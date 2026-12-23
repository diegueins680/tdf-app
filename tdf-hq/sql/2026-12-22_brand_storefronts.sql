-- Brand storefronts (MKT-BRAND-STORE-001, MKT-BRAND-INVITE-001,
-- MKT-STORE-LISTING-001; ADR 0138).
--
-- 1. `brand` ("Marca") becomes a directory profile kind for designers, makers
--    and other merchants that are not musical acts, and may own a merch store.
-- 2. Staff-issued, single-use merchant invitation links. Only a SHA-256 digest
--    of each token is stored. A redeemed, unrevoked link lets its account open
--    a store without the claim/verification queue: the store application of a
--    brand profile managed by that account is approved in the same
--    transaction, with the link's pilot commission. Products are still
--    reviewed by staff one by one.
-- 3. Every brand profile with an approved, active store owns exactly one
--    derived classified in the `merch-store` category, maintained by the same
--    directory_sync_profile_listing() that maintains artist listings.
--
-- Forward-only and idempotent.
\set ON_ERROR_STOP on
BEGIN;

SET LOCAL lock_timeout = '10s';
SET LOCAL statement_timeout = '10min';

-- ---------------------------------------------------------------------------
-- 1. Profile kind.
-- ---------------------------------------------------------------------------

DO $brand_profile_kind$
DECLARE
  existing RECORD;
BEGIN
  FOR existing IN
    SELECT conname FROM pg_constraint
    WHERE conrelid = 'directory_profile'::regclass AND contype = 'c'
      AND pg_get_constraintdef(oid) LIKE '%profile_kind%'
      AND pg_get_constraintdef(oid) NOT LIKE '%''brand''%'
  LOOP
    EXECUTE format('ALTER TABLE directory_profile DROP CONSTRAINT %I', existing.conname);
  END LOOP;
  IF NOT EXISTS (
    SELECT 1 FROM pg_constraint
    WHERE conrelid = 'directory_profile'::regclass
      AND conname = 'directory_profile_profile_kind_check'
  ) THEN
    ALTER TABLE directory_profile
      ADD CONSTRAINT directory_profile_profile_kind_check
      CHECK (profile_kind IN ('person','artist','band','project','organization','company','venue','studio','agency','label','distributor','school','brand'));
  END IF;
END
$brand_profile_kind$;

-- Kinds that may own a merch store. Musical acts were the original scope;
-- brands are merchants in their own right.
CREATE OR REPLACE FUNCTION merch_profile_kind_can_sell(kind_value TEXT)
RETURNS BOOLEAN
LANGUAGE SQL
IMMUTABLE
PARALLEL SAFE
AS $$
  SELECT kind_value IN ('artist','band','project','brand');
$$;

-- ---------------------------------------------------------------------------
-- 2. Merchant invitation links.
-- ---------------------------------------------------------------------------

CREATE TABLE IF NOT EXISTS merch_merchant_invitation (
  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
  token_sha256 TEXT NOT NULL UNIQUE CHECK (token_sha256 ~ '^[0-9a-f]{64}$'),
  invitee_label TEXT NOT NULL CHECK (char_length(btrim(invitee_label)) BETWEEN 1 AND 120),
  -- Pilot terms granted to the store this link opens. NULL keeps the default
  -- commission policy.
  pilot_commission_bps INTEGER CHECK (pilot_commission_bps BETWEEN 0 AND 10000),
  pilot_days INTEGER CHECK (pilot_days BETWEEN 1 AND 366),
  created_by_party_id BIGINT NOT NULL REFERENCES party(id) ON DELETE RESTRICT,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  expires_at TIMESTAMPTZ NOT NULL,
  redeemed_by_party_id BIGINT REFERENCES party(id) ON DELETE RESTRICT,
  redeemed_at TIMESTAMPTZ,
  revoked_at TIMESTAMPTZ,
  store_id UUID UNIQUE REFERENCES merch_store(id) ON DELETE RESTRICT,
  store_opened_at TIMESTAMPTZ,
  CONSTRAINT merch_merchant_invitation_window CHECK (
    expires_at > created_at AND expires_at <= created_at + INTERVAL '90 days'
  ),
  CONSTRAINT merch_merchant_invitation_pilot CHECK (
    (pilot_commission_bps IS NULL) = (pilot_days IS NULL)
  ),
  CONSTRAINT merch_merchant_invitation_redemption CHECK (
    (redeemed_by_party_id IS NULL) = (redeemed_at IS NULL)
  ),
  CONSTRAINT merch_merchant_invitation_redeemed_or_revoked CHECK (
    redeemed_at IS NULL OR revoked_at IS NULL
  ),
  CONSTRAINT merch_merchant_invitation_store CHECK (
    (store_id IS NULL) = (store_opened_at IS NULL)
    AND (store_id IS NULL OR redeemed_at IS NOT NULL)
  )
);

CREATE INDEX IF NOT EXISTS merch_merchant_invitation_created_idx
  ON merch_merchant_invitation (created_at DESC, id);
-- One open grant per account: a second link redeemed by the same account
-- before the first opened a store would be ambiguous.
CREATE UNIQUE INDEX IF NOT EXISTS merch_merchant_invitation_open_grant_uidx
  ON merch_merchant_invitation (redeemed_by_party_id)
  WHERE redeemed_by_party_id IS NOT NULL AND store_id IS NULL;

-- Store eligibility: a selling kind, published and allowed, owned by an active
-- manager, and either claimed, verified, or opened by a redeemed invitation.
CREATE OR REPLACE FUNCTION merch_validate_store_eligibility()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
  profile_record directory_profile%ROWTYPE;
BEGIN
  SELECT * INTO profile_record FROM directory_profile WHERE id = NEW.directory_profile_id FOR SHARE;
  IF NOT FOUND OR profile_record.subject_party_id <> NEW.seller_party_id THEN
    RAISE EXCEPTION 'Merch store seller must match its directory profile subject';
  END IF;
  IF NOT merch_profile_kind_can_sell(profile_record.profile_kind)
     OR profile_record.profile_status <> 'published'
     OR profile_record.moderation_status <> 'allowed' THEN
    RAISE EXCEPTION 'Only published, allowed artist, band, project, or brand profiles can request a merch store';
  END IF;
  IF NOT EXISTS (
    SELECT 1 FROM directory_profile_manager manager
    WHERE manager.profile_id = NEW.directory_profile_id
      AND manager.account_party_id = NEW.primary_owner_party_id
      AND manager.active AND manager.can_manage
  ) THEN
    RAISE EXCEPTION 'Merch store primary owner must be an active profile manager';
  END IF;
  IF EXISTS (
    SELECT 1 FROM directory_profile_manager manager
    WHERE manager.profile_id = NEW.directory_profile_id
      AND manager.account_party_id = NEW.primary_owner_party_id
      AND manager.active AND manager.can_manage
      AND manager.source_claim_id IS NOT NULL
    UNION ALL
    SELECT 1 FROM directory_verification verification
    WHERE verification.profile_id = NEW.directory_profile_id
      AND verification.status = 'verified'
  ) THEN
    RETURN NEW;
  END IF;
  -- Invitation path. The row lock makes concurrent requests take turns, so one
  -- invitation opens one store: the second request waits for the first to bind
  -- the invitation and then no longer finds an open grant.
  IF profile_record.profile_kind = 'brand' THEN
    PERFORM 1 FROM merch_merchant_invitation invitation
    WHERE invitation.redeemed_by_party_id = NEW.primary_owner_party_id
      AND invitation.revoked_at IS NULL
      AND (invitation.store_id IS NULL OR invitation.store_id = NEW.id)
    FOR UPDATE;
    IF FOUND THEN
      RETURN NEW;
    END IF;
  END IF;
  RAISE EXCEPTION 'Merch seller profile must be claimed, verified, or invited';
  RETURN NEW;
END $$;

-- ---------------------------------------------------------------------------
-- 3. Store-derived classified.
-- ---------------------------------------------------------------------------

INSERT INTO classified_category
  (id,catalog_id,code,name_es,name_en,description_es,description_en,current_slug,
   requirements,sort_order,active,workflow_state_id,source_name,source_version,intent)
SELECT '22000000-0000-4000-8000-000000000017'::uuid, catalog.id, 'merch-store',
       'Tienda de marca', 'Brand store',
       'Anuncio generado y sincronizado automáticamente desde la tienda activa de una marca.',
       'Listing generated and synchronized automatically from a brand''s active store.',
       'tienda-de-marca', '{"required":[],"derivation":"merch-store"}'::jsonb, 6, TRUE,
       state.id, 'TDF directory seed', '2026-12-22', 'offering'
FROM catalog_definition catalog
JOIN workflow_definition workflow ON workflow.id = catalog.workflow_id
JOIN workflow_state state ON state.workflow_id = workflow.id AND state.code = 'published'
WHERE catalog.code = 'classified-categories'
ON CONFLICT (code) DO NOTHING;

-- A store sells: its listing belongs on the offering side of the marketplace.
-- Repeated here so a category created by an earlier run is corrected too.
UPDATE classified_category SET intent = 'offering'
WHERE code = 'merch-store' AND intent <> 'offering';

-- Which derived category a profile currently earns, or NULL. Artist and band
-- profiles earn `artist-profile` by being public; a brand earns `merch-store`
-- only while its store is approved and active.
CREATE OR REPLACE FUNCTION directory_profile_listing_derivation(profile_id_value UUID)
RETURNS TEXT
LANGUAGE SQL
STABLE
AS $$
  SELECT CASE
    WHEN directory_profile_kind_is_artist(profile.profile_kind) THEN 'artist-profile'
    WHEN profile.profile_kind = 'brand' AND EXISTS (
      SELECT 1 FROM merch_store store
      WHERE store.directory_profile_id = profile.id
        AND store.application_status = 'approved'
        AND store.operational_status = 'active'
    ) THEN 'merch-store'
    ELSE NULL
  END
  FROM directory_profile profile
  WHERE profile.id = profile_id_value;
$$;

CREATE OR REPLACE FUNCTION directory_sync_profile_listing(profile_id_value UUID)
RETURNS UUID
LANGUAGE plpgsql
AS $$
DECLARE
  profile directory_profile%ROWTYPE;
  listing classified%ROWTYPE;
  store merch_store%ROWTYPE;
  derivation TEXT;
  category_id_value UUID;
  eligible BOOLEAN;
  publicly_listed BOOLEAN;
  title_value TEXT;
  description_value TEXT;
  slug_value TEXT;
  target_status TEXT;
  primary_location directory_profile_location%ROWTYPE;
  content_changed BOOLEAN;
BEGIN
  -- The row lock serializes this derivation with concurrent profile changes
  -- (reconciliation and recovery calls run outside the profile's own update).
  SELECT * INTO profile FROM directory_profile WHERE id = profile_id_value FOR UPDATE;
  IF NOT FOUND THEN
    RETURN NULL;
  END IF;

  derivation := directory_profile_listing_derivation(profile.id);
  eligible := derivation IS NOT NULL;
  publicly_listed := profile.profile_status = 'published'
    AND profile.visibility = 'public'
    AND profile.moderation_status = 'allowed'
    AND profile.canonical_profile_id IS NULL;

  SELECT * INTO listing FROM classified WHERE source_profile_id = profile.id;
  IF NOT FOUND AND NOT (eligible AND publicly_listed) THEN
    -- Draft, private, unlisted, moderated or non-deriving profiles are never advertised.
    RETURN NULL;
  END IF;

  IF derivation IS NULL THEN
    -- The listing exists but its source no longer earns it: keep its category
    -- and content and let the lifecycle below pause it.
    SELECT category.requirements->>'derivation' INTO derivation
    FROM classified_category category WHERE category.id = listing.category_id;
  END IF;

  IF derivation = 'merch-store' THEN
    SELECT * INTO store FROM merch_store WHERE directory_profile_id = profile.id;
    title_value := CASE
      WHEN length(btrim(coalesce(store.display_name, profile.public_name))) >= 5
        THEN left(btrim(coalesce(store.display_name, profile.public_name)), 160)
      ELSE btrim(coalesce(store.display_name, profile.public_name)) || ' · Tienda'
    END;
    description_value := CASE
      WHEN length(btrim(coalesce(store.description, ''))) >= 20 THEN left(btrim(store.description), 10000)
      WHEN length(btrim(coalesce(profile.bio, ''))) >= 20 THEN left(btrim(profile.bio), 10000)
      ELSE btrim(profile.public_name)
        || ' tiene su tienda en TDF. Visita su perfil para ver sus productos y contactarle.'
    END;
  ELSE
    title_value := CASE
      WHEN length(btrim(profile.public_name)) >= 5 THEN left(btrim(profile.public_name), 160)
      ELSE btrim(profile.public_name) || CASE WHEN profile.profile_kind = 'band' THEN ' · Banda' ELSE ' · Artista' END
    END;
    description_value := CASE
      WHEN length(btrim(coalesce(profile.bio, ''))) >= 20 THEN left(btrim(profile.bio), 10000)
      ELSE btrim(profile.public_name)
        || CASE WHEN profile.profile_kind = 'band' THEN ' es una banda' ELSE ' es artista' END
        || ' del Directorio Musical TDF. Visita su perfil para conocer su música y contactarle.'
    END;
  END IF;

  SELECT id INTO category_id_value FROM classified_category WHERE code = derivation;
  IF category_id_value IS NULL THEN
    RAISE EXCEPTION '% classified category is missing', derivation;
  END IF;

  PERFORM set_config('tdf.directory_listing_sync', 'on', true);

  IF listing.id IS NULL THEN
    slug_value := left(profile.slug, 150) || CASE WHEN derivation = 'merch-store' THEN '-tienda' ELSE '-perfil' END;
    IF EXISTS (SELECT 1 FROM classified WHERE slug = slug_value) THEN
      slug_value := left(profile.slug, 140)
        || CASE WHEN derivation = 'merch-store' THEN '-tienda-' ELSE '-perfil-' END
        || left(md5(profile.id::text), 8);
    END IF;
    INSERT INTO classified (
      author_profile_id, source_profile_id, category_id, title, slug, description,
      status, moderation_status, onsite, remote, available_to_travel, service_radius_km,
      expires_at, published_at
    ) VALUES (
      profile.id, profile.id, category_id_value, title_value, slug_value, description_value,
      'published', 'allowed',
      profile.onsite OR NOT (profile.onsite OR profile.remote OR profile.available_to_travel),
      profile.remote, profile.available_to_travel, profile.travel_radius_km,
      'infinity'::timestamptz, now()
    )
    ON CONFLICT (source_profile_id) WHERE source_profile_id IS NOT NULL DO NOTHING;
    SELECT * INTO listing FROM classified WHERE source_profile_id = profile.id;
  END IF;

  content_changed := listing.title IS DISTINCT FROM title_value
    OR listing.description IS DISTINCT FROM description_value
    OR listing.category_id IS DISTINCT FROM category_id_value
    OR listing.onsite IS DISTINCT FROM (profile.onsite OR NOT (profile.onsite OR profile.remote OR profile.available_to_travel))
    OR listing.remote IS DISTINCT FROM profile.remote
    OR listing.available_to_travel IS DISTINCT FROM profile.available_to_travel
    OR listing.service_radius_km IS DISTINCT FROM profile.travel_radius_km
    OR listing.expires_at IS DISTINCT FROM 'infinity'::timestamptz;
  IF content_changed THEN
    UPDATE classified SET
      title = title_value,
      description = description_value,
      category_id = category_id_value,
      onsite = profile.onsite OR NOT (profile.onsite OR profile.remote OR profile.available_to_travel),
      remote = profile.remote,
      available_to_travel = profile.available_to_travel,
      service_radius_km = profile.travel_radius_km,
      expires_at = 'infinity'::timestamptz,
      updated_at = now(),
      version = version + 1
    WHERE id = listing.id;
  END IF;

  -- Taxonomy mirrors the profile.
  DELETE FROM classified_genre item WHERE item.classified_id = listing.id
    AND NOT EXISTS (SELECT 1 FROM directory_profile_genre source WHERE source.profile_id = profile.id AND source.genre_id = item.genre_id);
  INSERT INTO classified_genre (classified_id, genre_id)
    SELECT listing.id, source.genre_id FROM directory_profile_genre source WHERE source.profile_id = profile.id
    ON CONFLICT DO NOTHING;
  DELETE FROM classified_instrument item WHERE item.classified_id = listing.id
    AND NOT EXISTS (SELECT 1 FROM directory_profile_instrument source WHERE source.profile_id = profile.id AND source.instrument_id = item.instrument_id);
  INSERT INTO classified_instrument (classified_id, instrument_id)
    SELECT listing.id, source.instrument_id FROM directory_profile_instrument source WHERE source.profile_id = profile.id
    ON CONFLICT DO NOTHING;
  DELETE FROM classified_profession item WHERE item.classified_id = listing.id
    AND NOT EXISTS (SELECT 1 FROM directory_profile_profession source WHERE source.profile_id = profile.id AND source.profession_id = item.profession_id);
  INSERT INTO classified_profession (classified_id, profession_id)
    SELECT listing.id, source.profession_id FROM directory_profile_profession source WHERE source.profile_id = profile.id
    ON CONFLICT DO NOTHING;

  -- Location never exceeds the profile's public precision: sector labels and
  -- commercial coordinates are reduced to the city; private locations are
  -- never read.
  SELECT * INTO primary_location FROM directory_profile_location item
   WHERE item.profile_id = profile.id
   ORDER BY item.primary_location DESC, item.created_at, item.id
   LIMIT 1;
  DELETE FROM classified_location item WHERE item.classified_id = listing.id
    AND (primary_location.id IS NULL OR NOT (
      item.country_id = primary_location.country_id
      AND item.subdivision_id IS NOT DISTINCT FROM CASE WHEN primary_location.precision = 'country' THEN NULL ELSE primary_location.subdivision_id END
      AND item.city_id IS NOT DISTINCT FROM CASE WHEN primary_location.precision IN ('city','sector','commercial_exact') THEN primary_location.city_id END
      AND item.metropolitan_area_id IS NOT DISTINCT FROM CASE WHEN primary_location.precision IN ('metro','city','sector','commercial_exact') THEN primary_location.metropolitan_area_id END
    ));
  IF primary_location.id IS NOT NULL THEN
    INSERT INTO classified_location (classified_id, country_id, subdivision_id, city_id, metropolitan_area_id, service_radius_km)
    SELECT listing.id, primary_location.country_id,
      CASE WHEN primary_location.precision = 'country' THEN NULL ELSE primary_location.subdivision_id END,
      CASE WHEN primary_location.precision IN ('city','sector','commercial_exact') THEN primary_location.city_id END,
      CASE WHEN primary_location.precision IN ('metro','city','sector','commercial_exact') THEN primary_location.metropolitan_area_id END,
      primary_location.service_radius_km
    WHERE NOT EXISTS (SELECT 1 FROM classified_location existing WHERE existing.classified_id = listing.id)
    ON CONFLICT DO NOTHING;
    UPDATE classified_location item
       SET service_radius_km = primary_location.service_radius_km
     WHERE item.classified_id = listing.id
       AND item.service_radius_km IS DISTINCT FROM primary_location.service_radius_km;
  END IF;

  -- Lifecycle: published while the source earns the listing and is publicly
  -- listed, paused otherwise. Moderator decisions (moderated, withdrawn,
  -- rejected) are final and are never reverted by the source.
  target_status := CASE WHEN eligible AND publicly_listed THEN 'published' ELSE 'paused' END;
  SELECT * INTO listing FROM classified WHERE id = listing.id;
  IF listing.status <> target_status AND listing.moderation_status = 'allowed' AND (
       (target_status = 'published' AND listing.status IN ('paused','expired','draft'))
    OR (target_status = 'paused' AND listing.status = 'published')
  ) THEN
    UPDATE classified SET status = target_status, expires_at = 'infinity'::timestamptz WHERE id = listing.id;
  END IF;

  PERFORM set_config('tdf.directory_listing_sync', 'off', true);
  PERFORM directory_refresh_classified_search(listing.id);
  RETURN listing.id;
END
$$;

-- Store approval, suspension, closure and renaming re-derive the listing in
-- the same transaction as the store change.
CREATE OR REPLACE FUNCTION merch_store_listing_sync_trigger()
RETURNS trigger
LANGUAGE plpgsql
AS $$
BEGIN
  PERFORM directory_sync_profile_listing(NEW.directory_profile_id);
  RETURN NEW;
END
$$;
DROP TRIGGER IF EXISTS merch_store_listing_sync_trigger ON merch_store;
CREATE TRIGGER merch_store_listing_sync_trigger
AFTER INSERT OR UPDATE OF application_status, operational_status, display_name, description, directory_profile_id
ON merch_store
FOR EACH ROW EXECUTE FUNCTION merch_store_listing_sync_trigger();

-- The read-only audit, now judging a listing by the derivation its profile
-- earns: a published store listing of a public brand is consistent, and a
-- brand whose store is active but has no listing is reported as missing. A
-- store listing takes its title from the store, so the profile-name
-- comparison stays with artist listings. Release verification raises on
-- these findings.
CREATE OR REPLACE FUNCTION directory_artist_listing_audit()
RETURNS TABLE(finding_kind TEXT, profile_id UUID, classified_id UUID, detail JSONB)
LANGUAGE SQL
STABLE
AS $$
  WITH profiles AS (
    SELECT profile.*,
      directory_profile_kind_is_artist(profile.profile_kind) AS is_artist,
      directory_profile_listing_derivation(profile.id) AS derivation,
      (profile.profile_status = 'published' AND profile.visibility = 'public'
        AND profile.moderation_status = 'allowed' AND profile.canonical_profile_id IS NULL) AS is_public
    FROM directory_profile profile
  ), derived AS (
    SELECT item.*, document.image_url AS document_image_url, document.source_status AS document_status,
      category.code AS category_code
    FROM classified item
    JOIN classified_category category ON category.id = item.category_id
    LEFT JOIN directory_search_document document
      ON document.entity_kind = 'classified' AND document.entity_id = item.id::text
    WHERE item.source_profile_id IS NOT NULL
  )
  SELECT 'missing_listing', profiles.id, NULL::uuid,
         jsonb_build_object('slug', profiles.slug, 'kind', profiles.profile_kind)
  FROM profiles
  WHERE profiles.derivation IS NOT NULL AND profiles.is_public
    AND NOT EXISTS (SELECT 1 FROM classified item WHERE item.source_profile_id = profiles.id)
  UNION ALL
  SELECT 'duplicate_derived_listing', derived.source_profile_id, derived.id,
         jsonb_build_object('count', count(*) OVER (PARTITION BY derived.source_profile_id))
  FROM derived
  WHERE (SELECT count(*) FROM classified item WHERE item.source_profile_id = derived.source_profile_id) > 1
  UNION ALL
  SELECT 'public_listing_non_public_profile', profiles.id, derived.id,
         jsonb_build_object('profileStatus', profiles.profile_status, 'visibility', profiles.visibility,
                            'moderation', profiles.moderation_status, 'listingStatus', derived.status)
  FROM derived JOIN profiles ON profiles.id = derived.source_profile_id
  WHERE derived.status = 'published' AND NOT (profiles.is_public AND profiles.derivation IS NOT NULL)
  UNION ALL
  SELECT 'unpublished_listing_public_profile', profiles.id, derived.id,
         jsonb_build_object('listingStatus', derived.status, 'listingModeration', derived.moderation_status)
  FROM derived JOIN profiles ON profiles.id = derived.source_profile_id
  WHERE derived.status <> 'published' AND profiles.is_public AND profiles.derivation IS NOT NULL
  UNION ALL
  SELECT 'orphaned_listing_non_artist_profile', profiles.id, derived.id,
         jsonb_build_object('kind', profiles.profile_kind, 'listingStatus', derived.status)
  FROM derived JOIN profiles ON profiles.id = derived.source_profile_id
  WHERE profiles.derivation IS NULL AND derived.status = 'published'
  UNION ALL
  SELECT 'inconsistent_listing_image', derived.source_profile_id, derived.id,
         jsonb_build_object('documentImage', derived.document_image_url,
                            'profileImage', directory_profile_preview_image_url(derived.source_profile_id))
  FROM derived
  WHERE derived.document_status IS NOT NULL
    AND derived.document_image_url IS DISTINCT FROM directory_profile_preview_image_url(derived.source_profile_id)
  UNION ALL
  SELECT 'stale_listing_search_document', derived.source_profile_id, derived.id,
         jsonb_build_object('listingStatus', derived.status, 'documentStatus', derived.document_status)
  FROM derived
  WHERE derived.status = 'published' AND derived.document_status IS DISTINCT FROM 'published'
  UNION ALL
  SELECT 'diverged_listing_content', profiles.id, derived.id,
         jsonb_build_object('listingTitle', derived.title, 'profileName', profiles.public_name)
  FROM derived JOIN profiles ON profiles.id = derived.source_profile_id
  -- Judged by the listing's own category: a suspended or closed store earns no
  -- derivation, yet its paused listing still carries the store's name.
  WHERE derived.category_code IS DISTINCT FROM 'merch-store'
    AND derived.title NOT IN (left(btrim(profiles.public_name), 160),
                              btrim(profiles.public_name) || ' · Banda',
                              btrim(profiles.public_name) || ' · Artista')
  UNION ALL
  -- Manual listings by artist profiles that look like a profile ad. Their
  -- categories carry different semantics (seeking musician, services, ...),
  -- so they are reported for human review and never merged automatically.
  SELECT 'ambiguous_manual_artist_listing', profiles.id, item.id,
         jsonb_build_object('slug', item.slug, 'title', item.title, 'status', item.status,
                            'category', category.code)
  FROM classified item
  JOIN profiles ON profiles.id = item.author_profile_id
  JOIN classified_category category ON category.id = item.category_id
  WHERE item.source_profile_id IS NULL
    AND profiles.is_artist
    AND item.status IN ('draft','pending_moderation','published','paused')
    AND (directory_normalize_text(item.title) = directory_normalize_text(profiles.public_name)
         OR directory_normalize_text(item.title) LIKE directory_normalize_text(profiles.public_name) || '%');
$$;

-- Recovery path, now covering both derivations.
CREATE OR REPLACE FUNCTION directory_reconcile_artist_listings()
RETURNS TABLE(profile_id UUID, classified_id UUID, listing_status TEXT)
LANGUAGE plpgsql
AS $$
DECLARE
  candidate RECORD;
  synced UUID;
BEGIN
  FOR candidate IN
    SELECT profile.id FROM directory_profile profile
    WHERE directory_profile_listing_derivation(profile.id) IS NOT NULL
       OR EXISTS (SELECT 1 FROM classified item WHERE item.source_profile_id = profile.id)
    ORDER BY profile.id
  LOOP
    synced := directory_sync_profile_listing(candidate.id);
    profile_id := candidate.id;
    classified_id := synced;
    listing_status := (SELECT item.status FROM classified item WHERE item.id = synced);
    RETURN NEXT;
  END LOOP;
END
$$;

COMMENT ON TABLE merch_merchant_invitation IS 'Staff-issued single-use merchant invitation. Redeeming binds it to one account; that account''s first brand store opens approved with the pilot commission.';
COMMENT ON FUNCTION directory_profile_listing_derivation(UUID) IS 'Derived classified category a profile currently earns: artist-profile, merch-store or NULL.';

COMMIT;
