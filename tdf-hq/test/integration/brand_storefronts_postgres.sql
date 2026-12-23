-- Integration assertions for 2026-12-22_brand_storefronts. Runs against a
-- disposable database that already has the migration applied. Every block
-- raises on the first violated expectation.
\set ON_ERROR_STOP on

CREATE OR REPLACE FUNCTION pg_temp.expect(condition BOOLEAN, message TEXT)
RETURNS VOID LANGUAGE plpgsql AS $$
BEGIN
  IF condition IS DISTINCT FROM TRUE THEN
    RAISE EXCEPTION 'assertion failed: %', message;
  END IF;
END
$$;

CREATE OR REPLACE FUNCTION pg_temp.expect_failure(statement TEXT, message TEXT)
RETURNS VOID LANGUAGE plpgsql AS $$
BEGIN
  BEGIN
    EXECUTE statement;
  EXCEPTION WHEN OTHERS THEN
    RETURN;
  END;
  RAISE EXCEPTION 'assertion failed (statement succeeded): %', message;
END
$$;

-- Fixture ---------------------------------------------------------------------
INSERT INTO party (id, display_name, is_org, created_at) VALUES
  (920001, 'Brand Owner', FALSE, now()),
  (920002, 'Brand Subject', TRUE, now()),
  (920003, 'Staff Issuer', FALSE, now()),
  (920004, 'Uninvited Owner', FALSE, now()),
  (920005, 'Uninvited Brand', TRUE, now()),
  (920006, 'Band Subject', TRUE, now())
ON CONFLICT (id) DO NOTHING;

CREATE OR REPLACE FUNCTION pg_temp.make_profile(
  slug_value TEXT, kind_value TEXT, name_value TEXT, subject_value BIGINT, owner_value BIGINT)
RETURNS UUID LANGUAGE plpgsql AS $$
DECLARE profile_id_value UUID := gen_random_uuid();
BEGIN
  INSERT INTO directory_profile (id, subject_party_id, profile_kind, public_name, slug, bio,
    portfolio, profile_status, visibility, moderation_status, completeness_score, published_at)
  VALUES (profile_id_value, subject_value, kind_value, name_value, slug_value,
    'Perfil de prueba con una biografía suficientemente larga para el anuncio.',
    '[]'::jsonb, 'published', 'public', 'allowed', .8, now());
  INSERT INTO directory_profile_manager(profile_id, account_party_id, can_view_private, can_edit,
    can_publish, can_contact, can_manage, active, granted_by)
  VALUES (profile_id_value, owner_value, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, owner_value);
  RETURN profile_id_value;
END
$$;

CREATE OR REPLACE FUNCTION pg_temp.make_store(profile_value UUID, subject_value BIGINT, owner_value BIGINT, slug_value TEXT, name_value TEXT)
RETURNS UUID LANGUAGE plpgsql AS $$
DECLARE store_id_value UUID := gen_random_uuid();
BEGIN
  INSERT INTO merch_store(id, directory_profile_id, seller_party_id, primary_owner_party_id, slug,
    display_name, application_note, application_idempotency_key, application_request_sha256)
  VALUES (store_id_value, profile_value, subject_value, owner_value, slug_value, name_value,
    'Solicitud de tienda de prueba', 'brand-store-test-' || slug_value, repeat('a', 64));
  RETURN store_id_value;
END
$$;

DO $brand_kind$
DECLARE
  brand_profile UUID;
  uninvited_profile UUID;
  band_profile UUID;
  store_value UUID;
  band_store UUID;
  listing classified%ROWTYPE;
  category_code TEXT;
BEGIN
  -- 1. `brand` is an accepted profile kind; unknown kinds still are not.
  brand_profile := pg_temp.make_profile('bonk-test-brand', 'brand', 'Bonk Test', 920002, 920001);
  PERFORM pg_temp.expect_failure(
    $q$INSERT INTO directory_profile (subject_party_id, profile_kind, public_name, slug) VALUES (920002,'merchant','X','bad-kind-profile')$q$,
    'unknown profile kinds are rejected');

  -- 2. A public brand without a store earns no listing.
  PERFORM pg_temp.expect(directory_profile_listing_derivation(brand_profile) IS NULL,
    'brand without store has no derivation');
  PERFORM pg_temp.expect(NOT EXISTS (SELECT 1 FROM classified WHERE source_profile_id = brand_profile),
    'brand without store has no classified');

  -- 3. An uninvited, unverified, unclaimed brand cannot open a store.
  uninvited_profile := pg_temp.make_profile('uninvited-brand', 'brand', 'Uninvited Brand', 920005, 920004);
  PERFORM pg_temp.expect_failure(
    format($q$SELECT pg_temp.make_store(%L, 920005, 920004, 'uninvited-store', 'Uninvited Store')$q$, uninvited_profile),
    'uninvited brand cannot open a store');

  -- 4. Invitation constraints.
  PERFORM pg_temp.expect_failure(
    $q$INSERT INTO merch_merchant_invitation(token_sha256, invitee_label, created_by_party_id, expires_at) VALUES (repeat('b',64),'Too long',920003, now() + interval '91 days')$q$,
    'invitation cannot outlive 90 days');
  PERFORM pg_temp.expect_failure(
    $q$INSERT INTO merch_merchant_invitation(token_sha256, invitee_label, pilot_commission_bps, created_by_party_id, expires_at) VALUES (repeat('c',64),'Half pilot',0,920003, now() + interval '30 days')$q$,
    'pilot commission needs a pilot length');
  INSERT INTO merch_merchant_invitation(token_sha256, invitee_label, pilot_commission_bps, pilot_days,
    created_by_party_id, expires_at, redeemed_by_party_id, redeemed_at)
  VALUES (repeat('d', 64), 'Bonk Test', 0, 90, 920003, now() + interval '30 days', 920001, now());
  PERFORM pg_temp.expect_failure(
    $q$INSERT INTO merch_merchant_invitation(token_sha256, invitee_label, created_by_party_id, expires_at, redeemed_by_party_id, redeemed_at) VALUES (repeat('e',64),'Second grant',920003, now() + interval '30 days', 920001, now())$q$,
    'one open grant per account');

  -- 5. The invited account opens a store on its brand profile; a store that is
  --    only requested earns no listing yet.
  store_value := pg_temp.make_store(brand_profile, 920002, 920001, 'bonk-test', 'Bonk Test Store');
  PERFORM pg_temp.expect(NOT EXISTS (SELECT 1 FROM classified WHERE source_profile_id = brand_profile),
    'requested store has no classified');

  -- 6. Approval publishes exactly one listing in the merch-store category.
  UPDATE merch_store SET application_status = 'approved', operational_status = 'active',
    reviewed_by = 920003, reviewed_at = now(), activated_at = now() WHERE id = store_value;
  SELECT * INTO listing FROM classified WHERE source_profile_id = brand_profile;
  SELECT code INTO category_code FROM classified_category WHERE id = listing.category_id;
  PERFORM pg_temp.expect(listing.status = 'published', 'active store publishes its listing');
  PERFORM pg_temp.expect(category_code = 'merch-store', 'store listing uses the merch-store category');
  PERFORM pg_temp.expect(listing.title = 'Bonk Test Store', 'listing title follows the store name');
  PERFORM pg_temp.expect(listing.slug = 'bonk-test-brand-tienda', 'listing slug derives from the profile slug');
  PERFORM pg_temp.expect(listing.expires_at = 'infinity'::timestamptz, 'store listing never expires');
  PERFORM pg_temp.expect((SELECT count(*) FROM classified WHERE source_profile_id = brand_profile) = 1,
    'exactly one listing per brand');
  PERFORM pg_temp.expect((SELECT intent FROM classified_category WHERE code = 'merch-store') = 'offering',
    'a store listing is an offer, not a request');
  -- Release verification raises on any audit finding about this listing.
  PERFORM pg_temp.expect(NOT EXISTS (
      SELECT 1 FROM directory_artist_listing_audit()
      WHERE profile_id = brand_profile OR classified_id = listing.id),
    'the listing audit accepts a published brand store listing');

  -- 7. Renaming the store renames the listing; the listing is not editable by hand.
  UPDATE merch_store SET display_name = 'Bonk Bonk Bonk' WHERE id = store_value;
  PERFORM pg_temp.expect((SELECT title FROM classified WHERE id = listing.id) = 'Bonk Bonk Bonk',
    'listing follows a store rename');
  PERFORM pg_temp.expect_failure(
    format($q$UPDATE classified SET title = 'Edited by hand' WHERE id = %L$q$, listing.id),
    'derived store listing is read-only');

  -- 8. Suspension pauses, reactivation resumes the same row.
  UPDATE merch_store SET operational_status = 'suspended', suspended_at = now(),
    suspension_reason = 'Suspendida para la prueba' WHERE id = store_value;
  PERFORM pg_temp.expect((SELECT status FROM classified WHERE id = listing.id) = 'paused',
    'suspended store pauses its listing');
  PERFORM pg_temp.expect(NOT EXISTS (
      SELECT 1 FROM directory_artist_listing_audit()
      WHERE profile_id = brand_profile OR classified_id = listing.id),
    'the listing audit accepts the paused listing of a suspended store named differently from its profile');
  UPDATE merch_store SET operational_status = 'active', suspended_at = NULL,
    suspension_reason = NULL WHERE id = store_value;
  PERFORM pg_temp.expect((SELECT status FROM classified WHERE id = listing.id) = 'published',
    'reactivated store resumes its listing');
  PERFORM pg_temp.expect((SELECT count(*) FROM classified WHERE source_profile_id = brand_profile) = 1,
    'reactivation reuses the listing');

  -- 9. Unpublishing the profile pauses the listing too.
  UPDATE directory_profile SET profile_status = 'paused' WHERE id = brand_profile;
  PERFORM pg_temp.expect((SELECT status FROM classified WHERE id = listing.id) = 'paused',
    'paused profile pauses the store listing');
  UPDATE directory_profile SET profile_status = 'published' WHERE id = brand_profile;
  PERFORM pg_temp.expect((SELECT status FROM classified WHERE id = listing.id) = 'published',
    'republished profile resumes the store listing');

  -- 10. Artist derivation is unchanged: a band still earns artist-profile, and
  --     its store does not change that.
  band_profile := pg_temp.make_profile('brand-test-band', 'band', 'Brand Test Band', 920006, 920004);
  SELECT code INTO category_code FROM classified_category category
    JOIN classified item ON item.category_id = category.id WHERE item.source_profile_id = band_profile;
  PERFORM pg_temp.expect(category_code = 'artist-profile', 'band keeps the artist-profile listing');
  INSERT INTO directory_verification(profile_id, verification_type, status, verified_by, verified_at)
  VALUES (band_profile, 'organization', 'verified', 920003, now());
  band_store := pg_temp.make_store(band_profile, 920006, 920004, 'brand-test-band', 'Brand Test Band Merch');
  UPDATE merch_store SET application_status = 'approved', operational_status = 'active',
    reviewed_by = 920003, reviewed_at = now(), activated_at = now() WHERE id = band_store;
  SELECT code INTO category_code FROM classified_category category
    JOIN classified item ON item.category_id = category.id WHERE item.source_profile_id = band_profile;
  PERFORM pg_temp.expect(category_code = 'artist-profile', 'band with a store keeps artist-profile');
  PERFORM pg_temp.expect((SELECT title FROM classified WHERE source_profile_id = band_profile) = 'Brand Test Band',
    'band listing title still follows the profile');

  -- 11. Reconciliation is a no-op on a consistent database and covers brands.
  PERFORM pg_temp.expect(EXISTS (
    SELECT 1 FROM directory_reconcile_artist_listings() result
    WHERE result.profile_id = brand_profile AND result.listing_status = 'published'),
    'reconciliation covers brand store listings');

  -- 12. A revoked invitation no longer opens stores.
  UPDATE merch_merchant_invitation SET revoked_at = now(), redeemed_by_party_id = NULL, redeemed_at = NULL
    WHERE token_sha256 = repeat('d', 64);
  PERFORM pg_temp.expect_failure(
    format($q$UPDATE merch_store SET primary_owner_party_id = primary_owner_party_id WHERE id = %L$q$, store_value),
    'eligibility is re-checked without a live invitation');
END
$brand_kind$;
