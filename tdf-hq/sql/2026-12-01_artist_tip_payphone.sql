BEGIN;

-- ADR 0137: propinas a artistas con split de PayPhone.
-- Cada propina por PayPhone es una fila con su reparto y su receptor
-- congelados y un checkout canónico de dominio 'artist_tip'. Solo la
-- reconciliación con evidencia verificada del proveedor puede marcarla pagada.
-- El camino Stripe (artist_tip, PAY-TIP-001) no cambia.
-- Aditiva e idempotente; el rollback está en
-- 2026-12-01_artist_tip_payphone_rollback.sql.

-- ---------------------------------------------------------------------------
-- 1. La propina. amount = platform_fee + processing_fee + artist_amount.
--    El receptor es la cuenta de cobro de PayPhone del perfil público del
--    artista en el directorio; su identificación se copia al crear la propina.
-- ---------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS artist_tip_charge (
  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
  artist_party_id BIGINT NOT NULL REFERENCES party(id),
  artist_profile_id BIGINT NOT NULL REFERENCES artist_profile(id),
  directory_profile_id UUID NOT NULL REFERENCES directory_profile(id),
  provider TEXT NOT NULL,
  amount_minor BIGINT NOT NULL,
  currency TEXT NOT NULL,
  platform_fee_minor BIGINT NOT NULL CHECK (platform_fee_minor >= 0),
  processing_fee_minor BIGINT NOT NULL CHECK (processing_fee_minor >= 0),
  processing_fee_payer TEXT NOT NULL,
  artist_amount_minor BIGINT NOT NULL CHECK (artist_amount_minor > 0),
  payout_account_id UUID NOT NULL REFERENCES marketplace_payout_account(id),
  payout_identifier_type TEXT NOT NULL,
  payout_identifier TEXT NOT NULL,
  checkout_id UUID NOT NULL REFERENCES commerce_checkout_session(id),
  tipper_email TEXT NOT NULL,
  tipper_name TEXT,
  message TEXT,
  idempotency_key TEXT NOT NULL,
  request_sha256 TEXT NOT NULL,
  status TEXT NOT NULL DEFAULT 'pending',
  expires_at TIMESTAMPTZ NOT NULL,
  paid_at TIMESTAMPTZ,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  version BIGINT NOT NULL DEFAULT 1,
  CONSTRAINT artist_tip_charge_provider_check CHECK (provider = 'payphone'),
  -- Límites de ADR 0137: USD 1,00 a USD 500,00, solo USD.
  CONSTRAINT artist_tip_charge_amount_check CHECK (amount_minor BETWEEN 100 AND 50000),
  CONSTRAINT artist_tip_charge_currency_check CHECK (currency = 'USD'),
  CONSTRAINT artist_tip_charge_payer_check CHECK (processing_fee_payer IN ('provider','platform')),
  CONSTRAINT artist_tip_charge_split_check
    CHECK (amount_minor = platform_fee_minor + processing_fee_minor + artist_amount_minor),
  CONSTRAINT artist_tip_charge_identifier_check
    CHECK ((payout_identifier_type = 'identification' AND payout_identifier ~ '^[0-9]{10}([0-9]{3})?$')
        OR (payout_identifier_type = 'phone' AND payout_identifier ~ '^\+[1-9][0-9]{7,14}$')),
  CONSTRAINT artist_tip_charge_idempotency_check
    CHECK (idempotency_key ~ '^[A-Za-z0-9_-]{1,128}$' AND request_sha256 ~ '^[0-9a-f]{64}$'),
  CONSTRAINT artist_tip_charge_status_check CHECK (status IN ('pending','paid','failed','expired')),
  CONSTRAINT artist_tip_charge_paid_check CHECK ((status = 'paid') = (paid_at IS NOT NULL)),
  CONSTRAINT artist_tip_charge_checkout_key UNIQUE (checkout_id),
  CONSTRAINT artist_tip_charge_idempotency_key UNIQUE (artist_party_id, idempotency_key)
);
CREATE INDEX IF NOT EXISTS artist_tip_charge_artist_created_idx
  ON artist_tip_charge (artist_party_id, created_at DESC);

-- ---------------------------------------------------------------------------
-- 2. Transiciones y congelamiento. Debe coincidir con
--    TDF.Commerce.ArtistTip.allowedTipChargeTransition. Una propina vencida
--    que aun así recibe dinero verificado pasa a pagada: PayPhone ya repartió
--    el cobro y el registro debe decir la verdad.
-- ---------------------------------------------------------------------------
CREATE OR REPLACE FUNCTION artist_tip_charge_transition_allowed(from_status TEXT, to_status TEXT)
RETURNS BOOLEAN
LANGUAGE sql
IMMUTABLE
PARALLEL SAFE
AS $$
  SELECT from_status = to_status OR (from_status, to_status) IN (
    ('pending','paid'), ('pending','failed'), ('pending','expired'), ('expired','paid')
  );
$$;

CREATE OR REPLACE FUNCTION artist_tip_charge_guard()
RETURNS trigger
LANGUAGE plpgsql
AS $$
BEGIN
  IF NOT artist_tip_charge_transition_allowed(OLD.status, NEW.status) THEN
    RAISE EXCEPTION 'undeclared artist tip transition: % -> %', OLD.status, NEW.status
      USING ERRCODE = '23514';
  END IF;
  IF NEW.artist_party_id <> OLD.artist_party_id OR NEW.artist_profile_id <> OLD.artist_profile_id
     OR NEW.directory_profile_id <> OLD.directory_profile_id OR NEW.provider <> OLD.provider
     OR NEW.amount_minor <> OLD.amount_minor OR NEW.currency <> OLD.currency
     OR NEW.platform_fee_minor <> OLD.platform_fee_minor
     OR NEW.processing_fee_minor <> OLD.processing_fee_minor
     OR NEW.processing_fee_payer <> OLD.processing_fee_payer
     OR NEW.artist_amount_minor <> OLD.artist_amount_minor
     OR NEW.payout_account_id <> OLD.payout_account_id
     OR NEW.payout_identifier_type <> OLD.payout_identifier_type
     OR NEW.payout_identifier <> OLD.payout_identifier
     OR NEW.checkout_id <> OLD.checkout_id
     OR NEW.idempotency_key <> OLD.idempotency_key
     OR NEW.request_sha256 <> OLD.request_sha256 THEN
    RAISE EXCEPTION 'artist tip amounts, split and recipient are frozen at creation'
      USING ERRCODE = '23514';
  END IF;
  -- Una propina solo pasa a pagada con evidencia verificada del proveedor
  -- ligada a su propio checkout canónico, por el monto y la moneda exactos.
  IF NEW.status = 'paid' AND OLD.status <> 'paid' AND NOT EXISTS (
       SELECT 1 FROM commerce_checkout_session checkout
       WHERE checkout.id = NEW.checkout_id
         AND checkout.domain_type = 'artist_tip'
         AND checkout.domain_order_id = NEW.id::text
         AND checkout.total_minor = NEW.amount_minor
         AND checkout.currency = NEW.currency
         AND commerce_checkout_has_verified_payment(checkout)
     ) THEN
    RAISE EXCEPTION 'Artist tip cannot become paid without bound verified payment evidence'
      USING ERRCODE = '23514';
  END IF;
  RETURN NEW;
END;
$$;

DROP TRIGGER IF EXISTS artist_tip_charge_guard_trigger ON artist_tip_charge;
CREATE TRIGGER artist_tip_charge_guard_trigger
BEFORE UPDATE ON artist_tip_charge
FOR EACH ROW EXECUTE FUNCTION artist_tip_charge_guard();

-- Una propina nace pendiente: nadie inserta una ya pagada.
CREATE OR REPLACE FUNCTION artist_tip_charge_guard_insert()
RETURNS trigger
LANGUAGE plpgsql
AS $$
BEGIN
  IF NEW.status <> 'pending' OR NEW.paid_at IS NOT NULL THEN
    RAISE EXCEPTION 'artist tips are created pending' USING ERRCODE = '23514';
  END IF;
  RETURN NEW;
END;
$$;

DROP TRIGGER IF EXISTS artist_tip_charge_insert_trigger ON artist_tip_charge;
CREATE TRIGGER artist_tip_charge_insert_trigger
BEFORE INSERT ON artist_tip_charge
FOR EACH ROW EXECUTE FUNCTION artist_tip_charge_guard_insert();

-- ---------------------------------------------------------------------------
-- 3. Sincronización con el checkout canónico (mismo patrón que los acuerdos).
--    El checkout de una propina solo pasa a pagado con evidencia verificada;
--    al pasar, la propina queda pagada. Orden de bloqueo: (checkout) ->
--    propina; el ejecutor bloquea la propina dentro de la transacción que
--    registra el intento y nunca bloquea después el checkout.
-- ---------------------------------------------------------------------------
CREATE OR REPLACE FUNCTION artist_tip_checkout_require_verified_payment()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.domain_type = 'artist_tip'
     AND NEW.status = 'paid'
     AND OLD.status <> 'paid'
     AND NOT commerce_checkout_has_verified_payment(NEW) THEN
    RAISE EXCEPTION 'Artist tip checkout cannot become paid without bound verified payment evidence';
  END IF;
  RETURN NEW;
END $$;

DROP TRIGGER IF EXISTS trg_artist_tip_require_verified_payment ON commerce_checkout_session;
CREATE TRIGGER trg_artist_tip_require_verified_payment
BEFORE UPDATE OF status ON commerce_checkout_session
FOR EACH ROW EXECUTE FUNCTION artist_tip_checkout_require_verified_payment();

CREATE OR REPLACE FUNCTION artist_tip_sync_verified_checkout()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.domain_type <> 'artist_tip' OR OLD.status = NEW.status OR NEW.status <> 'paid' THEN
    RETURN NEW;
  END IF;
  UPDATE artist_tip_charge
     SET status = 'paid', paid_at = COALESCE(NEW.paid_at, now()), updated_at = now(), version = version + 1
   WHERE checkout_id = NEW.id AND id::text = NEW.domain_order_id AND status IN ('pending','expired');
  RETURN NEW;
END $$;

DROP TRIGGER IF EXISTS trg_artist_tip_sync_verified_checkout ON commerce_checkout_session;
CREATE TRIGGER trg_artist_tip_sync_verified_checkout
AFTER UPDATE OF status ON commerce_checkout_session
FOR EACH ROW EXECUTE FUNCTION artist_tip_sync_verified_checkout();

-- ---------------------------------------------------------------------------
-- 4. Gate de runtime: apagado en todos los entornos hasta que PayPhone
--    autorice el split para la tienda de TDF y quede registrada la evidencia
--    de capacidades.
-- ---------------------------------------------------------------------------
INSERT INTO revenue_feature_flag(flag_key, enabled, environment, reason) VALUES
  ('fans.artist_tips_payphone', FALSE, 'production', 'ADR 0137: enable after PayPhone authorizes split payments and capability evidence is recorded'),
  ('fans.artist_tips_payphone', FALSE, 'staging', 'ADR 0137: enable when the PayPhone split flow is verified'),
  ('fans.artist_tips_payphone', FALSE, 'sandbox', 'ADR 0137: enable when the PayPhone split flow is verified')
ON CONFLICT (flag_key, environment) DO NOTHING;

INSERT INTO directory_audit_event(actor_party_id, action, entity_kind, entity_id, previous_state, new_state, correlation_id, metadata)
SELECT NULL, 'migration.apply', 'migration', '2026-12-01_artist_tip_payphone', NULL, 'applied',
       'migration-2026-12-01-artist-tip-payphone', '{"adr":"0137"}'::jsonb
WHERE NOT EXISTS (SELECT 1 FROM directory_audit_event
                  WHERE correlation_id = 'migration-2026-12-01-artist-tip-payphone');

COMMIT;
