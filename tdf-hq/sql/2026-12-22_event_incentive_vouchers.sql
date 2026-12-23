-- EVT-INCENTIVE-001: incentive vouchers of an event. A campaign belongs to one
-- event and says which actions earn a voucher, what the voucher is worth and
-- when it can be redeemed. A voucher is one single-use code per campaign,
-- account and action. Additive: creates no campaign and no voucher.
BEGIN;

SET LOCAL lock_timeout = '10s';
SET LOCAL statement_timeout = '5min';

CREATE TABLE IF NOT EXISTS public.event_incentive_campaign (
  id BIGSERIAL PRIMARY KEY,
  event_id BIGINT NOT NULL REFERENCES public.social_event(id) ON DELETE CASCADE,
  incentive_text TEXT NOT NULL,
  -- Actions count from this instant; an account created earlier is not new.
  starts_at TIMESTAMPTZ NOT NULL,
  -- A voucher is redeemed, and earned, before valid_until; redeemed from valid_from.
  valid_from TIMESTAMPTZ NOT NULL,
  valid_until TIMESTAMPTZ NOT NULL,
  account_action BOOLEAN NOT NULL DEFAULT FALSE,
  follow_action BOOLEAN NOT NULL DEFAULT FALSE,
  moment_action BOOLEAN NOT NULL DEFAULT FALSE,
  follow_party_id BIGINT REFERENCES public.party(id) ON DELETE RESTRICT,
  created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
  CONSTRAINT unique_event_incentive_campaign UNIQUE (event_id),
  CONSTRAINT event_incentive_campaign_text_check CHECK (btrim(incentive_text) <> ''),
  CONSTRAINT event_incentive_campaign_window_check
    CHECK (starts_at <= valid_from AND valid_from < valid_until),
  CONSTRAINT event_incentive_campaign_follow_check
    CHECK (NOT follow_action OR follow_party_id IS NOT NULL)
);

CREATE TABLE IF NOT EXISTS public.event_incentive_voucher (
  id BIGSERIAL PRIMARY KEY,
  campaign_id BIGINT NOT NULL REFERENCES public.event_incentive_campaign(id) ON DELETE CASCADE,
  party_id BIGINT NOT NULL REFERENCES public.party(id) ON DELETE CASCADE,
  action TEXT NOT NULL,
  code TEXT NOT NULL,
  issued_at TIMESTAMPTZ NOT NULL,
  redeemed_at TIMESTAMPTZ,
  redeemed_by_party_id BIGINT,
  CONSTRAINT event_incentive_voucher_action_check CHECK (action IN ('account', 'follow', 'moment')),
  CONSTRAINT event_incentive_voucher_code_check CHECK (code ~ '^TDFV-[0-9A-F]{32}$'),
  CONSTRAINT event_incentive_voucher_redeemed_check
    CHECK ((redeemed_at IS NULL) = (redeemed_by_party_id IS NULL)),
  -- Each action counts once per account.
  CONSTRAINT unique_event_incentive_voucher UNIQUE (campaign_id, party_id, action),
  CONSTRAINT unique_event_incentive_voucher_code UNIQUE (code)
);

-- The pending email code of an account that has not proved its address yet.
CREATE TABLE IF NOT EXISTS public.event_incentive_email_code (
  party_id BIGINT PRIMARY KEY REFERENCES public.party(id) ON DELETE CASCADE,
  code_sha256 TEXT NOT NULL,
  sent_at TIMESTAMPTZ NOT NULL,
  expires_at TIMESTAMPTZ NOT NULL,
  attempts INT NOT NULL DEFAULT 0 CHECK (attempts >= 0)
);

COMMIT;
