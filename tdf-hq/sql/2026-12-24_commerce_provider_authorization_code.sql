-- The provider's authorization code of an approved payment, shown to the buyer
-- in the payment history. It is evidence for display only: no payment state
-- depends on it, and a payment attempt has at most one.
BEGIN;
CREATE TABLE IF NOT EXISTS commerce_provider_authorization_code (
  payment_attempt_id UUID PRIMARY KEY REFERENCES commerce_payment_attempt(id) ON DELETE RESTRICT,
  authorization_code TEXT NOT NULL CHECK (char_length(authorization_code) BETWEEN 1 AND 64),
  recorded_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
COMMIT;
