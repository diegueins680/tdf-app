# Referral telemetry boundary

Existing campaign attribution is observational. Community referral labels must
be 1–80 ASCII letters, digits, underscore or hyphen, with at least one letter.
The web growth store and PostHog sanitizer both enforce that contract, including
SDK URL and initial-person properties. Invalid labels are dropped from growth
attribution and masked in telemetry. A syntactically valid label is not verified
as issued by TDF, and may still encode an opaque secret or personal identifier;
never use the marketing parameter as an access capability. This is a narrow
hardening change, not proof that all personal data are absent from analytics.
UTM behavior and Academy referral redemption remain unchanged. Existing stored
invalid referral labels are ignored on read; provider-side historical events
and retention are not modified. Do not grant benefits from this client signal.

## Verified community referrals

Signed-in users can obtain a reusable code in the community invitations section
of the fan hub. A new account can enter that code and explicitly agree to link
the accounts for first-action measurement. The server takes the recipient from
the authenticated session and looks up the issuer. A code grants no role or
benefit. Marketing labels and page visits cannot create a claim.

The first accepted issuer owns the attribution for that party. The same claim
can be retried. The database rejects self-referrals, a second issuer, and new
claims after onboarding completion or outside the existing 24-hour signup
window. This deduplicates account identities. It does not establish that each
account belongs to a distinct human.

Strict administrators can read lifetime aggregate counts from
`GET /community-referrals/summary`. An attributed party counts as activated
when its server-reconciled onboarding first value occurred at or after consent
and within 24 hours of signup. A completion without first-value evidence does
not count. Unreconciled actions can therefore cause undercounting. These totals
do not establish a viral coefficient or seven-day retention.

To exercise the database contract on a disposable PostgreSQL database, run
`psql -X -v ON_ERROR_STOP=1 -d DATABASE -f tdf-hq/test/sql/community_referrals.sql`
from the repository root.
