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
