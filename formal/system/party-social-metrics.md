# Contact follower figures (CRM-PARTY-SOCIAL-METRIC-001)

Owner request of 2027-01-02: every time a contact is created in the CRM, things like the number of
followers it has must be stored.

## Rule

- `party_social_metric` holds one row per contact (`party.id`), network and observation day: followers
  (required, not negative), and optionally accounts followed, posts, the profile's category and whether
  the network marks it as verified.
- The network is a lowercase name (`instagram`, `tiktok`, …) checked by format, not by a fixed list.
- `party_social_metric_record(...)` writes a row. Recording the same contact, network and day again
  replaces that day's figures, so a repeated intake cannot add a duplicate.
- `party_social_metric_latest` returns the newest row per contact and network, for sorting and filtering
  contacts by audience size.
- Deleting a contact deletes its figures.

## Limits

- The figures are what the public profile showed on the observation day, typed by the operator who adds
  the contact. Nothing fetches them automatically and nothing verifies them.
- There is no API route or screen yet: operators record and read figures in SQL. Contact creation through
  `POST /parties` does not require them.
- The table is not declared in the persistent models, so it is outside `identity_known_party_reference`:
  an identity merge does not move figures from the archived duplicate to the surviving contact.
- Only public profile counts are stored; no private data about followers.

## Evidence

`tdf-hq/test/integration/party_social_metrics.sql` runs the migration on a disposable PostgreSQL and checks
the latest-figure view, same-day replacement, ordering by followers, refused negative counts, refused
malformed network names, refused unknown contacts and deletion with the contact.
