# Artist profile organic sharing (web)

Hypothesis: a fan or artist can share a useful public profile with less friction,
and recipients can follow the artist through the existing authentication intent.
This is a product hypothesis, not measured lift. The optional share control uses
the native share sheet when available, copy otherwise, and a manual public URL
if sharing fails. It does not send messages, require login, or award incentives.

| Event | Meaning |
| --- | --- |
| artist_share_started | User explicitly requested native sharing or copy |
| artist_share_completed | OS share promise fulfilled or clipboard write succeeded; not proof of delivery |
| artist_share_cancelled / artist_share_failed | Observed abort or failure |
| artist_shared_viewed | Loaded artist with reviewed explicit campaign tags |
| artist_shared_visit_to_follow | New follow confirmed by the existing command or recovery path on that tagged visit |

Properties: public artist_id, platform, method for share actions. No contact
details, URL credentials, user identity in the link, or private search/hash.
Follow conversion deduplication is per mounted account/artist, not global;
deduplicate in analysis and reconcile with backend follow evidence. UTM tags
are aggregate and spoofable; they are not individual referrals or reward
eligibility. Native/mobile parity, production ingestion and browser tests
remain to be qualified. No economic policy change. Rollback by reverting PR.
