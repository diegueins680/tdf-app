# Social, messaging and webhook mutating routes: current behaviour (for owner review)

Derived on 2026-11-07 by reading `tdf-hq/src/TDF/Social/*`, `Interactions/Server.hs`, `Server/Reviews.hs`, `Reputation.hs`, `Server/SocialDiscovery.hs`, `Server/SocialSync.hs`, `ServerLiveSessions.hs` and the WhatsApp, Instagram and Facebook sections of `Server.hs` and `ServerExtra.hs` on main `f615c862`. New requirements written from it have status `implemented but unspecified`.

**Guards**
- The 24 non-webhook routes are behind `AuthProtect`; social, chat and interaction writes re-validate the session under row locks. Staff outbound messaging needs `hasSocialInboxAccess`; WhatsApp consent capture, opt-out and Meta backfill need the plain Admin role; discovery review and social sync need a strict administrator.
- The four webhook aliases verify the Meta `X-Hub-Signature-256` over the raw body before any effect (AUTH-WEBHOOK-001) and store inbound rows once.

## Route → requirement

| Routes | Requirement | Basis |
|---|---|---|
| friends add/remove, vcard, v2 relationships and preferences | SOCIAL-RELATIONSHIP-WRITES-001 | new |
| discovery review, Venice assistant chat, retired ChatKit session route, social-sync ingest, meta backfill | SOCIAL-STAFF-TOOLS-001 | new |
| chat dm, messages | MSG-CHAT-WRITES-001 | new |
| interactions commands, blocks, preferences | SOC-INTERACTION-WRITES-001 | new |
| reputation consents, preferences | REP-SELF-SERVICE-001 | new |
| navigation preference, visit | NAV-PREFERENCES-001 | new |
| whatsapp reply, operator-question, consent, opt-out; instagram and facebook reply | MSG-STAFF-OUTBOUND-001 | new (critical) |
| live-sessions intake | LIVE-SESSION-INTAKE-001 | new |
| hooks/whatsapp, webhooks/whatsapp, instagram/webhook, facebook/webhook | AUTH-WEBHOOK-001 (with MSG-*-REDELIVERY-001) | reviewed |

MSG-ACCESS/ATOMIC/NOTIFY-001 (chat), SOC-ABUSE-001 (write budget), PRIV-WHATSAPP-001 (consent) and AUTH-SOCIAL-OAUTH-001 (backfill sources) hold on these routes.

## Open behaviours for the owner to decide

**Consent (critical)**
- **Decided 2026-11-10.** `POST /whatsapp/reply` refuses with 409 a contact whose consent row is withdrawn; a contact with no consent row can still be answered. Still open: it does not mark the inbound message replied. **Decided 2026-11-18:** every send to a contact consults the same check — administrator send and resend (409), the course-registration auto-reply and the automatic AI reply (not sent). The operator question goes only to the operator phone.
- Staff consent capture sets consent immediately with no double opt-in; opt-out confirms even for a never-subscribed number.

**Authorization**
- Consent, opt-out and backfill are gated by the plain Admin role while their siblings require a strict administrator; the social v2 preferences route skips the process-level feature gate.
- Any account can create party rows through live-session intake without a rate limit.

**Concurrency**
- Discovery reviews and the legacy chat thread open race into unique constraints (500); chat sends and Meta replies have no send-once guard.
- Social-sync accepts both the canonical paths and the original double-prefix paths. Both use the same strict-administrator handlers.

## Scheduled Instagram imports for Diego Saá

When the repository variable `ARTIST_28_INSTAGRAM_IMPORTS_ENABLED` is `true`, the Artist social sync workflow runs daily at 10:37 UTC (05:37 Quito) on main. A workflow release or manual dispatch also triggers an import. The job uses the artist-28-instagram environment and the dedicated read-only Meta grant. It verifies the Business Discovery username `0iego.saa` before sending up to 50 public posts to the production administrator endpoint for party 28. Each run reports inserted and updated counts. The deployed v1 endpoint stores records for administrator access. Set the variable to `false` to pause future runs.

## Artist social publication (2026-12-07)

The product owner selected public visibility for artist posts. A privileged import confirms source visibility on the individual post. A legacy row, artist association, private account read or stored permalink alone cannot authorize publication. Unknown visibility defaults to private. An explicit withdrawal or a subsequent manual import without public confirmation hides the row. Public reads expire 48 hours after the last confirmation, allowing the daily importer one missed cycle.

`GET /artists/{artistId}/social-posts` resolves a public artist profile by its party ID. It returns up to 50 recent confirmed posts with a platform permalink and consistent profile attribution. The response includes only platform, permalink, optional public summary and optional publication time. The artist profile and CRM show the newest source publication first and use the confirmation time when the provider omits a publication time. Only permalinks without query parameters enter the public projection. Visitors can filter by platform, download CSV or JSON, or copy links for the latest 30 matching posts. Event candidates remain in the existing administrator review queue. No public interaction target or automatic event publication is activated.

`scripts/sync-artist-social.mjs` reads the latest provider posts for one configured artist and account. The Instagram adapter verifies the Business Discovery username, the TikTok adapter verifies the token’s open ID and the LinkedIn adapter checks the author, lifecycle and distribution. The shared ingest transaction deduplicates provider identities and records its counts. The older Instagram polling job cannot promote a private record or overwrite a public confirmation.


Run a read-only check with `node scripts/sync-artist-social.mjs --platform instagram --artist-id ARTIST_PARTY_ID --account INSTAGRAM_USERNAME`. The command returns counts. Add `--apply` to write to the explicitly configured TDF API. Instagram uses a Business Discovery-capable Meta token and Graph user ID; TikTok uses the user.info.basic and video.list grants; LinkedIn uses the Posts API read permission for the configured author type. The job reads public source content and does not post to these social networks.

### Provisioning the Instagram reader

Use the TDF app in Meta Graph API Explorer to authorize a Facebook **User** token with `instagram_basic`, `instagram_manage_insights` and `pages_read_engagement`. The verifier permits the default `public_profile` and the read-only `pages_show_list` dependency. It rejects any other additional scope, even when Meta returns an existing permission that was absent from the login configuration. The Business Discovery actor is the TDF professional account linked to the authorized Page. The target is the artist’s professional username. Meta documents an additional ads permission for Page roles assigned through Business Manager. [Meta’s endpoint reference](https://developers.facebook.com/documentation/instagram-platform/instagram-graph-api/reference/ig-user/business_discovery)

In a local terminal, run `python3 scripts/setup-instagram-discovery-reader.py --app APP_ID --viewer IG_ACTOR_ID --version v27.0 --account USERNAME --environment GITHUB_ENVIRONMENT`. For a separate Meta app, add `--dedicated-app` and enter its app secret at the hidden prompt. The tool then performs verification locally. The deployed-app mode uses the existing TDF SSH identity. Both modes require GitHub secret-write access for the selected environment. The hidden prompt takes the token. The helper validates its app, token type, grants and deadlines, exchanges a short-lived token, then reads up to 50 public posts for the specified artist. Only a successful target check stores the reader as the environment secret `INSTAGRAM_READ_TOKEN`. The helper prints the observed count and expiration and submits no posts. Repeat before token expiration or after a revocation. The environment also needs `INSTAGRAM_GRAPH_USER_ID` and `META_API_VERSION`. Scheduling is a separate operation.
