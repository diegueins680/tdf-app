# Product Analytics

TDF uses [PostHog](https://posthog.com) (EU cloud by default) as the single product-analytics + experiment readout tool. This doc covers the contract, the env vars, the events we emit, and how to add a new event.

## Contract at a glance

Both surfaces emit the **same event names** and the **same property shapes** so the dashboards work uniformly across mobile and web. The distinct id for a logged-in user is **`String(partyId)`** on both surfaces.

| Surface | Package | Init location | Identify location |
|---|---|---|---|
| Mobile (`tdf-mobile`) | `posthog-react-native` | `src/analytics/posthog.ts` (singleton) | `src/analytics/AnalyticsProvider.tsx` (observes `useAuth().partyId`) |
| Web (`tdf-hq-ui`) | `posthog-js` | `src/analytics/posthog.ts` (singleton, kicked off in `main.tsx`) | `src/session/SessionContext.tsx` (effect on `session.partyId`) |

Both surfaces fall back to a **no-op client** if no PostHog key is configured. Calls to `capture` / `identify` / `reset` are safe in dev, in preview builds, in tests.

## Web credential boundary

The web client uses PostHog only for sanitized event capture and identity. It sets
`advanced_disable_flags: true`: SDK `/flags` and remote configuration requests
otherwise include persisted initial-person URLs outside the event `before_send`
callback. A slow recovery-route chunk can leave a reset credential in that URL
while analytics starts or identifies a session. Disabling only feature flag
*evaluation* does not disable that request.

TDF application flags remain authoritative in the session API `featureFlags`
response. The web application does not consume PostHog feature flags, surveys,
remote site apps or experiments that depend on `/flags`. Adding such a dependency
requires a separately reviewed privacy boundary. Event capture, public campaign
attribution, identification and the existing event-envelope sanitizer remain active.
See the [SDK configuration contract](https://posthog.com/docs/libraries/js/config).

`e2e/web/analytics-privacy.spec.mjs` exercises the actual bundled SDK with a
synthetic reset URL before route cleanup, both anonymously and with a synthetic
identified session. All business and telemetry traffic is intercepted. The test
emulates ordinary visitor browser metadata because the SDK deliberately drops
bot events; it requires real decoded pageview/identify requests rather than
accepting an empty capture as privacy evidence. No real credentials, account,
mail, provider receipt or universal privacy guarantee is involved. SDK local
persistence and provider consent/retention remain separate audit surfaces.

## Environment variables

### Mobile

```env
EXPO_PUBLIC_POSTHOG_KEY=phc_xxx           # leave empty to disable analytics
EXPO_PUBLIC_POSTHOG_HOST=https://eu.i.posthog.com
```

### Web

```env
VITE_POSTHOG_KEY=phc_xxx                  # leave empty to disable analytics
VITE_POSTHOG_HOST=https://eu.i.posthog.com
```

Both keys are **client-side** PostHog project keys (start with `phc_`). They are public by design — PostHog rate-limits and segregates by project. Do **not** put server-side `phs_` keys in either of these vars; those belong on the backend if and when we add server-side event emission.

## Events we emit today

| Event | Surface | Emitter | Properties |
|---|---|---|---|
| `$identify` | mobile + web | on partyId becoming known | opaque `partyId` distinct id only; no person properties |
| `$screen` (mobile) / `$pageview` (web) | mobile + web | PostHog autocapture | route, screen name |
| `experiment_assigned` | mobile only | `ExperimentProvider` when the server returns `newlyAssigned: true` for the signed-in party | `experimentId`, `experimentVersion`, `variant`, `source: 'authenticated_identity_server'` |
| `experiment_viewed`, `experiment_converted`, … | mobile only | wherever `useExperimentEvent().track(...)` is called | `experimentId`, `variant`, free-form metadata |

The server assigns a variant once per party and experiment version. Reading an
existing assignment on reconnect or foreground refresh emits no assignment
event. Use `experiment_viewed` to measure exposure.

### Community growth funnel (web)

The acquisition and activation surfaces now attach the latest explicit
UTM/referral attribution to every growth event. Direct navigation keeps the
previous attribution. Only an allowlist of campaign parameters is persisted;
arbitrary query parameters, emails, and phone numbers are ignored.

| Funnel stage | Events |
|---|---|
| Landing | `acquisition_landing_viewed`, `acquisition_cta_clicked` |
| Auth entry | `auth_page_viewed`, `login_submitted`, `login_completed`, `login_failed` |
| Signup | `signup_started`, `signup_roles_selected`, `signup_submitted`, `signup_completed`, `signup_failed`, `signup_abandoned` |
| Activation | `fan_profile_saved`, `artist_profile_saved`, `fan_role_enabled`, `artist_followed`, `artist_unfollowed` |

Stable attribution properties are `attribution_source`,
`attribution_medium`, `attribution_campaign`, `attribution_content`,
`attribution_term`, `referral_code`, `attribution_landing_path`, and
`attribution_captured_at`.

### Event RSVP and sharing funnel

Web and mobile use the same snake-case event names and property keys. `event_id` is the
public event identifier; it is not a party identifier. `rsvp_status` is always one of
`accepted`, `maybe`, or `declined`, even though the mobile presentation model uses different
labels internally.

| Event | Properties |
|---|---|
| `event_shared_viewed` | `platform`, `event_id`, `attributed: true`, allowlisted `source` |
| `event_rsvp_started` | `platform`, `event_id`, `rsvp_status`, `origin` |
| `event_rsvp_auth_redirected` | `platform`, `event_id`, `rsvp_status` where available, `origin` |
| `signup_completed` / `login_completed` | Existing auth properties; no RSVP payload or identity is added |
| `event_rsvp_post_auth_resumed` | `platform`, `event_id`, `rsvp_status` where available, `origin` |
| `event_rsvp_created` / `event_rsvp_updated` / `event_rsvp_deleted` | `platform`, `event_id`, `rsvp_status` for writes, `origin` where available |
| `event_share_prompt_shown` | `platform`, `event_id`, `rsvp_status` |
| `event_share_started` | `platform`, `event_id`, `method` (`native`, `copy`, or `whatsapp`) |
| `event_share_completed` / `event_share_cancelled` / `event_share_failed` | `platform`, `event_id`, `method` |
| `event_link_copied` | `platform`, `event_id`, `method: copy` |
| `event_shared_visit_to_signup` | `platform`, `event_id`, auth `method` |
| `event_shared_visit_to_rsvp` | `platform`, `event_id`, `rsvp_status` |

Shared conversion is attributed only when the canonical URL contains the reviewed
`utm_campaign=event_rsvp` plus `utm_source=tdf_web|tdf_mobile`. The expiring auth intent
stores only a boolean result of that validation; it does not persist arbitrary campaign
values. Native share sheets normally reveal neither the selected destination nor actual
delivery, so `event_share_completed` means that the operating-system sheet completed its
observable action. No referral rewards or inferred destinations are implemented.

Web RSVP conversion now requires a successful response action and a known transition from no RSVP or declined to accepted/maybe. Privacy-only writes, repeated positive responses, unknown previous state and declines are excluded. The post-response invitation is shown only for that transition on an eligible public event, can be dismissed, and is cleared on removal or decline. Conversion deduplication is per mounted control/account/event, not globally authoritative; use distinct account/event pairs and reconcile with backend records before interpreting this as activation. Historical measurements before this contract change are not directly comparable. Mobile parity and server-side measurement require separate verification.

## Adding a new event

1. Pick a stable lowercase snake_case name, no PII in the event name itself.
2. **Mobile:**
   ```tsx
   import { useAnalytics } from '../analytics/AnalyticsProvider';
   const analytics = useAnalytics();
   analytics.capture('rsvp_created', { eventId, artistId });
   ```
3. **Web:**
   ```tsx
   import { useAnalytics } from '../analytics/useAnalytics';
   const analytics = useAnalytics();
   analytics.capture('rsvp_created', { eventId, artistId });
   ```
4. Document the event + property shape in the table above so the dashboards and future contributors stay in sync.

## What we deliberately do NOT do

- **No session recording.** Disabled at init on both surfaces. Turn on per-context only with explicit user consent.
- **No personal or credential data in analytics.** Identify only with opaque `partyId`. Never send email, phone, username, display name, roles, passwords, tokens, OAuth codes/state, or free-text personal information as event or person properties.
- **Sensitive URLs are redacted before delivery.** Web analytics masks reset/OAuth credentials, camel-case ticket lookup and transfer credentials, buyer fields, and private order/ticket resource IDs and known private navigation capabilities (including inventory scans and enrollment completion). Private order and payment-return pages redact every query value (including provider-specific `id`); URL fragments and embedded URL credentials are removed. Public event IDs and allowlisted UTM/referral query parameters on public pages remain available. All other query values are masked by default, including future notification or account-detail parameters. This applies to SDK-generated URL properties through `before_send`, including the top-level `$set` and `$set_once` person-property envelopes used for initial URLs/referrers and identification, not only explicit calls. SDK exceptions are not logged because they can echo payloads. New URL-bearing events must use the shared sanitizer and its sentinel-secret regression tests. A route-inventory test derives sensitive parameter cases from both public and protected route declarations. This protects telemetry; it does not replace backend authorization or implement financial attribution.
- **DOM autocapture is disabled.** Track only reviewed, named events from the shared taxonomy so labels and user-authored text are not collected implicitly.
- **No server-side event emission for v1.** When we add it for high-value actions (e.g. RSVP broadcast confirmation from `tdf-hq` Haskell), it gets its own doc + a PostHog `phs_` key in the Haskell env, not in the client envs.

## Smoke-checking the wiring locally

To verify assignment tracking without a PostHog key, run
`npm test -- --testTimeout=30000 --runTestsByPath __tests__/ExperimentProvider.test.tsx` in
`tdf-mobile`. The suite checks the four properties above for a new assignment
and verifies that a paused experiment emits no `experiment_assigned` event.

```bash
# Mobile
cd tdf-mobile
EXPO_PUBLIC_POSTHOG_KEY=phc_your_dev_key npm run start
# Then open the app, sign in, look for $identify + $screen in the PostHog
# 'Activity' tab tagged with your partyId.

# Web
cd tdf-hq-ui
VITE_POSTHOG_KEY=phc_your_dev_key npm run dev
# Then open http://localhost:5173 and look for $pageview + $identify.
```

If you see nothing in PostHog, check the browser console / Metro log — the no-op client prints a single `[analytics] PostHog disabled: <reason>` line on startup so you know immediately whether the env var was picked up.

Privacy references: [OWASP Logging Cheat Sheet](https://cheatsheetseries.owasp.org/cheatsheets/Logging_Cheat_Sheet.html) recommends excluding access credentials and unnecessary personal information from logs. The existing PostHog `before_send` integration enforces the same boundary for analytics payloads.


### Failure diagnostics

The `client_error` reporter redacts error names/messages and selected diagnostic
context before capture, drops unknown context and prevents replacement of its
core event fields. Section error boundaries use this reporter rather than
native exception capture with a raw Error and complete URL. Application-issued
console diagnostics contain only the redacted name/message, without raw stack,
cause or custom Error fields. Embedded URLs/paths are masked even inside prose.
Pattern redaction does not recognize arbitrary personal text: do not put account
or form data in error messages or allowed context. Browser/React/third-party
logs and historical provider retention are separate obligations. See
[the scoped failure diagnostic contract](../formal/system/client-error-privacy.md).
