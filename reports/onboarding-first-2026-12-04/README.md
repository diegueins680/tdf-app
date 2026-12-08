# TDF onboarding-first UX/UI audit · December 4, 2026

A returning visitor who mistyped their email during password recovery was told to check their connection. A guest booking a studio service could see an error while the email input still reported itself valid. On mobile, an old recovery response could replace a newly edited form with a success screen. This batch fixes all three correction paths. It uses the existing form controls, Spanish and English authentication copy, booking validation and account-neutral recovery confirmation.

## Reproduction and acceptance

| ID and priority | Journey and reproduction | Observed cause and impact | Implemented remedy and acceptance evidence |
|---|---|---|---|
| UX-DEC04-01 · High priority, high confidence, small web change | Guest or returning user, ES/EN. Open password recovery, enter a malformed address, select Send link. | The form only checked for an empty string. On desktop and phone the fixture received a request, returned the server's invalid-address response, and the dialog blamed the connection. Focus stayed away from the field and its accessibility state was valid. Frequency in production is unknown. | The client uses the signup email check and associates the localized correction with the focused input. A stricter address rejection from the backend also points to the field. Both captures record zero requests for the obviously malformed address. Bilingual browser cases cover invalid input, transport failure, retry, retained destination and focus. |
| UX-DEC04-02 · High priority, high confidence, small client changes | Start recovery for one address. While its response is delayed, edit the address or close and reopen the form. | Native component tests demonstrated that the first success replaced the new form in both sequences. On web the previous asynchronous handler could set feedback on the login page after the recovery dialog was dismissed. The old response implied progress for the wrong attempt. | Native recovery discards completions after the attempt changes. The web dialog uses the active mutation and clears its result on edit or close. A valid retry still yields the account-neutral confirmation. Both native controls failed on the pinned baseline and passed after the change. A real-browser web test covers close, reopen, delayed success, server rejection and corrected retry. |
| UX-DEC04-03 · Medium priority, high confidence, small web change | Guest at /reservar. Enter a name and malformed email, then select Continuar. | Booking rendered a generic alert below the controls. Both captured devices left focus on the button and exposed the email input as valid. The contact step also had no submit button for implicit keyboard submission. | Errors appear beside name and email with accessible descriptions. Continue focuses the first invalid field. Correcting the value clears the field error. Enter advances a valid contact step to scheduling. Browser checks exercise both pointer and keyboard paths, verify the date field, and record zero booking writes in that fixture. |

The Haskell recovery handler validates the address before looking up an account. The changed web client maps the specific HTTP 400 invalid-address response. Valid requests still receive the existing account-neutral response. Booking prices, service availability, policies, authorization and payment contracts retain their existing implementations.

| Evidence | Desktop | Pixel 7 emulation |
|---|---|---|
| Recovery before → after | [Before](before/chromium-desktop/recovery.png) · [After](after/chromium-desktop/recovery.png) | [Before](before/chromium-phone/recovery.png) · [After](after/chromium-phone/recovery.png) |
| Booking before → after | [Before](before/chromium-desktop/booking.png) · [After](after/chromium-desktop/booking.png) | [Before](before/chromium-phone/booking.png) · [After](after/chromium-phone/booking.png) |
| Request counts, focus, invalid state and local timing | [Before](before/chromium-desktop/observations.json) · [After](after/chromium-desktop/observations.json) | [Before](before/chromium-phone/observations.json) · [After](after/chromium-phone/observations.json) |

## Capabilities and baseline

| Capability | Status and evidence | Consequence |
|---|---|---|
| Source, network and GitHub | Verified remote main at b7845b4ee1ae5fce0848a3a647174e40c75c2fef. Local main d52a3d004 had unrelated edits and a dirty submodule. The audit used a separate writable clone and feature branch. GitHub authenticated. | Reproducible baseline and draft review. |
| Runtimes and dependencies | Node 24.8.0, npm 11.6.0, Stack available. Root and native lockfiles installed separately. An existing npm cache permission error required a fresh task-local cache. The repository doctor reported 14 OK, 4 warnings, 0 errors. | All four warnings concerned local-only workspace notes absent from the clean clone. |
| Browser, screenshots and fixtures | Playwright Chromium, Firefox and WebKit. Anonymous, customer, artist and staff fixtures. Desktop and emulated mobile screenshots captured from local production-mode web builds. | Browser actions, layout, accessibility assertions and intercepted API calls can be reproduced. |
| Native | Parent pin f901838 initialized and tested. Mobile main 119176c was 237 commits ahead. No iOS simulator was booted or Android device attached at preflight. | The mobile branch contains the focused patch on the pin. Its commit is published, and a local merge-tree check against mobile main found no conflict. Native tests use React Native Testing Library. The changed Expo app was also rendered in Chromium at a Pixel 7 viewport with an isolated local API. |
| Database, providers and analytics | Default local PostgreSQL socket had no server. Staging identity, test mail delivery, payment sandbox and representative field analytics were not established. Analytics taxonomy, source contracts and existing tests were inspectable. | HTTP outcomes use synthetic fixtures. Actual recovery delivery, field performance and conversion rates remain unverified. |

## Journey coverage

The inventory contains **440 surface entries** comprising 166 feature-registry entries, 204 web route declarations, 56 Expo routes and 14 static pages. Some entries refer to the same journey. The client access inventory evaluated 498 anonymous, ungranted, single-role and two-role session configurations derived from 31 role definitions. Actual server record grants can differ. [Surface-by-surface inventory](coverage.csv) · [Executed browser cases and skips](browser-results.json)

| Journey / role | Surfaces and states checked | Method and limits |
|---|---|---|
| New visitor, guest and returning customer | Root entry, login, signup, protected return, recovery, missing token, failed transport, retained locale, stale asset and failed analytics loading | Desktop and phone browser fixtures. Signup with email and password reaches Comunidad. A returning session can resume an interrupted action. Real OAuth and email delivery were outside these runs. |
| Fan and prospective artist | Shared artist profile and campaign links, failed signup/login, explicit follow, already-followed state, FanHub read failure, explicit exit and existing progress | Browser fixtures verify the intended action survives authentication and a confirmed follow requires the visitor's action. Source and native tests cover account-owned first value and governed access requests. |
| Directory visitor | City search, profile detail, return state, unavailable browser storage and narrow reflow | Browser fixtures. The phone case exercises an effective 320 CSS pixel width. |
| Prospective customer | Booking, Domo manual requests, ticket holds and empty marketplace | Browser fixtures distinguish a hold from a paid ticket and a manual inquiry from a confirmed transaction. Changed booking contact fields use name, email and telephone autocomplete. |
| Prospective student | Course deep link, form opening, local phone format, rejected phone and corrected retry | Synthetic course registration in Chromium. Provider settlement and a real class enrollment remain unverified. |
| Staff, selectors and ranking | Staff event budget, identity selector, category priority and contextual ranking | Browser staff fixture exercised monetary field correction. Component tests covered selector behavior and ranking controls. Source shows avatar initials and explicit move controls. Live staff grants and assistive-technology operation of the ranking editor remain unverified. |
| Native visitor | Auth, onboarding, returned intent, existing account completion, first-value actions and delayed recovery | Full Jest suite on the pinned source plus the mobile patch. Native VoiceOver/TalkBack, keyboard overlap, hardware orientation changes and physical-device rendering remain open. |
| Remaining management and public surfaces | See each route, access definition, device and state in the inventory | Source inventory only unless an executed case above names the interaction. There was no participant research in this run. |

## What changed since the earlier audits

- **August brand and contrast review.** The current light theme uses #6d28d9 for the primary action, #be123c for the secondary action and #595963 for secondary text. The August report's palette findings do not describe these tokens. Browser checks exercised light signup and the visible recovery dialog, including axe. Platform-wide contrast and screen-reader behavior remain open.
- **August onboarding and September signup.** Reverified the simpler signup fields, safe return routing, explicit follow, and returning-user completion handling. The current web signup asks for email and password and shows its terms notice beside the create action. September screenshots show an older form. Campaign return, failed login, and retry now have executable browser coverage. On native, the experiment provider retains the backend rollout gate. No experiment or assignment was activated.
- **September recovery and commerce.** The network-error fixture still reports failure and preserves the email and language. This audit identified a separate inaccurate response to malformed input. The legacy booking receipt, guest ticket hold and marketplace empty-state checks passed on the current build. Historical production leakage, provider incidents, or field conversion rates were not re-established.
- The current analytics code distinguishes signup completion, confirmed first value and onboarding completion. Field Web Vitals instrumentation exists. No new personal information, email, token or input text was added to analytics. The effect on recovery completion, booking completion and abandonment is **not yet measured**.

## Verification and reproduction

| Check | Result |
|---|---|
| Web baseline | Four existing auth and booking suites passed 79 tests. Baseline screenshot run passed on desktop and phone and recorded both defects. |
| Web candidate | Full Jest suite passed **4,989 tests in 435 suites**. Web lint, TypeScript and the production build passed. The initial bundle guard measured five preloads and 405,779 gzip bytes, compared with 405,780 before. |
| Cross-journey browser checks | **114 passed, 2 skipped** on desktop and Pixel 7 Chromium, including two after-capture cases. The suite skips the phone-specific 320px check on desktop and the duplicate light-theme check on phone. **10 additional checks passed** across Chromium tablet, Firefox desktop, WebKit desktop and iPhone WebKit emulation. See individual cases for the applicable project. |
| Mobile | Baseline auth/onboarding selection passed 104 tests. The two new delayed-response tests both failed before the mobile fix. Afterward **749 tests passed in 107 suites**. Asset checks, ESLint, TypeScript, release configuration and Expo public configuration passed. Jest emitted an asynchronous-handle warning after the full suite and exited successfully. A separate offline Expo web preview verified that correcting the email while the first request was in flight preserved the new address and that submitting it showed confirmation after the second synthetic response. [Rendered Expo result](after/expo-web-recovery.png) |
| Backend | Inspected ServerAuth and the existing OpenAPI contract. The patch changes presentation and client request ownership. No database migration or backend binary is part of the patch. |
| Local performance | One unthrottled reading per route/device/build, captured with screenshots. Across the eight observations LCP ranged from 384 to 916 ms and the observed layout-shift sums from 0 to 0.056. Initial JS size was effectively flat. These small lab samples cannot establish a performance trend. Field p75 LCP, CLS and INP were not measured. |

Run the web checks from the parent root. To reproduce the 749 native tests, use mobile draft commit c12e7dd in an isolated checkout of the submodule. Restore the parent’s admitted gitlink before running its specification checks. The normal browser configuration builds and serves a local preview. The evidence capture configuration expects a completed web build and uses port 4188.

```sh
npm run ai:doctor
npm run lint --workspace=tdf-hq-ui
npm run build --workspace=tdf-hq-ui
npm run test --workspace=tdf-hq-ui -- --maxWorkers=2 --watchman=false
REQUIRE_MOBILE_WORKSPACE=1 npm run test:mobile -- --watchman=false
npm --prefix tdf-mobile run release:check
npm run test:e2e:web -- persona-public booking-introduction auth-landing fanhub-onboarding artist-follow course-enrollment staff-event-money directory-entry --project=chromium-desktop --project=chromium-phone --workers=2
npm run test:e2e:web -- persona-public booking-introduction --grep 'booking introduction|PW-PER-LOCALE (es|en) signup' --project=chromium-tablet --project=webkit-iphone --project=firefox-critical --project=webkit-critical --workers=2
UX_AUDIT_CAPTURE=/tmp/tdf-ux-capture npm run test:e2e:web -- --config=reports/onboarding-first-2026-12-04/playwright.config.mjs
node scripts/ux-audit-inventory.mjs /tmp/tdf-ux-inventory
```

To recreate a before image, build the stated baseline in a separate checkout and run the supplied capture spec and config there. Each JSON observation records the actual focus, submitted request count, invalid state and lab sample for its matching screenshot. The checked-in browser result list retains the original capture spec name used during execution.

The repository catalog check detected two changed fingerprints for the same client error-code union and localization switch. Their successor reviews preserve the previous decisions and classify the new invalid-address code as a fixed client response. The specification discovery and traceability indexes were regenerated for the admitted parent pin and changed web files. All 111 catalog history checks passed with the preserved reviews.

## December 5 recovery walkthrough

Starting from the shared DJ-booth booking, a visitor could recover the account and resume editing contact details for the selected service. Spanish Chromium (Pixel 7 profile) and English WebKit (iPhone 13 profile) each completed the journey using a real local API, PostgreSQL and SMTP. A separate iPhone 16 simulator running iOS 18.3 opened the English replacement from a native test mail reader in Safari.

| Observation | Spanish | English |
|---|---|---|
| First message and replacement | Both delivered. The two request responses were HTTP 200. | Both delivered. The two request responses were HTTP 200. |
| Expired link | HTTP 400 with a Spanish explanation and a working replacement action. [Error shown](after/recovery-expired-es-2026-12-05.png) | HTTP 400 with an English explanation and a working replacement action. [Error shown](after/recovery-expired-en-2026-12-05.png) |
| Fresh browser profile | Confirmation and session lookup both returned HTTP 200 for the expected synthetic account. [Resumed booking](after/recovery-booking-es-2026-12-05.png) | Confirmation and session lookup both returned HTTP 200 for the expected synthetic account. [Resumed booking](after/recovery-booking-en-2026-12-05.png) |

**Copy correction.** The reset form promised a dashboard. A visitor who started from a booking actually returned to that booking. The English and Spanish hints now explain that saving the password also signs the visitor in. The recovery regression fixture now mirrors the observed HTTP 200 and waits for the response to the original address in its delayed-response case. [Original hint in simulator Safari](before/recovery-safari-dashboard-hint-2026-12-05.png)

**iOS Safari.** On an iPhone 16 simulator running iOS 18.3, a tap in the native test mail reader opened the delivered English link in system Safari. For the full completion run, the reader opened the replacement through the same OS mechanism and a local test script operated Safari’s rendered password fields and Save button. The API accepted the new password, the browser’s session matched the synthetic account, and the script edited the contact name on the original DJ-booth service URL. The simulator displayed its system password-saving prompt over the booking. There were zero booking or payment writes. [Corrected reset screen](after/recovery-safari-reset-2026-12-05.png) · [Returned booking and iOS prompt](after/recovery-safari-booking-2026-12-05.png)

**Reproduction.** Use the web build and Haskell API from parent head `5f66fe5f4` for the original observation, or the follow-up revision for the copy correction. The local test build set Warp’s listener to loopback. Configure the frontend and `HQ_APP_URL` on the same local origin, initialize an empty disposable PostgreSQL database with startup migrations and `2026-10-04_auth_recovery_expiry.sql`, and route SMTP to a local HTML mailbox. The synthetic accounts sign up through the normal API. Use one Spanish and one English account.

1. Open `/reservar?service=dj-booth-practice`, follow the booking’s sign-in link, choose **Recover access** or **Recuperar acceso**, and submit the account email.
2. Open the delivered HTML and tap its reset button in a fresh browser profile. For the expiry case, age both timestamps of that account’s disposable challenge by 901 seconds before submitting a new password. Confirm the localized explanation and request a replacement from the page.
3. Open the replacement message in another fresh profile. Save a new password, check that `/session` identifies the original account, and verify the exact service URL, selected service and editable contact step. Stop before submitting a booking. Both browser runs recorded zero booking or payment writes.

The follow-up web build, bundle budget and lint passed. The reset component suite passed both Spanish and English cases. The delayed-response regression passed in desktop and phone Chromium. Both specification index checks and the catalog-list audit passed. The catalog inventory matched the checked-in report apart from the generation timestamp.

```sh
npm run build --workspace=tdf-hq-ui
npm run lint --workspace=tdf-hq-ui
npm run test --workspace=tdf-hq-ui -- --runInBand --watchman=false ResetPasswordPage
npm run test:e2e:web -- persona-public --grep 'recovery keeps the result' --project=chromium-desktop --project=chromium-phone --workers=2
python3 scripts/specification-inventory.py --check
python3 scripts/specification-conformance.py --check
npm run audit:catalog-lists
```

That walkthrough exposed Spanish contact labels after English recovery. The follow-up below addresses the booking form. Physical mail clients, hardware screen readers and production mail delivery remain unverified.

## December 5 bilingual booking follow-up

Guests can now edit their contact details, correct invalid fields, choose a time, review the price and understand the deposit status in English or Spanish. The page displays the catalog’s name for the selected language and continues to submit the same service offering ID. It uses the studio and visitor time zones when explaining availability. The receipt distinguishes a pending deposit from a confirmed payment.

The first real Spanish walkthrough exposed a second issue. Loading the returning account’s English preference switched the booking to English after its Spanish recovery email. The booking now keeps the email language for that return visit and resumes the saved account language when the visitor leaves it.

| Journey | Verification |
|---|---|
| Returning visitor, real local services | A Pixel 7 Chromium profile in Spanish and an iPhone 13 WebKit profile in English each received two local SMTP messages, saw an expired link rejected (HTTP 400), and used the replacement to sign in (HTTP 200). The session matched the synthetic account. Each edited the contact name and reached the date/time selector and booking summary on the original DJ-booth URL. Both runs recorded zero booking or payment writes. |
| Guest, synthetic checkout | Desktop Chromium, phone Chromium and iPhone WebKit passed nine cases covering the booking introduction and the bilingual deposit flow. The tests checked accessible contact errors, the submitted offering ID, the pending deposit and correction of a rejected transfer reference. The payment provider and transfer responses were fixtures. |

[Earlier English recovery return](after/recovery-booking-en-2026-12-05.png) · [English contact step after the change](after/booking-contact-en-2026-12-05.png) · [English scheduling summary](after/booking-schedule-en-2026-12-05.png)

On December 7 the final production build repeated both local recovery walkthroughs successfully. The build passed its initial JavaScript budget at 405,846 gzip bytes across five preloads. Lint, the specification checks, the catalog audit and its 111 tests passed. The six focused web suites passed all 36 tests. The full web run passed 428 of 435 suites on the first attempt. All seven remaining suites passed when rerun serially with the original test timeouts.

This run exposed Spanish-only messages on the separate order-tracking page. Physical-device mail delivery, hardware screen readers and live payment settlement remain unverified.

## December 7 order tracking

Following **Track this order** from an English receipt used to open an entirely Spanish page. The tracking page now shows the deposit, remaining balance, bank-reference review, service status, hold deadline and retry action in the visitor’s language. A confirmed deposit can appear alongside a cancelled service, and an expired hold no longer shows an active deadline. The page clears the previous order when a different link lacks lookup access.

For a booking resumed from a recovery email, the tab remembers that language for the specific order. This lets a provider return open the tracking page in the same language. Account preferences apply again outside the recovered booking and its order.

The guest browser scenario starts with a synthetic DJ-booth booking, corrects and submits a transfer reference after a simulated rejection, opens the tracking link, verifies the pending deposit and refreshes the order. The lookup uses the browser’s stored order token. The browser test intercepts all checkout and provider requests. Component tests cover refunds, disputes, payment verification and missing order access. [English desktop receipt tracking](after/booking-order-en-2026-12-07.png) · [Spanish phone receipt tracking](after/booking-order-es-2026-12-07.png)

## Remaining work and usability script

| Priority | Dependency and impact | Acceptance |
|---|---|---|
| 1. Complete recovery on a device | The local SMTP and phone-browser journey now passes in both languages. Actual Mail or Gmail behavior on physical phones still needs a hardware session. | Start from an artist or booking link, request and receive the email, open it, change the password and return to the original permitted task. Repeat in Spanish and English, including an expired link. |
| 2. Verify accessibility on native hardware | Requires an iOS and Android build pointed at fixtures and a screen-reader session. The important uncertainty is whether people hear the error and can correct it with the keyboard open. | With VoiceOver and TalkBack, enter a malformed address, hear the correction, edit it and submit. Repeat at enlarged text sizes and after rotation. |
| 3. Measure actual first value | Requires aggregate, consented telemetry with a valid signup denominator and enough observations by locale/device. Recovery checks and form submissions alone cannot demonstrate activation. | Report sample size, eligibility window and confirmed first action. Compare completion and abandonment only when there is sufficient coverage. |

**Facilitator script.** Use synthetic accounts and stop before any real submission. Ask each participant to say what they expect to happen next, then observe without pointing to the controls. Record the first point of hesitation, whether they needed help, and how they knew they had finished.

- **Stuart.** Start from a shared booking link, enter an incorrect contact address, correct it and find a studio time. What tells you whether a reservation already exists?
- **Staff.** Open the event workspace, select the intended person among similar names, correct an invalid budget and explain which action would save the change.
- **Artist.** Open a shared artist page, start signup, return to that page and identify the separate actions for following the artist and requesting profile access.
- **Customer.** From an interrupted booking, request a reset link. Change the address while the first request is pending. Describe which address you expect the next message to use and how you would return to the booking.

The web implementation is in [parent PR #903](https://github.com/diegueins680/tdf-app/pull/903). Mobile recovery [PR #255](https://github.com/diegueins680/TDF-mobile/pull/255) merged into mobile main on December 7 (Ecuador time) after Android, the iOS simulator and validation passed. [Mobile merge commit](https://github.com/diegueins680/TDF-mobile/commit/c534d564b1131b9f3a586665a97903c8946dae9a). The parent pin advances from `f901838` to `c12e7dd`, a single commit that changes the recovery screen and its tests. On Node 20.19.4, the pinned revision passed all 749 tests in 107 suites on a full rerun. The mobile branch updated against mobile main passed all 56 auth-screen tests. The web and mobile patches can be reverted independently.

At the December 4 handoff, CI Safe Install had reported one high and one moderate DOMPurify advisory against the existing dependency lock. The first hosted Android smoke run passed four journeys and timed out after a fresh onboarding login tap. The emulator screenshot still showed the welcome screen. That run and the cancelled iOS simulator job were retried with their original assertions. See the pull requests for current hosted status.

On December 5, the hosted mobile checks passed, including the Android and iOS retries. The web Safe Install failure on the previous head is tracked by [dependency PR #901](https://github.com/diegueins680/tdf-app/pull/901).
