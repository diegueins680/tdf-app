#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

run_npm() {
  env \
    -u npm_config__jsr_registry \
    -u npm_config_npm_globalconfig \
    -u npm_config_verify_deps_before_run \
    -u pnpm_config_verify_deps_before_run \
    npm "$@"
}

echo "▶ Generating the specification registers (not committed)"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/specification-inventory.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/specification-conformance.py"

echo "▶ Verifying repository-wide invariants"
node "$ROOT/scripts/verify-video-campaign-access.mjs"
node --test "$ROOT/scripts/__tests__/video-campaign-access.test.mjs"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-merge-admission.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-checkout-money-verifier.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-google-account-name-verifier.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-privacy-request-ledger.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-requirement-declarations.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-new-specification-surfaces.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-public-route-denial.py"
node --test "$ROOT/scripts/__tests__/compiled-api-surface.test.mjs"
node --test "$ROOT/scripts/__tests__/music-track-search-model.test.mjs"
node "$ROOT/scripts/check-api-availability.mjs"
node "$ROOT/scripts/check-architecture-boundaries.mjs"
node --test "$ROOT/scripts/__tests__/architecture-boundaries.test.mjs"
node "$ROOT/scripts/check-dependency-security.mjs"
node "$ROOT/scripts/check-browser-vendor.mjs"
node --test "$ROOT/scripts/__tests__/browser-vendor.test.mjs"
node "$ROOT/scripts/check-native-resolver-lock.mjs"
node --test "$ROOT/scripts/__tests__/native-resolver-lock.test.mjs"
node --test "$ROOT/scripts/__tests__/torrent-worker-routing.test.mjs" "$ROOT/scripts/__tests__/torrent-fixture-lifecycle.test.mjs"
node --test "$ROOT/scripts/__tests__/dependency-security.test.mjs"
node --test "$ROOT/scripts/__tests__/formal-result-summary.test.mjs"
node --test "$ROOT/scripts/__tests__/alloy-controls.test.mjs"
node "$ROOT/scripts/check-build-trust.mjs"
node --test "$ROOT/scripts/__tests__/build-trust.test.mjs"
node --test "$ROOT/scripts/__tests__/disposable-postgres-url.test.mjs"
node --test "$ROOT/scripts/__tests__/test-process-session.test.mjs"
node --test "$ROOT/scripts/__tests__/test-child-completion.test.mjs"
node --test "$ROOT/scripts/__tests__/experiment-http-cleanup.test.mjs"
node --test "$ROOT/scripts/__tests__/music-worker-heartbeat-shutdown.test.mjs"
node --test "$ROOT/scripts/__tests__/mobile-distribution-expiry.test.mjs"
node --test "$ROOT/scripts/__tests__/merch-runtime-safety.test.mjs"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-hetzner-inspection.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-hetzner-backup.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-recovery-files.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-physical-postgres-recovery.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-release-journal.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-guarded-release.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-recovery-tools.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-recovery-envelope.py"
node --test "$ROOT/scripts/__tests__/hetzner-inspection.test.mjs"
node --test "$ROOT/scripts/__tests__/hetzner-preparation.test.mjs"
node --test "$ROOT/scripts/__tests__/persistent-uploads.test.mjs"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-persistent-uploads-container-diagnostics.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-hetzner-restore.py"
PYTHONDONTWRITEBYTECODE=1 python3 "$ROOT/scripts/test-isolated-application-canary.py"
node --test "$ROOT/scripts/__tests__/hetzner-restore.test.mjs"
node --test "$ROOT/scripts/__tests__/hetzner-migration-rehearsal.test.mjs"
run_npm run generate:studio-internship-audit --prefix "$ROOT"
git -C "$ROOT" diff --exit-code -- \
  docs/internships/studio-audit/generated-summary.json \
  docs/internships/studio-audit/studio-feature-inventory.csv \
  docs/internships/studio-audit/test-case-index.csv \
  test/internships/studio-audit/draft-project.json \
  test/internships/studio-audit/draft-stuart-account.json \
  test/internships/studio-audit/studio-feature-inventory.json \
  test/internships/studio-audit/test-cases.json
node --test "$ROOT/scripts/__tests__/studio-internship-audit.test.mjs"
node --test "$ROOT/scripts/__tests__/local-api-fixture.test.mjs"
node --test "$ROOT/scripts/__tests__/event-report-crypto.test.mjs" "$ROOT/scripts/__tests__/event-preview.test.mjs" "$ROOT/scripts/__tests__/ticket-page-preview.test.mjs" "$ROOT/scripts/__tests__/seo-previews.test.mjs"
node --test "$ROOT/scripts/__tests__/app-smart-link.test.mjs"
run_npm run verify:formal --prefix "$ROOT"
run_npm run test:auto-loop --prefix "$ROOT"
run_npm run test:formal --prefix "$ROOT"
run_npm run test:artist-enrichment --prefix "$ROOT"
run_npm run test:production-release --prefix "$ROOT"
run_npm run test:ci-pipeline --prefix "$ROOT"
node --test "$ROOT/scripts/__tests__/playwright-image.test.mjs"
node --test "$ROOT/scripts/__tests__/thumbnail-failure-diagnostics.test.mjs"
node --test "$ROOT/scripts/__tests__/generated-api-conformance.test.mjs"
node --test "$ROOT/scripts/__tests__/delivery-matrix.test.mjs" "$ROOT/scripts/__tests__/verification-evidence.test.mjs"
node --test "$ROOT/scripts/__tests__/operations-api-schema.test.mjs"
run_npm run test:instagram-token-workflows --prefix "$ROOT"
run_npm run test:music-directory-visual-artifacts --prefix "$ROOT"
run_npm run test:persona-program --prefix "$ROOT"

node --test "$ROOT/scripts/__tests__/artist-import-idempotency.test.mjs"
node --test "$ROOT/scripts/__tests__/diagnose-social.test.mjs"
node --test "$ROOT/scripts/__tests__/payment-readiness-helper.test.mjs"

python3 "$ROOT/scripts/test_production_access.py"
python3 "$ROOT/scripts/test_android_beta_email.py"
python3 "$ROOT/scripts/test_mail_deliverability_monitor.py"
node --test "$ROOT/scripts/__tests__/production-catalog-inventory.test.mjs"

node --test "$ROOT/scripts/__tests__/retired-messaging-refresher.test.mjs"
node --test "$ROOT/scripts/__tests__/campaign-tiktok-ui.test.mjs"
