# AI Workflow

This file is the current source of truth for working in this repo with Codex, Copilot, or any other coding agent.

## Start Here

Run this first from the repo root:

```bash
npm run ai:doctor
```

That preflight checks:

- required workspace memory files (`SOUL.md`, `USER.md`, recent `memory/*.md`)
- core CLI availability (`codex`, `gh`, `git`)
- GitHub auth state when CI polling is enabled
- current git branch and worktree cleanliness
- risky unattended loop settings, especially pushing directly to `main`

## Canonical Sources

- System requirements, authority, traceability and open conformance obligations: `formal/system/README.md`. `specs.yaml` is historical v1 material.
- Current production operations: `ops/hetzner/README.md`. Use `scripts/inspect-hetzner-production.mjs` for read-only runtime evidence; the historical Fly preflight/release commands are retired. A successful inspection is not release readiness.
- Inventories require the exact initialized Mobile gitlink: `python3 scripts/specification-inventory.py` and then `python3 scripts/specification-conformance.py`. Their outputs (`formal/system/inventory.json`, `formal/system/traceability.json`) are generated and ignored by Git; never commit them.
- After API regeneration, run `node scripts/check-generated-api.mjs`; root Git pathspecs cannot detect generated-file drift inside Mobile.
- Personal/session behavior: `AGENTS.md`, `SOUL.md`, `USER.md`
- Backend build authority: `tdf-hq/stack.yaml` selects the toolchain and `tdf-hq/tdf-hq.cabal` defines the package. Retired Hpack input is preserved only in `docs/archive/backend-package-legacy.yaml`; do not regenerate the active Cabal file from it.
- Backend contract used by generated clients: `tdf-hq/docs/openapi/api.yaml`
- Generated client outputs:
  - `tdf-hq-ui/src/api/generated/types.ts`
  - `tdf-mobile/src/api/generated/types.ts`
- Continuous loop entrypoint: `scripts/continuous-improvement-loop.mjs`
- Default unattended loop config: `scripts/continuous-improvement-loop.codex.json`

Do not hand-edit generated API client files.

## Recommended Day-to-Day Flow

1. Create or switch to a feature branch.
2. Run `npm run ai:doctor`.
3. Make the smallest defensible change.
4. Run only the relevant verification:
   - Backend: `cd tdf-hq && stack test && stack build`
   - Web UI: `npm run test:ui && npm run build:ui`
   - Mobile: `npm run test:mobile && npm run typecheck:mobile`
   - Formal checks for invariants/model logic: `npm run verify:formal`
5. If API shapes changed, update `tdf-hq/docs/openapi/api.yaml` and regenerate clients:
   - `npm run generate:api:ui`
   - `npm run generate:api:mobile`
6. Update docs when the workflow or contract changed.

## Continuous Improvement Loop

The macOS LaunchAgent `net.tdfrecords.product-improvement` runs the [product improvement prompt](docs/engineering/recurring-product-improvement.md) with the signed-in Codex CLI daily at 09:00 local time (America/Guayaquil). It uses interaction evidence to propose at most one draft PR per run and revisits released changes. Its reviewer is `tdfrecords`.

The loop proposes changes; it never lands them:

- it never commits to, merges into, or pushes `main`, and it never merges or deletes other branches
- each iteration branches from the fetched base commit and publishes the verified commit as `continuous-improvement-loop/<timestamp>-<n>-<uuid>` with a draft pull request
- if publication is interrupted, the worktree records the verified commit and resumes the pending draft before starting another iteration
- keep the worker identity separate from the publishing identity and restrict the publisher to the loop namespace using repository rules
- it runs only in its own linked worktree (`CONTINUOUS_LOOP_WORKTREE`), so it cannot touch a checkout someone is working in
- failed or unverified iterations are discarded, not checkpointed
- idea discovery treats an `UPDATE` or `DELETE` without `WHERE` as critical only in SQL that can reach live data; test SQL is not reported and a migration is a warning
- the UX audit asks for keyboard support only on the element that carries the click handler, and not when that element is a native control or a component that renders one
- idea discovery never proposes a file in a record directory (`reports/`, `evidence/`, `archives/`, `artifacts/`, `review/`) or a minified file, and findings the audit can only guess from the text are warnings, not errors
- idea discovery learns from outcomes (Thompson sampling over kinds of idea, `scripts/lib/discovery-learning.mjs`): a kind that keeps ending with no change, a failed gate or a closed pull request is proposed less often, a kind whose pull requests are merged more often, and every kind is still tried; a learned value never displaces a critical finding or leaves the best priority tier
- a failed local verification gives the worker one repair (`verificationRepairCommand`, `maxVerificationRepairAttempts`): it reads the end of the gate output, fixes it, and the whole verification runs again; nothing is committed unless a verification passes
- the default unattended config keeps `pollGitHub` off until auth is healthy and you explicitly opt in

Setup:

```bash
git worktree add --detach ../tdf-app-loop-work origin/main
export CONTINUOUS_LOOP_WORKTREE="$(cd ../tdf-app-loop-work && pwd)"
npm run loop:start        # or: npm run loop:install-launchd
```

For the login job, `CONTINUOUS_LOOP_TOOL_REF=origin/main npm run loop:install-launchd` runs a copy of `scripts/` taken at that revision instead of the branch this checkout is on.

Useful toggles:

```bash
npm run loop:ci-polling-status
npm run loop:enable-ci-polling
npm run loop:disable-ci-polling
```

Recommended guardrails:

- Keep `verifyCommand` pointed at a real build-and-test gate; the loop refuses to run without one.
- Keep `maxOpenPullRequests` small so review stays ahead of the loop.
- Turn `pollGitHub` on only when `gh auth` is healthy or you intentionally provide a valid token.
- Review `tmp/continuous-improvement-loop/status.json` and `tmp/continuous-improvement-loop.log`.
- Only use `--allow-dirty` for manual runs where you intentionally want to preserve an existing baseline.

## Known Repo-Specific Traps

- Some older docs still implied the backend OpenAPI was auto-generated. For client generation in this repo, `tdf-hq/docs/openapi/api.yaml` is the spec that matters.
- Older agent docs also claimed the backend or mobile lacked automated tests. That is stale: both exist now.
- `FORMAL_VERIFICATION.md` is the source of truth for when to add invariants, model checks, and property tests.
- `tdf-mobile/` is an opt-in submodule (`update = none`) so web deployments can check out without mobile repository access. For mobile work, run `git submodule update --init --checkout --recursive`. Mobile CI checkout steps override the default with `submodule.tdf-mobile.update=checkout`. If mobile is missing or incomplete, root mobile scripts skip unless `REQUIRE_MOBILE_WORKSPACE=1`.
- `gh auth` can be shadowed by stale `GH_TOKEN` / `GITHUB_TOKEN` / `GITHUB_PAT` values; re-auth or clear them if polling looks broken.

## When Updating AI Tooling

If you change prompts, agent docs, or loop behavior:

1. Update this file first.
2. Update `.github/copilot-instructions.md` if the change affects Copilot context.
3. Keep `README.md`, `DEVELOPMENT.md`, and `CONTRIBUTING.md` aligned.
4. Re-run `npm run ai:doctor`.
