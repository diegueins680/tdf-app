# TDF Records Management Platform

Comprehensive business management system for TDF Records, featuring CRM, scheduling, lesson packages, invoicing, inventory tracking, and trial lesson management.

> **📚 New to the project?** Check out [DOCUMENTATION.md](DOCUMENTATION.md) for a complete guide to all available documentation.

## 🏗️ Architecture

This is a monorepo containing three main applications:

Production web is served at `https://www.tdfrecords.net`; the canonical backend
is `https://api.tdfrecords.net` on Hetzner. Follow
[the current operations runbook](ops/hetzner/README.md) and its
[validation record](ops/hetzner/validation-2026-09-28.md), including outstanding
interactive authentication/upload gates. Retained Fly/Trader resources are not
authority to deploy TDF back to the retired API or restore a stale database.

Authoritative contracts and boundaries:

- `tdf-hq/docs/openapi/api.yaml` generates the web and pinned mobile clients;
  handlers and authorization tests establish implemented behavior.
- `scripts/production-migrations.json` orders reviewed SQL and introduction
  commits; the production migration ledger records applied checksums. Broad
  Persistent startup migration remains disabled.
- The feature registry and runtime gates determine availability; merging code
  does not authorize enabling experimental adapters or payment providers.
- `FORMAL_VERIFICATION.md` and `formal/system/README.md` index domain
  specifications, mappings, bounded checks and outstanding obligations.
- `specs.yaml` preserves the original CRM web v1 requirements, including its
  web-only/offline-false scope and historical role list. It is not a current
  whole-product deployment, native-platform or authorization inventory.
- The `tdf-mobile` gitlink selects the compatible native source. Mobile
  `eas.json` and native release checks define release hosts/platform builds;
  a source pin or merge is not evidence of store delivery.


### Backend - `tdf-hq/`
**Tech Stack:** Haskell + Servant + PostgreSQL + Persistent  
**Purpose:** REST API server with server-validated sessions, an OpenAPI contract, and PDF generation

- CRM & party management with role-based access control
- Resource scheduling (studios, rehearsal rooms, classrooms)
- Package catalog & purchase tracking
- Invoicing & payment processing
- Inventory & equipment management
- Trial lesson workflows
- Pipeline/Kanban management for services

[→ Backend Documentation](tdf-hq/README.md)

### Web UI - `tdf-hq-ui/`
**Tech Stack:** React + Vite + MUI + React Query + TypeScript  
**Purpose:** Admin/management web interface

- Party (customer) management with search & filters
- FullCalendar-based booking interface
- Kanban pipelines for mixing/mastering workflows
- Package & invoice management
- Dark/light theme toggle with persistence
- Type-safe API client generated from OpenAPI specs
- Public Fan Hub (`/fans`) where fans can create accounts, follow artists, and jump directly to their Spotify/YouTube presences

[→ Web UI Documentation](tdf-hq-ui/README.md)

### Desktop App - `tdf-desktop/`
**Tech Stack:** Electron (Chromium) + electron-builder + electron-updater
**Purpose:** macOS and Windows shell that hosts the canonical web application with native media controls, validated deep links and a shell update channel

- Same session, permissions, routes and API as the web; no business logic in the shell
- Installers built in CI (`.github/workflows/desktop.yml`); unsigned builds are marked `UNSIGNED-TEST`
- Decision and limits: [ADR 0134](docs/adr/0134-desktop-shell-electron.md), [docs/desktop/README.md](docs/desktop/README.md)

### Mobile App - `tdf-mobile/`
**Tech Stack:** Expo + React Native + React Query + TypeScript  
**Purpose:** Mobile interface for students and staff

- Student lesson scheduling
- Package balance tracking
- Calendar integration
- **Connectivity:** API mutations require a connection. Cached catalog/onboarding data and explicit error recovery do not establish a durable offline booking queue or automatic mutation replay.

**Note:** This is a Git submodule. Run `git submodule update --init --checkout --recursive` after cloning.

[→ Mobile Documentation](MOBILE_APP.md)

## 🚀 Quick Start

### Prerequisites
- **Backend:** Stack with `tdf-hq/stack.yaml` (GHC 9.10.3); production PostgreSQL 17 with the extensions specified in `ops/hetzner/README.md`
- **Root/frontend:** Node.js 22+ (`package.json`; CI uses Node 22), npm 10+
- **Mobile:** use the pinned submodule’s `.nvmrc` and lockfile. Its standalone CI currently selects Node 20.19.4; root CI also verifies the coupled client on Node 22. Do not infer the Mobile pin’s toolchain from the root package.
- **Optional:** Docker + Docker Compose

### Development Setup

```bash
# 1. Clone the repository
git clone <repository-url>
cd tdf-app

# 2. Install frontend dependencies
npm install

# 3. Backend setup
cd tdf-hq
cp config/default.env .env
# Edit .env with your database credentials
stack setup
stack build
stack run

# Google Sign-In (optional)
# Set GOOGLE_CLIENT_ID in tdf-hq/.env and VITE_GOOGLE_CLIENT_ID in tdf-hq-ui/.env
# Use a Web OAuth client from Google Cloud; both values should match

# 4. Web UI setup (new terminal, from repo root)
cd tdf-hq-ui
cp .env.example .env
# Set VITE_API_BASE=http://localhost:8080
npm run dev

# 5. Mobile setup (new terminal, from repo root)
cd tdf-mobile
# Set EXPO_PUBLIC_API_BASE=http://localhost:8080
# Set EXPO_PUBLIC_UPLOAD_URL=http://localhost:8080/drive/upload (for inventory photos)
npm run start

# Optional: Radio streaming stack
# See streaming/README.md and set RADIO_INGEST_BASE / RADIO_PUBLIC_BASE / RADIO_WHIP_BASE in backend env.
```

### Inventory photos (Google Drive proxy)
- Backend exposes `POST /drive/upload` (uses Google Drive token). Configure in `tdf-hq/.env`:
  ```
  DRIVE_ACCESS_TOKEN=<Google access token with drive.file scope>
  DRIVE_UPLOAD_FOLDER_ID=<optional target folder>
  ```
- Mobile needs:
  ```
  EXPO_PUBLIC_UPLOAD_URL=http://<api-host>:8080/drive/upload
  EXPO_PUBLIC_API_TOKEN="Bearer <your-api-token>"
  ```
  Inventory will upload camera/galería photos via that endpoint and store the returned URL on assets.

### Google Drive uploads (web UI)
- Needed for the Drive picker flow in the admin UI (uploads via OAuth PKCE).
- Create an OAuth 2.0 Client ID of type **Web application** in Google Cloud Console. Add `http://localhost:5173/oauth/google-drive/callback` for local dev and your deployed domain (e.g. `https://www.tdfrecords.net/oauth/google-drive/callback`) as authorized redirect URIs.
- Backend exchanges OAuth codes, so set `GOOGLE_CLIENT_SECRET` (or `DRIVE_CLIENT_SECRET`) alongside `GOOGLE_CLIENT_ID`.
- Set in `tdf-hq-ui/.env`:
  ```
  VITE_GOOGLE_DRIVE_CLIENT_ID=<the client ID you created>
  VITE_GOOGLE_DRIVE_REDIRECT_URI=<one of the authorized redirect URIs above>
  VITE_GOOGLE_DRIVE_FOLDER_ID=<optional default Drive folder ID for uploads>
  ```
- The redirect URI must match exactly one of the authorized URIs on the OAuth client.

### Using Docker Compose

```bash
cd tdf-hq
make up      # Start PostgreSQL + API
make seed    # Seed initial data
make logs    # View logs
```

## 📦 Submodules & Backups

- `tdf-mobile/` is tracked as a Git submodule (Expo app). After cloning, run `git submodule update --init --checkout --recursive` so `tdf-mobile` pulls the correct commit.
- Local UI snapshots live under `tdf-hq-ui.backup.*` and are ignored by Git. They are useful for experimentation but should never be committed or referenced by CI.
- Mobile checkout is opt-in (`update = none` in `.gitmodules`). Web deployments (Cloudflare/Vercel) need only `tdf-hq-ui` and skip the mobile repository. Mobile development requires repository access and the explicit `--checkout` command above; `git clone --recursive` alone leaves mobile unpopulated.

## 📋 Project Structure

```
tdf-app/
├── tdf-hq/              # Haskell backend
│   ├── app/             # Entry point
│   ├── src/TDF/         # Core library
│   ├── docs/            # API documentation & OpenAPI specs
│   ├── scripts/         # Dev utilities, migrations
│   └── sql/             # Raw SQL migrations
├── tdf-hq-ui/           # React web application
│   ├── src/
│   │   ├── api/         # Generated API clients
│   │   ├── features/    # Feature modules
│   │   ├── components/  # Shared components
│   │   └── pages/       # Route pages
│   └── public/
├── tdf-mobile/          # Expo mobile app
│   ├── app/             # Expo Router pages
│   ├── src/
│   │   ├── api/         # Generated API clients
│   │   └── components/  # Shared components
│   └── openapi/         # OpenAPI spec files
├── docs/                # Project-wide documentation
│   └── legacy/          # Archived docs
├── patches/             # Git patches (archived)
├── archives/            # Historical files & backups
└── scripts/             # Shared utility scripts
```

## 🔧 Common Tasks

### Generate API Clients

```bash
# Web UI (from root)
npm run generate:api:ui

# Mobile (from root)
npm run generate:api:mobile

# Or individually
cd tdf-hq-ui && npm run generate:api
cd tdf-mobile && npm run generate:api
```

### Run Tests

```bash
# Web UI
npm run test:ui

# Backend (when implemented)
cd tdf-hq && stack test
```

### Quality Gate (lint + typecheck + backend build/tests)

```bash
npm run quality
npm run verify:formal
```

> `npm run quality` runs the formal verification gate, ESLint + TypeScript checks for UI/mobile, builds the Haskell executable (`stack build tdf-hq:exe:tdf-hq-exe`), and then runs `stack test` so regressions across TypeScript + Haskell are caught locally before pushing. `npm run verify:formal` runs the lightweight formal gate directly: model checks plus the formal-methods audit. Configure Stack/DB access first if you run full quality on a fresh machine.

### Continuous Improvement Loop

The repo now includes a guarded automation harness for the workflow:

1. discover an improvement idea
2. implement it through a configured worker command
3. run a static UI audit
4. fix UI findings
5. run formal verification on the loop state machine
6. fix formal findings
7. commit and push
8. poll GitHub checks and optionally repair failures
9. repeat

Useful commands:

```bash
npm run ai:doctor
npm run loop:ci-polling-status
npm run loop:enable-ci-polling
npm run loop:disable-ci-polling
npm run loop:idea
npm run audit:ui:static
npm run audit:formal
npm run verify:formal
npm run verify:auto-loop
npm run loop:improve -- --config scripts/continuous-improvement-loop.example.json
npm run loop:start
npm run loop:status
npm run loop:tail
npm run loop:stop
npm run loop:install-launchd
```

Forever-runner contract:
- The loop never commits to, merges into, or pushes `main`. Each iteration branches from the latest `origin/main`, and a successful one is pushed as `continuous-improvement-loop/<timestamp>-<n>` and opened as a draft pull request for a person to review.
- It runs only in its own linked git worktree (`CONTINUOUS_LOOP_WORKTREE`), never in a working checkout: `git worktree add --detach ../tdf-app-loop-work origin/main`. It refuses to start anywhere else.
- Nothing is committed until `verifyCommand` passes. The default gate (`scripts/continuous-improvement-loop-verify.mjs`) always runs `scripts/quality-repo.sh`, adds `scripts/quality-ui.sh` for web changes and `scripts/quality-backend.sh` for backend changes, and refuses changes under the `tdf-mobile` submodule.
- The default gate first runs a specification step that mirrors the hosted checks: it regenerates `formal/system/inventory.json` and `formal/system/traceability.json` (generated files that Git ignores), refuses a change to a source file that no requirement in `formal/system/requirements.json` covers, and runs the catalog list audit. It needs PyYAML (`CONTINUOUS_LOOP_PYTHON` selects the interpreter, `python3` by default). With `traceabilityFile` set, the loop also skips ideas that target such an uncovered file.
- The loop remembers targets that produced nothing to propose (the worker made no change, or the iteration failed twice) in `attempted-targets.json` beside the supervisor status file (`attemptedTargetsFile` or `CONTINUOUS_LOOP_ATTEMPTED_TARGETS_FILE` override the path) and leaves them alone until the file changes on the base branch. Delete an entry to retry it sooner.
- The loop learns which kinds of idea are worth proposing. A kind is a lane and a rule, for example `logical:unprotected-json-parse`. Each outcome is evidence for its kind: no change and a closed pull request count against it, a failed iteration counts against it by half, an opened pull request counts for it by half, and a merge completes it. Discovery samples each kind's belief (Thompson sampling) and proposes the highest inside a priority tier, so no kind is dropped for good and older evidence fades. Critical findings keep their precedence. The state is `learning-state.json` beside the supervisor status file (`learningStateFile` in the config overrides it); delete it to start again. The log line `Learning policy recorded …` shows each kind's attempts and expected share of merged changes.
- Each iteration records the audit findings already present in the base it starts from, so code merged to `main` while the loop runs is backlog and is never handed to the worker as something that iteration must fix.
- A failed step, failed verification, or timed-out worker discards that iteration's changes (hard reset of the loop worktree) and the loop moves on to the next idea. Unfinished work is never checkpointed or pushed.
- The repository gate needs the pinned `tdf-mobile` sources. With `checkoutSubmodules` on, each iteration checks them out at the revision the base records before anything reads them, so a new loop worktree needs no manual step.
- At most `maxOpenPullRequests` (default 3) loop pull requests stay open; the loop waits for review instead of piling up more.
- `npm run loop:start` launches a dedicated supervisor (`scripts/continuous-improvement-loop-supervisor.sh`). It enforces a single-instance lock, restarts the loop if the child exits, blocks with a reason in the status file when a precondition is missing (worktree, GitHub auth, Codex CLI, free disk space), and stops restarting after repeated identical crashes until `tmp/continuous-improvement-loop/repair-needed.md` is deleted.
- `npm run loop:install-launchd` installs the supervisor as a login job and re-enables it if it was disabled. Set `CONTINUOUS_LOOP_TOOL_REF` (for example `origin/main`) to make the job run a copy of `scripts/` taken at that revision, kept under the state directory, instead of whatever branch this checkout happens to be on; install again to move to a newer revision. `CONTINUOUS_LOOP_NPM_CACHE` gives the loop its own npm cache, for a machine whose `~/.npm` it cannot write to.
- Set `CONTINUOUS_LOOP_NPM_VERSION` (for example `10`) when the machine's npm is newer than the one CI installs with. The verification gate then runs `npx npm@<version> ci`. npm 11 applies the root `fflate` override to the web app's own dependency and leaves out the nested copy the lockfile records, so web lint fails on `tdf-hq-ui/src/features/contests/kitImport.ts` whatever the iteration changed.
- The supervisor blocks while less than `CONTINUOUS_LOOP_MIN_FREE_MB` (default 3072) of disk space is free and resumes on its own once space is available.
- Each worker step runs in its own process group and is stopped, with its children, after `stepTimeoutMinutes` (default 180) or when the loop is stopped.
- Operator-visible state lives in `tmp/continuous-improvement-loop/status.json` with PID, child PID, phase, heartbeats, restart counters, and last-exit details.
- Logs stay in `tmp/continuous-improvement-loop.log` and remain tail-able with `npm run loop:tail`.
- Stop the runner cleanly with `npm run loop:stop`. Under launchd, create the stop file (`tmp/continuous-improvement-loop/stop`) instead: the supervisor stops the loop child and idles until the file is removed, so `KeepAlive` cannot resume it behind your back.
- While a loop pull request for a file is open, or was closed without merging, discovery skips that file, so the same fix is not proposed twice.
- `scripts/install-continuous-improvement-loop-launchd.sh` installs a macOS LaunchAgent with `RunAtLoad` + `KeepAlive`, which is the durable contract for always-on execution across crashes and reboots.

Notes:
- With `pollGitHub` on, the loop polls GitHub Actions for the latest `origin/main` commit before discovery and routes failing workflow logs through `ciRepairCommand`; the repair is proposed as a pull request like any other iteration.
- `loop:improve` is agent-agnostic: wire `implementationCommand`, `uiFixCommand`, `formalFixCommand`, and `ciRepairCommand` to your preferred coding worker. Hooks can use `{tool_root}` to reference this tooling from the loop worktree.
- `commitMessageTemplate` defaults to `{commit_message}` and can use `{commit_type}`, `{commit_summary}`, `{primary_path}`, and `{files_changed}` if you want a custom format.
- Pull requests and GitHub polling use the `gh` login, so run `gh auth status` first and ensure the repo remote points at GitHub.
- The checked-in `scripts/continuous-improvement-loop.codex.json` keeps `pollGitHub` off by default; enable it deliberately once GitHub auth is healthy.
- Use `npm run loop:enable-ci-polling` and `npm run loop:disable-ci-polling` instead of hand-editing the JSON when switching modes.
- `allowPushToMain`, `CONTINUOUS_LOOP_ALLOW_PUSH_TO_MAIN`, and `pushBranch` are no longer supported and are rejected at startup.
- Tuning knobs for the forever runner: `CONTINUOUS_LOOP_WORKTREE`, `CONTINUOUS_LOOP_MIN_FREE_MB`, `CONTINUOUS_LOOP_RESTART_DELAY_SECONDS`, `CONTINUOUS_LOOP_SUPERVISOR_POLL_SECONDS`, `CONTINUOUS_LOOP_LOG_FILE`, and `CONTINUOUS_LOOP_STATE_DIR`.

### Build for Production

```bash
# Web UI
npm run build:ui

# Backend
cd tdf-hq && stack build --copy-bins
```

## ☁️ Deployments

| Target | Root Directory | Install Command | Build Command | Output | Notes |
| --- | --- | --- | --- | --- | --- |
| **Cloudflare Pages** (`tdf-app.pages.dev`) | `.` | `npm install` | `npm run build:ui` | `tdf-hq-ui/dist` | Add env vars `NODE_VERSION=22`, `VITE_API_BASE=https://<your-backend-domain>`, `VITE_TZ=America/Guayaquil`. Never place bearer credentials in `VITE_*` variables. |
| **Vercel** | `tdf-hq-ui` | `npm install` | `npm run build` | `dist` | Framework preset: Vite. Same env vars as above. |

> Tip: when deploying the UI, match the backend URL (`VITE_API_BASE`) with your API domain so CORS succeeds. For Cloudflare, the repo root stays `.` and the build script (`npm run build:ui`) emits the UI in `tdf-hq-ui/dist`.

Cloudflare submodule authentication failures occur before the build command runs. The committed `.gitmodules` setting skips mobile during default recursive checkout. Deploy a commit containing this setting; retrying an older commit will still use its old configuration. GitHub Actions jobs that require mobile explicitly override this default. See [Git submodule update configuration](https://git-scm.com/docs/gitmodules).

## 🔐 Environment Variables

### Backend (`tdf-hq/.env`)
```env
DB_HOST=127.0.0.1
DB_PORT=5432
DB_USER=postgres
DB_PASS=your_password
DB_NAME=tdf_hq
APP_PORT=8080
RESET_DB=false
SEED_DB=false
# Optional, local-only demo credential seeding. Supply through a secret store;
# never commit values or configure them in hosted/production environments.
TDF_SEED_DEMO_PASSWORD=
TDF_SEED_TOKEN_PREFIX=
HQ_APP_URL=http://localhost:5173
SMTP_HOST=smtp.gmail.com
SMTP_PORT=587
SMTP_USERNAME=apikey
SMTP_PASSWORD=secret
SMTP_FROM=ops@tdfrecords.com
SMTP_FROM_NAME=TDF Records
SMTP_TLS=true
# Optional CORS overrides (comma-separated lists accepted)
ALLOW_ORIGINS=https://tdfui.pages.dev,https://your-admin.app
ALLOW_ORIGIN=
ALLOW_ALL_ORIGINS=false
```

### Web UI (`tdf-hq-ui/.env`)
```env
VITE_API_BASE=http://localhost:8080
VITE_TZ=America/Guayaquil
```

### Mobile (`tdf-mobile/.env`)
```env
EXPO_PUBLIC_API_BASE=http://localhost:8080
```

## 📚 Business Features

### CRM & Parties
- Unified party model (customers, teachers, staff)
- Role-based access (Admin, Manager, Teacher, Reception, etc.)
- Instagram/WhatsApp integration
- Emergency contacts & tax ID tracking

### Scheduling
- Multi-resource booking (studios, rehearsal rooms, classrooms)
- 60-minute minimum bookings with 15-minute buffers
- Cancellation policies (24-hour free cancellation)
- Attendance tracking
- Google Calendar two-way sync

### Packages & Billing
- Hour-based packages (e.g., "Guitar 24h" - 24 hours for $500)
- Expiration tracking (120 days)
- Non-transferable, credit-only refunds
- Split payments & installments
- Multi-method payments (cash, bank transfer, POS)

### Inventory
- Serial number tracking
- Location management
- Check-in/check-out system
- QR/barcode support
- Maintenance scheduling (quarterly, annual)
- Consumables & reorder points

### Services & Pipelines
- **Recording:** Inquiry → Quoted → Scheduled → In Session → Editing → Approved → Delivered
- **Mixing:** Brief → Prep → v1 Sent → Revisions → Approved → Delivered
- **Classes:** Enrolled → Scheduled → Attended → Make-up Needed → Completed
- **Event Production:** Lead → Proposal → Confirmed → Pre-Prod → Onsite → Settled

## 🔒 Security Notes

⚠️ **Important:** Never commit sensitive files:
- `.env` files
- API keys or OAuth secrets
- Database credentials
- Private keys

All sensitive files are now in `.gitignore`. Review `archives/` directory for any accidentally committed secrets.

## 📖 Documentation

### 📚 Documentation Hub
**[→ Complete Documentation Index](DOCUMENTATION.md)** - Your starting point for all documentation

### Essential Guides
- **[AI_WORKFLOW.md](AI_WORKFLOW.md)** - Canonical AI workflow, preflight, and loop guardrails
- **[QUICKSTART.md](QUICKSTART.md)** - Get up and running in minutes
- **[QUICK_START_REFERENCE.md](QUICK_START_REFERENCE.md)** - Command cheat sheet
- **[DEVELOPMENT.md](DEVELOPMENT.md)** - Detailed development workflows
- **[CONTRIBUTING.md](CONTRIBUTING.md)** - Contribution guidelines
- **[BEST_PRACTICES.md](BEST_PRACTICES.md)** - Code quality and standards
- **[DEPLOYMENT_GUIDE.md](DEPLOYMENT_GUIDE.md)** - Complete deployment procedures
- **[TROUBLESHOOTING.md](TROUBLESHOOTING.md)** - Common issues and solutions

### Technical Documentation
- **[Backend (Haskell)](tdf-hq/README.md)** - API architecture and patterns
- **[Frontend (React)](tdf-hq-ui/README.md)** - Web UI structure and components
- **[Mobile App (React Native)](MOBILE_APP.md)** - Mobile development guide
- **[User Roles API Reference](QUICK_REFERENCE.md)** - Multi-role user management endpoints and examples

### Specialized Documentation
- **[UI_VISUAL_GUIDE.md](UI_VISUAL_GUIDE.md)** - UI components and design specs
- **[TESTING_GUIDE.md](TESTING_GUIDE.md)** - Comprehensive testing procedures
- **[Architecture docs](docs/)** - System architecture and data flows
- **[FEATURES.md](FEATURES.md)** - Complete feature catalog
- **[SECURITY_NOTICE.md](SECURITY_NOTICE.md)** - Security guidelines

### OpenAPI & Contracts
- **[OpenAPI Specs](tdf-hq/docs/openapi/)** - API specifications
- **[Business Requirements](specs.yaml)** - Business logic and rules

## 🤝 Contributing

Please read [CONTRIBUTING.md](CONTRIBUTING.md) for details on our code of conduct and the process for submitting pull requests.

**Quick checklist:**
1. Create feature branches from `main`
2. Follow existing code style and conventions
3. Update tests and documentation
4. Generate API clients after OpenAPI changes (`npm run generate:api:ui`, `npm run generate:api:mobile`)
5. Run quality checks (`npm run quality`)
6. Test locally before pushing

## 📄 License

MIT License - See individual project READMEs for details

---

**TDF Records** - Empowering creativity through technology 🎵
