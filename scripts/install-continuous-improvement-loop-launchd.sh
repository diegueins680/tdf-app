#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
CONFIG="${1:-${CONTINUOUS_LOOP_CONFIG:-$ROOT/scripts/continuous-improvement-loop.codex.json}}"
LABEL="${CONTINUOUS_LOOP_LAUNCHD_LABEL:-ai.openclaw.tdf-app.continuous-improvement-loop}"
PLIST_PATH="${CONTINUOUS_LOOP_LAUNCHD_PLIST:-$HOME/Library/LaunchAgents/${LABEL}.plist}"
STATE_DIR="${CONTINUOUS_LOOP_STATE_DIR:-$ROOT/tmp/continuous-improvement-loop}"
LOG_FILE="${CONTINUOUS_LOOP_LOG_FILE:-$ROOT/tmp/continuous-improvement-loop.log}"
PID_FILE="${CONTINUOUS_LOOP_PID_FILE:-$ROOT/tmp/continuous-improvement-loop.pid}"
CHILD_PID_FILE="${CONTINUOUS_LOOP_CHILD_PID_FILE:-$STATE_DIR/child.pid}"
STATUS_FILE="${CONTINUOUS_LOOP_STATUS_FILE:-$STATE_DIR/status.json}"
STOP_FILE="${CONTINUOUS_LOOP_STOP_FILE:-$STATE_DIR/stop}"
HEARTBEAT_FILE="${CONTINUOUS_LOOP_HEARTBEAT_FILE:-$STATE_DIR/heartbeat.txt}"
WORKTREE="${CONTINUOUS_LOOP_WORKTREE:-}"
SUPERVISOR="$ROOT/scripts/continuous-improvement-loop-supervisor.sh"

if [ -z "$WORKTREE" ] || [ ! -d "$WORKTREE" ]; then
  echo "CONTINUOUS_LOOP_WORKTREE must point at the loop's dedicated linked git worktree." >&2
  exit 1
fi
WORKTREE="$(cd "$WORKTREE" && pwd)"

# By default the job runs the tooling of this checkout, so whatever branch is checked out
# here (or an unfinished edit) becomes the loop. With CONTINUOUS_LOOP_TOOL_REF the job runs
# a copy of scripts/ taken at that revision instead; install again to move to a newer one.
TOOL_REF="${CONTINUOUS_LOOP_TOOL_REF:-}"
if [ -n "$TOOL_REF" ]; then
  TOOL_SHA="$(git -C "$ROOT" rev-parse --verify --quiet "${TOOL_REF}^{commit}")" || {
    echo "CONTINUOUS_LOOP_TOOL_REF does not name a commit: $TOOL_REF" >&2
    exit 1
  }
  TOOL_ROOT="$STATE_DIR/tools/$TOOL_SHA"
  if [ ! -x "$TOOL_ROOT/scripts/continuous-improvement-loop-supervisor.sh" ]; then
    rm -rf "$TOOL_ROOT.partial"
    mkdir -p "$TOOL_ROOT.partial"
    git -C "$ROOT" archive "$TOOL_SHA" scripts | tar -x -C "$TOOL_ROOT.partial"
    rm -rf "$TOOL_ROOT"
    mv "$TOOL_ROOT.partial" "$TOOL_ROOT"
  fi
  case "$CONFIG" in
    "$ROOT"/scripts/*) CONFIG="$TOOL_ROOT/${CONFIG#"$ROOT"/}" ;;
  esac
  if [ ! -f "$CONFIG" ]; then
    echo "Loop config not found at $TOOL_REF: $CONFIG" >&2
    exit 1
  fi
  SUPERVISOR="$TOOL_ROOT/scripts/continuous-improvement-loop-supervisor.sh"
  # The copy has no .env of its own: keep loading the one of the checkout it came from.
  ENV_FILE="${CONTINUOUS_LOOP_ENV_FILE:-$ROOT/.env}"
fi
ENV_FILE="${ENV_FILE:-${CONTINUOUS_LOOP_ENV_FILE:-}}"
# npm refuses a cache it cannot write to; a dedicated one keeps the dependency install
# independent of the state of the user's own cache.
NPM_CACHE="${CONTINUOUS_LOOP_NPM_CACHE:-}"
NPM_VERSION="${CONTINUOUS_LOOP_NPM_VERSION:-}"
GUI_DOMAIN="gui/$(id -u)"
PATH_VALUE="${PATH:-/usr/local/bin:/opt/homebrew/bin:/usr/bin:/bin:/usr/sbin:/sbin}"
NODE_BIN_VALUE="${CONTINUOUS_LOOP_NODE_BIN:-$(command -v node 2>/dev/null || true)}"

mkdir -p "$HOME/Library/LaunchAgents" "$STATE_DIR" "$(dirname "$LOG_FILE")"

cat > "$PLIST_PATH" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key>
  <string>${LABEL}</string>
  <key>ProgramArguments</key>
  <array>
    <string>${SUPERVISOR}</string>
    <string>${CONFIG}</string>
  </array>
  <key>WorkingDirectory</key>
  <string>${WORKTREE}</string>
  <key>RunAtLoad</key>
  <true/>
  <key>KeepAlive</key>
  <true/>
  <key>StandardOutPath</key>
  <string>${LOG_FILE}</string>
  <key>StandardErrorPath</key>
  <string>${LOG_FILE}</string>
  <key>EnvironmentVariables</key>
  <dict>
    <key>PATH</key>
    <string>${PATH_VALUE}</string>
    <key>CONTINUOUS_LOOP_WORKTREE</key>
    <string>${WORKTREE}</string>
    <key>CONTINUOUS_LOOP_CONFIG</key>
    <string>${CONFIG}</string>
    <key>CONTINUOUS_LOOP_STATE_DIR</key>
    <string>${STATE_DIR}</string>
    <key>CONTINUOUS_LOOP_LOG_FILE</key>
    <string>${LOG_FILE}</string>
    <key>CONTINUOUS_LOOP_PID_FILE</key>
    <string>${PID_FILE}</string>
    <key>CONTINUOUS_LOOP_CHILD_PID_FILE</key>
    <string>${CHILD_PID_FILE}</string>
    <key>CONTINUOUS_LOOP_STATUS_FILE</key>
    <string>${STATUS_FILE}</string>
    <key>CONTINUOUS_LOOP_STOP_FILE</key>
    <string>${STOP_FILE}</string>
    <key>CONTINUOUS_LOOP_HEARTBEAT_FILE</key>
    <string>${HEARTBEAT_FILE}</string>
    <key>CONTINUOUS_LOOP_NODE_BIN</key>
    <string>${NODE_BIN_VALUE}</string>${NPM_CACHE:+
    <key>npm_config_cache</key>
    <string>${NPM_CACHE}</string>}${NPM_VERSION:+
    <key>CONTINUOUS_LOOP_NPM_VERSION</key>
    <string>${NPM_VERSION}</string>}${ENV_FILE:+
    <key>CONTINUOUS_LOOP_ENV_FILE</key>
    <string>${ENV_FILE}</string>}
  </dict>
</dict>
</plist>
EOF

if launchctl print "${GUI_DOMAIN}/${LABEL}" >/dev/null 2>&1; then
  launchctl bootout "$GUI_DOMAIN" "$PLIST_PATH" >/dev/null 2>&1 || true
fi

# Installing is the operator turning the loop on, so a job disabled earlier is re-enabled;
# launchd refuses to bootstrap a disabled one.
launchctl enable "${GUI_DOMAIN}/${LABEL}" >/dev/null 2>&1 || true
launchctl bootstrap "$GUI_DOMAIN" "$PLIST_PATH"
launchctl kickstart -k "${GUI_DOMAIN}/${LABEL}"

echo "Installed and started launchd runner."
echo "Label: ${LABEL}"
echo "Plist: ${PLIST_PATH}"
echo "Worktree: ${WORKTREE}"
echo "Tooling: ${SUPERVISOR%/scripts/*}${TOOL_REF:+ (copy of ${TOOL_REF} at ${TOOL_SHA})}"
echo "Log: ${LOG_FILE}"
echo "PID file: ${PID_FILE}"
echo "Child PID file: ${CHILD_PID_FILE}"
echo "Status: ${STATUS_FILE}"
echo "Heartbeat: ${HEARTBEAT_FILE}"
