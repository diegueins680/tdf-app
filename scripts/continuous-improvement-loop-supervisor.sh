#!/usr/bin/env bash
set -euo pipefail

# Supervises the continuous improvement loop.
#
# ROOT is the checkout that holds this tooling. WORKTREE is a separate linked git worktree
# that the loop owns: every iteration branches from the remote base branch there, and
# failed attempts are discarded there. The supervisor never commits, merges, or pushes.

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
CONFIG="${1:-${CONTINUOUS_LOOP_CONFIG:-$ROOT/scripts/continuous-improvement-loop.codex.json}}"
WORKTREE="${CONTINUOUS_LOOP_WORKTREE:-}"
STATE_DIR="${CONTINUOUS_LOOP_STATE_DIR:-$ROOT/tmp/continuous-improvement-loop}"
LOG_FILE="${CONTINUOUS_LOOP_LOG_FILE:-$ROOT/tmp/continuous-improvement-loop.log}"
LOG_MAX_SIZE_BYTES="${CONTINUOUS_LOOP_LOG_MAX_SIZE_BYTES:-104857600}"  # 100 MB default
PID_FILE="${CONTINUOUS_LOOP_PID_FILE:-$ROOT/tmp/continuous-improvement-loop.pid}"
CHILD_PID_FILE="${CONTINUOUS_LOOP_CHILD_PID_FILE:-$STATE_DIR/child.pid}"
STATUS_FILE="${CONTINUOUS_LOOP_STATUS_FILE:-$STATE_DIR/status.json}"
STOP_FILE="${CONTINUOUS_LOOP_STOP_FILE:-$STATE_DIR/stop}"
HEARTBEAT_FILE="${CONTINUOUS_LOOP_HEARTBEAT_FILE:-$STATE_DIR/heartbeat.txt}"
LOCK_DIR="${CONTINUOUS_LOOP_LOCK_DIR:-$STATE_DIR/lock}"
REPAIR_FILE="$STATE_DIR/repair-needed.md"
RESTART_DELAY_SECONDS="${CONTINUOUS_LOOP_RESTART_DELAY_SECONDS:-30}"
POLL_INTERVAL_SECONDS="${CONTINUOUS_LOOP_SUPERVISOR_POLL_SECONDS:-15}"
# 0 disables the whole-child timeout; individual steps are bounded by stepTimeoutMinutes.
CHILD_TIMEOUT_SECONDS="${CONTINUOUS_LOOP_CHILD_TIMEOUT_SECONDS:-0}"
# The verification gates and their workers are memory-hungry; on macOS swap grows on the
# same volume in 1 GB steps, so a thin margin can take the whole machine to a full disk.
MIN_FREE_MB="${CONTINUOUS_LOOP_MIN_FREE_MB:-3072}"
# The runner rechecks the same reserve before every iteration.
export CONTINUOUS_LOOP_MIN_FREE_MB="$MIN_FREE_MB"

export PATH="${CONTINUOUS_LOOP_PATH:-/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:${HOME}/.local/bin:${PATH:-}}"
# A pinned copy of the tooling holds only scripts/, so the installer names the checkout's
# environment file.
ENV_FILE="${CONTINUOUS_LOOP_ENV_FILE:-$ROOT/.env}"
if [ -f "$ENV_FILE" ]; then
  set -a
  # shellcheck disable=SC1090
  source "$ENV_FILE"
  set +a
fi

mkdir -p "$STATE_DIR" "$(dirname "$LOG_FILE")"
export CONTINUOUS_LOOP_LOG_FILE="$LOG_FILE"
export CONTINUOUS_LOOP_PID_FILE="$PID_FILE"
export CONTINUOUS_LOOP_CHILD_PID_FILE="$CHILD_PID_FILE"
export CONTINUOUS_LOOP_STATUS_FILE="$STATUS_FILE"
export CONTINUOUS_LOOP_STOP_FILE="$STOP_FILE"
export CONTINUOUS_LOOP_HEARTBEAT_FILE="$HEARTBEAT_FILE"
export CONTINUOUS_LOOP_RESTART_DELAY_SECONDS="$RESTART_DELAY_SECONDS"
export CONTINUOUS_LOOP_SUPERVISOR_POLL_SECONDS="$POLL_INTERVAL_SECONDS"
export CONTINUOUS_LOOP_CONFIG="$CONFIG"
export CONTINUOUS_LOOP_CHILD_TIMEOUT_SECONDS="$CHILD_TIMEOUT_SECONDS"
export CONTINUOUS_LOOP_WORKTREE="$WORKTREE"

file_size_bytes() {
  stat -f%z "$1" 2>/dev/null || stat -c%s "$1" 2>/dev/null || echo 0
}

rotate_log_if_oversized() {
  if [ -f "$LOG_FILE" ] && [ "$(file_size_bytes "$LOG_FILE")" -gt "$LOG_MAX_SIZE_BYTES" ]; then
    mv "$LOG_FILE" "$LOG_FILE.$(date -u +%Y%m%dT%H%M%SZ).old"
  fi
}

log() {
  rotate_log_if_oversized
  printf '[%s] %s\n' "$(date -u +%Y-%m-%dT%H:%M:%SZ)" "$*" >> "$LOG_FILE"
}

# Keep at most N rotated logs, removing the oldest first.
rotate_old_logs() {
  local max_backups="${CONTINUOUS_LOOP_LOG_MAX_BACKUPS:-3}"
  local count=0
  local f
  for f in "$LOG_FILE."*.old; do
    [ -f "$f" ] || continue
    count=$((count + 1))
  done
  while [ "$count" -gt "$max_backups" ]; do
    local oldest=""
    for f in "$LOG_FILE."*.old; do
      [ -f "$f" ] || continue
      if [ -z "$oldest" ] || [ "$f" \< "$oldest" ]; then
        oldest="$f"
      fi
    done
    if [ -n "$oldest" ]; then
      rm -f "$oldest"
      count=$((count - 1))
    else
      break
    fi
  done
}

gh_auth_token_available() {
  if gh auth token >/dev/null 2>&1; then
    return 0
  fi

  GH_TOKEN= GITHUB_TOKEN= GITHUB_PAT= gh auth token >/dev/null 2>&1
}

json_update() {
  local state="$1"
  local phase="$2"
  local details="${3:-}"
  local child_pid="${4:-}"
  local last_exit_code="${5:-}"
  local restart_count="$6"
  local stale_restarts="$7"
  python3 - "$STATUS_FILE" "$state" "$phase" "$details" "$child_pid" "$last_exit_code" "$restart_count" "$stale_restarts" "$CONFIG" "$$" "$LOG_FILE" "$PID_FILE" "$CHILD_PID_FILE" "$STOP_FILE" "$POLL_INTERVAL_SECONDS" "$RESTART_DELAY_SECONDS" "$HEARTBEAT_FILE" "$WORKTREE" <<'PY'
import datetime, json, os, sys
(
    status_file,
    state,
    phase,
    details,
    child_pid,
    last_exit_code,
    restart_count,
    stale_restarts,
    config_path,
    supervisor_pid,
    log_file,
    pid_file,
    child_pid_file,
    stop_file,
    poll_interval,
    restart_delay,
    heartbeat_file,
    worktree,
) = sys.argv[1:19]
try:
    with open(status_file, 'r', encoding='utf-8') as fh:
        data = json.load(fh)
except Exception:
    data = {}
now = datetime.datetime.now(datetime.timezone.utc).isoformat()
data.update({
    'updatedAt': now,
    # Liveness of the supervisor itself; the loop child reports "runnerHeartbeat".
    'lastHeartbeat': now,
    'supervisorState': state,
    'supervisorPhase': phase,
    'details': details,
    'lastMessage': details,
    'supervisorPid': int(supervisor_pid),
    'configPath': config_path,
    'worktree': worktree,
    'logFile': log_file,
    'pidFile': pid_file,
    'childPidFile': child_pid_file,
    'stopFile': stop_file,
    'heartbeatFile': heartbeat_file,
    'pollIntervalSeconds': int(poll_interval or '0'),
    'restartDelaySeconds': int(restart_delay or '0'),
    'restartCount': int(restart_count or '0'),
    'staleRestartCount': int(stale_restarts or '0'),
})
# While the child is healthy it owns "state"/"phase"; the supervisor only overrides them
# when it changes what is happening.
if phase != 'supervising':
    data['state'] = state
    data['phase'] = phase
if child_pid:
    data['childPid'] = int(child_pid)
elif state in {'starting', 'stopping', 'stopped', 'blocked'}:
    data['childPid'] = None

if state == 'blocked':
    data['runnerPid'] = None
    data['currentIteration'] = None
    data['contextDir'] = None
    data['ideaTitle'] = None
if last_exit_code:
    try:
        data['lastExitCode'] = int(last_exit_code)
    except Exception:
        data['lastExitCode'] = last_exit_code
if 'startedAt' not in data:
    data['startedAt'] = now
tmp = '%s.supervisor-%d.tmp' % (status_file, os.getpid())
with open(tmp, 'w', encoding='utf-8') as fh:
    json.dump(data, fh, indent=2)
    fh.write('\n')
os.replace(tmp, status_file)
with open(heartbeat_file, 'w', encoding='utf-8') as fh:
    fh.write(now + '\n')
PY
}

is_pid_alive() {
  local pid="$1"
  [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null
}

stop_child() {
  local pid="${1:-}"
  if ! is_pid_alive "$pid"; then
    return 0
  fi
  # The child forwards SIGTERM to the process group of its running step.
  kill "$pid" 2>/dev/null || true
  for _ in $(seq 1 30); do
    if ! is_pid_alive "$pid"; then
      return 0
    fi
    sleep 1
  done
  kill -9 "$pid" 2>/dev/null || true
}

# The lock is a directory holding the owner's PID. A supervisor that has just won the
# mkdir may not have written its PID yet, so an empty owner is treated as initializing
# for a short grace period, and taking over a stale lock is serialized by a second
# directory so two starting supervisors cannot both clear it and both run.
LOCK_INIT_GRACE_SECONDS="${CONTINUOUS_LOOP_LOCK_INIT_GRACE_SECONDS:-5}"
LOCK_TAKEOVER_DIR="$LOCK_DIR.takeover"

write_lock_pid() {
  # Write then rename, so a reader never sees a partially written PID.
  local tmp="$LOCK_DIR/pid.$$.tmp"
  echo "$$" > "$tmp"
  mv -f "$tmp" "$LOCK_DIR/pid"
}

read_lock_owner() {
  cat "$LOCK_DIR/pid" 2>/dev/null || true
}

wait_for_lock_owner() {
  local owner="" tries=$(( LOCK_INIT_GRACE_SECONDS * 10 ))
  while :; do
    owner="$(read_lock_owner)"
    if [ -n "$owner" ] || [ ! -d "$LOCK_DIR" ] || [ "$tries" -le 0 ]; then
      break
    fi
    tries=$(( tries - 1 ))
    sleep 0.1
  done
  printf '%s' "$owner"
}

report_lock_held() {
  local owner="$1"
  if [ -n "$owner" ]; then
    echo "Continuous improvement loop supervisor already running (pid $owner, lock $LOCK_DIR)" >&2
  else
    echo "Continuous improvement loop supervisor lock is being taken at $LOCK_DIR" >&2
  fi
  exit 1
}

acquire_lock() {
  local owner current
  if mkdir "$LOCK_DIR" 2>/dev/null; then
    write_lock_pid
    return 0
  fi
  owner="$(wait_for_lock_owner)"
  if is_pid_alive "$owner"; then
    report_lock_held "$owner"
  fi
  # Stale lock from a supervisor that was killed without running its cleanup.
  if ! mkdir "$LOCK_TAKEOVER_DIR" 2>/dev/null; then
    echo "Another supervisor is taking over the stale lock at $LOCK_DIR (remove $LOCK_TAKEOVER_DIR if none is starting)" >&2
    exit 1
  fi
  # Re-check under the takeover guard: another supervisor may have taken the lock since.
  current="$(read_lock_owner)"
  if [ -d "$LOCK_DIR" ] && { [ "$current" != "$owner" ] || is_pid_alive "$current"; }; then
    rmdir "$LOCK_TAKEOVER_DIR" 2>/dev/null || true
    report_lock_held "$current"
  fi
  rm -rf "$LOCK_DIR"
  if ! mkdir "$LOCK_DIR" 2>/dev/null; then
    rmdir "$LOCK_TAKEOVER_DIR" 2>/dev/null || true
    report_lock_held "$(read_lock_owner)"
  fi
  write_lock_pid
  rmdir "$LOCK_TAKEOVER_DIR" 2>/dev/null || true
}

# Take the lock before installing the cleanup trap, so a supervisor that loses the race
# cannot delete the running supervisor's lock or child PID file on its way out.
acquire_lock

child_pid=""

cleanup() {
  stop_child "$child_pid"
  rm -f "$CHILD_PID_FILE"
  # Only release a lock this supervisor still owns.
  if [ "$(read_lock_owner)" = "$$" ]; then
    rm -rf "$LOCK_DIR"
  fi
}
trap 'cleanup' EXIT
trap 'exit 143' TERM INT HUP

echo "$$" > "$PID_FILE"

restart_count=0
stale_restart_count=0
child_started_epoch=0
last_error_signature=""
last_error_time=0
error_repeat_count=0
last_logged_blocker=""

json_update "starting" "startup" "Supervisor booting" "" "" "$restart_count" "$stale_restart_count"
log "continuous-improvement-loop supervisor started pid=$$ config=$CONFIG worktree=${WORKTREE:-unset}"

config_flag_enabled() {
  # Usage: config_flag_enabled <key> <default: true|false>
  python3 - "$CONFIG" "$1" "$2" <<'PY' >/dev/null 2>&1
import json, sys
with open(sys.argv[1], 'r', encoding='utf-8') as fh:
    config = json.load(fh)
default = sys.argv[3] == 'true'
raise SystemExit(0 if config.get(sys.argv[2], default) else 1)
PY
}

preflight_block_reason() {
  if [ -f "$STATE_DIR/.pause-codex" ]; then
    echo "blocked: Codex pause flag is present ($STATE_DIR/.pause-codex); remove it to resume"
    return 0
  fi

  if [ -z "$WORKTREE" ]; then
    echo "blocked: CONTINUOUS_LOOP_WORKTREE is not set; point it at a dedicated linked git worktree for the loop"
    return 0
  fi

  if [ ! -d "$WORKTREE" ] || ! git -C "$WORKTREE" rev-parse --is-inside-work-tree >/dev/null 2>&1; then
    echo "blocked: loop worktree $WORKTREE does not exist or is not a git worktree"
    return 0
  fi

  local config_check=""
  if ! config_check="$(cd "$WORKTREE" && node "$ROOT/scripts/continuous-improvement-loop.mjs" --config "$CONFIG" --validate-config-only 2>&1)"; then
    echo "blocked: ${config_check}"
    return 0
  fi

  if grep -Eq 'codex-loop-worker|(^|[^[:alnum:]_-])codex([^[:alnum:]_-]|$)' "$CONFIG" 2>/dev/null && ! command -v codex >/dev/null 2>&1; then
    echo 'blocked: Codex CLI is required by the configured worker but is not available in PATH'
    return 0
  fi

  if config_flag_enabled pollGitHub true || config_flag_enabled openPullRequest true; then
    if ! gh_auth_token_available; then
      echo 'blocked: GitHub access is required (pull requests or CI polling) but neither token env vars nor `gh auth token` are available'
      return 0
    fi
  fi

  local free_mb
  free_mb="$(df -Pm "$WORKTREE" 2>/dev/null | awk 'NR==2 {print $4}')"
  if [ -n "$free_mb" ] && [ "$free_mb" -lt "$MIN_FREE_MB" ]; then
    echo "blocked: only ${free_mb} MB of disk space is free (minimum ${MIN_FREE_MB} MB); free space to resume"
    return 0
  fi

  return 1
}

report_blocked() {
  local blocker="$1"
  json_update "blocked" "preflight-blocked" "$blocker" "" "" "$restart_count" "$stale_restart_count"
  # Log a blocker once, not on every poll. Numbers are ignored when comparing so a
  # fluctuating figure (free megabytes) does not count as a new blocker.
  local blocker_kind="${blocker//[0-9]/}"
  if [ "$blocker_kind" != "$last_logged_blocker" ]; then
    log "$blocker"
    last_logged_blocker="$blocker_kind"
  fi
}

start_child() {
  local blocker
  blocker="$(preflight_block_reason || true)"
  if [ -n "$blocker" ]; then
    child_pid=""
    child_started_epoch=0
    rm -f "$CHILD_PID_FILE"
    report_blocked "$blocker"
    return 1
  fi
  last_logged_blocker=""

  json_update "starting" "launching-child" "Starting loop child" "" "" "$restart_count" "$stale_restart_count"
  rotate_log_if_oversized
  rotate_old_logs
  (
    cd "$WORKTREE"
    CONTINUOUS_LOOP_SUPERVISOR_STATUS_FILE="$STATUS_FILE" \
      exec node "$ROOT/scripts/continuous-improvement-loop.mjs" --config "$CONFIG"
  ) >> "$LOG_FILE" 2>&1 &
  child_pid=$!
  child_started_epoch="$(date +%s)"
  echo "$child_pid" > "$CHILD_PID_FILE"
  json_update "running" "child-running" "Loop child running" "$child_pid" "" "$restart_count" "$stale_restart_count"
  log "child started pid=$child_pid"
  return 0
}

stop_requested() {
  [ -f "$STOP_FILE" ]
}

# A stop request holds until the stop file is removed. The supervisor stays alive and idle
# rather than exiting, because a KeepAlive launchd job would relaunch it immediately and a
# fresh supervisor must not mistake that relaunch for permission to resume.
handle_stop() {
  if [ -n "$child_pid" ]; then
    json_update "stopping" "stop-requested" "Stop requested" "$child_pid" "" "$restart_count" "$stale_restart_count"
    stop_child "$child_pid"
    child_pid=""
    child_started_epoch=0
    rm -f "$CHILD_PID_FILE"
  fi
  log "stop requested; loop child stopped and supervisor idle until $STOP_FILE is removed"
  while stop_requested; do
    json_update "stopped" "stopped" "Stopped by operator; remove $STOP_FILE to resume" "" "" "$restart_count" "$stale_restart_count"
    sleep "$POLL_INTERVAL_SECONDS"
  done
  log "stop file removed; resuming"
}

if ! stop_requested; then
  start_child || true
fi

while true; do
  if stop_requested; then
    handle_stop
  fi

  if [ -z "$child_pid" ]; then
    sleep "$POLL_INTERVAL_SECONDS"
    if stop_requested; then
      handle_stop
    fi
    start_child || true
    continue
  fi

  if ! is_pid_alive "$child_pid"; then
    exit_code=0
    wait "$child_pid" || exit_code=$?
    child_pid=""
    child_started_epoch=0
    rm -f "$CHILD_PID_FILE"
    restart_count=$((restart_count + 1))

    # Crash-loop detection: the same exit code more than 3 times within 10 minutes of
    # each other means restarting is not helping.
    now_epoch="$(date +%s)"
    error_sig="exit:${exit_code}"
    if [ "$error_sig" = "$last_error_signature" ] && [ $((now_epoch - last_error_time)) -le 600 ]; then
      error_repeat_count=$((error_repeat_count + 1))
    else
      error_repeat_count=1
      last_error_signature="$error_sig"
    fi
    last_error_time="$now_epoch"

    if [ "$error_repeat_count" -gt 3 ]; then
      cat > "$REPAIR_FILE" <<REPAIR
# CIL Supervisor Repair Needed

**Detected:** $(date -u +"%Y-%m-%dT%H:%M:%SZ")
**Reason:** Child exited with the same error signature ${error_repeat_count} times within 10 minutes.
**Last exit code:** ${exit_code}
**Restart count:** ${restart_count}
**Suggested action:** Inspect the child log at ${LOG_FILE}, resolve the root cause, then delete this file to resume.
REPAIR
      log "CRASH-LOOP BLOCKED: child exited ${error_repeat_count} times with ${error_sig}; repair artifact at ${REPAIR_FILE}"
      # Stay blocked until the operator removes the repair file or requests a stop.
      while [ -f "$REPAIR_FILE" ]; do
        if stop_requested; then
          handle_stop
        fi
        json_update "blocked" "crash-loop-detected" "Child crashed ${error_repeat_count} times with same error; delete ${REPAIR_FILE} to resume" "" "$exit_code" "$restart_count" "$stale_restart_count"
        sleep "$POLL_INTERVAL_SECONDS"
      done
      log "crash-loop repair artifact removed; resuming"
      error_repeat_count=0
      last_error_signature=""
    fi

    json_update "restarting" "child-exited" "Loop child exited; restarting after delay" "" "$exit_code" "$restart_count" "$stale_restart_count"
    log "child exited code=$exit_code; restarting in ${RESTART_DELAY_SECONDS}s"
    sleep "$RESTART_DELAY_SECONDS"
    if stop_requested; then
      handle_stop
    fi
    start_child || true
    sleep "$POLL_INTERVAL_SECONDS"
    continue
  fi

  now_epoch="$(date +%s)"
  if [ "$CHILD_TIMEOUT_SECONDS" -gt 0 ] && [ "$child_started_epoch" -gt 0 ] && [ $((now_epoch - child_started_epoch)) -gt "$CHILD_TIMEOUT_SECONDS" ]; then
    stale_restart_count=$((stale_restart_count + 1))
    restart_count=$((restart_count + 1))
    json_update "restarting" "child-timeout" "Loop child exceeded timeout; forcing restart" "$child_pid" "124" "$restart_count" "$stale_restart_count"
    log "child timeout pid=$child_pid age=$((now_epoch - child_started_epoch))s; restarting"
    stop_child "$child_pid"
    child_pid=""
    child_started_epoch=0
    sleep "$RESTART_DELAY_SECONDS"
    start_child || true
  else
    json_update "running" "supervising" "Supervisor healthy" "$child_pid" "" "$restart_count" "$stale_restart_count"
  fi

  sleep "$POLL_INTERVAL_SECONDS"
done
