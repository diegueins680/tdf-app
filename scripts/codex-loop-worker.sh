#!/usr/bin/env bash
set -euo pipefail

MODE="${1:?usage: codex-loop-worker.sh <implement|logical-fix|formal-fix|ux-fix|ui-fix|ci-repair|verification-repair> <task-file>}"
TASK_FILE="${2:?usage: codex-loop-worker.sh <implement|logical-fix|formal-fix|ux-fix|ui-fix|ci-repair|verification-repair> <task-file>}"
REPO_ROOT="${CONTINUOUS_LOOP_REPO_ROOT:-$(pwd)}"
ITERATION="${CONTINUOUS_LOOP_ITERATION:-unknown}"

if [ ! -f "$TASK_FILE" ]; then
  echo "Task file not found: $TASK_FILE" >&2
  exit 1
fi

PROMPT_FILE="$(mktemp "${TMPDIR:-/tmp}/codex-loop-prompt.XXXXXX")"
OUTPUT_FILE="$(mktemp "${TMPDIR:-/tmp}/codex-loop-output.XXXXXX")"
trap 'rm -f "$PROMPT_FILE" "$OUTPUT_FILE"' EXIT

case "$MODE" in
  implement)
    TASK_LABEL="implementation"
    TASK_GOAL="Read the improvement idea and implement it with the smallest high-signal change that adds user value."
    ;;
  logical-fix)
    TASK_LABEL="logical correctness remediation"
    TASK_GOAL="Read the logical correctness audit report and fix every listed issue in the codebase. Prefer explicit, predictable logic. Add or update tests that would have caught the flaw."
    ;;
  formal-fix)
    TASK_LABEL="formal methods remediation"
    TASK_GOAL="Read the formal methods audit report and fix every listed issue using explicit invariants, preconditions, postconditions, type contracts, and tests where appropriate."
    ;;
  ux-fix)
    TASK_LABEL="UX quality remediation"
    TASK_GOAL="Read the UX quality audit report and fix every listed issue. Make the UI simpler, more minimal, more intuitive, and more engaging. Reduce clutter and make affordances obvious."
    ;;
  ui-fix)
    TASK_LABEL="UI remediation"
    TASK_GOAL="Read the UI audit report and fix every listed issue in the report."
    ;;
  ci-repair)
    TASK_LABEL="CI remediation"
    TASK_GOAL="Read the CI report and make the smallest change that is most likely to restore green checks."
    ;;
  verification-repair)
    TASK_LABEL="local verification repair"
    TASK_GOAL="This iteration's change failed the repository's verification before commit. Read the report and make the smallest change that makes the failing gate pass, keeping the improvement itself. If the gate rejects the improvement as such, revert only what it rejects."
    ;;
  *)
    echo "Unsupported mode: $MODE" >&2
    exit 1
    ;;
esac

cat > "$PROMPT_FILE" <<EOF
You are running one unattended continuous-improvement-loop subtask in the repository at:
$REPO_ROOT

Iteration: $ITERATION
Subtask: $TASK_LABEL

$TASK_GOAL

Constraints:
- Stay scoped to this subtask only.
- You may inspect, edit, and test the repository locally.
- Build and test the Haskell backend in tdf-hq/ with stack ONLY. The project uses lts-24.42 (GHC 9.10.3) via tdf-hq/stack.yaml; use 'stack build' and 'stack test' (run from inside tdf-hq/). Do NOT use cabal or the system GHC — that is a different toolchain the project does not use, its build artifacts (dist-newstyle/) are ignored, and a green cabal build does not mean a green project build.
- Do not commit, push, pull, rebase, or start a long-running server.
- Do not modify or stage unrelated user artifacts, especially pre-existing files under screencast/meta-app-review/output/ or screencast/meta-app-review/frame-check/.
- Prefer the smallest defensible change over large speculative rewrites.
- If you touch logic, add or update verification when practical.
- Do not add a static list to code or tests (an array literal of strings or of records): the repository's list audit rejects every new one until a person reviews it, and the whole change is then discarded. Write a test fixture as one string, and reuse an existing list where the code already has one.
- Every source or test file you add or change must be covered by a requirement in formal/system/requirements.json. When you add a file, add its path to the 'implementation' or 'tests' list of the requirement it serves; otherwise the change is discarded.
- Do not change the loop's own tooling (scripts/continuous-improvement-loop*, scripts/codex-loop-worker.sh, scripts/lib/, scripts/__tests__/continuous-improvement-loop.test.mjs, scripts/__tests__/discovery-learning.test.mjs) unless the idea is about that tooling. Every open loop pull request that edits those files conflicts with the others.
- If the task file is already satisfied, make no changes and explain why.
- End your final response with exactly one of:
  RESULT: done
  RESULT: blocked

Task file path: $TASK_FILE

Task file contents:
---
$(cat "$TASK_FILE")
---
EOF

CODEX_STDERR="$(mktemp "${TMPDIR:-/tmp}/codex-loop-stderr.XXXXXX")"
trap 'rm -f "$PROMPT_FILE" "$OUTPUT_FILE" "$CODEX_STDERR"' EXIT

set +e
cat "$PROMPT_FILE" | codex -a never -s workspace-write exec -C "$REPO_ROOT" --color never -o "$OUTPUT_FILE" - 2>"$CODEX_STDERR"
CODEX_EXIT=$?
set -e

cat "$OUTPUT_FILE"
cat "$CODEX_STDERR" >&2

if [ "$CODEX_EXIT" -ne 0 ]; then
  # Known transient Codex failures (usage limits, the image-generation backend defect
  # below) still fail this step: the loop discards the iteration, waits, and moves on to
  # the next idea, so a half-finished edit is never mistaken for a completed one.
  if grep -qi 'usage limit' "$OUTPUT_FILE" 2>/dev/null || grep -qi 'usage limit' "$CODEX_STDERR" 2>/dev/null; then
    echo "Codex usage limit reached; this iteration will be discarded." >&2
    exit 75
  fi
  # codex (gpt-5.5) sometimes offers its built-in image_generation tool bound to the
  # non-existent model 'gpt-image-2', which the backend rejects with a 400
  # (image_generation_user_error). There is no codex config field to disable that tool.
  # Report it distinctly; the loop discards the iteration and cycles to the next idea.
  if grep -qiE 'image_generation_user_error|gpt-image-2' "$OUTPUT_FILE" 2>/dev/null \
    || grep -qiE 'image_generation_user_error|gpt-image-2' "$CODEX_STDERR" 2>/dev/null; then
    echo "Codex image-generation backend defect; this iteration will be discarded." >&2
    exit 75
  fi
  exit "$CODEX_EXIT"
fi

RESULT_MARKER="$(grep -Eo 'RESULT: (done|blocked)' "$OUTPUT_FILE" | tail -n1 || true)"

if [ -z "$RESULT_MARKER" ]; then
  echo "Codex worker did not emit a valid RESULT marker." >&2
  exit 1
fi

if [ "$RESULT_MARKER" = "RESULT: blocked" ]; then
  exit 1
fi
