#!/usr/bin/env bash
set -euo pipefail

# ==============================================================================
# Usage:
#   ./.project/scripts/run-feature.sh [options] <discussion-file-or-slug>
#
# Options:
#   --orch-model <name>       Orchestrator model       (default: neon)
#   --orch-effort <level>     Orchestrator effort      (default: high)
#   --planner-model <name>    Planner subagent model   (default: neon)
#   --planner-effort <level>  Planner subagent effort  (default: medium)
#   --exec-model <name>       Executor subagent model  (default: helium)
#   --exec-effort <level>     Executor subagent effort (default: medium)
#   -h, --help                Show this help message
#
# Config precedence: CLI flags > env vars > .project/models.env > defaults
# ==============================================================================

PROMPTS_DIR=".project/prompts"
DISCUSSIONS_DIR=".project/DISCUSSIONS"
TASKS_DIR=".project/TASKS"
LOGS_DIR=".project/logs"
CONFIG_FILE=".project/models.env"

# Load optional project-level defaults if present
if [[ -f "$CONFIG_FILE" ]]; then
  # shellcheck disable=SC1090
  source "$CONFIG_FILE"
fi

# Env var overrides / fallback defaults
ORCH_MODEL="${ORCH_MODEL:-neon}"
ORCH_EFFORT="${ORCH_EFFORT:-high}"
PLANNER_MODEL="${PLANNER_MODEL:-neon}"
PLANNER_EFFORT="${PLANNER_EFFORT:-medium}"
EXEC_MODEL="${EXEC_MODEL:-helium}"
EXEC_EFFORT="${EXEC_EFFORT:-medium}"

usage() {
  sed -n '4,18p' "$0" | sed 's/^# \{0,1\}//'
  exit 0
}

# Parse CLI flags
POSITIONAL=()
while [[ $# -gt 0 ]]; do
  case "$1" in
    --orch-model)     ORCH_MODEL="$2"; shift 2 ;;
    --orch-effort)    ORCH_EFFORT="$2"; shift 2 ;;
    --planner-model)  PLANNER_MODEL="$2"; shift 2 ;;
    --planner-effort) PLANNER_EFFORT="$2"; shift 2 ;;
    --exec-model)     EXEC_MODEL="$2"; shift 2 ;;
    --exec-effort)    EXEC_EFFORT="$2"; shift 2 ;;
    -h|--help)        usage ;;
    --)               shift; POSITIONAL+=("$@"); break ;;
    -*)               echo "Unknown option: $1" >&2; exit 1 ;;
    *)                POSITIONAL+=("$1"); shift ;;
  esac
done

if [[ ${#POSITIONAL[@]} -lt 1 ]]; then
  echo "Error: missing <discussion-file-or-slug>." >&2
  usage
fi

# ------------------------------------------------------------------------------
# ADAPTER: Replace this function with your coding CLI's headless invocation
# Args: $1 = model, $2 = effort, $3 = system_prompt_file, $4 = user_prompt, $5 = log_file
# ------------------------------------------------------------------------------
run_agent() {
  local model="$1"
  local effort="$2"
  local sys_prompt_file="$3"
  local user_prompt="$4"
  local log_file="$5"

  local agy_model
  case "$model" in
    neon|carbon|hydrogen) agy_model="gemini-4-${model}-${effort}" ;;
    helium)               agy_model="gemini-helium-${effort}" ;;
    *)                    agy_model="$model" ;;
  esac

  local combined_prompt
  combined_prompt="$(cat "$sys_prompt_file")"$'\n\n---\n\n'"${user_prompt}"

  agy \
    --dangerously-skip-permissions \
    --model "$agy_model" \
    --effort "$effort" \
    --print "$combined_prompt" \
    2>&1 | tee "$log_file"
}

# ------------------------------------------------------------------------------
# Argument & path resolution
# ------------------------------------------------------------------------------
INPUT="${POSITIONAL[0]}"
if [[ -f "$INPUT" ]]; then
  DISCUSSION_FILE="$INPUT"
  SLUG="$(basename "$INPUT" .md)"
else
  SLUG="${INPUT%.md}"
  DISCUSSION_FILE="${DISCUSSIONS_DIR}/${SLUG}.md"
fi

TASK_FILE="${TASKS_DIR}/${SLUG}.md"
TIMESTAMP="$(date +%Y%m%d-%H%M%S)"

for f in \
  "$DISCUSSION_FILE" \
  "${PROMPTS_DIR}/orchestrator-plan.md" \
  "${PROMPTS_DIR}/orchestrator-exec.md"; do
  if [[ ! -f "$f" ]]; then
    echo "Missing required file: $f" >&2
    exit 1
  fi
done

mkdir -p "$TASKS_DIR" "$LOGS_DIR"

echo "==> Model configuration:"
echo "    Orchestrator : ${ORCH_MODEL} (${ORCH_EFFORT})"
echo "    Planners     : ${PLANNER_MODEL} (${PLANNER_EFFORT})"
echo "    Executors    : ${EXEC_MODEL} (${EXEC_EFFORT})"
echo ""

# ------------------------------------------------------------------------------
# Phase 1: Planning Session (Fresh Context)
# ------------------------------------------------------------------------------
echo "==> [Phase 1] Launching Planning Orchestrator..."
PLAN_LOG="${LOGS_DIR}/${SLUG}-plan-${TIMESTAMP}.log"

PLAN_PROMPT=$(cat <<EOF
Read the discussion specification at: ${DISCUSSION_FILE}
Use the subagent prompt templates in:
- ${PROMPTS_DIR}/planner-pragmatic.md
- ${PROMPTS_DIR}/planner-defensive.md

Subagent configuration:
- Spawn both planners using model="${PLANNER_MODEL}", effort="${PLANNER_EFFORT}".

Audit their proposals against the codebase and write the final execution plan to: ${TASK_FILE}
EOF
)

run_agent "$ORCH_MODEL" "$ORCH_EFFORT" "${PROMPTS_DIR}/orchestrator-plan.md" "$PLAN_PROMPT" "$PLAN_LOG"

if [[ ! -s "$TASK_FILE" ]]; then
  echo "Planning finished, but ${TASK_FILE} was not created or is empty. Check ${PLAN_LOG}." >&2
  exit 1
fi

# ------------------------------------------------------------------------------
# Human Gate: Review / Edit TASKS.md before spending execution tokens
# ------------------------------------------------------------------------------
echo ""
echo "==> Plan generated at: ${TASK_FILE}"
while true; do
  read -r -p "Action: [a]pprove & execute, [e]dit in \$EDITOR, [v]iew, [q]uit: " choice
  case "$choice" in
    a|A) break ;;
    e|E) "${EDITOR:-vi}" "$TASK_FILE" ;;
    v|V) "${PAGER:-less}" "$TASK_FILE" ;;
    q|Q) echo "Aborted before execution."; exit 0 ;;
    *) echo "Please choose a, e, v, or q." ;;
  esac
done

# ------------------------------------------------------------------------------
# Phase 2: Execution Session (Fresh Context)
# ------------------------------------------------------------------------------
echo "==> [Phase 2] Launching Execution Orchestrator..."
EXEC_LOG="${LOGS_DIR}/${SLUG}-exec-${TIMESTAMP}.log"

EXEC_PROMPT=$(cat <<EOF
Read the approved implementation plan at: ${TASK_FILE}
Use the executor prompt template at: ${PROMPTS_DIR}/executor.md

Subagent configuration:
- Spawn all executor subagents using model="${EXEC_MODEL}", effort="${EXEC_EFFORT}".

Spawn executor subagents per phase according to the worktree and file ownership rules, review their changes in two stages, and spawn follow-up executors for any fixes until all verification commands pass.
EOF
)

run_agent "$ORCH_MODEL" "$ORCH_EFFORT" "${PROMPTS_DIR}/orchestrator-exec.md" "$EXEC_PROMPT" "$EXEC_LOG"

echo ""
echo "==> Done. Logs saved to ${LOGS_DIR}/${SLUG}-*-${TIMESTAMP}.log"
echo "==> Run 'git status' and 'git diff --stat' to inspect changes."
