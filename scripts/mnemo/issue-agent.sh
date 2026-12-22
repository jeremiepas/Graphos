#!/usr/bin/env bash
#
# One agent attempt of the issue workflows (space graphos), with the prompt on standard input, in
# the current directory.
#
#   issue-agent.sh ROLE < prompt.md
#
# ROLE is one of intake, propose, plan, check, task, review, fix. The model of a role is
# GRAPHOS_MODEL_<ROLE> (for example GRAPHOS_MODEL_REVIEW), else GRAPHOS_MODEL, else Ternary Bonsai
# 2.5 27B on montech through LiteLLM. A model written `claude/<model>` (claude/sonnet,
# claude/opus) runs Claude Code instead of opencode.
#
# When the attempt fails and GRAPHOS_MODEL_FALLBACK is set (for example claude/sonnet), the same
# prompt is given once to that model. The review role should use a model other than the task and
# fix roles: a model does not review its own code.
#
# Exit codes: 0 the agent ended, 1 it failed, 2 usage or environment error.

set -euo pipefail

readonly DEFAULT_MODEL="litellm/montech/Ternary-Bonsai-2.5-27B"

err() {
  echo "issue-agent: $*" >&2
}

role="${1:-}"
case "${role}" in
  intake | propose | plan | check | task | review | fix) ;;
  *)
    err "usage: issue-agent.sh intake|propose|plan|check|task|review|fix < prompt"
    exit 2
    ;;
esac

upper="$(printf '%s' "${role}" | tr '[:lower:]' '[:upper:]')"
var="GRAPHOS_MODEL_${upper}"
model="${!var:-${GRAPHOS_MODEL:-${DEFAULT_MODEL}}}"

prompt="$(mktemp "${TMPDIR:-/tmp}/issue-agent.XXXXXX")"
trap 'rm -f "${prompt}"' EXIT
cat >"${prompt}"
if [[ ! -s "${prompt}" ]]; then
  err "empty prompt"
  exit 2
fi

run_model() {
  local which="$1"
  case "${which}" in
    claude/*)
      command -v claude >/dev/null || { err "claude is not on PATH"; return 2; }
      claude -p --model "${which#claude/}" --permission-mode acceptEdits --no-session-persistence \
        --strict-mcp-config --allowedTools Bash Read Edit Write Grep Glob <"${prompt}"
      ;;
    *)
      command -v opencode >/dev/null || { err "opencode is not on PATH"; return 2; }
      opencode run --auto --model "${which}" <"${prompt}"
      ;;
  esac
}

echo "issue-agent: ${role} on ${model} in ${PWD}" >&2
if run_model "${model}"; then
  exit 0
fi
fallback="${GRAPHOS_MODEL_FALLBACK:-}"
if [[ -n "${fallback}" && "${fallback}" != "${model}" ]]; then
  echo "issue-agent: ${role} failed on ${model}; one attempt on ${fallback}" >&2
  run_model "${fallback}" && exit 0
fi
exit 1
