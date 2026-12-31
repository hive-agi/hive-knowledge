#!/usr/bin/env bash
# Claude Code PreToolUse hook: show the permission prompt before `memory unseal`.
#
# Install (settings.json of the Claude Code user or project):
#
#   {"hooks": {"PreToolUse": [{"matcher": "mcp__hive__memory",
#                              "hooks": [{"type": "command",
#                                         "command": "/abs/path/to/seal-unseal-ask.sh"}]}]}}
#
# A hook `if` cannot filter on MCP arguments, so the matcher takes every
# memory call and this script picks out command=unseal from the hook's stdin
# JSON (.tool_input.command). Every other memory command passes untouched.
#
# UX only. The prompt renders inside the agent's own harness, so it is never
# proof that a human said yes: the server-side consent gate (Emacs / notify)
# and gpg's pinentry stay the real checks. Whether "ask" still prompts under
# bypassPermissions, auto mode or `claude -p` is not documented; do not rely
# on it there. Without jq the script asks nothing (the server gate remains).

input=$(cat)
command -v jq >/dev/null 2>&1 || exit 0
cmd=$(printf '%s' "$input" | jq -r '.tool_input.command // empty' 2>/dev/null)
if [ "$cmd" = "unseal" ]; then
  printf '%s\n' '{"hookSpecificOutput":{"hookEventName":"PreToolUse","permissionDecision":"ask","permissionDecisionReason":"memory unseal decrypts a sealed entry. Allow only if you asked for it; the operator consent gate still asks too."}}'
fi
exit 0
