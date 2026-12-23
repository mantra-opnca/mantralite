#!/usr/bin/env bash
# Before Claude ends a turn, the static parity gate must pass. A second stop in a row is let
# through (`stop_hook_active`), so a failure Claude cannot repair does not hold the session.
set -uo pipefail
active=$(python3 -c 'import json,sys; print(json.load(sys.stdin).get("stop_hook_active", False))' 2>/dev/null)
[ "$active" = "True" ] && exit 0
cd "${CLAUDE_PROJECT_DIR:-$(pwd)}" || exit 0
if ! output=$(just parity-static 2>&1); then
  printf 'mantralite parity gate fails; repair it or say why it cannot pass:\n%s\n' "$output" >&2
  exit 2
fi
exit 0
