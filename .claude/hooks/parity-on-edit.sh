#!/usr/bin/env bash
# After Claude edits a file that carries the R interface, run the static parity gate and hand a
# failure back to Claude (exit status 2 with the reason on stderr).
set -uo pipefail
path=$(python3 -c 'import json,sys; print(json.load(sys.stdin).get("tool_input",{}).get("file_path",""))' 2>/dev/null)
root="${CLAUDE_PROJECT_DIR:-$(pwd)}"
case "$path" in
  "$root"/R/*|"$root"/tools/*|"$root"/NAMESPACE|"$root"/inst/catalog/*) ;;
  *) exit 0 ;;
esac
cd "$root" || exit 0
if ! output=$(just parity-static 2>&1); then
  printf 'mantralite parity gate failed after editing %s:\n%s\n' "${path#"$root"/}" "$output" >&2
  exit 2
fi
exit 0
