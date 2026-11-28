#!/usr/bin/env bash
# run all fixtures with ./DeGSA/runTests.sh
# to select specific fixtures, pass one option per error code, for example:
#   ./runTests.sh -SEM2.1 -SEM3.1
#   ./runTests.sh -SYN5.3 -SEM4
set -eu
set -o pipefail

here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
source "$here/launch.sh"
tests="$here/luna/tests"
declare -A groups selected
shopt -s nullglob
for path in "$tests"/sem/sem*/ "$tests"/syn/syn*.fa; do
    name=$(basename "$path" .fa)
    code=${name^^}
    groups[${code//_/.}]=$path
done

usage() {
    echo "Usage: ${0##*/} [-SEM2.1] [-SYN5.3] ..."
    echo "Without arguments, run all semantic and syntax groups."
}

for option in "$@"; do
    case $option in
        -h|--help) usage; exit 0 ;;
    esac
    code=${option#-}
    if [[ ! $option =~ ^-(SEM|SYN)[0-9]+(\.[0-9]+)*$ || ! -v groups[$code] ]]; then
        echo "Unknown test group: $option" >&2
        usage >&2
        exit 2
    fi
    selected[$code]=1
done

if ! build_degsa >/dev/null 2>&1; then
    echo "DeGSA compilation failed" >&2
    exit 1
fi

work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
status=0
while IFS= read -r group; do
    if (( $# )) && [[ ! -v selected[$group] ]]; then
        continue
    fi
    family=${group:0:3}
    printf '=== %s %s TESTS ===\n' "$family" "${group:3}"
    path=${groups[$group]}
    if [[ -d $path ]]; then
        fixtures=("$path"/*.fa)
    else
        fixtures=("$path")
    fi
    for fixture in "${fixtures[@]}"; do
        name=${fixture##*/}
        dir="$work/$group/$name.run"
        mkdir -p -- "$dir"
        cp -- "$fixture" "$dir/$name"
        result=FAIL
        if run_degsa "$dir/$name" >"$dir/log" 2>&1 &&
           ! grep -q 'failed with exit code' "$dir/log" &&
           python3 - "$family" "$fixture" "$dir/.adapt/reporter/found_errors.json" <<'PY'
import json
import re
import sys
from collections import Counter
from pathlib import Path

family = sys.argv[1]
source, report = map(Path, sys.argv[2:])
expected = Counter(re.findall(rf"^[ \t]*//[ \t]*({family}\d+(?:\.\d+)*)[ \t]*$", source.read_text(), re.M))
try:
    entries = json.loads(report.read_text())
    if not isinstance(entries, list):
        raise ValueError("expected a report array")
    actual = Counter(entry["error_code"] for entry in entries if entry["error_code"].startswith(family))
except (OSError, ValueError, KeyError, TypeError, AttributeError):
    sys.exit(1)
sys.exit(actual != expected)
PY
        then
            result=OK
        else
            status=1
        fi
        printf '[%s] %s\n' "$result" "$name"
    done
    printf '\n'
done < <(printf '%s\n' "${!groups[@]}" | sort -V)
exit "$status"
