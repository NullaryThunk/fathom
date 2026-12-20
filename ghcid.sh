#!/usr/bin/env bash
# Start ghcid on the Fathom Stack project.
# Run from anywhere: ./ghcid.sh   (extra args are passed on to ghcid)
# --allow-eval: lines like  -- $> expr  are evaluated on every save.
# --lint: runs hlint on the loaded files after each reload with no errors.
set -euo pipefail

# The Stack project lives in code/ next to this script.
cd "$(dirname "$0")/code"

exec ghcid --allow-eval --lint --command "stack ghci" "$@"
