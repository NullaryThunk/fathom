#!/usr/bin/env bash
# Start ghcid on the Fathom Stack project.
# Run from anywhere: ./ghcid.sh   (extra args are passed on to ghcid)
# --allow-eval: lines like  -- $> expr  are evaluated on every save.
set -euo pipefail

# The Stack project lives in code/ next to this script.
cd "$(dirname "$0")/code"

exec ghcid --allow-eval --command "stack ghci" "$@"
