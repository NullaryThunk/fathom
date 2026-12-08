#!/usr/bin/env bash
# Start ghcid on the Fathom Stack project.
# Run from anywhere: ./ghcid.sh   (extra args are passed on to ghcid)
set -euo pipefail

# The Stack project lives in code/ next to this script.
cd "$(dirname "$0")/code"

exec ghcid --command "stack ghci" "$@"
