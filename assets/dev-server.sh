#!/bin/sh
# Dev asset server, watched by Phoenix (config/dev.exs).
# Dies with the server: when the Phoenix port closes, stdin hits
# EOF and vite is terminated, so :8080 never outlives :4000.
cd "$(dirname "$0")"
node node_modules/vite/bin/vite.js &
pid=$!
trap 'kill "$pid" 2>/dev/null; wait "$pid" 2>/dev/null' EXIT
while IFS= read -r line; do :; done
