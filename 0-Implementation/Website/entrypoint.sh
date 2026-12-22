#!/bin/sh
# Serves the page straight away and refreshes the data every UPDATE_HOURS.
set -eu
mkdir -p /state/public
(
  while true; do
    Rscript Website/update.R /state || echo "Update failed; the site keeps the last good data" >&2
    sleep "$((${UPDATE_HOURS:-6} * 3600))"
  done
) &
exec nginx -c /app/Website/nginx.conf -g 'daemon off;'
