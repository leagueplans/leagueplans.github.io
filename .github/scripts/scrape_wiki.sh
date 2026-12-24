#!/bin/bash
set -o errexit
set -o nounset
set -o pipefail
# Takes a name for a scraper and runs it, writing its output to tmp/. sync_scrape.sh copies that
# into the UI, in a job of its own.

readonly SCRAPER=$1
readonly TMP='tmp'

case "${SCRAPER}" in
  "skill-icons")
    sbt "scraper/run \"scraper=${SCRAPER}\" \"target-directory=${TMP}\""
    ;;

  *)
    echo "::error::Nothing to scrape for ${SCRAPER}"
    exit 1
    ;;
esac
