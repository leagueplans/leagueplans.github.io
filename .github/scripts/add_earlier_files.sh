#!/bin/bash
set -o errexit
set -o nounset
set -o pipefail
# Adds the scripts, styles, and data of the last few deploys to the site that's about to be
# deployed. Their names change whenever they do, and a deploy replaces everything that was there, so
# without this, a page from just before a deploy asks for files that have gone.
#
# Takes the folder to add them to. Needs GH_TOKEN and GH_REPO, and GITHUB_RUN_ID, which GitHub sets.

readonly TARGET=$1
readonly ARTIFACT='built-files'
readonly DEPLOYS=5

# Only Publish's own runs on main count: another workflow could have run a pull request's code, which
# can save an artifact under any name.
runs="$(gh run list --workflow publish.yml --branch main --limit 100 --json databaseId --jq '.[].databaseId')"
saved="$(gh api "repos/${GH_REPO}/actions/artifacts?name=${ARTIFACT}&per_page=100" \
  --jq '.artifacts[] | select(.expired | not) | .workflow_run.id')"

# A later run has a higher ID
earlier="$(grep --fixed-strings --line-regexp --file=<(echo "${runs}") <<< "${saved}" \
  | grep --invert-match --line-regexp "${GITHUB_RUN_ID}" \
  | sort --numeric-sort --reverse --unique \
  | sed "${DEPLOYS}q" || true)"

for run in ${earlier}; do
  files="$(mktemp --directory)"
  if gh run download "${run}" --name "${ARTIFACT}" --dir "${files}"; then
    # Never replaces one of the new build's files
    for file in "${files}"/*; do
      [[ -e "${TARGET}/$(basename "${file}")" ]] || cp "${file}" "${TARGET}/"
    done
    echo "Added the files from run ${run}"
  else
    echo "::warning::Couldn't get the files from run ${run}, so pages from that deploy may not load"
  fi
done
