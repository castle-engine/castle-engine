#!/usr/bin/env bash
set -euo pipefail

# ----------------------------------------------------------------------------
# Update MetaDarkStyle sources in src/ from upstream
# https://github.com/zamtmn/metadarkstyle .
#
# Usage:
#   ./update.sh          # update to latest upstream "main" branch
#   ./update.sh <ref>    # update to given upstream branch, tag or commit
#
# Replaces src/ contents with upstream src/ (without IDE integration in dsgn/)
# and upstream README.md (with license).
# Writes the upstream commit to src/upstream_version.txt .
# Afterwards, review the changes (git diff) and test the editor on Windows.
# ----------------------------------------------------------------------------

UPSTREAM_URL='https://github.com/zamtmn/metadarkstyle.git'
UPSTREAM_REF="${1:-main}"

cd "$(dirname "$0")"

TEMP_DIR="$(mktemp -d)"
trap 'rm -Rf "${TEMP_DIR}"' EXIT

git clone --quiet "${UPSTREAM_URL}" "${TEMP_DIR}/metadarkstyle"
git -C "${TEMP_DIR}/metadarkstyle" checkout --quiet "${UPSTREAM_REF}"
UPSTREAM_COMMIT="$(git -C "${TEMP_DIR}/metadarkstyle" rev-parse HEAD)"
UPSTREAM_DATE="$(git -C "${TEMP_DIR}/metadarkstyle" log -1 --format=%cs)"

rm -Rf src/
cp -R "${TEMP_DIR}/metadarkstyle/src" src
rm -Rf src/dsgn/
cp "${TEMP_DIR}/metadarkstyle/README.md" src/README.md

cat > src/upstream_version.txt <<EOF
Copied from ${UPSTREAM_URL}
Commit ${UPSTREAM_COMMIT} (${UPSTREAM_DATE})
by tools/castle-editor/components/metadarkstyle/update.sh .
Do not modify files in this directory, rerun update.sh instead.
EOF

echo "Updated src/ to MetaDarkStyle commit ${UPSTREAM_COMMIT} (${UPSTREAM_DATE})."
