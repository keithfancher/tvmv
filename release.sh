#!/usr/bin/env bash

# Release a version: update package files, build, commit, and create a tag.
#
# Note: Does NOT push the created tag. The release date is simply what's added
# to the `CHANGELOG.md` entry. Defaults to today's date.
#
# See `release.md` for more context and instructions!
#
# Usage: ./release.sh VERSION [YYYY-MM-DD]
# Example: ./release.sh 0.7.1 2026-12-09

set -euo pipefail

if [[ $# -lt 1 || $# -gt 2 ]]; then
  echo "Usage: $0 VERSION [YYYY-MM-DD]" >&2
  exit 2
fi

version=$1
release_date=${2:-$(date +%F)}

if [[ ! $version =~ ^[0-9]+\.[0-9]+\.[0-9]+([.-][A-Za-z0-9.-]+)?$ ]]; then
  echo "Invalid version: $version" >&2
  exit 2
fi

if [[ ! $release_date =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]]; then
  echo "Date must be YYYY-MM-DD: $release_date" >&2
  exit 2
fi

git rev-parse --show-toplevel >/dev/null
if [[ -n $(git status --porcelain) ]]; then
  echo "Working tree is not clean; commit or stash changes first." >&2
  exit 1
fi

if git rev-parse -q --verify "refs/tags/$version" >/dev/null; then
  echo "Tag already exists: $version" >&2
  exit 1
fi

count=$(grep -Ec '^[[:space:]]*version:[[:space:]]*' package.yaml || true)
if [[ $count -ne 1 ]]; then
  echo "Expected exactly one version: field in package.yaml; found $count" >&2
  exit 1
fi

count=$(grep -Ec '^currentVersion[[:space:]]*=[[:space:]]*"[^"]*"' app/Version.hs || true)
if [[ $count -ne 1 ]]; then
  echo 'Expected exactly one currentVersion string in app/Version.hs' >&2
  exit 1
fi

count=$(grep -Ec '^## (\[Unreleased\]|Unreleased)[[:space:]]*$' CHANGELOG.md || true)
if [[ $count -ne 1 ]]; then
  echo "Expected exactly one Unreleased heading in CHANGELOG.md; found $count" >&2
  exit 1
fi

sed -i -E "s/^([[:space:]]*version:[[:space:]]*).*/\1$version/" package.yaml
sed -i -E "s/^(currentVersion[[:space:]]*=[[:space:]]*\")[^\"]*(\".*)$/\1$version\2/" app/Version.hs

tmp=$(mktemp CHANGELOG.md.XXXXXX)
trap 'rm -f "$tmp"' EXIT

awk -v version="$version" -v release_date="$release_date" '
  /^## (\[Unreleased\]|Unreleased)[[:space:]]*$/ {
    count++
    print "## " version " - " release_date
    next
  }
  { print }
  END {
    if (count != 1) exit 1
  }
' CHANGELOG.md > "$tmp"

mv "$tmp" CHANGELOG.md
trap - EXIT

stack build

git add -- package.yaml app/Version.hs CHANGELOG.md
git add -u -- '*.cabal'
git commit -m "Version \`$version\`!"
git tag "$version"

echo "Committed and tagged $version locally. Nothing was pushed."
