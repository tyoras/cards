#!/bin/bash
# Creates and pushes the next release tag. The tag pipeline then creates the GitLab release (see CONTRIBUTING.md).
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

fail() {
  echo "Error: $*" >&2
  exit 1
}

[ "$(git rev-parse --abbrev-ref HEAD)" = "master" ] || fail "releases are made from master (git switch master)"
[ -z "$(git status --porcelain)" ] || fail "the working tree is not clean (commit or stash your changes)"

git fetch --quiet origin master --tags
[ "$(git rev-parse HEAD)" = "$(git rev-parse origin/master)" ] ||
  fail "master differs from origin/master (git pull --rebase, or git push first)"

last_tag=$(git describe --tags --abbrev=0 2>/dev/null || true)
IFS=. read -r major minor patch <<<"${last_tag:-0.0.0}"

# The base version declared for sbt-typelevel wins when it is ahead of the last tag
base=$(sed -nE 's/.*tlBaseVersion[[:space:]]*:=[[:space:]]*"([0-9]+)\.([0-9]+)".*/\1 \2/p' build.sbt)
read -r base_major base_minor <<<"$base"
if [ -n "$base" ] && { [ "$base_major" -gt "$major" ] ||
  { [ "$base_major" -eq "$major" ] && [ "$base_minor" -gt "$minor" ]; }; }; then
  proposal="$base_major.$base_minor.0"
else
  proposal="$major.$minor.$((patch + 1))"
fi

range=${last_tag:+$last_tag..}HEAD
[ -n "$(git rev-list "$range")" ] || fail "no commit since $last_tag"

echo "Commits since ${last_tag:-the beginning}:"
git log --oneline --no-decorate "$range"
echo

read -r -e -i "$proposal" -p "Tag to create: " tag
[[ "$tag" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]] || fail "'$tag' is not a version like 1.2.3"
git rev-parse -q --verify "refs/tags/$tag" >/dev/null && fail "tag $tag already exists"

read -r -p "Create and push tag $tag on $(git rev-parse --short HEAD)? [y/N] " answer
[[ "$answer" =~ ^[yY]$ ]] || fail "aborted"

git tag -a "$tag" -m "Release $tag"
git push origin "refs/tags/$tag"

echo
echo "Tag $tag pushed. The release is created at the end of its pipeline:"
echo "https://gitlab.com/tyoras/cards/-/pipelines?ref=$tag"
