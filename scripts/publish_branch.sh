#!/usr/bin/env bash
# publish_branch.sh DIR BRANCH MESSAGE
# Replaces BRANCH with a single commit that holds the contents of DIR.
# The branch keeps no history, so files that are rewritten every day
# (results, logs) do not make the repository grow.
set -euo pipefail
dir="$1"; branch="$2"; msg="$3"
[ -d "$dir" ] || { echo "publish_branch: no such folder: $dir"; exit 1; }
tmp="$(mktemp -d)"
cp -r "$dir"/. "$tmp"/
cd "$tmp"
git init -q
git checkout -q -b "$branch"
git config user.name "chill-tracker bot"
git config user.email "41898282+github-actions[bot]@users.noreply.github.com"
touch .nojekyll
git add -A
git commit -q -m "$msg"
git push -q --force "https://x-access-token:${GITHUB_TOKEN}@github.com/${GITHUB_REPOSITORY}.git" "$branch"
echo "published $(git rev-parse --short HEAD) to $branch"
