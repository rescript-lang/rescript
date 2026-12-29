#!/usr/bin/env bash
set -euo pipefail

# Run in the website checkout, after the compiler bundle and catalogue are
# publicly readable. The checkout's existing SSH deploy key can push commits
# that trigger the normal website GitHub Actions workflow. No API token needed.
version="${1:?release version required}"
release_branch="${2:?release website branch required}"
git check-ref-format --branch "$release_branch" >/dev/null

# All active documentation sites sync the shared playground catalogue. The
# website's default branch is production, and its next versioned branch is the
# preview (when it exists). Also keep API documentation on the release major.
production_branch="$(git ls-remote --symref origin HEAD | awk '$1 == "ref:" && $3 == "HEAD" {sub(/^refs\/heads\//, "", $2); print $2}')"
if [[ -z "$production_branch" ]]; then
  echo "Could not determine the website's production branch." >&2
  exit 1
fi
git check-ref-format --branch "$production_branch" >/dev/null
branches=("$release_branch" "$production_branch")
if [[ "$production_branch" =~ ^v([0-9]+)$ ]]; then
  preview_branch="v$((10#${BASH_REMATCH[1]} + 1))"
  if git ls-remote --exit-code origin "refs/heads/$preview_branch" >/dev/null; then
    branches+=("$preview_branch")
  else
    status=$?
    # --exit-code returns 2 if the requested ref does not exist.
    if [[ "$status" != 2 ]]; then
      exit "$status"
    fi
  fi
fi

# Only data/api is part of the API documentation commit. In the unchanged
# case, the empty commit is an explicit deploy marker, not a content change.
git config user.name "github-actions[bot]"
git config user.email "github-actions@rescript-lang.org"
if ! git diff --cached --quiet; then
  echo "Unexpected staged changes in the website checkout." >&2
  exit 1
fi
git add data/api
if git diff --cached --quiet -- data/api; then
  git commit --allow-empty -m "Deploy playground for v$version"
else
  git commit -m "Update API docs for v$version"
fi

# Create deployment markers on the other active branches without copying the
# release branch's API data or switching away from its validated checkout.
# Publish each branch exactly once, atomically: a concurrent branch update
# causes the entire ordinary fast-forward push to fail instead of deploying a
# partial set of sites.
refs=("$(git rev-parse HEAD):refs/heads/$release_branch")
seen=("$release_branch")
for branch in "${branches[@]}"; do
  if [[ " ${seen[*]} " == *" $branch "* ]]; then
    continue
  fi
  seen+=("$branch")
  git fetch --no-tags origin "refs/heads/$branch"
  # An empty commit has the existing branch's exact tree and parent. There
  # is no need to check out another copy of the website just to create it.
  marker="$(git commit-tree 'FETCH_HEAD^{tree}' -p FETCH_HEAD -m "Deploy playground for v$version")"
  refs+=("$marker:refs/heads/$branch")
done

git push --atomic origin "${refs[@]}"
