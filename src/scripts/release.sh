#!/bin/bash
#
# Release helper. Encodes the checklist from docs guides/site.md so the two
# historical failure modes cannot happen:
#   - tagging a commit whose CHANGELOG.md lacks the release section (v1.1.2)
#   - tagging before the release PR is merged and pulled (v1.1.3)
#
# Usage:
#   release.sh prep X.Y.Z   on branch vX.Y.Z, before opening the PR
#   release.sh tag          on main, after the release PR is merged
#
set -euo pipefail

die() { echo "error: $*" >&2; exit 1; }

cd "$(git rev-parse --show-toplevel)"

cmd=${1:-}

case "$cmd" in
  prep)
    version=${2:-}
    [ -n "$version" ] || die "usage: release.sh prep X.Y.Z"
    printf '%s' "$version" | grep -qE '^[0-9]+\.[0-9]+\.[0-9]+$' \
      || die "version must be X.Y.Z (no leading v): got '$version'"

    branch=$(git branch --show-current)
    [ "$branch" = "v$version" ] \
      || die "run prep from branch v$version (currently on '$branch')"

    grep -qF "## [$version]" CHANGELOG.md \
      || die "CHANGELOG.md has no '## [$version]' section; the release action requires it"
    grep -qF "[$version]: https://github.com/jozhw/.dotfiles/compare/" CHANGELOG.md \
      || die "CHANGELOG.md is missing the compare link for [$version]"

    ./src/scripts/org_to_md.sh
    yarn --cwd docs build
    git diff --check

    echo
    git status --short
    echo
    echo "prep ok. Stage files BY NAME (never 'git add .'), commit as"
    echo "  release: prepare v$version"
    echo "then push and open a PR to main. After it merges: make release-tag"
    ;;

  tag)
    branch=$(git branch --show-current)
    [ "$branch" = "main" ] || die "tag only runs on main (currently on '$branch')"

    [ -z "$(git status --porcelain)" ] || die "working tree is not clean"

    git pull --ff-only origin main

    # The version comes FROM the changelog at HEAD, so it is impossible to
    # tag a commit that lacks its release section.
    version=$(grep -m1 -oE '^## \[[0-9]+\.[0-9]+\.[0-9]+\]' CHANGELOG.md | tr -d '#[] ')
    [ -n "$version" ] || die "no '## [X.Y.Z]' heading found in CHANGELOG.md"

    if git rev-parse -q --verify "refs/tags/v$version" >/dev/null; then
      die "tag v$version already exists -- if the changelog's newest entry is
       $version, the release PR for the next version has not been merged
       and pulled yet. Published tags are never moved."
    fi

    [ "$(git rev-parse HEAD)" = "$(git rev-parse origin/main)" ] \
      || die "local main is not in sync with origin/main"

    git tag -a "v$version" -m "v$version"
    git show --no-patch "v$version"
    # Fully qualified refspec: a branch may share the tag's name.
    git push origin "refs/tags/v$version"

    echo
    echo "pushed v$version -- verify the release workflow:"
    echo "  https://github.com/jozhw/.dotfiles/actions/workflows/release.yml"
    ;;

  *)
    die "usage: release.sh prep X.Y.Z | release.sh tag"
    ;;
esac
