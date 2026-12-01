# Release process

Authoritative human checklist: `docs/src/content/docs/guides/site.md`,
section "Cutting a release". This file is the assistant-oriented distillation,
including failure modes that have actually happened.

## Streamlined commands (preferred)

The checklist below is encoded in `src/scripts/release.sh`, driven by make:

- `make release-prep VERSION=X.Y.Z` — on branch `vX.Y.Z`, before the PR.
  Verifies the CHANGELOG section and compare link exist, regenerates the
  Emacs docs, builds the site, and runs `git diff --check`. Staging and
  committing stay manual (by-name staging is a hard rule here).
- `make release-tag` — on `main`, after the release PR is merged. Refuses
  to run off-main, with a dirty tree, or out of sync with origin; pulls
  `--ff-only`; derives the version from the newest CHANGELOG heading (so a
  commit without its release section cannot be tagged); refuses if that
  tag already exists; then tags annotated and pushes `refs/tags/vX.Y.Z`.

Prefer these over typing the raw git commands — both historical release
failures (v1.1.2, v1.1.3) were ordering mistakes these guards catch.

## The shape of a release

1. Work happens on a version branch named after the release: `v1.1.2`,
   `v1.1.3`, ... (semantic version with a leading `v`).
2. **Before merging**, on that branch:
   - Add a `## [X.Y.Z] - YYYY-MM-DD` section to `CHANGELOG.md`
     (Keep-a-Changelog style: `### Added` / `### Changed` / `### Fixed`),
     and add the compare link at the bottom of the file:
     `[X.Y.Z]: https://github.com/jozhw/.dotfiles/compare/vPREV...vX.Y.Z`.
     The heading uses the version WITHOUT the `v`. **The release action
     hard-fails without this section.**
   - Regenerate the Emacs docs: `./src/scripts/org_to_md.sh` (required if
     `Emacs.org` changed at all during the release).
   - Verify the site builds: `yarn --cwd docs build`.
   - `git diff --check` and review `git status --short` — stage files
     explicitly, never `git add .` (machine-local state and credentials
     can be lying around; see conventions.md).
3. Push the branch, open a PR to `main`, the user merges it.
4. **Only after the merge**, on the updated `main`:
   ```shell
   git switch main && git pull --ff-only origin main
   grep -nF '## [X.Y.Z]' CHANGELOG.md   # must match — see failure mode 1
   git tag -a vX.Y.Z -m "vX.Y.Z"        # annotated; message is just the version
   git push origin refs/tags/vX.Y.Z     # fully qualified — see failure mode 2
   ```
5. The `release.yml` workflow fires on the tag push and creates the GitHub
   Release from the matching CHANGELOG section. Verify it in the Actions tab.
6. Delete the merged version branch (local and remote). Past version
   branches do not linger.

## Failure modes seen in practice

1. **Tag pushed without a CHANGELOG entry** (happened with v1.1.2): the
   workflow checks out the tagged commit, so the entry must exist IN the
   tagged commit — adding it to `main` afterwards and re-running does not
   help. And per policy below, the tag must not be moved. Recovery: cut the
   next patch version with the missing entry backfilled (v1.1.3 did this).
2. **`git push origin vX.Y.Z` fails with "matches more than one"**: the
   branch and the tag share the name. Always push tags as
   `refs/tags/vX.Y.Z`. Deleting the branch after merge removes the
   ambiguity for later commands.
3. **Docs drift**: `Emacs.org` changed but
   `docs/src/content/docs/emacs/` was not regenerated before the release.
   Run `./src/scripts/org_to_md.sh` as part of release prep, not after.

## Hard rules

- **Never move, re-point, or reuse a published version tag**, even if its
  release workflow failed. Cut a new patch version instead.
- The tagged commit must be on `main` (the workflow enforces
  `branch: main`). Never tag the release branch before it is merged.
- A commit on `main` without a tag releases nothing; a branch named
  `vX.Y.Z` triggers nothing. Only the tag push triggers the workflow.
