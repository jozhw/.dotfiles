# .llm — orientation for AI assistants

Read this directory before making changes in this repository. It exists
because assistants have repeatedly missed repository-specific process (most
notably the release pipeline) that is documented elsewhere or only visible
in history.

## Files here

- [releases.md](releases.md) — how releases work, end to end. Read this
  BEFORE creating a version branch, touching CHANGELOG.md, or tagging.
- [conventions.md](conventions.md) — commit style, generated files, the
  Emacs literate-config workflow, and secrets rules.

## What this repository is

Personal dotfiles for jozhw, deployed by symlinking from `$HOME` (files
live here at the same relative paths they occupy in `$HOME`). Highlights:

- `Emacs.org` — literate Emacs configuration. The single source of truth
  for everything under `.emacs.d/` (see conventions.md).
- `docs/` — an Astro/Starlight documentation site (deployed to
  https://dotfiles.jozhw.com via Netlify). The pages under
  `docs/src/content/docs/emacs/` are GENERATED from `Emacs.org`.
- `src/scripts/` — maintenance scripts, including `org_to_md.sh` which
  regenerates the docs pages from `Emacs.org`.
- `.bin/` — rsync/backup helper scripts for the NAS (ds1522p).
- `design/` — design notes and templates for the docs site.
- `CHANGELOG.md` — Keep-a-Changelog format; releases are cut from it.
- `.github/workflows/release.yml` — creates a GitHub Release when a
  `v*` tag is pushed.

## Canonical documentation

The human-facing release checklist lives in
`docs/src/content/docs/guides/site.md` ("Cutting a release"). If that file
and `.llm/releases.md` ever disagree, the guide wins — and update this
directory to match.
