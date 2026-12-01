# Changelog

All notable changes to this project will be documented in this file.

## [1.1.3] - 2026-11-30

### Added

- A `.llm/` directory documenting the release process, repository conventions,
  and generated-file workflows for AI assistants working in this repository.
- The 1.1.2 changelog entry, which was missing when the `v1.1.2` tag was
  pushed, so its GitHub Release was never created. The tag remains valid;
  this release restores the pipeline.

### Changed

- Regenerated the Starlight Emacs docs from `Emacs.org`, which had drifted
  after the 1.1.2 configuration fixes.

## [1.1.2] - 2026-11-30

### Added

- Proton Pass as the SSH agent, for the shell (`.rc`), TRAMP in Emacs, and
  git commit signing (switched from GPG to the SSH key).
- Beets and RStudio configuration; cargo env sourcing and bun setup in the
  shell files.
- A docs design philosophy and runbook template under `design/`.

### Changed

- Faster Emacs startup: deferred Org loading, lazy pdf-tools activation,
  buffer-local auto-tangle hook, and removal of duplicate or unused setup
  (second evil-collection init, package.el/MELPA remnants, theme-buffet,
  company/company-box).
- Renamed the NAS rsync helper from otzar to core and moved lihyot syncing
  to its own script.

### Fixed

- Literate-config bugs: two blocks missing `:tangle` (helpful and
  auth-sources never reached the tangled modules), swapped `string-match-p`
  arguments in the desktop-session macro, a malformed pulsar `:hook`, a
  malformed `major-mode-remap-alist` entry, a call to the nonexistent
  `delete-word`, counted evil-deletes going to the black-hole register, an
  unconditional `gls` that broke dired on hosts without coreutils, dead
  counsel memoize code, and two no-op settings (`tramp-own-remote-path`
  setq, `eglot-prefer-local-server`).
- Credentials hygiene: `.config/ly-source` (API keys behind a symlink) and
  the varlock plugin cache are now gitignored.

## [1.1.1] - 2026-09-28

### Added

- Denote Markdown support, with timestamp-only daily capture and named synthesis notes.
- Homebrew installation of `uv` and `~/.local/bin` on the shell path.

### Changed

- Unified the Emacs knowledge-base paths under `~/Core/otzar/`, with Synthesis, Gnosis, and Agenda workflows.
- Made Denote responsible for daily notes directly in `synthesis/` and disabled Obsidian daily-note capture.
- Documented local recording storage, versioned transcripts, and the release workflow.

### Fixed

- Limited Eglot file watches and raised the shell file-descriptor limit to address language-server connection failures.
- Aligned agenda archives with the lowercase Otzar paths and corrected the project picker to use `~/Core/projects/`.

## [1.1.0] - 2026-09-16

### Added

- A single-file Org Agenda workflow with daily capture, state history, and yearly datetree archives.
- Obsidian, Xeft, ECA, R language-server, Pandoc, and Emacs 31 configuration support.
- Modular, ordered Homebrew package scripts; NAS rsync helpers; and Restic backup jobs.
- A generated Starlight documentation site sourced from the literate Emacs configuration.

### Changed

- Migrated Emacs package management to `straight.el` and simplified Denote metadata.
- Reorganized Homebrew packages, documentation, and archived legacy configuration.
- Made project Makefiles responsible for LaTeX builds instead of compiling `.tex` files on save.
- Kept the selected Emacs theme fixed during a session instead of rotating it hourly.

### Fixed

- Avoided conflicts between built-in and externally installed Emacs packages.
- Made tree-sitter grammar installation resilient when an individual grammar fails.
- Corrected Org paths, startup directory creation, and theme selection behavior.
- Updated tree-sitter detection for the Emacs 31 API.
- Prevented nested Restic locks from skipping or deadlocking scheduled jobs.
- Made dotfile synchronization portable to macOS and safe for non-main branches.

## [1.0.0] - 2026-01-10

Initial release.

[1.1.3]: https://github.com/jozhw/.dotfiles/compare/v1.1.2...v1.1.3
[1.1.2]: https://github.com/jozhw/.dotfiles/compare/v1.1.1...v1.1.2
[1.1.1]: https://github.com/jozhw/.dotfiles/compare/v1.1.0...v1.1.1
[1.1.0]: https://github.com/jozhw/.dotfiles/compare/v1.0.0...v1.1.0
[1.0.0]: https://github.com/jozhw/.dotfiles/releases/tag/v1.0.0
