# Repository conventions

## Commit messages

- Format: `[scope] lowercase imperative summary`, e.g.
  `[emacs] fix config bugs and startup inefficiencies`,
  `[ssh] use proton pass as ssh agent`, `[gitignore] ...`.
- One logical change per commit; split unrelated file groups.
- Commits are signed (SSH key via the Proton Pass agent; `gpgsign = true`
  with `gpg.format = ssh` in `.gitconfig`).

## Generated files — edit the source, then regenerate

Two layers of this repository are generated but still committed:

1. **`.emacs.d/` is tangled from `Emacs.org`.** Never hand-edit
   `early-init.el`, `init.el`, or anything in `.emacs.d/jw-emacs-modules/`
   as the primary change — edit `Emacs.org` and re-tangle:
   ```shell
   emacs --batch --eval '(progn (require (quote org)) \
     (org-babel-tangle-file "~/.dotfiles/Emacs.org"))'
   ```
   Commit `Emacs.org` and the tangled files together. (Interactively,
   saving `Emacs.org` auto-tangles via a hook in the config itself.)
   Tangle blocks must carry `:tangle "<path>"` explicitly — a block header
   with a bare path string but no `:tangle` keyword silently tangles
   nowhere (this bug shipped twice).
2. **`docs/src/content/docs/emacs/` is generated from `Emacs.org`** by
   `./src/scripts/org_to_md.sh`. Never hand-edit those pages. Regenerate
   whenever `Emacs.org` changes, at the latest during release prep.

`docs/dist/`, `docs/node_modules/`, `.emacs.d/straight/`, eln caches and
similar build output are gitignored — do not fight the ignore rules.

## Secrets and machine-local state

- **Never commit** anything under `.config/ly-source` — it is a SYMLINK to
  `~/.local/share/ly-source/client`, a directory of API keys and client
  credentials. (Gitignore patterns for it must not use a trailing slash,
  because `dir/` patterns do not match symlinks.)
- Varlock: `config.json` and `plugins-cache/` are ignored; `.authinfo`,
  `.env`, `*.signed`, and `**/.secrets` likewise.
- Machine-local application state (beets `state.pickle`, qBittorrent,
  iterm2 AppSupport, cagent ids) stays ignored even when the surrounding
  config directory is tracked.
- Consequence: review `git status --short` and stage files by name;
  `git add .` is forbidden by the release checklist for this reason.

## Branches

- `main` is the default branch; work lands via PRs.
- Release work uses `vX.Y.Z` branches (see releases.md); other work uses
  descriptive branches. Merged version branches get deleted.

## Multi-machine portability

These dotfiles run on macOS (primary, macOS 27) and Ubuntu (24.04+).
Anything platform-specific must be guarded — e.g. `(when (eq system-type
'darwin) ...)` or `(when (executable-find "gls") ...)` in Emacs,
`DESKTOP_SESSION` checks for Linux window managers. Paths like
`/opt/homebrew/...` are macOS-only; do not add unguarded dependencies on
them in shared files (miniconda, for example, lives there on macOS but at
`~/miniconda3` on Linux).

Package installs are mirrored: `.config/brew/scripts/brew_<NN>_<category>.sh`
(macOS) and `.config/apt/scripts/apt_<NN>_<category>.sh` (Ubuntu) use the
same numbering and buckets. Entry points at the repo root: `install.sh`
(one-shot: detects the OS, installs packages, sets up git-lfs, stows) and
the per-OS package wrappers `install_macos.sh` / `install_ubuntu.sh`. When adding a package, add it to both sides
or leave a comment in the other file explaining why it is platform-specific.
