# Instructions for AI assistants

Read `.llm/README.md` before changing anything in this repository. In
particular:

- Releases follow a strict pipeline (version branch → CHANGELOG entry →
  docs regeneration → PR → tag on main). Read `.llm/releases.md` before
  touching `CHANGELOG.md`, creating a `vX.Y.Z` branch, or tagging.
- `.emacs.d/` and `docs/src/content/docs/emacs/` are generated from
  `Emacs.org`. Edit the source and regenerate; see `.llm/conventions.md`.
- Never `git add .` here — credentials and machine-local state exist in
  the working tree by design. Stage files by name.
