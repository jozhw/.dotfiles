# Documentation Design Philosophy

How the Starlight documentation site (`docs/`) is organized, and the reasoning
behind it. This is a reference for future-me when adding or reshaping docs.

## The core test

> **Document what is not self-documenting.**

If a source file already explains itself, a parallel docs page is just a second
thing to keep in sync — and out-of-sync docs are worse than no docs. Before
writing a page, ask: *can I recover this from the source, the config, or git
history?* If yes, don't write it. If no, write it.

This test sorts the repo cleanly:

| Content | Self-documenting? | Docs treatment |
| --- | --- | --- |
| `Emacs.org` literate config | Yes (prose + code) | **Mirror only** — generated, never hand-edited |
| Shell rc files, brew lists, stow | Mostly | One short bootstrap guide, not per-line docs |
| Homelab services (Garage) | **No** — setup/backup/recovery live in my head | **Runbooks. The real reason this site exists.** |
| Scripts (Atzlan) | Partially | Usage + examples per script |
| Cross-cutting topics (permissions, docker) | No | Reference / troubleshooting I'd otherwise re-google |

The editor and shell docs are nice-to-haves. The homelab runbooks and reference
troubleshooting are where the site earns its keep: operational knowledge decays
from memory and cannot be reconstructed from a config file at 2am when a service
is down.

## One organizing principle

Organize by **what future-me is trying to do**, not by where files live in the
repo. The earlier sidebar mixed three principles at once (by repo layout, by
codename, by topic), which is why it felt arbitrary. The current structure is a
Diátaxis-lite split — get-started / how-to / reference:

```
Start Here       Replaces the old auto-generated "Overview".
  ├─ About       What this is + philosophy.
  └─ Bootstrap   Standing up a new machine (brew + stow).
Editor (Emacs)   Generated from Emacs.org (a mirror) + a usage page.
Shell & CLI      zsh/profile, GPG/tool setup, terminal, CLI tools.
Homelab          One runbook per self-hosted service. The crown jewel.
Scripts (Atzlan) Per-script usage (rsync, yt-dlp, sshfs, libheif, …).
Reference        Cross-cutting how-tos (permissions, docker, networking).
Meta             How to edit/build this site.
```

## Rules that follow from this

1. **Codenames are fine, mixing principles is not.** "Atzlan" and "Garage" are
   kept as flavor, but each top-level group is now *either* a purpose *or* a
   codename — never a grab-bag.
2. **Minimize the generated/hand-written boundary.** Only `Emacs.org` is
   genuinely generatable, so only the `emacs/` pages are generated (via
   `src/scripts/org_to_md.sh`). Everything else is hand-written. A small,
   explicit boundary is what keeps the site from quietly lying.
3. **No orphaned generators.** The old "Overview" group was generated from a
   `README.org` that no longer exists, so it drifted. Generated content must
   have a living source, or it becomes hand-written content on purpose.
4. **Homelab pages share a template.** Every service runbook follows the same
   shape (purpose → compose location → first-time setup → backup/restore →
   common breakage) so they're scannable under pressure. See
   `RUNBOOK_TEMPLATE.md` in this folder.
5. **Frontmatter is load-bearing.** A single malformed `title:` once broke the
   entire build. Keep `title`/`description` valid and quoted where needed.

## When adding a new page

- New homelab service → copy `design/RUNBOOK_TEMPLATE.md` into `docs/.../garage/`.
- New script → add a page under `atzlan/` with purpose + usage + examples.
- New Emacs section → edit `Emacs.org`, then run `./src/scripts/org_to_md.sh`.
  Never edit `docs/.../emacs/*.md` by hand.
- Anything else → ask the core test first.
