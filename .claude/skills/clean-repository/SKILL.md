---
name: clean-repository
description: Clean up the EasyCalculator repository - junk files, leftovers, build output, caches, empty files and folders, and stale references. Use when asked to clean up, tidy, remove garbage or leftovers, and before a release or a commit of finished work.
---

# Clean the repository

Look first, delete second, then prove nothing broke. Run from the repo root.

## 1. Find
```sh
git status --porcelain --ignored        # untracked (??) and ignored (!!)
git clean -ndX; git clean -nd           # dry runs only; never use -f here
find . -path ./.git -prune -o -empty -print
find . -path ./.git -prune -o \( -name .DS_Store -o -name Rplots.pdf -o -name 'Rplot*.png' \
  -o -name '*.Rout' -o -name '*.Rout.fail' -o -name '*.tar.gz' -o -name '*.Rcheck' \
  -o -name '*~' -o -name '*.bak' -o -name '*.orig' -o -name '*.rej' -o -name '*.swp' \
  -o -name '*.tmp' -o -name '~$*' -o -name '*_cache' -o -name __pycache__ \) -print
git stash list; git worktree list; git branch -vv
```

## 2. Sort each hit

| Group | Examples | Action |
|---|---|---|
| Rebuilt by a command | `Rplots.pdf`, `pkgdown-site/`, `*.Rcheck/`, `*.tar.gz` (also in `dev/release/`), `*_cache/`, `*.Rout` | Delete |
| System and editor junk | `.DS_Store`, `*~`, `*.swp`, `*.bak`, `*.orig`, `*.rej`, `~$*` | Delete |
| Empty files and folders | anything from `find -empty` outside `.git` | Delete, unless a tool needs it (`.nojekyll`, `.gitkeep`) |
| May hold the user's work or secrets | `.RData`, `.Rhistory`, `.Renviron`, `.Rproj.user/`, `.claude/settings.local.json` | Ask. Never delete `.Renviron` |
| Tracked files, anything else under `dev/`, stashes, branches, worktrees | `dev/backlog/`, `dev/developments/`, stale scripts | List them and ask |

Open or list anything you do not recognise before deciding. Delete by explicit path.

## 3. Stop it coming back
- A new kind of junk goes in `.gitignore`, and in `.Rbuildignore` if it could reach the package tarball.
- If a script or example created it, fix the source. A plot drawn by `Rscript` with no device open writes `Rplots.pdf`.

## 4. Stale references and the website
- Search the docs (`README.md`, `NEWS.md`, `CLAUDE.md`, `AGENTS.md`, `dev/*.md`, `.claude/skills/`) for removed names.
- `dev/FILE_INDEX.md` must match `git ls-files` plus new untracked files.
- `man/` must match `devtools::document()` (it removes orphaned `.Rd` files it generated).
- Live site leftovers: `git fetch && git ls-tree -r --name-only origin/gh-pages`. The pkgdown workflow cleans these on the next push; never edit `gh-pages` by hand.

## 5. Verify
```sh
air format . --check
Rscript -e 'devtools::document(); devtools::test(); devtools::check(manual = FALSE); pkgdown::check_pkgdown()'
git status --porcelain --ignored
```
Checks can create new junk, so repeat step 1 afterwards. Report what was deleted, what was kept and why, and what needs a decision.
