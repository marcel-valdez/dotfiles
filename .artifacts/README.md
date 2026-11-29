# .artifacts

Design documents for features of these dotfiles, one folder per feature.

| Feature | What it covers | Start here |
|---|---|---|
| [tmux-notify](tmux-notify/) | tmux 3.8+ floating-pane keybindings and the tmux-notify notification system (SQLite store, Textual viewer, fzf history) | [spec/capability-map.md](tmux-notify/spec/capability-map.md) |
| [tmux-mode-hints](tmux-mode-hints/) | Repeat-mode and key-table `display-message` guiding hints, ble.sh `vbell` message styling, and `display-message` caveats | [README.md](tmux-mode-hints/README.md) |

## Layout

Each feature folder is laid out like a project root, so the documents'
relative links work unchanged:

```
.artifacts/<feature>/
  docs/intent/             why the feature exists and what it must do
  docs/superpowers/plans/  step-by-step implementation plans
  spec/                    specs and the capability map
```

## Decision (2026-11-28)

Keep each feature's design documents under `.artifacts/<feature>/` instead of
top-level `docs/` and `spec/` folders.

- This repo is checked out as the home directory, so top-level `docs/` and
  `spec/` folders are `~/docs` and `~/spec`: they clutter `~` and mix with
  anything else that lands there.
- One folder per feature keeps a feature's intent, plans and specs together,
  and keeps features apart as more are added.

`.gitignore` allowlists everything under `.artifacts/`, so a new feature folder
needs no `.gitignore` change.
