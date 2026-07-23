# oil.hx

An oil.nvim-style file manager for [Helix](https://github.com/helix-editor/helix/) + Steel — edit a directory listing like a normal buffer (rename by editing a line, delete by deleting a line, create by adding one, copy with plain `y`/`p`), then `:w` to review and apply the changes in a floating confirm dialog.

Built entirely on the buffer-native plugin primitives (`define-buffer-type` / `create-buffer!` from `helix/buffer-types.scm`) instead of the raw terminal-component API, so the listing is a real, modally-editable Helix buffer — normal motions, undo, selections, all of it — not a hand-rolled widget.

> Inspired by [oil.nvim](https://github.com/stevearc/oil.nvim). Not a port of its full feature set — see "Scope" below.

---

## Requirements

A Helix build with the buffer-native primitives this plugin uses: `buffer-set-text!`, `buffer-set-keymap!`, `buffer-mark-saved!`, the `document-will-save` hook, and `helix/buffer-types.scm`. Follow the plugin-enabled Helix + Steel setup instructions in [STEEL.md](https://github.com/mattwparas/helix/blob/steel-event-system/STEEL.md).

## Installation

```sh
forge pkg install --git <this repo's URL once pushed>
```

Then in `init.scm`:

```scheme
(require "oil/oil.scm")
```

Bind it to whatever key you like, e.g. (nixvim-style `-`):

```scheme
(keymap (global) (normal (- ":oil")))
```

## Usage

| Command | Description |
|---|---|
| `:oil` | Open the file manager for the current file's directory (or the Helix cwd, if the current buffer has no path). Reuses an already-open oil buffer if there is one, re-rendering it for the new directory. |
| `:oil-enter` | Enter the directory under the cursor, or open the file under the cursor |
| `:oil-up` | Go to the parent directory |
| `:oil-refresh` | Reload the current directory from disk, discarding unsaved edits |
| `:oil-close` | Close the file manager buffer |

Inside the file manager buffer (these are buffer-local, only active there):

| Key | Action |
|---|---|
| `<ret>` | Enter directory / open file |
| `-` | Parent directory |
| `q` | Close |
| `R` | Refresh |
| `y` / `p` | Copy — Helix's own yank/paste, unmodified (see "Copying" below) |

### Editing

- **Rename**: edit an entry's text in place.
- **Delete**: delete the line.
- **Create**: add a new line. End it with `/` to create a directory.
- **Copy**: yank an entry's whole line (`x` then `y`, or any line-wise yank), move to the target directory, paste (`p`/`P`). Works across a buffer reuse/navigation, so cross-directory copies are just "yank here, navigate there, paste."

A deleted name paired with a created name of the *same kind* (file with file, directory with directory) is applied as a rename (`mv`), not a delete followed by a create — this matters because a naive delete+create would destroy the file's contents. Renames are two-phase (via a temp name) so that e.g. swapping two entries' names in one save can't clobber one with the other. A pasted name that collides with an existing entry is reported as an error rather than silently auto-renamed — rename one of them, then paste again.

### Confirming changes

`:w` never writes the buffer's literal text anywhere — the directory listing is never a real file. Instead it computes the difference between the buffer and the directory as it was when last listed/refreshed, and pushes a floating dialog listing every pending rename/delete/create/copy:

```
╭─oil: apply 2 change(s)?───────────────╮
│                                        │
│   ~ subdir2/ -> renamed2/              │
│   + newfile.txt                        │
│                                        │
│ [y] apply     [n / Esc] cancel         │
╰────────────────────────────────────────╯
```

`y`/Enter applies; `n`/Escape cancels, leaving the filesystem untouched and the buffer marked modified so it's obvious the edits weren't applied.

### Live feedback

- **Pending-change highlighting**: lines with uncommitted renames/creates/copies are dimmed (the theme's `comment` scope) as you type, recomputed on every edit.
- **Per-type icons**: a Nerd Font glyph per line, colored by a real theme scope loosely matching the language's usual brand color (Rust `keyword`, Python `function`, Scheme `punctuation.bracket`, etc. — Helix doesn't expose raw RGB to plugins, so this is "visually distinct and roughly fitting," not pixel-perfect devicons parity).
- **Directory coloring**: directory names are colored via the theme's `info` scope.
- **Sorting**: directories first, then files, each alphabetical.

## Scope

This is deliberately narrow. Compared to a mature oil.nvim-style plugin, it does **not** have:

- Git status hints
- Hidden-file / gitignore toggles
- Cut (copy only)
- Identity-tracked renames — pairing is positional (nth deleted name of a given kind pairs with the nth created name of that kind), so a single-line rename is always correct, but several simultaneous renames in one save may pair in an order you didn't intend. The confirm dialog always shows exactly what's about to happen before anything is applied, so nothing is ever silently wrong — worst case, review it and cancel.

## License

MIT
