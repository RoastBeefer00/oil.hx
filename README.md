# oil-native.hx

An oil.nvim-style file manager for [Helix](https://github.com/helix-editor/helix/) + Steel — edit a directory listing like a normal buffer (rename by editing a line, delete by deleting a line, create by adding one), then `:w` to review and apply the changes.

Built entirely on the new buffer-native plugin primitives (`define-buffer-type` / `create-buffer!` from `helix/buffer-types.scm`) instead of the raw terminal-component API, so the listing is a real, modally-editable Helix buffer — normal motions, undo, selections, all of it — not a hand-rolled widget.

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
(require "oil-native/oil-native.scm")
```

## Usage

| Command | Description |
|---|---|
| `:oil-native` | Open the file manager for the current file's directory (or the Helix cwd, if the current buffer has no path) |
| `:oil-native-enter` | Enter the directory under the cursor, or open the file under the cursor |
| `:oil-native-up` | Go to the parent directory |
| `:oil-native-refresh` | Reload the current directory from disk, discarding unsaved edits |
| `:oil-native-close` | Close the file manager buffer |

Inside the file manager buffer (these are buffer-local, only active there):

| Key | Action |
|---|---|
| `<ret>` | Enter directory / open file |
| `-` | Parent directory |
| `q` | Close |
| `R` | Refresh |

### Editing

- **Rename**: edit an entry's text in place.
- **Delete**: delete the line.
- **Create**: add a new line. End it with `/` to create a directory.

`:w` computes the difference between the buffer and the directory as it was when last listed, shows a summary in the status line, and asks for confirmation:

```
oil-native: apply 2 change(s)? [y/N]
```

Answer `y`/`yes` to apply, anything else to cancel — on cancel, nothing touches the filesystem and the buffer stays marked modified so it's obvious the edits weren't applied. `:w` never writes the buffer's literal text anywhere; the directory listing is never a real file.

A deleted name paired with a created name of the *same kind* (file with file, directory with directory) is applied as a rename (`mv`), not a delete followed by a create — this matters because a naive delete+create would destroy the file's contents. Renames are two-phase (via a temp name) so that e.g. swapping two entries' names in one save can't clobber one with the other.

### Directory coloring

Directories are colored via `set-document-highlights!` using the theme's `constant` scope, applied whenever the listing is (re)rendered.

## Scope

This is deliberately narrow — it exists mainly to exercise the buffer-native plugin primitives end to end, not to replace a full file manager. Compared to a mature oil.nvim-style plugin, it does **not** have:

- A clipboard (yank/cut/paste)
- Git status hints
- Hidden-file / gitignore toggles
- Identity-tracked renames — pairing is positional (nth deleted name of a given kind pairs with the nth created name of that kind), so a single-line rename is always correct, but several simultaneous renames in one save may pair in an order you didn't intend. The confirmation prompt always shows exactly what's about to happen before anything is applied, so nothing is ever silently wrong — worst case, review the summary and answer `n`.
- Live re-highlighting while editing — directories are colored on open/navigate/refresh, not on every keystroke.

## License

MIT
