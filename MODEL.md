# FileBrowser model

This file defines FileBrowser's terms and the path and view invariants they use.

## Views and modes

- **dired view**: FileBrowser's main view, where you browse directories and
  act on files. The view displays a directory listing. For example, hiding
  file stats makes the listing more compact.
- **Rename mode**: the mode of a dired view where you edit entry names in place.
  Entering Rename mode does not open a separate view.
- **Jump List**: a separate view of saved jump points.
- **Help**: a separate view of FileBrowser's command reference, currently
  presented as an output panel.

## Path and view invariants

- Directory paths include a trailing `os.sep`.
- File paths do not include a trailing `os.sep`.
- `dired_project_root`, when present, carries a selected row's project folder
  context across navigation. It is a case-normalized directory path, not a
  copy of project settings; it must still be a declared root containing the
  directory being listed.
- `dired_path` is the view root and is stored with a trailing `os.sep` for
  normal directories.
- `dired_path` can be set to the sentinel `ThisPC\\` to represent the drive
  listing. `DiredBaseCommand.get_path()` normalizes that sentinel to the empty
  string (`''`).
- The empty string (`''`) is used internally to indicate the "This PC" root
  when listing drives on Windows.

## `dired_index`

`dired_index` is a list aligned 1:1 with the visible lines of the buffer.
It contains:

- Two empty strings for the header lines (when the header is enabled).
- `PARENT_SYM` for the parent link line (when the parent link is shown).
- Absolute paths for each visible entry.
- Directory entries use a trailing `os.sep`, file entries do not.
- An empty string for the closing hint line, e.g.
  `(4 files hidden - press H to show)`, when there is one.

The index is the source of truth for visibility (e.g., "is this folder visible
in this view?"). Row decorations are never part of these paths.

After the last U+200B stats separator, a flagged row carries a visibility label:
`hidden`, `excluded`, or `hidden, excluded` by default; `H`, `E`, or `HE` with
short labels; or the corresponding invisible compact tag with labels off.
Unflagged stats rows have no suffix.
Compact rows carry at most one generated codepoint at EOL: U+2061 for hidden,
U+2062 for excluded, U+2063 for both. U+2060 is a neutral tag for an otherwise
unflagged name that ends in any reserved codepoint (including U+2060). Only the
final codepoint signals state; literal characters before it remain name text.
Rename mode renders indexed names without either suffix. A directory’s trailing
separator is optional when editing; the index still identifies it as a directory.

## `dired_expanded_paths`

`dired_expanded_paths` stores the set of expanded directories for a view.

- Each entry is an absolute directory path with a trailing `os.sep`.
- It is persisted on the view and rebuilt from the buffer in
  `recreate_dired_expanded_paths_from_view()`.
- It is merged into refreshes to decide which directories should be expanded.
