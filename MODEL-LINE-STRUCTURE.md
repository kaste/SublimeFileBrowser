# Line structure: invisible separators and flags

Item lines in a dired view contain invisible separators and a flags segment.
The syntax uses them to highlight items by their properties (link, hidden,
system, ...), and Python uses them to read a line back without guessing
from its visible text.


## Line layout

Written with stand-ins, `|` for COL and `,` for SEG:

```
  '            Item           |Size|Mtime|Attrs'
  'Indent,Flags,Icon,Name,Note|Size|Mtime|Attrs'
```

| Character             | Code point | Name in code        | Role                              |
| --------------------- | ---------- | ------------------- | --------------------------------- |
| ZERO WIDTH SPACE      | `U+200B`   | `SEGMENT_SEP` (SEG) | separates segments, not aligned   |
| INVISIBLE SEPARATOR   | `U+2063`   | `COLUMN_SEP` (COL)  | starts an aligned stats column    |
| ZERO WIDTH JOINER     | `U+200D`   | `BIT_ON`            | a set bit in the flags segment    |
| ZERO WIDTH NON-JOINER | `U+200C`   | `BIT_OFF`           | an unset bit in the flags segment |
| WORD JOINER           | `U+2060`   |                     | spare, `BIT_OFF` for debugging    |
| FUNCTION APPLICATION  | `U+2061`   |                     | spare                             |
| INVISIBLE TIMES       | `U+2062`   |                     | spare                             |
| INVISIBLE PLUS        | `U+2064`   |                     | spare, `BIT_ON` for debugging     |

**Debugging the bits:** with `"draw_unicode_white_space": "all"`, Sublime
draws markers for `U+200B`, `U+200C` and `U+2063`, but not for `U+200D`, so
set bits stay invisible.  To see every bit, temporarily use `U+2064` for
`BIT_ON` and `U+2060` for `BIT_OFF`: both files have the lines commented out,
`common.py` (`BIT_ON`, `BIT_OFF`, the regexes follow) and `dired.sublime-syntax`
(`on`, `off`).  To read the
characters of the current line without changing anything, run in the console:
`[hex(ord(c)) for c in view.substr(view.line(view.sel()[0].a))]`


- The item column always has five segments (`ITEM_SEGS`), the note can be
  empty.  Header and parent (`⠤`) lines are plain text.
- Padding goes before a separator and belongs to the preceding segment or
  column.
- A line has either all three stats columns or none.
- Attrs shows the flags as letters (`FLAG_LETTERS`), e.g. `d--h--o-` for an
  expanded hidden directory.
- In the source, the characters are written as `chr(0x...)` or `\x{...}`,
  never literally.  They are invisible in the view because of
  `"draw_unicode_white_space": "none"` (`dired.sublime-settings`).

**Compatibility:** `U+200B` used to separate the stats from the name.  The
stats now use `U+2063`.


## Flags

The flags segment has `FLAG_WIDTH` (8) characters, character `i` is bit `i`.

| Bit | Constant      | Meaning                                          | Set in       |
| --- | ------------- | ------------------------------------------------ | ------------ |
| 0   | `FLAG_DIR`    | expandable item: directory, drive, link to a dir | scan         |
| 1   | `FLAG_LINK`   | symlink, junction or mount point                 | scan         |
| 2   |               | reserved for `EXEC`, see below                   | (scan)       |
| 3   | `FLAG_HIDDEN` | `H` hides it: Windows attribute, or a pattern    | scan, filter |
| 4   | `FLAG_SYSTEM` | Windows system attribute                         | scan         |
| 5   |               | spare (was `EXCLUDED`, see below)                |              |
| 6   | `FLAG_OPEN`   | expanded directory                               | render       |
| 7   |               | spare                                            |              |

The bit order is internal to `common.py` and `dired.sublime-syntax` and can
change as long as both change together.  Color schemes only use scopes.

Scans are cached and shared across views, so each flag is set in the first
stage that has the data for it:

| Stage  | Function                      | Data                               |
| ------ | ----------------------------- | ---------------------------------- |
| scan   | `_do_scandir`                 | file system, shared across views   |
| filter | `_directory_scanner` (`scan`) | the view's settings                |
| render | `format_items`                | the view's state (what's expanded) |

Collapsing a directory in place (`apply_change_into_view`) updates OPEN, the
icon and the attrs column without a new render.

### Executable files (reserved)

**EXEC** is an idea for identifying executable files. It could be used
for highlighting but also for adding a file-launcher mechanism. It's
not implemented, and the bit can be dropped if it's not wanted.


### Hidden and system items

**HIDDEN** means what `H` (`dired_show_hidden_files`) hides, as on master.
It has two sources, set in two stages:

- **scan** (`_scan_flags`): the Windows "hidden" attribute, stored by the
  file system.
- **filter** (`hidden_by_pattern` in `_directory_scanner`): Sublime's
  `folder_exclude_patterns` and `file_exclude_patterns` (as the sidebar
  applies them, see `sidebar_excludes.py`), and
  `dired_hidden_files_patterns`.  On Linux and macOS, dotfiles are hidden
  with the pattern `".*"`.

The filter reads the patterns even while hidden items are shown, so they are
flagged then instead of filtered.  The source isn't stored, but can be
recovered: `listings.read()` only has the attribute, `scan()` adds the
patterns.

**SYSTEM** is the Windows "system" attribute.  It's not part of `H`,
`dired_show_system_files` shows or hides it.

**Telling the sources apart (not implemented):** a separate EXCLUDED bit for
pattern-hidden items would let schemes color them differently from
attribute-hidden ones.  It was left out: one more bit, syntax context, color
role and precedence rule, for a distinction users rarely need, since they
wrote the pattern themselves.  A variant would decide per pattern whether it
counts as hidden or excluded, which adds configuration for the same small
benefit.

**Platform conventions (not implemented):**
- Hidden: macOS stores a hidden flag like Windows does (`UF_HIDDEN` in
  `st_flags`, from the same `stat` call, set with `chflags hidden`).  It
  would be a simple addition to HIDDEN's scan part.  Dotfiles are a naming
  convention, not an attribute, and stay a pattern.
- System: Linux and macOS have no equivalent of the Windows attribute.
- Executable: the Unix execute permission (`st_mode`) on Linux and macOS;
  on Windows, it would mean the extensions in `PATHEXT`.  See EXEC above.


## Reading lines in Python

The helpers are in `common.py`:

- **Lines:** `split_line`, `name_field`, `visible_len`, `visible_text`
- **Flags:** `encode_flags`, `decode_flags`, `flags_text`
- **Points in the view:** `_get_flags_point`, `_get_icon_point`,
  `_get_name_point`
- **Regexes for `view.find_all`:** `RX_TO_ICON`, `RX_EXPANDED_DIR`, derived
  from the characters and icons (`SYM_FILE`, `SYM_DIR`, `SYM_DIR_OPEN`)

**Rename mode** doesn't edit these lines.  Its rows have no separators, just
the visible indent, icon and name (`visible_text` of the listing's prefix),
in their own syntax (`rename/dired.sublime-syntax`).  `_get_name_point`
reads both kinds of rows (`RE_RENAME_PREFIX`).


## Syntax highlighting

`dired.sublime-syntax` checks each scoped flag by its bit index.  If it is
set, its scope covers the rest of the line, from the flags on.  LINK
(`dired.link`), HIDDEN (`dired.hidden`) and SYSTEM (`dired.fileattr.system`)
have scopes, see the [README](README.md#important-color-scopes).

Directories and files have the line scopes `dired.item.directory` and
`dired.item.file`.

Color scheme rules should also include the name's scope, e.g.
`dired.hidden string.name`.  Otherwise, a scheme's general `string`
rule wins.  `string.name` also matches the stats columns.  Longer selectors
only match the names, and also win over a scheme's own `string.name.*` rules
(see `dired.hidden-tmTheme`).

Selectors can combine flags, e.g. system items that aren't hidden:

```
dired.fileattr.system string.name - dired.hidden
```


## Open questions

- **Links:** show `LNK` instead of `DIR` in the size column?
- **Configurable icons:** DIR and OPEN already contain what the icon shows.
  If the code reads them instead of the icon, the icons could be configurable.
