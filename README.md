
# FileBrowser for SublimeText

Ditch sidebar and browse your files in a normal tab with keyboard, like a pro!

![One FileBrowser directory listing shown in six horizontal bands, each using a different Sublime Text color scheme](assets/file-list-color-schemes.png)

## Installation

You can install via [Sublime Package Control](http://wbond.net/sublime_packages/package_control)

Or clone this repo into your SublimeText Packages directory and rename it to `FileBrowser`. Then
install its dependencies: `typing_extensions` is required, `watchdog` only for auto-refresh (note
it is an optional feature you may ignore it).

1. Satisfy dependencies
    * If you have Package Control installed, bring up command palette and run *Package Control: Satisfy Dependencies* command
    * If you have *no* Package Control, then download the wheels (`.whl`) of
      [typing_extensions 4.13.2](https://pypi.org/project/typing-extensions/4.13.2/#files) and
      [watchdog 4.0.2](https://pypi.org/project/watchdog/4.0.2/#files), of watchdog the one for your
      platform (on macOS the `cp38` one).  Wheels are zip archives, extract them into `Lib/python38`
      in Sublime Text's data directory (*Preferences → Browse Packages…*, then one level up).  These
      are the last versions supporting Python 3.8.
2. Restart Sublime Text
 

## Commands and Keybindings

This plugin does not add any keybindings for opening a directory browser tab. The commands
are available under **FileBrowser:** in the *Command Palette*. You can bind <kbd>F1</kbd>
to open the current file's directory with this piece of code (that you can add to
your `Key Bindings - User` file):

``` json
{
  "keys": ["f1"],
  "command": "dired",
  "args": { "immediate": true }
}
```

You also can use optional arguments to tweak behavior:

* `"immediate": true` — open a dired view immediately without prompting.  If `false` (the default)
  open an input box to enter the root dir of the dired view.  This input box implements a completion
  helper on `<tab>` and is prefilled with the directory of the current view's file, unless you also
  set `project`, see below.
* `"project": true` — always prefer project's directory(s) rather than path of current view.
* `"single_pane": true` — always use a single File Browser view, i.e. prefer to reuse existing one
  rather than create a new.
* `"other_group": "left"` (or `"right`) — open FileBrowser in other group, i.e. like sidebar; if
  you use `"left"` then all other tabs from left group will be moved into the right one.

You can mix these arguments as you like (perhaps, even bind several shortcuts for different cases);
e.g. to completely mimic sidebar, it would be:

``` json
{
  "keys": ["f1"],
  "command": "dired",
  "args": {
    "immediate": true,
    "single_pane": true,
    "other_group": "left",
    "project": true
  }
}
```

### Commands

| Commands                                                     | Description                                           |
| :----------------------------------------------------------- | :---------------------------------------------------- |
| **FileBrowser: Open Directory…**                              | Asks for a directory to open                           |
| **FileBrowser: Open Current File’s Directory or Project**      | Opens the directory of the current file or project     |
| **FileBrowser: Open Left Sidebar**                            | Opens a directory browser as a sidebar on the left     |
| **FileBrowser: Open Right Sidebar**                           | Opens a directory browser as a sidebar on the right    |
| **FileBrowser: Open Jump List**                               | Shows the jump list view (see jump list section below) |
| **FileBrowser: Open Jump List Quick Panel**                   | Shows the jump list in a quick panel                   |

### Shortcuts
##### General Shortcuts
| Command          | Shortcut     |
| :--------------- | :----------- |
| Shortcuts page   | <kbd>?</kbd> |
| Refresh view     | <kbd>r</kbd> |

##### Navigation Shortcuts
| Command                                               | Shortcut                                   |
| :---------------------------------------------------- | :----------------------------------------- |
| Move to previous                                      | <kbd>k</kbd> or <kbd>↑</kbd>               |
| Move to next                                          | <kbd>j</kbd> or <kbd>↓</kbd>               |
| Expand directory                                      | <kbd>l</kbd> or <kbd>→</kbd>               |
| Collapse directory                                    | <kbd>h</kbd> or <kbd>←</kbd>               |
| Expand all visible directories                        | <kbd>ctrl+.</kbd>                          |
| Collapse deepest expanded directories                 | <kbd>ctrl+,</kbd>                          |
| Open file or directory                                | <kbd>enter</kbd>                           |
| Go to parent directory                                | <kbd>backspace</kbd>                       |
| Back (history)                                        | <kbd>alt+left</kbd>                        |
| Forward (history)                                     | <kbd>alt+right</kbd>                       |
| Go to first                                           | <kbd>⌘+↑</kbd> or <kbd>ctrl+home</kbd>     |
| Go to last                                            | <kbd>⌘+↓</kbd> or <kbd>ctrl+end</kbd>      |
| Fuzzy filter                                          | <kbd>/</kbd> or <kbd>i</kbd>               |
| Filter by extension                                   | <kbd>*</kbd>                               |
| Toggle filter                                         | <kbd>I</kbd>                               |
| Go to directory                                       | <kbd>g</kbd>                               |
| Quick jump to directory                               | <kbd>p</kbd>                               |
| Find in files                                         | <kbd>s</kbd>                               |
| Toggle mark and move down                             | <kbd>space</kbd> or <kbd>shift+↓</kbd>     |
| Toggle mark and move up                               | <kbd>shift+↑</kbd>                         |
| Toggle mark                                           | <kbd>m</kbd>                               |
| Toggle all marks                                      | <kbd>t</kbd>                               |
| Unmark all                                            | <kbd>u</kbd>                               |
| Unmark all and reset copy/cut list                    | <kbd>ctrl+space</kbd>                      |

##### Action Shortcuts
| Command                                               | Shortcut                                   |
| :---------------------------------------------------- | :----------------------------------------- |
| Rename                                                | <kbd>R</kbd>                               |
| Delete to trash                                       | <kbd>D</kbd>                               |
| Create directory                                      | <kbd>cd</kbd>, <kbd>enter</kbd>            |
| Create directory and open it                          | <kbd>cd</kbd>, <kbd>⌘+enter</kbd>          |
| Create file                                           | <kbd>cf</kbd>, <kbd>enter</kbd>            |
| Create file and open it                               | <kbd>cf</kbd>, <kbd>⌘+enter</kbd>          |
| Create/Edit/Remove jump point                         | <kbd>P</kbd>                               |
| Toggle hidden files                                   | <kbd>H</kbd>                               |
| Toggle system files (Windows)                         | <kbd>alt+shift+h</kbd>                     |
| Toggle stats column (size & modified time)            | <kbd>S</kbd>                               |
| Open in Finder/File Explorer                          | <kbd>\\</kbd>                              |
| Open in new window                                    | <kbd>W</kbd>                               |
| Open all marked items in new tabs                     | <kbd>⌘+enter</kbd> / <kbd>ctrl+enter</kbd> |
| Preview file in another group                         | <kbd>shift+enter</kbd>                     |
| Toggle add directory to project                       | <kbd>f</kbd>                               |
| Set current directory as the only one for the project | <kbd>F</kbd>                               |
| Quicklook for Mac or open in default app on other OSs | <kbd>O</kbd>                               |

If you prefer to open file(s) on Mac in the default app instead of Quick Look, add the following code in
your user key bindings file (binds <kbd>O</kbd> to open in the default app):

```js
{
  "keys": ["O"],
  "command": "dired_quick_look", "args": { "preview": false },
  "context": [
    { "key": "selector", "operator": "equal", "operand": "text.dired" },
    { "key": "setting.dired_rename_mode", "operand": false }
  ]
}
```

##### *Rename Mode* Shortcuts
| Command          | Shortcut           |
| :--------------- | :----------------- |
| Apply changes    | <kbd>enter</kbd>   |
| Discard changes  | <kbd>escape</kbd>  |

**NOTE**: All these keyboard shortcuts can be customized in your own key-binding file. Open the
          default key-bindings file (`Preferences` → `Package Settings` → `FileBrowser` →
          `Keybinding — Default`) and copy the ones you want to change to your `Keybinding — User`
          file.

### File statistics column
Press <kbd>S</kbd> to toggle an inline stats column that shows each entry’s size and last modified
timestamp. The feature is backed by the `dired_show_stats` setting (enabled by default). Set it to
`false` if you prefer a compact listing or want stats only when you press <kbd>S</kbd>:

```json
{
  "dired_show_stats": false
}
```

### Navigation History

Use Alt+Left (Back) and Alt+Right (Forward) to walk a per‑view navigation history.


## Usage

### Selecting Files and Directories
You can select files and/or directories by marking them with <kbd>m</kbd> (no move),
<kbd>space</kbd> or <kbd>Shift + ↑/↓</kbd>.
Press <kbd>u</kbd> to unmark all items, or <kbd>ctrl+space</kbd> to also reset the copy/cut list.
You can also use Sublime Text multiple cursors to extend your cursor to the line that has those
files/directories.

You can expand or collapse selected directories using <kbd>l</kbd>/<kbd>→</kbd> to
expand and <kbd>h</kbd>/<kbd>←</kbd> to collapse.

### Search
Besides incremental search available by <kbd>i</kbd> and <kbd>/</kbd>, you also may use build-in "Goto Symbol…" (<kbd>⌘+r</kbd> or <kbd>ctrl + r</kbd>).

The incremental search is also a fuzzy search but expands into sub-directories
if there aren't any results in the current tree.

You can also prefix the fuzzy term with its path relative
to the view root. For example, `test/md` fuzzy-matches `md` in names under
`test/` only; `test/fixtures/md` narrows the search to `test/fixtures/`.

Pressing <kbd>Backspace</kbd> when the input is already empty cancels the
filter input.

Note that the file listing will be frozen while the search input has focus
and will not see file changes when notified from the fs watcher.


### "Find in Files…" integration
Press <kbd>s</kbd> to summon "Find in Files…" panel — if you've marked some files they will fill
*Where* field, otherwise it will be filled by current directory path.

### Rename Mode
The rename command puts the view into **rename mode**. The view is made editable so files can be
renamed directly in the view using all of your SublimeText tools: multiple cursors, search and
replace, etc. Edited names are outlined; a row that
cannot be applied, e.g. an empty name, gets a red bar at the right edge.

After you are done with editing press <kbd>enter</kbd> to commit your changes or <kbd>escape</kbd>
to cancel them.

### Cut, copy and paste files
You can move and copy files/folders. Shortcuts are quite standard: <kbd>x</kbd>, <kbd>c</kbd>, 
<kbd>v</kbd> with <kbd>⌘</kbd> or <kbd>ctrl</kbd>.

You can copy and/or cut as many items and from many locations as you like — status-bar will show 
amounts of copied and cut items. File-size totals for marked, copied, and cut items are
cached and recalculated in the background when their lists change or the view is refreshed.
While a total is pending, or when a list contains directories or unavailable files, only
its count is shown. Rendering the status bar does not access those paths.
If you change your mind — <kbd>ctrl+space</kbd> will clear both lists (and all marks). _Note_, those
lists are stored in FileBrowser settings file, so you can edit it by hand if need.

As soon as you paste, each item will be either copied or moved into folder under cursor.  
If you want to alter the destination path without moving cursor, you may do so with 
<kbd>⌘+shift+v</kbd> or <kbd>ctrl+shift+v</kbd> to open prompt; you may use prompt without copy/cut 
before, i.e. if those lists in settings file are empty then prompt will take marked or selected 
item(s) and suggest copying them.

On Windows, FileBrowser also shares the system file clipboard with Explorer. Files copied or cut
in Explorer can be pasted into a dired view. The items selected by the latest copy or cut command
in dired can likewise be pasted into Explorer; their full paths are also available as plain text
for terminals and other text fields. A cut is treated as a move only when Windows explicitly marks
the clipboard with the `Preferred DropEffect` move flag.

On Windows all operations will be done via system API with all its features (renaming semantics, 
interactive overwrite, progress-bar, pause/cancel, and so on).

On other OSes all operations will be done via Python API, which is not that cool, but you will see 
a vague progress in status-bar and can choose what to do in case of conflicts (overwrite, duplicate, 
skip), however, there are some restrictions, e.g. folders cannot be overwritten or merged.  
Duplication adds separator and generic number to old name, e.g. duplicate of `file.ext` would be 
`file — 2.ext`, you can change separator to any string (beware [illegal path characters](http://stackoverflow.com/questions/1976007/what-characters-are-forbidden-in-windows-and-linux-directory-names)), 
e.g. 

```json
{
  "dired_dup_separator": "_"
}
```

so new filename would be `file_2.ext`

### Open in new window
Selecting a couple of files and/or directories (either by marking them or using the normal multiple
cursor feature of SublimeText) and pressing <kbd>w</kbd> will open them in a new window.

### Close FileBrowser when files have been opened
Add the following code in your user key bindings file:

```json
{
  "keys": ["enter"],
  "command": "dired_select", "args": {"and_close": true},
  "context": [
    { "key": "selector", "operator": "equal", "operand": "text.dired" },
    { "key": "setting.dired_rename_mode", "operand": false }
  ]
}
```

### Jump List & Jump Points
#### Adding Jump Points
While in *Browse Mode*, you can press <kbd>P</kbd>(Shift + p) to add the current directory to your
*Jump List*, we call it a *Jump Point*. It's like Bookmarks or Favorites in other file managers.
To add several at once, edit `dired_jump_points` in your FileBrowser user settings: each key is a
bookmark name and each value is an absolute folder path with its trailing directory separator.

#### Viewing Jump List
There are several ways to view your Jump list:

##### Jump List in a Quick Panel in Browse Mode
While in *Browse Mode*, press <kbd>p</kbd> to fuzzy-search your jump points.
If you jump from one saved folder to another, the panel preselects the folder you left the next
time you open it. Press <kbd>p</kbd> then <kbd>Enter</kbd> to jump back and forth.

![Jump List quick panel showing the FileBrowser and Packages jump points](assets/jump-list-quick-panel.png)

Press <kbd>Enter</kbd> to browse the folder in the current window without changing the project.
Press <kbd>Ctrl+Enter</kbd> to open the folder as a project in a new window.

##### Jump List in a Quick Panel from anywhere
Bring up *Command Palette* and search for `FileBrowser: Open Jump List Quick Panel`.
If you want to save some key stokes you can add the following code in your user key bindings file:

```json
{
  "keys": ["f3"],
  "command": "dired_jump"
}
```

You can change `f3` in the above code to your custom keyboard shortcut.

The panel uses the same keys from an editor tab: <kbd>Enter</kbd> opens or reuses a FileBrowser
view without replacing the editor. When opening a new window, `dired_open_on_jump` controls
where its browser appears: `"left"` (default), `"right"`, `true` (full view), or `false` (none).

##### Jump List View
Bring up *Command Palette* and search for `FileBrowser: Open Jump List`.
This command will open a *Jump List View* that looks like this:

![Jump List view showing the FileBrowser and Packages jump points and their paths](assets/jump-list-view.png)

If you want to save some key stokes you can add the following code in your user key bindings file:

```json
{ "keys": ["f3"], "command": "dired_jump_list" }
```

You can change `f3` in the above code to your custom keyboard shortcut.
Jump List View can be browsed using the <kbd>up</kbd>/<kbd>down</kbd> or <kbd>j</kbd>/<kbd>k</kbd>.
Pressing <kbd>enter</kbd> on a jump point will open it in a new window with a Browse Mode view as
sidebar or what was configured with `dired_open_on_jump`.
Press <kbd>Ctrl+Enter</kbd> instead to browse the folder in the current window without changing its project.

##### Jump List in a new empty window e.g. Hijacking
You can also configure FileBrower to automatically open *Jump List View*  in new empty windows.
That is when you run the `new_window` command (through menu or using shortcuts) or when SublimeText
starts and there's no previous windows open.
To do this you need to add the code below to your user settings file (`Preferences` →
`Package Settings` → `FileBrowser` → `Settings — User`)

```json
{ "dired_hijack_new_window": "jump_list" }
```

#### Edit/Delete Jump points
When you are in *Jump List View* pressing <kbd>P</kbd> (Shift + p) allow you to rename or delete
(by clearing the name) the jump point that is currently highlighted.

When a jump point is opened in *Browse Mode* pressing <kbd>P</kbd> will also do the same.

In *Browse Mode*, `★ →` before the path in the header means the current directory is a jump point.

### Hidden files
FileBrowser respects Sublime’s `folder_exclude_patterns` and `file_exclude_patterns`.
Press <kbd>H</kbd> to show hidden and excluded items, or press it again to hide them.

FileBrowser tells you when hiding leaves a listing without files: an expanded folder
says `<3 hidden>` instead of `<empty>`, and the listing itself ends with a line such as
`(4 files hidden - press H to show)`. When you open a folder whose entries are all
hidden, like `__pycache__`, or go up from a folder that is hidden in its parent,
FileBrowser turns <kbd>H</kbd> on for you.

If your project folders overlap, FileBrowser keeps using the rules of the folder you’re
browsing. Open a path directly, and it uses the innermost project folder that contains it.

To show hidden items by default, set:

```json
{ "dired_show_hidden_files": true }
```

On Windows, to also show "system" Files, set:

```json
{ "dired_show_system_files": true }
```

Items with the Windows "hidden" attribute count as hidden, too. Most system files are
also hidden, and a file with both attributes is only shown if both settings are on.

For extra rules on file **and** directory names use `dired_hidden_files_patterns`.
This separate FileBrowser setting uses Python `fnmatch` syntax (including `[abc]`):

```json
{ "dired_hidden_files_patterns": [".*", "__pycache__", "*.pyc"] }
```

Like Sublime’s sidebar, FileBrowser reads the Sublime exclude patterns from your
Preferences and from the folder entries of your project. Patterns in a project’s
`"settings"` or in the FileBrowser settings don’t apply; put FileBrowser-only rules in
`dired_hidden_files_patterns` instead.

### VCS integration

We integrate with `git` (and optionally with `hg`) and highlight changed or new files.
You can turn this off by setting `git_path` to `false`.  For `hg` you must opt-in as it
is rarely used these days.  Just set `hg_path` to `hg` or an absolute path to its executable
in case it's not on `PATH`.

Set `"vcs_color_blind": true` to distinguish changes by shape instead of hue:
modified files get a horizontal line under the icon, untracked files a
vertical line to its left.

See further below which scopes we use here.


### Hijacking a new empty window
**FileBrowser** can hijack new empty windows and show you a *Browse Mode* or *Jump List View*. That
is when you run the `new_window` command (through menu or using shortcuts) or when SublimeText
starts and there's no previous windows open.

This feature is disabled by default. You can activate it by setting
`dired_hijack_new_window` to `"jump_list"` or `"dired"` in your user settings file (`Preferences` →
`Package Settings` → `FileBrowser` → `Settings — User`).

To disable this feature set it back to `false` or remove if from your user settings file.

``` json
{ "dired_hijack_new_window": "jump_list"}
```


### Using Mouse!
We believe keeping your hands on keyboard and not moving them away to reach the mouse or track-pad
will increase your productivity. Despite this, there might be situations where using a mouse to
click on a file is easier or you might be in transition to becoming a keyboard ninja and still
prefer the mouse by habit.
For these situations, you can just double click a file or directory to open them.
Although we stand firm with our belief, we're *liberals*! :)


### Auto-refresh
This feature is supposed to automatically refresh a corresponding view(s) whenever something happen 
within open and/or expanded directories (i.e. a file was created/removed/modified).

Auto-refresh of a corresponding view shall be happen not more than once per second (for performance 
reason), however, the longest delay is not restricted, which means in some rare cases auto-refresh 
may not happen for long unrestricted time, but of course you can always refresh a view manually with 
<kbd>r</kbd>.

Auto-refresh can be disabled globally in user settings file

``` json
{ "dired_autorefresh": false }
```

Auto-refresh can also be toggled per view via the context menu.

If auto-refresh is enabled but the filesystem observer is unavailable,
FileBrowser rereads the current tree when the view gains focus instead.
Disabling auto-refresh disables this fallback too.

## Tweaking Look and Feel

#### Dired view colors

The dired view uses your active color scheme, and roughly derives colors
from `--greenish` and `--blueish` and `line_diff_modified/--yellowish`.
Stats are a quieter version of the file or directory color. Marked items
reverse their name color and background; cut items fade. And so on.

You can customize these colors by editing you scheme and/or by using the
dired settings.  Generally, scheme wins over settings.

The syntax reveals the used scopes (`ctrl+alt+shift+p`).
In addition to that we use `item.modified.dired`, `item.untracked.dired`,
`dired.marked`, `dired.copied`, `dired.cut` and `dired.renamed` for regions.  Colorblind mode
uses `item.colorblind.dired` for both markers, in the scheme's text color by
default.

**To customize without editing a scheme**, use
`Packages/User/dired.sublime-settings`. For example, make modified entries
orange in just one scheme and leave Breakers following its gutter:

```json
{
    "dired_color_overrides": {
        "*": { "directory": { "font_style": "bold" } },
        "One Dark (SL)": { "modified": { "foreground": "#F09609" } }
    }
}
```

Use the scheme filename without its extension, or `"*"` for all schemes.

Available keys are `file`, `directory`, `file_stats`, `directory_stats`,
`symbol`, `rename`, `renamed`, `hint`, `marked`, `copied`, `cut`, `modified`,
`untracked` and
`colorblind`. Use
a hex color such as `#f80`, or borrow a foreground from the active scheme:
`"modified": "scope(markup.changed)"`. Sublime resolves the scope normally,
using the default foreground if no rule matches.

Refer [package settings](dired.sublime-settings) but generally each
`foreground`, `background` and `font_style` inherits independently: a named
override wins over `"*"`, then the default. A string instead of a style object
is shorthand for `foreground`.

Both color fields accept Sublime color scheme values such as `#f80`,
`var (--greenish)` or `color(scope(markup.changed) blend(background() 50%))`.
FileBrowser substitutes the sampled scope foreground and editor background;
Sublime evaluates the expression. Only when a region’s entire `background`
value is `background()` does FileBrowser use the nearest distinct color, so
Sublime draws the foreground as ink instead of a fill. E.g. to mark entries
with editor background ink on white, use
`"marked": {"foreground": "background ()", "background": "#fff"}`.

FileBrowser generates `Packages/User/FileBrowser/<scheme>.sublime-color-scheme`
for the schemes used by open dired views, including both schemes when using
automatic light/dark switching. A handwritten file at the destination is left
alone. Don't edit generated files. The Jump List uses your active
scheme directly. To give it a different scheme, set `color_scheme` in
`Packages/User/dired_jumplist.sublime-settings`. The help panel keeps its bundled scheme.


#### [DRAFT] Colors based on hidden column

Items also carry scopes for their flags, independent of `dired_show_stats`:
- `dired.hidden`: everything <kbd>H</kbd> hides, visible while hidden files are
  shown: the Windows "hidden" attribute, Sublime's exclude patterns and
  `dired_hidden_files_patterns` (e.g. dotfiles with `".*"`).
- `dired.fileattr.system`: the Windows "system" attribute. Items with both
  ("superhidden") get both scopes.
- `dired.link`: symlinks (all platforms) and junctions (Windows). Hard links
  are not marked.

FileBrowser's own colors use the keys `hidden`, `system` and `link` in
`dired_color_overrides`. Hidden names are dimmed, system names get a hue of
their own, and names with both get the `system` color, dimmed like hidden
ones (`FileBrowser: hidden+system`, no key of its own). Links are italic.
A rule for a flag in your own color scheme, like the ones below, replaces
FileBrowser's color for that flag.

These scopes cover the item line except for the indent and come *before* the
name scopes, so a rule needs to name the part it colors to win over broad
rules like `string`. Combinations are plain selectors:

```jsonc
// e.g. Packages/User/Mariana.sublime-color-scheme
{
    "rules": [
        {
            "name": "Hidden item",
            "scope": "dired.hidden string.name - dired.fileattr.system",
            "foreground": "color(var(green) a(0.6) s(+ 10%))"
        },
        {
            "name": "System item",
            "scope": "dired.fileattr.system string.name - dired.hidden",
            "foreground": "color(var(blue5) s(+ 10%))"
        },
        {
            "name": "Hidden system item",
            "scope": "dired.hidden dired.fileattr.system string.name",
            "foreground": "color(var(blue5) a(0.6) s(+ 10%))"
        },
        {
            "name": "Link",
            "scope": "dired.link string.name",
            "font_style": "italic"
        }
    ]
}
```

`string.name` also covers the stats columns. If your color scheme has its own
`string.name.*` rules, you may need longer selectors, e.g.
`dired.hidden string.name.file.extension.dired`.

`var()` and `color()` adjustments such as `a(0.6)` only work in a
`.sublime-color-scheme`. A `.tmTheme` needs fixed colors, see
`dired.hidden-tmTheme` in this package.

Item lines contain invisible characters that encode these flags and the
column layout. They are only invisible because dired views set
`"draw_unicode_white_space": "none"`; don't override that setting for dired
views.


#### Customizing UI Elements
If you don't like `⠤` symbol and want to hide it (then you should use keyboard binding `backspace`
to go to parent directory) you can do it in your user settings file (`Preferences` →
`Package Settings` → `FileBrowser` → `Settings — User`) and paste the code below:

``` json
{ "dired_show_parent": false }
```

If you don't want to see header (underlined full path) on top of file list:

```json
{ "dired_header": false }
```

If you want to see full path in tab title and thus in window title if tab is focused:

```json
{ "dired_show_full_path": true }
```

#### Changing font
Changing the font of sidebar in SublimeText is not that easy! not if you're using FileBrowser as
your sidebar. Since it is just a normal Sublime view with a special syntax, you can change the font
to whatever font that's available on your system.

To do that, add the code below (don't forget to change the font name!) to user settings file
(`Preferences` → `Package Settings` → `FileBrowser` → `Settings — User`).

``` json
{ "font_face": "comic sans" }
```

#### Changing font size
Normally you want the FileBrowser to use a smaller font compared to your normal views. It helps you
see more content and also prevents any font size changes when you make your normal view font bigger
or smaller.

You can change the font size by adding the code below to user settings file (`Preferences` →
`Package Settings` → `FileBrowser` → `Settings — User`).

``` json
{ "font_size": 13 }
```

#### Changing nested directories indentation
The amount of indentation for nested directories is controlled by `tab_size`. By default FileBrowser
is using a tab_size of 3 but you can customize it in your user settings file (`Preferences` →
`Package Settings` → `FileBrowser` → `Settings — User`).

#### Other settings
##### Disable confirmation dialog for deleting (sending items to trash):
```js
{ "dired_confirm_deletions": false }
```

##### Change path separator used for display

Just nerdy or to debug cross-platform path handling, you can also force a specific directory separator
in the view (e.g. on Windows, show `/` like on macOS/Linux):

```json
{
  "dired_display_path_separator": "posix"
}
```

##### Change initial width of FileBrowser column (as sidebar):
You can configure the width in three ways:

- `float` as a fraction of the window width (`1.0` == full width).
- `int` as an exact pixel width; if the value is larger than the current window width (e.g. `1920`), it falls back to `0.9`.
- `[lo, hi]` as two floats so FileBrowser can pick a dynamic width between those bounds based on content (this is the default).

```js
{ "dired_width": 250 }  // approximately 250 pixels
```

or

```js
{ "dired_width": 0.2 }  // fifth part of window
```

or the dynamic default

```js
{ "dired_width": [0.25, 0.5] }  // pick a width between 25–50% of the window
```

##### Keep Vintageous enabled in FileBrowser view (beware of keybindings incompatibilities)
note it is Vintageous setting, if it does not work you should report into appropriate 
[repository](https://github.com/guillermooo/Vintageous/issues)

```js
{ "__vi_external_disable": false }
```

## General tip for Windows users
DirectWrite rendering gives better Unicode support and better font appearance overall, to enable it
add following setting into `Preferences` → `Settings — User`:

``` json
{ "font_options": ["directwrite"] }
```

## Testing

The Python tests run inside Sublime Text with
[UnitTesting](https://github.com/SublimeText/UnitTesting).

With Docker running and `UnitTesting/docker` on your `PATH`, run from the package root:

```sh
ut-run-tests .                              # unit tests and syntax checks
ut-run-tests . --file tests/test_dired.py    # one Python test file
ut-run-tests . --file tests/test_prompt.py
```

The headless runner uses an isolated Sublime Text instance in Docker, leaving your
interactive editor and its UnitTesting installation untouched. Prompt tests use
real input panels; settings tests restore the original cut queue and settings file.
`unittesting.json` enables deferred tests so they can wait for UI and settings updates.

In Sublime Text, you can also use UnitTesting's **Test Package** command with
`FileBrowser` as the package name.

## Credit

This project started as a fork of the awesome [dired plugin](https://packagecontrol.io/packages/dired),
originally by [Michael Kleehammer](https://github.com/mkleehammer) but now hosted by
[kublaios](https://github.com/kublaios/dired).

@aziz and @vovkkk did more work at https://github.com/aziz/SublimeFileBrowser which I forked here.

#### License
See the LICENSE file
