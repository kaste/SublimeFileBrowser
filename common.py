'''Common stuff, used in other modules'''
from __future__ import annotations
import re
import os
import sys
import stat
from os.path import isdir, join, basename
import fnmatch
from collections import OrderedDict
from itertools import chain
from threading import Lock
from functools import lru_cache
from typing import Iterable, NamedTuple
from typing_extensions import TypeAlias

import sublime
from sublime import Region

from . import status
from .lib.utils import directory_key
from .sidebar_excludes import SidebarExcludes

flatten = chain.from_iterable
PLATFORM = sublime.platform()
NT = PLATFORM == 'windows'
LIN = PLATFORM == 'linux'
OSX = PLATFORM == 'osx'
FILE_ATTRIBUTE_HIDDEN = 0x2
FILE_ATTRIBUTE_SYSTEM = 0x4


# --- Line layout -------------------------------------------------------------------
# COLUMN_SEP (here: '|') starts an aligned column. SEGMENT_SEP (here: ',') separates
# segments of a column without affecting alignment. Note: The characters are only
# invisible because dired views set "draw_unicode_white_space": "none".
#
#   '            Item           |Size|Mtime|Attrs'
#   'Indent,Flags,Icon,Name,Note|Size|Mtime|Attrs'
#
# See MODEL-LINE-STRUCTURE.md for details.
# -----------------------------------------------------------------------------------

# Line Structure Info
COLUMN_SEP      = chr(0x2063)   # INVISIBLE SEPARATOR
SEGMENT_SEP     = chr(0x200B)   # ZERO WIDTH SPACE
BIT_ON          = chr(0x200D)   # ZERO WIDTH JOINER
BIT_OFF         = chr(0x200C)   # ZERO WIDTH NON-JOINER
# Debug: Sublime doesn't draw a marker for U+200D.  To see every bit, swap in
# these two lines, and `on`/`off` in dired.sublime-syntax:
# BIT_ON        = chr(0x2064)   # INVISIBLE PLUS
# BIT_OFF       = chr(0x2060)   # WORD JOINER
ITEM_SEGS       = 5             # indent, flags, icon, name, note
FLAG_WIDTH      = 8             # Number of Bits/Characters in the Flags Segment

# Flag Column Bits in order
FLAG_DIR        = 1 << 0        # expandable item
FLAG_LINK       = 1 << 1        # symlink/junction/mount-point
#LAG_EXEC       = 1 << 2        # reserved (EXEC)
FLAG_HIDDEN     = 1 << 3        # H hides it: the Windows attribute (scan) or a pattern (filter)
FLAG_SYSTEM     = 1 << 4        # system attribute (Windows)
#LAG_NONE       = 1 << 5        # unused (was EXCLUDED, see MODEL-LINE-STRUCTURE.md)
FLAG_OPEN       = 1 << 6        # if item is expanded (state in view)
#LAG_NONE       = 1 << 7        # unused

# Visible representations of Flags (Attrs Column)
FLAG_LETTERS    = 'dl-hs-o-'

# To calculate the visible length of the line
_STRIP_INVISIBLES = dict.fromkeys(map(ord, COLUMN_SEP + SEGMENT_SEP + BIT_ON + BIT_OFF))

# Icons
SYM_FILE        = '≡'
SYM_DIR         = '▸'
SYM_DIR_OPEN    = '▾'


# Sublime regexes for view.find_all, derived from the characters above
def _rx(chars):
    r'''chr(0x200B) -> \x{200B}, so printed patterns stay readable.'''
    return ''.join(r'\x{%04X}' % ord(c) for c in chars)


RX_SEG          = _rx(SEGMENT_SEP)
RX_BIT          = '[' + _rx(BIT_OFF + BIT_ON) + ']'
RX_TO_ICON      = rf'^\t*{RX_SEG}{RX_BIT}*{RX_SEG}'  # up to the SEG before the icon
RX_EXPANDED_DIR = RX_TO_ICON + SYM_DIR_OPEN

# Python regex: the indent and icon of a Rename row, which has no separators
RE_RENAME_PREFIX = re.compile('[ \t]*[' + SYM_FILE + SYM_DIR + SYM_DIR_OPEN + '] ')


def encode_flags(flags: int) -> str:
    return ''.join(BIT_ON if flags >> i & 1 else BIT_OFF for i in range(FLAG_WIDTH))


def flags_text(flags: int) -> str:
    '''The flags as visible letters, e.g. 'dl-h--o-'.'''
    return ''.join(c if flags >> i & 1 else '-' for i, c in enumerate(FLAG_LETTERS))


def decode_flags(segment: str) -> int:
    return sum(1 << i for i, ch in enumerate(segment) if ch == BIT_ON)


def split_line(text: str) -> tuple[list[str], list[str]] | None:
    '''Split an item line into the segments of its item column
    [Indent, Flags, Icon, Name, Note] and its stats columns.  Nothing is stripped.

    Returns None for non-item lines (header, parent) and for item lines that
    don't match the layout, e.g. because a name contains a separator.'''
    item_col, *stats = text.split(COLUMN_SEP)
    segments = item_col.split(SEGMENT_SEP)
    if len(segments) != ITEM_SEGS:
        return None
    return segments, stats


def name_field(segments: list[str]) -> str:
    '''The name from split_line()'s segments, without the padding before a note.'''
    return segments[3].rstrip('\t')


def visible_len(text: str, tab_size: int) -> int:
    '''Display width of text: structure characters are zero-width and, as
    Sublime does, don't count for tab stops.'''
    return len(visible_text(text).expandtabs(tab_size))


def visible_text(text: str) -> str:
    '''Text without the structure characters, e.g. the indent and icon.'''
    return text.translate(_STRIP_INVISIBLES)


def visible_rowcol(view, point: int) -> tuple[int, int]:
    '''Row and column of point, not counting the structure characters, e.g.
    where it lands on a Rename row.'''
    line_start = view.line(point).a
    return view.rowcol(point)[0], len(visible_text(view.substr(Region(line_start, point))))


class EntryInfo(NamedTuple):
    name: str
    is_dir: bool
    size: int | None
    mtime: float | None
    flags: int = 0


class ListingItem(NamedTuple):
    name: str
    full_path: str
    is_dir: bool
    size: int | None
    mtime: float | str | None
    depth: int
    expanded: bool
    note: str
    flags: int = 0

if NT:
    import ctypes


BROWSE_SYNTAX = 'Packages/FileBrowser/dired.sublime-syntax'
RENAME_SYNTAX = 'Packages/FileBrowser/rename/dired.sublime-syntax'

MARK_OPTIONS = sublime.DRAW_NO_OUTLINE
RE_FILE = re.compile(r'^(\s*)([^\\//].*)$')
PARENT_SYM = "⠤"


_RE_SPLIT_DIGITS = re.compile(r'(\d+)')


def first(seq, pred):
    '''similar to built-in any() but return the object instead of boolean'''
    return next((item for item in seq if pred(item)), None)


@lru_cache(maxsize=8192)
def natural_sort_key(value: str):
    """Return a key for human-friendly sorting (numbers in numerical order)."""
    return [
        int(chunk) if chunk.isdigit() else chunk.lower()
        for chunk in _RE_SPLIT_DIGITS.split(value)
    ]


def NATURAL_SORT(info):
    return -info.is_dir, natural_sort_key(info.name)


def sort_nicely(names):
    """Sort the given list in the way that humans expect."""
    names.sort(key=natural_sort_key)


def set_proper_scheme(view):
    '''
    this is callback, it is not meant to be called directly
        view.settings().add_on_change('color_scheme', lambda: set_proper_scheme(view))
    set once, right after view is created
    _note_, color_scheme must not be set directly, but in a setting file
    '''
    # Since we cannot create file with syntax, there is moment when view has no settings,
    # but it is activated, so some plugins (e.g. Color Highlighter) set wrong color scheme
    color_scheme = sublime.load_settings('dired.sublime-settings').get('color_scheme')
    if view.settings().get('color_scheme') == color_scheme:
        return

    if color_scheme:
        view.settings().set('color_scheme', color_scheme)
    else:
        view.settings().erase('color_scheme')


def calc_width(view):
    '''
    return float width, which must be
        0.0 < width < 1.0 (other values acceptable, but cause unfriendly layout)
    used in show.show() and "dired_select" command with other_group=True
    '''
    width = view.settings().get('dired_width', [0.25, 0.5])
    if isinstance(width, float):
        pass
    elif isinstance(width, int):  # assume it is pixels
        vw, _ = view.viewport_extent()
        width = 1 - round((vw - width) / vw, 2)
        if width >= 1:
            width = 0.9
    else:
        if not isinstance(width, list) or len(width) != 2:
            sublime.error_message(
                "FileBrowser:\n\ndired_width must be set to a list of two floats."
            )
            width = [0.25, 0.5]
        width = dynamic_width(view, *sorted(width))
    width = max(0.1, min(1.0, width))
    return width


def dynamic_width(view, lo=0.25, hi=0.5):
    '''
    Compute a reasonable sidebar width for a dired view.

    If stats are shown, use the visual length of the last line (tabular
    content). Otherwise, assume a ~40 character content width. In both
    cases, use `em_width()` to convert characters to pixels and cap the
    result to at most half the window width.
    '''
    em_width = view.em_width()
    viewport_width, _ = view.viewport_extent()

    s = view.settings()
    show_stats = s.get('dired_show_stats', False)

    if show_stats and view.size():
        # Use the last line as a proxy for the widest tabular row.
        last_region = view.line(view.size())
        line_text = view.substr(last_region).rstrip('\n')
        line_len = visible_len(line_text, s.get('tab_size') or 4)
        # Cut the date away
        chars = line_len - 14
    else:
        # No stats: assume a compact listing of about 40 characters.
        chars = 40

    width = (chars * em_width) / viewport_width
    width = max(lo, min(hi, width))
    return width


def get_group(groups, nag):
    '''
    groups  amount of groups in window
    nag     number of active group
    return number of neighbour group
    '''
    if groups <= 4 and nag < 2:
        group = 1 if nag == 0 else 0
    elif groups == 4 and nag >= 2:
        group = 3 if nag == 2 else 2
    else:
        group = nag - 1
    return group


def display_path_separator(settings) -> str:
    value = (settings.get('dired_display_path_separator') or 'native').lower()
    if value in ('posix', 'unix', '/'):
        return '/'
    if value in ('windows', 'nt', '\\'):
        return '\\'
    return os.sep


def relative_path(rpath):
    '''rpath is either list or empty string (if list, we need only first item);
    return either empty string or rpath[0] (or its parent), e.g.
        foo/bar/ → foo/bar/
        foo/bar  → foo/
    '''
    if rpath:
        rpath = rpath[0]
        if rpath[-1] != os.sep:
            rpath = os.path.split(rpath)[0] + os.sep
        if rpath == os.sep:
            rpath = ''
    return rpath


def hijack_window():
    '''Execute on loading plugin or on new window open;
    allow to open FileBrowser automatically
    '''
    settings = sublime.load_settings('dired.sublime-settings')
    command = settings.get("dired_hijack_new_window")
    if command:
        if command == "jump_list":
            sublime.set_timeout(lambda: sublime.windows()[-1].run_command("dired_jump_list"), 1)
        else:
            sublime.set_timeout(
                lambda: sublime.windows()[-1].run_command("dired", {"immediate": True}), 1)


def emit_event(event_type: str, payload: object):
    '''Notify our filesystem observer about changes in our views'''
    # Look the observer up on each call, either module may have been reloaded since
    fs_observer = sys.modules.get(f'{__package__}.0_dired_fs_observer')
    observer = getattr(fs_observer, 'observer', None)
    if observer:
        observer.post(event_type, payload)


def sync_view_watches(view):
    settings = view.settings()
    root = settings.get('dired_path')
    if not root:
        return
    if settings.get('dired_autorefresh', True):
        paths = settings.get('dired_expanded_paths') or []
        emit_event('set_paths', (view.id(), paths + ([root] if root != 'ThisPC\\' else [])))
    else:
        emit_event('stop_watch', view.id())


def path_error(path, error):
    if isinstance(error, PermissionError):
        return 'Access denied'
    if isinstance(error, (FileNotFoundError, NotADirectoryError)):
        try:
            info = os.lstat(os.path.normpath(path))  # inspect the entry, not its target
        except OSError:
            pass
        else:
            if NT and info.st_reparse_tag == stat.IO_REPARSE_TAG_MOUNT_POINT:
                return 'Junction target does not exist'
            if stat.S_ISLNK(info.st_mode):
                return 'Symlink target does not exist'
    return None


def is_windows_directory_link(info):
    return bool(NT and info and info.st_file_attributes & stat.FILE_ATTRIBUTE_DIRECTORY
                and info.st_reparse_tag in (stat.IO_REPARSE_TAG_SYMLINK, stat.IO_REPARSE_TAG_MOUNT_POINT))


class DiredBaseCommand:
    """
    Convenience functions for dired TextCommands
    """
    @property
    def path(self):
        return self.view.settings().get('dired_path')

    def get_path(self):
        path = self.path
        if path == 'ThisPC\\':
            path = ''
        return path

    def filecount(self):
        """
        Returns the number of files and directories in the view.
        """
        return self.view.settings().get('dired_count', 0)

    def move_to_extreme(self, extreme="bof"):
        """
        Moves the cursor to the beginning or end of file list.  Clears all sections.
        """
        files = self.fileregion(with_parent_link=True)
        self.view.sel().clear()
        if extreme == "bof":
            ext_region = Region(files.a, files.a)
        else:
            name_point = self._get_name_point(self.view.line(files.b))
            ext_region = Region(name_point, name_point)
        self.view.sel().add(ext_region)
        self.view.show_at_center(ext_region)

    def move(self, forward=None, allow_header=False):
        """
        Moves the cursor one line forward or backwards.  Clears all sections.
        If allow_header is true, moving up from the first entry goes to BOF.
        """
        assert forward in (True, False), 'forward must be set to True or False'

        files = self.fileregion(with_parent_link=True)
        if not files:
            return

        first_row = self.view.rowcol(files.a)[0]
        index = self.get_all() if allow_header and not forward else []
        has_header = index[:2] == ['', '']
        new_sels = [
            (
                0
                if has_header and self.view.rowcol(selection.a)[0] <= first_row
                else self._get_name_point(self.next_line(forward, selection.a, files))
            )
            for selection in self.view.sel()
        ]

        self.view.sel().clear()
        for n in new_sels:
            self.view.sel().add(Region(n, n))
        name_point = new_sels[-1] if forward else new_sels[0]
        surroundings = True if self.view.rowcol(name_point)[0] < 3 else False
        self.view.show(name_point, surroundings)

    def next_line(self, forward, pt, filergn):
        '''Return Region of line for pt within filergn'''
        if filergn.contains(pt):
            # Try moving by one line.
            line = self.view.line(pt)
            pt = forward and (line.b + 1) or (line.a - 1)
        if not filergn.contains(pt):
            # Not (or no longer) in the list of files, so move to the closest edge.
            pt = (pt > filergn.b) and filergn.b or filergn.a
        return self.view.line(pt)

    def _get_name_point(self, line):
        '''Start of the name, or of the line if it's not an item.'''
        point = self._point_after_segment(line, 3)
        if point == line.a:  # no separators: a Rename row, or not an item
            match = RE_RENAME_PREFIX.match(self.view.substr(line))
            if match:
                point += match.end()
        return point

    def _get_flags_point(self, line):
        '''Start of the flags, or of the line if it's not an item.'''
        return self._point_after_segment(line, 1)

    def _get_icon_point(self, line):
        '''Start of the icon, or of the line if it's not an item.'''
        return self._point_after_segment(line, 2)

    def _point_after_segment(self, line, nth):
        text = self.view.substr(line)
        idx = -1
        for _ in range(nth):
            idx = text.find(SEGMENT_SEP, idx + 1)
            if idx < 0:
                return line.a
        return line.a + idx + 1

    def show_parent(self):
        return self.view.settings().get('dired_show_parent', False)

    def fileregion(self, with_parent_link=False):
        """
        Returns a region containing the lines containing filenames.
        If there are no filenames None is returned.
        """
        if with_parent_link:
            all_items = sorted(self.view.find_by_selector('dired.item'))
        else:
            all_items = sorted(self.view.find_by_selector('dired.item.directory') +
                               self.view.find_by_selector('dired.item.file'))
        if not all_items:
            return None
        return Region(all_items[0].a, all_items[-1].b)

    def get_parent(self, line: Region, path: str) -> str:
        '''
        Returns relative path for line
            • line is a region
            • path is self.path
            • `self.index` must be loaded (call `self.load_index()`) before calling
        '''
        return self.get_fullpath_for(line).replace(path, '', 1)

    def get_fullpath_for(self, line: Region) -> str:
        return self.index[self.view.rowcol(line.a)[0]]

    def load_index(self) -> None:
        """Load the view's `dired_index` into `self.index`.

        Accessing view state may block on Sublime's UI thread; avoid calling this
        repeatedly in tight loops. Instead, call once and reuse `self.index`.
        """
        self.index = get_index(self.view)

    def get_all(self) -> list[str]:
        """
        Returns a list of all filenames in the view.
        dired_index is always supposed to represent current state of view,
        each item matches corresponding line, thus list will never be empty unless sth went wrong;
        if header is enabled then first two elements are empty strings
        """
        return get_index(self.view)

    def get_all_relative(self, path):
        return [f.replace(path, '', 1) for f in self.get_all()]

    def get_selected(self, parent=True, full=False) -> list[str]:
        """
        parent
            if False, returned list does not contain PARENT_SYM even if it is in view
        full
            if True, items in returned list are full paths, else relative

        Returns a list of selected filenames.
        `self.index` must be loaded (call `self.load_index()`) before calling
        """
        return selected_paths(self.view, self.index, parent=parent, full=full)

    def get_marked(self, full=False) -> list[str]:
        """Return the set of marked items based on persisted paths.

        Intersects `dired_marked_paths` with the current, visible index so the
        result reflects what’s shown in this view. Returns absolute paths when
        `full=True`, otherwise paths relative to the current root.
        """
        if not self.filecount():
            return []
        self.load_index()
        marked = set(self.view.settings().get('dired_marked_paths') or [])
        visible = [p for p in self.index if p and p in marked]
        if full:
            return visible
        root = self.get_path()
        if not root:
            return visible
        return [p.replace(root, '', 1) if p.startswith(root) else p for p in visible]

    def _get_lines(self, regions, within):
        '''
        regions is a list of non-overlapping region(s), each may have many lines
        within  is a region which is supposed to contain each line
        '''
        return (
            line
            for line in flatten(self.view.lines(r) for r in regions)
            if within.contains(line)
        )

    def set_ui_in_rename_mode(self, edit):
        header = self.view.settings().get('dired_header', False)
        if header:
            regions = self.view.find_by_selector(
                'text.dired header.dired punctuation.definition.separator.dired')
        else:
            regions = self.view.find_by_selector('text.dired dired.item.parent_dir')
        if not regions:
            return
        region = regions[0]
        start = region.begin()
        self.view.erase(edit, region)
        if header:
            new_text = "——[RENAME MODE]——" + ("—" * (region.size() - 17))
        else:
            new_text = "⠤ [RENAME MODE]"
        self.view.insert(edit, start, new_text)

    def update_status(self, *, refresh=False):
        '''Update derived summaries when datasets change, then render cached data.'''
        status.update(self.view, refresh=refresh)
        self.set_status()

    def set_status(self):
        '''Render current paths and cached summaries without probing or scheduling.'''
        # if view is not focused, view.window() may be None
        window          = self.view.window() or sublime.active_window()
        path_in_project = any(folder == self.path[:-1] for folder in window.folders())
        settings        = self.view.settings()
        clipboard       = sublime.load_settings('dired.sublime-settings')
        copied_items    = clipboard.get('dired_to_copy') or []
        cut_items       = clipboard.get('dired_to_move') or []
        marked_items    = settings.get('dired_marked_paths') or []

        # Derive hidden-files flag view settings if not set
        show_hidden = getattr(self, 'show_hidden', settings.get('dired_show_hidden_files', True))
        # Derive system-files flag view settings if not set (Only has an effect on Windows)
        show_system = getattr(self, 'show_system', settings.get('dired_show_system_files', True))

        # Show contextual help hints in the status bar
        enabled = settings.get('dired_filter_enabled', True)
        has_flt = settings.get('dired_filter') or settings.get('dired_filter_extension')
        filter_active = enabled and has_flt
        help_segments = ['?: Help']
        if filter_active:
            help_segments.append('I: Disable Filter')
        if marked_items:
            help_segments.append('u: Unmark All')
        if copied_items or cut_items:
            help_segments.append('ctrl+space: Clear Clipboard')
        help_segment = "[{0}] ".format(', '.join(help_segments))

        hidden_info = 'On' if show_hidden else 'Off'
        if NT:
            hidden_info += ", System: {}".format('On' if show_system else 'Off')

        status = "{help}{root}Hidden: {hidden}{marked}{copied}{cut}".format(
            help=help_segment,
            root='Project root, ' if path_in_project else '',
            hidden=hidden_info,
            marked=_format_status_items(self.view, 'marked', marked_items),
            copied=_format_status_items(self.view, 'copied', copied_items),
            cut=_format_status_items(self.view, 'cut', cut_items)
        )
        self.view.set_status("__FileBrowser__", status)

    def prepare_filelist(self, names, path, goto, indent, insert_at):
        '''
        Splice the corresponding absolute paths into `self.index` at the
        given `insert_at` row so row→path mapping stays correct.
        '''
        items   = []
        tab     = self.view.settings().get('tab_size')
        line    = self.view.line(self.sel.a if self.sel is not None else self.view.sel()[0].a)
        content = self.view.substr(line).replace('\t', ' ' * tab)
        ind     = re.compile(r'^(\s*)').match(content).group(1)
        level   = indent * int((len(ind) / tab) + 1) if ind else indent
        files   = []
        index_dirs  = []
        index_files = []
        for name in names:
            full_name = join(path, goto, name)
            if isdir(full_name):
                index_dirs.append('%s%s' % (full_name, os.sep))
                items.append(''.join([level, "▸ ", name, os.sep]))
            else:
                index_files.append(full_name)
                files.append(''.join([level, "≡ ", name]))
        index = index_dirs + index_files
        self.index = self.index[:insert_at] + index + self.index[insert_at:]
        items += files
        return items

    def list_directory(self, path, *, context_view=None) -> tuple[list[str], str]:
        '''List entries in a directory or return an error.
        Respects hidden-file setting and returns sorted names.'''
        try:
            scan = self._directory_scanner(context_view)
            entries, _ = scan(path, fresh=True)
            items = [info.name for info in entries]
            error = ''
        except OSError as e:
            items = []
            error = self._format_os_error(e)
        return items, error

    def list_only_dirs(self, path, *, context_view=None) -> tuple[list[str], str]:
        '''List all directories (unfiltered by name/extension), respecting hidden setting.
        Used for prompt completion.'''
        items, error = self.list_directory(path, context_view=context_view)
        if items:
            items = [n for n in items if isdir(join(path, n))]
        return items, error

    def _format_os_error(self, error: OSError) -> str:
        message = str(error)
        if NT:
            message = (
                message
                .split(':')[0]
                .replace('[Error 5] ', 'Access denied')
                .replace('[Error 3] ', 'Not exists, press r to refresh')
            )
        return message

    def walkdir(
        self,
        dir_path: str,
        *,
        expanded: set[str] | None = None,
        auto_expand: int = 0,
        depth: int = 0,
        directory_prefix: tuple[str, ...] = (),
        sortfunc=NATURAL_SORT,
        transient=False,
    ) -> tuple[list[ListingItem], str]:
        """Return a flattened tree of ListingItem objects for the given root."""
        scan = self._directory_scanner()
        expanded = expanded or set()
        transient = transient or auto_expand != 0

        # A binary pattern like '.venv/*' excludes the contents, not the directory name.
        skip_contents = set()
        if auto_expand:
            patterns = self.view.settings().get('binary_file_patterns', [])
            skip_contents = {p[:-2] for p in patterns if p.endswith('/*')}

        def walk(path: str, depth: int) -> tuple[list[ListingItem], str, int]:
            try:
                infos, candidates = scan(path, sortfunc=sortfunc, transient=transient)
            except OSError as error:
                return [], path_error(path, error) or self._format_os_error(error), 0

            # Follow the literal directory prefix before searching names.
            required = directory_prefix[depth] if depth < len(directory_prefix) else None
            auto_descend = depth < len(directory_prefix) + auto_expand
            entries: list[ListingItem] = []
            for info in infos:
                if required is not None:
                    if not info.is_dir or os.path.normcase(info.name) != required:
                        continue

                full_path = join(path, info.name) + (os.sep if info.is_dir else '')
                descend = auto_descend or full_path in expanded
                if info.is_dir and descend and info.name not in skip_contents:
                    sub_entries, sub_err, sub_hidden = walk(full_path, depth + 1)
                    note = sub_err or ('' if sub_entries else empty_note(sub_hidden))
                    entries.append(ListingItem(
                        info.name, full_path, True, info.size, info.mtime,
                        depth, True, note, info.flags
                    ))
                    entries.extend(sub_entries)
                else:
                    entries.append(ListingItem(
                        info.name, full_path, info.is_dir, info.size, info.mtime,
                        depth, False, "", info.flags
                    ))

            return entries, '', 0 if infos else len(candidates)

        entries, error, _ = walk(dir_path, depth)
        return entries, error

    def hidden_in_empty(self, path: str) -> int:
        """Count the hidden entries of `path` if none are visible."""
        visible, candidates = self._scan_quietly(path)
        return 0 if visible else len(candidates)

    def hidden_hint(self, path: str) -> str:
        """Line for a listing of `path` where H would add its first files.

        Mention everything H would add, folders included.
        """
        visible, candidates = self._scan_quietly(path)
        if any(not e.is_dir for e in visible):
            return ''
        shown = set(visible)
        hidden = [e for e in candidates if e not in shown]
        if visible and all(e.is_dir for e in hidden):
            return ''
        return format_hidden_hint(hidden) if hidden else ''

    def _scan_quietly(self, path: str) -> tuple[list[EntryInfo], list[EntryInfo]]:
        try:
            return self._directory_scanner()(path)
        except OSError:
            return [], []

    def _directory_scanner(self, context_view=None):
        settings = self.view.settings()
        show_hidden = getattr(
            self, 'show_hidden', settings.get('dired_show_hidden_files', True)
        )
        show_system = getattr(
            self, 'show_system', settings.get('dired_show_system_files', True)
        )

        system_mask = 0 if show_system else FLAG_SYSTEM
        hidden_mask = 0 if show_hidden else FLAG_HIDDEN
        # Read the patterns even when hidden items are shown: they are
        # flagged then, not filtered.  Only once a directory was read, though.
        sidebar = None
        normcase = os.path.normcase
        hidden_patterns = settings.get('dired_hidden_files_patterns') or []
        if isinstance(hidden_patterns, str):
            hidden_patterns = [hidden_patterns]
        hidden_match = _compile_fnmatch(
            tuple(p for p in hidden_patterns if isinstance(p, str))
        )

        def hidden_by_pattern(entry: EntryInfo, kept: set[EntryInfo]) -> bool:
            """Sublime's exclude patterns (`kept` is what they keep), or
            dired_hidden_files_patterns."""
            return (entry not in kept
                    or bool(hidden_match and hidden_match(normcase(entry.name))))

        def scan(
            path: str, *, sortfunc=NATURAL_SORT, fresh=False, transient=False
        ) -> tuple[list[EntryInfo], list[EntryInfo]]:
            """Return the visible entries, sorted, and those H would show.

            The visible entries are a subset of the second list, which leaves
            out only the system files, as H doesn't show them.  Both carry
            FLAG_HIDDEN for everything H hides.
            """
            nonlocal sidebar
            # The listing has the file system's FLAG_HIDDEN (the attribute) ...
            entries = listings.read(path, fresh=fresh, transient=transient)
            if not path:  # drive listing
                return sorted(entries, key=NATURAL_SORT), entries

            if system_mask:  # not part of the H toggle
                entries = [e for e in entries if not e.flags & system_mask]
            if sidebar is None:
                sidebar = SidebarExcludes(context_view or self.view)
            # ... and the patterns add their part.  Flag both lists alike, so
            # H's hint can still compare them.
            kept = set(sidebar.visible(path, entries))
            entries = [
                e._replace(flags=e.flags | FLAG_HIDDEN) if hidden_by_pattern(e, kept) else e
                for e in entries
            ]
            visible = entries
            if hidden_mask:
                visible = [e for e in visible if not e.flags & hidden_mask]
            return sorted(visible, key=sortfunc), entries

        return scan

    def recreate_dired_expanded_paths_from_view(self):
        # Update persisted expanded paths based on current view state
        # Collect current expanded directory paths from visible arrows
        regions = self.view.find_all(RX_EXPANDED_DIR)
        if regions:
            self.load_index()
            paths = []
            for r in regions:
                row = self.view.rowcol(r.a)[0]
                if 0 <= row < len(self.index):
                    paths.append(self.index[row])
            self.view.settings().set('dired_expanded_paths', paths)
        else:
            self.view.settings().set('dired_expanded_paths', [])

    def restore_sels(self, sels=None):
        '''
        sels is tuple of two elements:
            0 list of filenames
                relative paths to search in the view
            1 list of Regions
                copy of view.sel(), used for fallback if filenames are not found
                in view (e.g. user deleted selected file)
        '''
        if sels:
            seled_fnames, seled_regions = sels
            path = self.get_path()
            regions = []
            for selection in seled_fnames or []:
                matches = self._find_in_view(selection)
                for region in matches:
                    filename = self.get_parent(region, path)
                    if filename == selection:
                        name_point = self._get_name_point(region)
                        regions.append(Region(name_point, name_point))
                        break
            if regions:
                return self._add_sels(regions)
            else:
                # If we’re live filtering and previously landed on the parent line,
                # prefer the first actual item instead of restoring the old region.
                flt = self.view.settings().get('dired_filter')
                enabled = self.view.settings().get('dired_filter_enabled', True)
                filter_extension = self.view.settings().get('dired_filter_extension')
                if enabled and (flt or filter_extension):
                    # Check if first selection region is the parent link
                    is_parent = 'parent_dir' in self.view.scope_name(seled_regions[0].a)
                    has_items = bool(
                        self.view.find_by_selector('text.dired dired.item.directory string.name.directory.dired ')
                        or self.view.find_by_selector('text.dired dired.item.file string.name.file.dired ')
                    )
                    if is_parent and has_items:
                        return self._add_sels()  # triggers filtered-first fallback
                # e.g. when user remove file(s), we just restore sel RegionSet
                # despite positions may be wrong sometimes
                return self._add_sels(seled_regions)
        # fallback:
        return self._add_sels()

    def _find_in_view(self, item):
        '''item is Unicode'''
        fname = re.escape(basename(os.path.abspath(item)) or item.rstrip(os.sep))
        if item[-1] == os.sep:
            # The displayed separator is configurable (dired_display_path_separator).
            icons, dir_sep = SYM_DIR + SYM_DIR_OPEN, r'[/\\]'
        else:
            icons, dir_sep = SYM_FILE, ''
        return self.view.find_all(f'{RX_TO_ICON}[{icons}] {RX_SEG}{fname}{dir_sep}')

    def _add_sels(self, sels=None):
        fbs = self.view.find_by_selector
        self.view.sel().clear()

        def bof_():
            if header := fbs('text.dired header.dired'):
                return header[0].b
            return 0

        if sels:
            bof = bof_()
            eof = self.view.size()
            for s in sels:
                if bof < s.begin() <= eof:
                    self.view.sel().add(s)

        if not sels or not list(self.view.sel()):  # all sels more than eof
            # Prefer first real item when a live filter is active
            flt = self.view.settings().get('dired_filter')
            enabled = self.view.settings().get('dired_filter_enabled', True)
            filter_extension = self.view.settings().get('dired_filter_extension')
            if enabled and (flt or filter_extension):
                item = (
                    fbs('text.dired dired.item.file string.name.file.dired ')
                    or fbs('text.dired dired.item.directory string.name.directory.dired ')
                    or fbs('text.dired dired.item.parent_dir ')
                )
            else:
                item = (
                    fbs('text.dired dired.item.directory string.name.directory.dired ')
                    or fbs('text.dired dired.item.file string.name.file.dired ')
                    or fbs('text.dired dired.item.parent_dir ')
                )
            s = Region(item[0].a, item[0].a) if item else Region(0, 0)
            self.view.sel().add(s)

        self.view.show(s, False)

    # --- Clipboard highlight helpers -----------------------------------------

    def refresh_clipboard_highlights(self, copied=None, cut=None):
        """Apply visual highlights for items in the internal clipboard.

        If lists are not provided, read them from settings. This is invoked:
        - after copy/cut to show immediate feedback,
        - after refresh/expand to restore highlights after a redraw.
        """
        if copied is None or cut is None:
            # Merge from both global and view settings for robustness
            g = sublime.load_settings('dired.sublime-settings')
            v = self.view.settings()
            if copied is None:
                copied = (g.get('dired_to_copy') or []) or (v.get('dired_to_copy') or [])
            if cut is None:
                cut = (g.get('dired_to_move') or []) or (v.get('dired_to_move') or [])

        self._draw_path_regions('copied', copied)
        self._draw_path_regions('cut', cut)

    def refresh_mark_highlights(self):
        """Re-create marked item highlights from source-of-truth paths.

        Reads absolute paths from `dired_marked_paths` on the view and draws
        regions using the current index. Keeps visuals in sync after any redraw.
        """
        marks = self.view.settings().get('dired_marked_paths') or []
        self._draw_path_regions('marked', marks)

    def _draw_path_regions(self, state, paths):
        entries = self._regions_for_paths(paths)
        if state == 'copied':
            self.view.add_regions(state, [r for _, r in entries], 'dired.copied', '', MARK_OPTIONS)
        else:
            groups = [(False, state, 'file'), (True, state + '_directories', 'directory')]
            for directory, key, kind in groups:
                regions = [r for path, r in entries if path.endswith(os.sep) == directory]
                if regions:
                    self.view.add_regions(key, regions, f'dired.{state}.{kind}', '', MARK_OPTIONS)
                else:
                    self.view.erase_regions(key)

    def _regions_for_paths(self, paths):
        """Return (path, region) pairs, from the name through the stats.

        Uses `self.index` (row -> full path) for a direct lookup.
        """
        if not paths:
            return []

        # Ensure we have the up-to-date index
        self.load_index()

        # Build path -> row map, skipping header and parent entries
        row_by_path = {
            p: i for i, p in enumerate(self.index) if p and p != PARENT_SYM
        }

        regions = []
        for item in set(paths):
            row = row_by_path.get(item)
            if row is None:
                continue
            pt = self.view.text_point(row, 0)
            line = self.view.line(pt)
            name_point = self._get_name_point(line)
            regions.append((item, Region(name_point, line.b)))
        return regions

    def display_path(self, folder):
        return display_path(folder)

    # --- History management ----------------------------------------------------

    def _apply_history_entry(self, entry):
        """Restore a saved history entry: path, expanded dirs, selections, viewport."""
        window = self.view.window()
        if not window:
            return   # view has been closed already

        from .show import show
        show(
            window,
            entry['path'],
            reuse_view=self.view,
            expanded=entry['expanded'],
            project_root=entry.get('project_root'),
            record_history=False,
        )

        # Re-assign `self.index` after the refresh triggered by `show()` has rewritten
        # the buffer and updated `dired_index`.  After that `index` on this command
        # (=`self`) is not in sync with the actual view's `dired_index`!
        self.load_index()
        self.restore_sels((entry['selection'], [Region(a, b) for a, b in entry['regions']]))
        self.view.set_viewport_position(entry['viewport'], False)

    # --- Live filter highlight -------------------------------------------------

    def update_filter_highlight(self):
        """Highlight occurrences of the active filter within visible item names.

        Uses `add_regions` with a soft background style. Clears highlights when
        no filter is set. Safe to call after any view rewrite (refresh/expand).
        """
        key = 'dired_filter_hits'
        s = self.view.settings()
        directory_prefix, flt, ext = active_filter_query(s)
        if not flt and not ext:
            self.view.erase_regions(key)
            return

        regions = []
        # Extension highlight
        if ext:
            for r in self.view.find_by_selector('text.dired string.name.file.dired'):
                name = self.view.substr(r)
                if len(name) >= len(ext) and name.lower().endswith(ext):
                    start = r.b - len(ext)
                    regions.append(Region(start, r.b))
        # Name fuzzy highlight
        if flt:
            for r in (
                self.view.find_by_selector('text.dired string.name.file.dired')
                + self.view.find_by_selector('text.dired string.name.directory.dired')
            ):
                name = self.view.substr(r)
                if directory_prefix and self.view.indentation_level(r.a) < len(directory_prefix):
                    continue
                if pos := fuzzy_match(flt, name):
                    regions.extend(Region(r.a + p, r.a + p + 1) for p in pos)

        # Subtle when not actively typing in the filter input panel
        subtle_highlighting = not self.view.settings().get('dired_filter_live', False)
        if regions:
            # Use a standard region scope for visibility across themes
            self.view.add_regions(
                key,
                combine_adjacent_regions(sorted(regions)),
                scope="region.bluish",
                flags=(
                    64
                    | (
                        sublime.DRAW_SOLID_UNDERLINE | sublime.DRAW_NO_OUTLINE
                        if subtle_highlighting else
                        0
                    )
                    | sublime.RegionFlags.DRAW_NO_FILL
                    | sublime.RegionFlags.NO_UNDO
                ),
            )
        else:
            self.view.erase_regions(key)


def _format_status_items(view, kind, paths):
    if not paths:
        return ''
    size = status.cached_size(view, kind, paths)
    size_info = f'; {format_size_short(size)}' if size else ''
    return f', {kind}({len(paths)}{size_info})'


def format_size_short(num_bytes: int) -> str:
    """Return a compact human-readable size like '12kB' or '3MB'."""
    if num_bytes <= 0:
        return ''
    units = ['B', 'kB', 'MB', 'GB', 'TB', 'PB']
    size = float(num_bytes)
    unit = 0
    while size >= 1024.0 and unit < len(units) - 1:
        size /= 1024.0
        unit += 1
    return f'{int(size + 0.5)}{units[unit]}'


def empty_note(hidden: int) -> str:
    """Note for a directory without visible entries."""
    return f'{hidden} hidden' if hidden else 'empty'


def format_hidden_hint(hidden: list[EntryInfo]) -> str:
    """E.g. (4 files hidden - press H to show), or entries if mixed."""
    kinds = {e.is_dir for e in hidden}
    if len(kinds) > 1:
        what = 'entries'
    else:
        what = 'folder' if True in kinds else 'file'
        what += '' if len(hidden) == 1 else 's'
    return f'({len(hidden)} {what} hidden - press H to show)'


@lru_cache(maxsize=32)
def _compile_fnmatch(patterns: tuple[str, ...]):
    """Return one matcher for all patterns, as `fnmatch.fnmatch` would apply them.

    Call it with a normcased name.
    """
    if not patterns:
        return None
    regex = '|'.join(fnmatch.translate(os.path.normcase(p)) for p in patterns)
    return re.compile(regex).match


class FilterSnapshot:
    """Rows for one open filter panel. Only the focused panel retains rows."""

    def __init__(self):
        self.depth = 0
        self.focused = True
        self._trees = {}

    def walk(self, walkdir, root, expanded, directory_prefix):
        key = (root, directory_prefix, self.depth)
        if key in self._trees:
            return self._trees[key]
        result = walkdir(root, expanded=set(expanded), auto_expand=self.depth, directory_prefix=directory_prefix, transient=True)
        if self.focused and not result[1]:
            self._trees[key] = result
        return result

    def release(self):
        self.focused = False
        self.clear()

    def clear(self):
        self._trees.clear()


filter_snapshots: dict[int, FilterSnapshot] = {}


class DirectoryListings:
    """Share directory scans across views until invalidated or evicted."""

    def __init__(self):
        self._directories: OrderedDict[str, list[EntryInfo]] = OrderedDict()
        self._generation = 0
        self._lock = Lock()

    def read(self, path: str, *, fresh=False, transient=False) -> list[EntryInfo]:
        path = os.path.normpath(path) if path else ''  # preserve the drive-list sentinel
        if fresh:  # one-off completion/child discovery, not a change notification
            return _do_scandir(path)
        key = os.path.normcase(path)
        with self._lock:
            if key in self._directories:
                if not transient:
                    self._directories.move_to_end(key)
                return self._directories[key]
            generation = self._generation
        rows = _do_scandir(path)
        if not transient:
            with self._lock:
                # Don't publish a scan that raced with invalidation.
                if generation == self._generation:
                    self._directories[key] = rows
                    if len(self._directories) > 64:
                        self._directories.popitem(last=False)
        return rows

    def invalidate(self, path, *, subtree=False):
        key = os.path.normcase(os.path.normpath(path)) if path else ''
        with self._lock:
            self._generation += 1
            self._directories.pop(key, None)
            if subtree and key:
                prefix = os.path.join(key, '')
                for child in tuple(self._directories):
                    if child.startswith(prefix):
                        del self._directories[child]


listings = DirectoryListings()


def _is_link(entry: os.DirEntry, stat_res: os.stat_result | None) -> bool:
    '''Symlinks, plus junctions and mount points on Windows (not covered by
    is_symlink()).'''
    try:
        if entry.is_symlink():
            return True
    except OSError:
        pass
    return bool(NT and stat_res and stat_res.st_reparse_tag == stat.IO_REPARSE_TAG_MOUNT_POINT)


def _scan_flags(entry: os.DirEntry, is_directory: bool, stat_res: os.stat_result | None) -> int:
    '''File system flags only, because scans are shared across views.'''
    flags = FLAG_DIR if is_directory else 0
    if _is_link(entry, stat_res):
        flags |= FLAG_LINK
    if NT:
        attrs = getattr(stat_res, 'st_file_attributes', 0)
        if attrs & FILE_ATTRIBUTE_HIDDEN:  # the file system's part, patterns come in the filter
            flags |= FLAG_HIDDEN
        if attrs & FILE_ATTRIBUTE_SYSTEM:
            flags |= FLAG_SYSTEM
    return flags


def _do_scandir(path: str) -> list[EntryInfo]:
    if not path:
        return [
            EntryInfo(f"{drive}:", True, None, None, FLAG_DIR)
            for drive in 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
            if isdir(f"{drive}:")
        ]

    items: list[EntryInfo] = []
    with os.scandir(path) as iterator:
        for entry in iterator:
            name = entry.name
            try:
                stat_res = entry.stat(follow_symlinks=False)
            except OSError:
                stat_res = None

            try:
                is_directory = entry.is_dir()
            except OSError:
                is_directory = False

            is_directory = is_directory or is_windows_directory_link(stat_res)
            flags = _scan_flags(entry, is_directory, stat_res)
            size = stat_res.st_size if stat_res and not is_directory else None
            mtime = stat_res.st_mtime if stat_res else None
            items.append(EntryInfo(name, is_directory, size, mtime, flags))

    return items


def display_path(folder: str) -> str:
    """Abbreviate the home directory without changing the displayed name's case."""
    home = os.path.expanduser('~')
    if not directory_key(folder).startswith(directory_key(home)):
        return folder

    relative = os.path.relpath(folder, home)
    display = '~' if relative == os.curdir else join('~', relative)
    if folder.endswith((os.sep, os.altsep or os.sep)):
        display += folder[-1]
    return display


def combine_adjacent_regions(regions: Iterable[sublime.Region]) -> list[sublime.Region]:
    prev = None
    rv = []
    for r in regions:
        if prev is None or prev.b != r.a:
            rv.append(r)
            prev = r
        else:
            prev.b = r.b
    return rv


def filter_entries(
    entries: list[ListingItem], term: str, extension: str, *, first_match_depth: int
) -> tuple[list[ListingItem], ListingItem | None]:
    """Return visible rows and the first direct match (not a context-only ancestor)."""
    if not first_match_depth and not term and not extension:
        return entries, None

    kept: list[ListingItem] = []
    first_match = None
    for e in reversed(entries):
        if (e.depth >= first_match_depth
                and (not extension or not e.is_dir and os.path.splitext(e.name)[1].lower() == extension)
                and (not term or fuzzy_match(term, e.name))):
            first_match = e
            kept.append(e)
        elif e.is_dir and kept and kept[-1].full_path.startswith(e.full_path):
            kept.append(e)
    kept.reverse()
    return kept, first_match


def active_filter_query(settings) -> tuple[tuple[str, ...], str, str]:
    if not settings.get('dired_filter_enabled', True):
        return (), '', ''
    directory_prefix, term = split_filter_query(settings.get('dired_filter') or '')
    return directory_prefix, term, settings.get('dired_filter_extension', '').lower()


def split_filter_query(query: str) -> tuple[tuple[str, ...], str]:
    """Split a root-relative directory prefix from the fuzzy basename term."""
    *dirs, term = query.strip().replace(os.sep, '/').split('/')
    return tuple(os.path.normcase(d) for d in dirs), term


@lru_cache(maxsize=8192)
def fuzzy_match(term: str, text: str) -> tuple[int, ...]:
    """Return highlight indices, preferring adjacency, then the rightmost boundary."""
    if not term or len(term) > len(text):
        return ()
    if '\n' in text:
        # A regex gap can't consume past a newline with `.*`.
        match = _fuzzy_pattern(term).search(text)
        return tuple(match.start(i) for i in range(1, len(term) + 1)) if match else ()

    term, ascii_term, positions = _prepare_fuzzy_term(term)
    folded = text.lower() if text.isascii() else text.translate(_FUZZY_ASCII_FOLD)
    if ascii_term and (term[0] not in folded or term[-1] not in folded):
        return ()
    if term[0] != '.' and folded.startswith(term):
        return tuple(range(len(term)))

    if term[0] == '.' and folded.endswith(term):
        # An exact suffix is already the rightmost possible start.
        return tuple(range(len(text) - len(term), len(text)))

    layers: list[dict[int, int]] = []
    suffix: dict[int, int] = {}
    boundary = -1
    for ch, find_positions in positions:
        links: dict[int, int] = {}
        next_boundary = -1
        for pos in find_positions(ch, folded):
            if not layers or pos + 1 in suffix or pos < boundary:
                links[pos] = pos + 1 if pos + 1 in suffix else boundary
                if pos:
                    prev = text[pos - 1]
                    if not (prev.isalnum() or prev == '_'):
                        next_boundary = pos
        if not links:
            return ()
        layers.append(links)
        suffix, boundary = links, next_boundary

    # A leading dot prefers the last viable start (extension search). Otherwise
    # try offset zero, then a boundary, then the leftmost interior match.
    if term[0] == '.':
        pos = max(suffix)
    elif 0 in suffix:
        pos = 0
    else:
        pos = boundary if boundary != -1 else min(suffix)
    indices = []
    for links in reversed(layers):
        indices.append(pos)
        pos = links[pos]
    return tuple(indices)


# IGNORECASE equates these four non-ASCII letters to ASCII ones. Fold only
# these classes, one code point at a time, so filename offsets never move.
_FUZZY_ASCII_FOLD = str.maketrans(
    'ABCDEFGHIJKLMNOPQRSTUVWXYZ' + 'İıſK',
    'abcdefghijklmnopqrstuvwxyz' + 'iisk',
)


@lru_cache(maxsize=128)
def _prepare_fuzzy_term(term: str):
    """Choose each character's search once, not once per filename."""
    if term.isascii():
        term = term.lower()
        ascii_term = True
    else:
        term = term.translate(_FUZZY_ASCII_FOLD)
        ascii_term = term.isascii()  # e.g. K folds to k
    return term, ascii_term, tuple(
        (ch, _literal_positions if ascii_term or ch.isascii() else _ignorecase_positions)
        # Work backwards: each entry points to the preferred *completable* suffix.
        # Only the rightmost viable boundary matters if adjacency fails.
        for ch in reversed(term)
    )


def _literal_positions(ch: str, folded: str) -> Iterable[int]:
    pos = folded.find(ch)
    while pos != -1:
        yield pos
        pos = folded.find(ch, pos + 1)


def _ignorecase_positions(ch: str, folded: str) -> Iterable[int]:
    for match in re.finditer(re.escape(ch), folded, re.IGNORECASE):
        yield match.start()


@lru_cache(maxsize=128)
def _fuzzy_pattern(term: str) -> re.Pattern:
    gap = r'(?:.*\W)??'
    prefix = '.*' if term.startswith('.') else gap
    return re.compile(prefix + gap.join(f'({re.escape(ch)})' for ch in term), re.IGNORECASE)


def get_index(view: sublime.View) -> list[str]:
    return _get_index(view.id(), view.change_count())


@lru_cache(maxsize=16)
def _get_index(vid: sublime.ViewId, cc: int) -> list[str]:
    view = sublime.View(vid)
    index: list[str] = view.settings().get('dired_index', [])
    if not index:
        sublime.error_message(
            'FileBrowser:\n\n"dired_index" is empty,\n'
            'that shouldn’t happen ever, there is some bug.'
        )
    return index


def selected_paths(
    view: sublime.View,
    index: list[str],
    *,
    parent: bool = True,
    full: bool = False
) -> list[str]:
    """Return selected item paths from the given view/index."""
    path = view.settings().get('dired_path')
    if path == 'ThisPC\\':
        path = ''
    line_regions = flatten(view.lines(r) for r in view.sel())
    selected_rows = (view.rowcol(r.a)[0] for r in line_regions)
    len_index = len(index)
    selected_names = (
        item if full else item.replace(path, '', 1)
        for row in selected_rows
        if 0 <= row < len_index
        if (item := index[row])
        if parent or item != PARENT_SYM
    )
    return list(selected_names)


HistoryEntry: TypeAlias = dict


def build_history_entry(view: sublime.View) -> HistoryEntry:
    """Build a history entry for the given dired view."""
    index = get_index(view)
    return {
        'path': view.settings().get('dired_path'),
        'project_root': view.settings().get('dired_project_root'),
        'expanded': view.settings().get('dired_expanded_paths', []),
        'selection': selected_paths(view, index, parent=False, full=False),
        'regions': [(r.a, r.b) for r in view.sel()],
        'viewport': view.viewport_position(),
    }


def history_push(view: sublime.View):
    settings = view.settings()
    entry = build_history_entry(view)
    history: list[HistoryEntry] = settings.get('dired_history', [])
    cursor = settings.get('dired_history_cursor', 0)
    history = history[:cursor] + [entry]
    cursor = len(history)
    settings.set('dired_history', history)
    settings.set('dired_history_cursor', cursor)
    return history, cursor


def history_replace(view: sublime.View):
    settings = view.settings()
    entry = build_history_entry(view)
    history = settings.get('dired_history')
    cursor = settings.get('dired_history_cursor')
    if history is None:
        raise RuntimeError("history_replace called before any `history` is recorded")
    if cursor is None:
        raise RuntimeError("history_replace called before `history_cursor` is initialized")

    history = history[:cursor] + [entry] + history[cursor + 1:]
    settings.set('dired_history', history)
    return history
