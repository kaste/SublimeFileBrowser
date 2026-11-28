# coding: utf8

'''This module contains all commands for operations with files:
    create, delete, rename, copy, and move
'''
from __future__ import annotations

import os
import re
import shutil
import itertools
import threading
from collections import defaultdict
from os.path import basename, dirname, isdir, isfile, exists, join

import sublime
from sublime import Region
from sublime_plugin import EventListener, TextCommand

from .common import (
    DiredBaseCommand, display_path_separator, relative_path, emit_event,
    NT, PARENT_SYM, RENAME_SYNTAX)
from .lib.rename import (
    RenameMove, no_replace_rename_available, plan_renames, rename_no_replace)
from . import prompt
from .busy_spinner import busy_indicator

if NT:
    import ctypes
    from ctypes import wintypes
    from Default.send2trash.plat_win import SHFILEOPSTRUCTW
    from .lib.windows_clipboard import (
        ClipboardBusyError,
        clear_file_clipboard,
        clear_our_file_clipboard,
        get_file_clipboard,
        set_file_clipboard,
    )

# Line structure, kept apart from the upstream imports above.
from .common import split_line, visible_rowcol, visible_text


class dired_create(TextCommand, DiredBaseCommand):
    def run(self, edit, which=None):
        assert which in ('file', 'directory'), "which: " + which
        emit_event('ignore_view', self.view.id())
        self.load_index()
        rel_path   = relative_path(self.get_selected(parent=False) or '')

        self.which = which
        self.refresh = True
        pv = self.view.window().show_input_panel(
            which.capitalize() + ':', rel_path, self.on_done, None, None)
        pv.run_command('move_to', {'to': 'eol', 'extend': False})
        pv.settings().set('dired_create', True)
        pv.settings().set('which', which)
        pv.settings().set('dired_path', self.path)

    def on_done(self, value):
        value = value.strip()
        if not value:
            return False

        fqn = join(self.path, value)
        if exists(fqn):
            sublime.error_message('{0} already exists'.format(fqn))
            return False

        if self.which == 'directory':
            os.makedirs(fqn)
        else:
            with open(fqn, 'wb'):
                pass
        if self.refresh:  # user press enter
            emit_event('watch_view', self.view.id())
            self.view.run_command('dired_rescan', {'goto': fqn})

        # user press ctrl+enter, no refresh
        return fqn


class dired_create_and_open(dired_create):
    '''Being called with ctrl+enter while user is in Create prompt
    So self.view is prompt view
    '''
    def run(self, edit):
        self.which = self.view.settings().get('which', '')
        if not self.which:
            return sublime.error_message('oops, does not work!')

        self.refresh = False
        value = self.view.substr(Region(0, self.view.size()))
        fqn = self.on_done(value)
        if not fqn:
            return sublime.status_message('oops, does not work!')

        sublime.active_window().run_command('hide_panel', {'cancel': True})

        dired_view = sublime.active_window().active_view()
        if dired_view.settings().has('dired_path'):
            self.refresh = True
        if self.which == 'directory':
            dired_view.settings().set('dired_path', fqn + os.sep)
        else:
            sublime.active_window().open_file(fqn)
        if self.refresh:
            emit_event('watch_view', dired_view.id())
            dired_view.run_command('dired_rescan', {'goto': fqn})


class dired_delete(TextCommand, DiredBaseCommand):
    '''Send the marked or selected items to the trash'''
    def run(self, edit):
        view = self.view
        window = view.window()
        assert window

        self.load_index()
        files = self.get_marked() or self.get_selected(parent=False)
        if not files:
            return sublime.status_message('Nothing selected')

        if len(files) == 1:
            msg = "Delete {0}?".format(files[0])
        else:
            msg = "Delete {0} items?".format(len(files))

        if (
            view.settings().get('dired_confirm_deletions', True)
            and not sublime.ok_cancel_dialog(msg)
        ):
            return

        emit_event('ignore_view', view.id())

        files_, directories_ = [], []
        for filename in files:
            fqn = join(self.path, filename)
            (directories_ if isdir(fqn) else files_).append(fqn)

        if files_:
            window.run_command("delete_file", {"files": files_, "prompt": False})
        if directories_:
            window.run_command("delete_folder", {"dirs": directories_, "prompt": False})

        emit_event('watch_view', view.id())
        view.run_command('dired_rescan')


class dired_rename(TextCommand, DiredBaseCommand):
    def run_(self, edit_token, args):
        super().run_(edit_token, args)
        # The entry rewrite only reaches undo history when its edit finishes.
        if self.view.settings().get('dired_rename_mode'):
            self.view.clear_undo_stack()

    def run(self, edit):
        if not self.filecount():
            return sublime.status_message('Directory seems empty, nothing could be renamed')
        if not no_replace_rename_available():
            # Say so now, not after the user has typed the new names.
            return sublime.error_message(
                'FileBrowser Rename needs a rename that never replaces an entry, '
                'and this system offers none. Use another file manager.')

        root = self.get_path()
        view = self.view
        selections = [(visible_rowcol(view, r.a), visible_rowcol(view, r.b)) for r in view.sel()]
        index = self.get_all()
        lines = view.substr(Region(0, view.size())).split('\n')
        if len(index) != len(lines):
            return sublime.error_message('Listing lines do not match the index')

        # A backslash is legal filename text on POSIX, not an editable separator.
        dir_sep = display_path_separator(view.settings()) if NT else os.sep
        entries = []
        name_points = []  # (row, column) where each entry's name starts
        for row, entry in enumerate(index):
            if not entry or entry == PARENT_SYM:
                continue
            entries.append(entry)
            line = view.line(view.text_point(row, 0))
            # Rename rows keep only the visible indent and icon of the listing.
            prefix = visible_text(view.substr(Region(line.a, self._get_name_point(line))))
            name_points.append((row, len(prefix)))
            lines[row] = prefix + listed_name(entry)
            if entry.endswith(os.sep):
                lines[row] += dir_sep

        emit_event('ignore_view', view.id())
        # The edits only make sense against this listing; see `read_edits`.
        view.settings().set('rename', {'root': root, 'entries': entries})
        view.settings().set('dired_rename_mode', True)
        view.set_read_only(False)
        view.assign_syntax(RENAME_SYNTAX)
        view.replace(edit, Region(0, view.size()), '\n'.join(lines))
        self.set_ui_in_rename_mode(edit)
        # Rows can move with their text, e.g. by swapping lines. A region
        # per name keeps track of which entry a row shows.
        for key, (row, column) in enumerate(name_points):
            start = view.text_point(row, column)
            view.add_regions(entry_key(key), [Region(start, view.line(start).b)],
                             flags=sublime.HIDDEN)
        view.sel().clear()
        for start, end in selections:
            # Browse rows are longer: a column in their stats may not exist here.
            view.sel().add(Region(view.text_point(*start, clamp_column=True),
                                  view.text_point(*end, clamp_column=True)))
        protect_rename_layout(view)

        self.view.set_status(
            "__FileBrowser__",
            "[enter: Apply changes, escape: Discard changes]"
            + (
                ' ¡¡¡DO NOT RENAME DISKS!!! you can rename their children though'
                if not root else ''
            )
        )


class dired_rename_cancel(TextCommand, DiredBaseCommand):
    """Cancel rename mode"""
    def run(self, edit):
        leave_rename_mode(self.view)
        self.view.run_command('dired_refresh')


class dired_rename_commit(TextCommand, DiredBaseCommand):
    def run(self, edit):
        if not self.view.settings().has('rename'):
            self.view.run_command('dired_rename_cancel')
            return

        root = self.get_path()
        try:
            before, after, expanded = self.read_edits()
        except EditRefused as error:
            return sublime.error_message(str(error))

        try:
            moves = plan_renames(root, before, after)
        except (ValueError, OSError) as error:
            return sublime.error_message(f'FileBrowser Rename: {error}')

        done, error = apply_moves(moves)
        if error and not done:
            return sublime.error_message(error)  # Keep the edits to correct.
        if error:
            sublime.error_message(
                f'{error}\n\nStopped after {done} completed moves. '
                'Review the console for their paths before continuing.')
            expanded = []

        if not moves:
            sublime.status_message('Exit rename mode, no changes')
        leave_rename_mode(self.view)
        to_expand = [join(root, directory) + os.sep for directory in expanded]
        self.view.run_command('dired_rescan', {'to_expand': to_expand})

    def read_edits(self) -> tuple[list[str], list[str], list[str]]:
        """Return the relative paths before and after the edits.

        The third list holds the final relative paths of expanded directories.
        """
        snapshot = self.view.settings().get('rename')
        self.load_index()
        root = self.get_path()
        entries = [entry for entry in self.index if entry and entry != PARENT_SYM]
        if snapshot != {'root': root, 'entries': entries}:
            raise EditRefused(
                'The listing changed during Rename mode.\n\n'
                'Press Escape to discard the edits and start again.')

        before = [entry[len(root):] for entry in entries]
        if self.view.rowcol(self.view.size())[0] + 1 != len(self.index):
            raise EditRefused('You cannot add or remove lines')
        rows = self.entry_rows(len(entries))

        after = []
        expanded = {}  # Original relative directory -> final expanded directory.
        for entry, old, row in zip(entries, before, rows):
            name, is_expanded = self.edited_name(row, entry)
            old = old.rstrip(os.sep)
            drive_root = not basename(old)
            new = name if drive_root else join(dirname(old), name)
            if entry.endswith(os.sep):
                new += os.sep
            if is_expanded:
                # Parents precede children in the index. Disk operations
                # still need the old parent until its children are renamed.
                parent = dirname(old)
                expanded[old] = join(expanded.get(parent, parent), name)
            after.append(new)

        return before, after, list(expanded.values())

    def entry_rows(self, count: int) -> list[int]:
        """Return the row of each entry, in listing order, found by its region.

        Rows may be reordered within a folder, not moved to another one.
        """
        rows = []
        for key in range(count):
            regions = self.view.get_regions(entry_key(key))
            if not regions:
                raise EditRefused(
                    'Lost track of the edited rows.\n\n'
                    'Press Escape to discard the edits and start again.')
            rows.append(self.view.rowcol(regions[0].a)[0])
        if len(set(rows)) != len(rows):
            raise EditRefused('You cannot add or remove lines')

        indents = [self.indent(row) for row in rows]
        listed = range(count)
        shown = sorted(listed, key=rows.__getitem__)
        if tree_parents(listed, indents) != tree_parents(shown, indents):
            raise EditRefused('You cannot move an entry to another folder')
        return rows

    def indent(self, row: int) -> int:
        text = self.view.substr(self.view.line(self.view.text_point(row, 0)))
        return len(text) - len(text.lstrip(' \t'))

    def edited_name(self, row: int, entry: str) -> tuple[str, bool]:
        """Return the name typed for `entry` and whether it is expanded."""
        point = self.view.text_point(row, 0)
        line = self.view.line(point)
        kind = 'directory' if entry.endswith(os.sep) else 'file'
        if not self.view.match_selector(point, 'dired.item.' + kind):
            raise EditRefused('Keep the entry icon before the name')

        start = self._get_name_point(line)
        name = self.view.substr(Region(start, line.b))
        if kind == 'directory' and name.endswith(('/', os.sep)):
            name = name[:-1]

        if name_problem(entry, name):
            raise EditRefused('You cannot rename a disk' if is_drive(entry)
                              else 'Enter a single file or directory name')

        return name, kind == 'directory' and self.view.substr(start - 2) == '▾'


class EditRefused(Exception):
    """The Rename buffer cannot be read as a set of new names."""


def leave_rename_mode(view: sublime.View) -> None:
    settings = view.settings()
    for key in range(len((settings.get('rename') or {}).get('entries', []))):
        view.erase_regions(entry_key(key))
    view.erase_regions(CHANGED_NAMES)
    view.erase_regions(REFUSED_ROWS)
    settings.erase('rename')
    settings.set('dired_rename_mode', False)
    emit_event('watch_view', view.id())


def entry_key(key: int) -> str:
    return f'dired_rename_{key}'


def listed_name(entry: str) -> str:
    stem = entry.rstrip(os.sep)
    return basename(stem) or stem  # A drive keeps its full name, e.g. C:


def is_drive(entry: str) -> bool:
    return not basename(entry.rstrip(os.sep))


def name_problem(entry: str, name: str) -> str:
    """Say why `name` cannot replace the name of `entry`, if it cannot."""
    if is_drive(entry):
        return '' if name == entry.rstrip(os.sep) else 'a disk keeps its name'
    if not name:
        return 'empty name'
    if name in ('.', '..') or '\0' in name or basename(name) != name:
        return 'not a single name'
    return ''


def tree_parents(order, indents) -> dict[int, int | None]:
    """Map each entry to the one it is nested under when shown in `order`."""
    parents = {}
    stack: list[int] = []
    for key in order:
        while stack and indents[stack[-1]] >= indents[key]:
            stack.pop()
        parents[key] = stack[-1] if stack else None
        stack.append(key)
    return parents


def apply_moves(moves: list[RenameMove]) -> tuple[int, str]:
    """Run `moves` in order. Return how many completed and why it stopped."""
    for count, (source, target, editor_parent) in enumerate(moves):
        try:
            rename_no_replace(source, target)
        except OSError as error:
            return count, f'Could not rename {source} → {target}:\n{error}'
        print(f'FileBrowser rename: {source} → {target}')
        retarget(join(editor_parent, basename(source)),
                 join(editor_parent, basename(target)))
    return len(moves), ''


def retarget(a: str, b: str) -> None:
    """Point every open buffer at or below path `a` to the same place in `b`."""
    a, b = a.rstrip(os.sep), b.rstrip(os.sep)
    old = os.path.normcase(a)
    for window in sublime.windows():
        for view in window.views(include_transient=True):
            name = view.file_name()
            if not name:
                continue
            key = os.path.normcase(name)
            if key == old or key.startswith(old + os.sep):
                view.retarget(b + name[len(a):])


class DiredRenameLayout(EventListener):
    def on_selection_modified(self, view):
        if view.settings().get('dired_rename_mode'):
            protect_rename_layout(view)

    def on_modified(self, view):
        if view.settings().get('dired_rename_mode'):
            mark_edits(view)


def mark_edits(view: sublime.View) -> None:
    """Outline each edited name, and annotate each row commit would refuse."""
    entries = (view.settings().get('rename') or {}).get('entries', [])
    names = shown_names(view, entries)
    changed = [
        name
        for key, (name, typed) in names.items()
        if typed != listed_name(entries[key])
    ]
    # An emptied name is drawn as a bar.
    view.add_regions(CHANGED_NAMES, changed, scope='dired.renamed',
                     flags=sublime.DRAW_NO_FILL | sublime.DRAW_EMPTY)

    # A blank annotation draws just a bar at the right edge; the reasons
    # stay unsaid for now.
    refused = refused_rows(view, entries, names)
    style = view.style_for_scope('dired.renamed')
    view.add_regions(
        REFUSED_ROWS, [name for name, _ in refused], scope='dired.renamed',
        flags=sublime.DRAW_NO_FILL | sublime.DRAW_NO_OUTLINE,
        annotations=['&nbsp;'] * len(refused),
        annotation_color=style.get('background') or style['foreground'])


CHANGED_NAMES = 'dired_rename_changed_names'
REFUSED_ROWS = 'dired_rename_refused_rows'


def shown_names(view: sublime.View, entries: list[str]) -> dict[int, tuple[Region, str]]:
    """Map each entry key to its name region and the name typed there.

    Leaves out entries whose row commit cannot find or read; it says so.
    """
    names = {}
    for key, entry in enumerate(entries):
        anchor = view.get_regions(entry_key(key))
        if not anchor:
            continue
        line = view.line(anchor[0].a)
        prefix = RENAME_ROW_PREFIX.match(view.substr(line))
        if not prefix:
            continue

        name = Region(line.a + prefix.end(), line.b)
        typed = view.substr(name)
        if entry.endswith(os.sep) and typed.endswith(('/', os.sep)):
            typed = typed[:-1]
        names[key] = name, typed
    return names


def refused_rows(
    view: sublime.View, entries: list[str], names: dict[int, tuple[Region, str]]
) -> list[tuple[Region, str]]:
    """Return the name of each row commit would refuse, with the reason."""
    reasons = {
        key: problem
        for key, (_, typed) in names.items()
        if (problem := name_problem(entries[key], typed))
    }

    def refuse(keys, reason):
        for key in keys:
            reasons.setdefault(key, reason)

    # A cut row's anchor collapses into the row that follows.
    by_row = defaultdict(list)
    for key, (name, _) in names.items():
        by_row[name.a].append(key)
    refuse((key for keys in by_row.values() if len(keys) > 1 for key in keys),
           'a row was cut here')

    by_name = defaultdict(list)
    for key, (_, typed) in names.items():
        parent = dirname(entries[key].rstrip(os.sep))
        by_name[parent, os.path.normcase(typed)].append(key)
    refuse((key for keys in by_name.values() if len(keys) > 1 for key in keys),
           'duplicate name')

    indents = {key: name.a - view.line(name.a).a - 2 for key, (name, _) in names.items()}
    listed = tree_parents(sorted(names), indents)
    shown = tree_parents(sorted(names, key=lambda key: names[key][0].a), indents)
    refuse((key for key in names if listed[key] != shown[key]),
           'moved to another folder')

    # Rows sharing a line show one reason; annotations follow region order.
    rows = {names[key][0].a: (names[key][0], reason) for key, reason in reasons.items()}
    return [rows[point] for point in sorted(rows)]


def protect_rename_layout(view: sublime.View) -> None:
    """Allow edits only when every selection lies within a single name.

    Headings, indents and icons stay as they are; so do line breaks.
    """
    view.set_read_only(not all(within_name(view, region) for region in view.sel()))


def within_name(view: sublime.View, region: Region) -> bool:
    line = view.line(region.begin())
    prefix = RENAME_ROW_PREFIX.match(view.substr(line))
    return bool(prefix) and line.a + prefix.end() <= region.begin() <= region.end() <= line.b


RENAME_ROW_PREFIX = re.compile(r'[ \t]*[▸▾≡] ')


class dired_copy_files(TextCommand, DiredBaseCommand):
    '''Store filename(s) in settings, when user copy or cut'''
    def run(self, edit, cut=False):
        self.load_index()
        marked = self.get_marked(full=True)
        used_marked = bool(marked)
        filenames = marked or self.get_selected(parent=False, full=True)
        if not filenames:
            return sublime.status_message('Nothing chosen')
        settings  = sublime.load_settings('dired.sublime-settings')
        copy_list = settings.get('dired_to_copy', [])
        cut_list  = settings.get('dired_to_move', [])
        # The latest action wins when an item was already queued for the
        # opposite operation.
        if cut:
            copy_list = [f for f in copy_list if f not in filenames]
            cut_list.extend(f for f in filenames if f not in cut_list)
        else:
            cut_list = [f for f in cut_list if f not in filenames]
            copy_list.extend(f for f in filenames if f not in copy_list)
        cut_list = list(dict.fromkeys(cut_list))
        copy_list = list(dict.fromkeys(copy_list))
        settings.set('dired_to_move', cut_list)
        settings.set('dired_to_copy', copy_list)
        sublime.save_settings('dired.sublime-settings')

        if NT:
            try:
                set_file_clipboard(filenames, cut=cut)
            except OSError as error:
                print('FileBrowser: could not set Windows clipboard:', error)
                sublime.status_message(
                    'Files queued in FileBrowser, but Windows clipboard is busy'
                )

        # Highlight items currently in the internal clipboard (copied/cut)
        self.refresh_clipboard_highlights(copied=copy_list, cut=cut_list)

        # If marks were used, clear all marks (same effect as pressing 'u')
        if used_marked:
            self.view.settings().set('dired_marked_paths', [])
            self.refresh_mark_highlights()

        # If there are multiple selections, collapse to the last one first
        if not used_marked:
            sels = list(self.view.sel())
            if len(sels) > 1:
                last = sels[-1]
                line = self.view.line(last.a)
                name_point = self._get_name_point(line)
                self.view.sel().clear()
                self.view.sel().add(Region(name_point, name_point))

        # Move selection to the next item only when copying a single current item
        if not used_marked:
            try:
                self.view.run_command('dired_next_line', {"forward": True})
            except Exception:
                pass

        # Update status bar to reflect current clipboard and mark counts
        self.update_status()


class dired_paste_files(TextCommand, DiredBaseCommand):
    '''Init file operation(s) for stored names in settings, when user paste'''
    def run(self, edit):
        sources = _get_paste_sources(self.view.settings())
        if sources is None:
            return
        sources_move, sources_copy, clipboard_sequence = sources
        if not (sources_move or sources_copy):
            return sublime.status_message('Nothing to paste')

        self.load_index()
        selected = self.get_selected(parent=False, full=True)
        if not selected:
            destination = self.get_path()
        elif (
            (selection := selected[0])
            and selection.endswith(os.sep)
            and not is_directory_expanded(self.view)
        ):
            destination = os.path.dirname(selection.rstrip(os.sep)) + os.sep
        else:
            destination = os.path.dirname(selected[0]) + os.sep

        emit_event('ignore_view', self.view.id())
        if NT:
            return call_SHFileOperationW(
                self.view,
                sources_move,
                sources_copy,
                destination,
                clipboard_sequence,
            )
        else:
            return call_SystemAgnosticFileOperation(
                self.view, sources_move, sources_copy, destination)


def is_directory_expanded(view):
    line_region = view.line(view.sel()[0].a)
    parts = split_line(view.substr(line_region))
    return bool(parts) and parts[0][2].strip() == '▾'


class dired_paste_files_to(TextCommand, DiredBaseCommand):
    '''Init prompt for path where to paste, then init file ops.'''
    def run(self, edit):
        self.load_index()
        sources = _get_paste_sources(self.view.settings())
        if sources is None:
            return
        sources_move, sources_copy, clipboard_sequence = sources
        sources_copy = (
            sources_copy
            or self.get_marked(full=True)
            or self.get_selected(parent=False, full=True)
        )

        mitems = len(sources_move)
        citems = len(sources_copy)
        if not (mitems or citems):
            return sublime.status_message('Nothing to paste')

        both = mitems and citems
        msg = '%s%s to:' % (('Move %d' % mitems) if mitems else '',
                            ('%sopy %d' % (' and c' if both else 'C', citems)) if citems else '')
        path = self.get_path()
        window = self.view.window() or sublime.active_window()
        emit_event('ignore_view', self.view.id())
        self.clipboard_sequence = clipboard_sequence
        prompt.start(msg, window, path, self.initfo, sources_move, sources_copy)

    def initfo(self, destination, move, copy):
        if NT:
            return call_SHFileOperationW(
                self.view,
                move,
                copy,
                destination,
                self.clipboard_sequence,
            )
        else:
            return call_SystemAgnosticFileOperation(self.view, move, copy, destination)


def _get_paste_sources(settings):
    sources_move = settings.get('dired_to_move', [])
    sources_copy = settings.get('dired_to_copy', [])
    if not NT:
        return sources_move, sources_copy, None

    try:
        clipboard = get_file_clipboard()
    except ClipboardBusyError:
        sublime.status_message('Windows clipboard is busy; try pasting again')
        return None
    except OSError as error:
        print('FileBrowser: could not read Windows clipboard:', error)
        sublime.status_message('Could not read the Windows clipboard')
        return None

    if clipboard and (
        not clipboard.is_ours or not (sources_move or sources_copy)
    ):
        if clipboard.cut:
            return clipboard.paths, [], clipboard.sequence_number
        return [], clipboard.paths, None
    return sources_move, sources_copy, None


class dired_clear(TextCommand):
    '''Unmark all items and empty the copy/cut list'''
    def run(self, edit):
        self.view.run_command('dired_mark', {'mark': False, 'markall': True})
        self.view.run_command('dired_clear_copy_cut_list')


class dired_clear_copy_cut_list(TextCommand, DiredBaseCommand):
    def run(self, edit, clear_system=True):
        sublime.load_settings('dired.sublime-settings').set('dired_to_move', [])
        sublime.load_settings('dired.sublime-settings').set('dired_to_copy', [])
        sublime.save_settings('dired.sublime-settings')
        if NT and clear_system:
            clear_our_file_clipboard(sublime.set_timeout_async)
        # Also clear visual highlights for copied/cut items
        self.refresh_clipboard_highlights(copied=[], cut=[])
        self.view.run_command('dired_rescan')


def _dups(sources_copy, destination):
    '''return list of files that should be duplicated silently'''
    return [
        p
        for p in sources_copy
        if os.path.split(p.rstrip(os.sep))[0] == destination.rstrip(os.sep)
    ]


class call_SHFileOperationW(object):
    '''call Windows API for file operations'''
    def __init__(
        self,
        view,
        sources_move,
        sources_copy,
        destination,
        clipboard_sequence=None,
    ):
        self.view = view
        self.clipboard_sequence = clipboard_sequence
        if sources_move:
            self.shfow_m_thread = threading.Thread(
                target=self.caller, args=(1, sources_move, destination))
            self.shfow_m_thread.start()
        if sources_copy:
            # if user paste files in the same folder where they are then
            # it shall duplicate these files w/o asking anything
            dups = _dups(sources_copy, destination)
            if dups:
                self.shfow_d_thread = threading.Thread(
                    target=self.caller, args=(2, dups, destination, True))
                self.shfow_d_thread.start()
                sources_copy = [p for p in sources_copy if p not in dups]
                if sources_copy:
                    self.shfow_c_thread = threading.Thread(
                        target=self.caller, args=(2, sources_copy, destination))
                    self.shfow_c_thread.start()
            else:
                self.shfow_c_thread = threading.Thread(
                    target=self.caller, args=(2, sources_copy, destination))
                self.shfow_c_thread.start()

    def caller(self, mode, sources, destination, duplicate=False):
        '''mode is int: 1 (move), 2 (copy)'''

        fFlags = 8 if duplicate else 0  # FOF_RENAMEONCOLLISION

        SHFileOperationW = ctypes.windll.shell32.SHFileOperationW
        SHFileOperationW.argtypes = [ctypes.POINTER(SHFILEOPSTRUCTW)]
        pFrom = '\x00'.join(sources) + '\x00'
        pTo   = ('%s\x00' % destination) if destination else None
        wf = ctypes.WINFUNCTYPE(wintypes.HWND)
        get_hwnd = wf(ctypes.windll.user32.GetForegroundWindow)
        args  = SHFILEOPSTRUCTW(
            hwnd   = get_hwnd(),
            wFunc  = wintypes.UINT(mode),
            pFrom  = wintypes.LPCWSTR(pFrom),
            pTo    = wintypes.LPCWSTR(pTo),
            fFlags = fFlags,
            fAnyOperationsAborted = wintypes.BOOL()
        )
        with busy_indicator(
            self.view,
            status_key="__0FileBrowser__",
            start_after=1.0,
        ):
            out = SHFileOperationW(ctypes.byref(args))

        sublime.set_timeout(
            lambda: emit_event('watch_view', self.view.id()), 1)
        if not out and destination and not args.fAnyOperationsAborted:
            sublime.set_timeout(
                lambda: self.view.run_command(
                    'dired_clear_copy_cut_list', {'clear_system': False}
                ),
                1,
            )
            if mode == 1:
                if self.clipboard_sequence is not None:
                    try:
                        clear_file_clipboard(self.clipboard_sequence)
                    except OSError as error:
                        print('FileBrowser: could not clear Windows clipboard:', error)
                for s in sources:
                    retarget(s, join(destination, basename(s)))
        else:  # probably user cancel op., or sth went wrong; keep settings
            sublime.set_timeout(lambda: self.view.run_command('dired_rescan'), 1)


class call_SystemAgnosticFileOperation(object):
    '''file operations using Python standard library'''
    def __init__(self, view, sources_move, sources_copy, destination):
        self.view    = view
        self.window  = view.window()
        self.threads = []
        self.errors  = {}

        if sources_move:
            self.caller('move', sources_move, destination)
        if sources_copy:
            # if user paste files in the same folder where they are then
            # it shall duplicate these files w/o asking anything
            dups = _dups(sources_copy, destination)
            if dups:
                self.caller('dup', dups, destination)
                sources_copy = [p for p in sources_copy if p not in dups]
                if sources_copy:
                    self.caller('copy', sources_copy, destination)
            else:
                self.caller('copy', sources_copy, destination)

        self.check_errors()
        self.start_threads()

    def check_errors(self):
        msg = (
            'FileBrowser:\n\n'
            'Some files exist already, Cancel to skip all, OK to overwrite or rename.\n\n'
            '\t{0}'.format('\n\t'.join(self.errors.keys()))
        )
        self.actions = [['Overwrite', 'Folder cannot be overwritten'],
                        ['Duplicate', 'Item will be renamed automatically']]
        if self.errors and sublime.ok_cancel_dialog(msg):
            self.show_quick_panel()

    def start_threads(self):
        if self.threads:
            for t in self.threads:
                t.start()
            self.progress_bar(self.threads)

    def show_quick_panel(self):
        '''dialog asks if user would like to duplicate, overwrite, or skip item'''
        t, f    = self.errors.popitem()
        options = self.actions + [['from %s' % f, 'Skip'], ['to   %s' % t, 'Skip']]
        done    = lambda i: self.user_input(i, f, t)
        sublime.set_timeout(
            lambda: self.window.show_quick_panel(options, done, sublime.MONOSPACE_FONT),
            10
        )
        return

    def user_input(self, i, name, new_name):
        if i == 0:
            self._setup('overwrite', name, new_name)
        if i == 1:
            self.duplicate(name, new_name)
        if self.errors:
            self.show_quick_panel()
        else:
            self.start_threads()

    def caller(self, mode, sources, destination):
        for fqn in sources:
            new_name = join(destination, basename(fqn.rstrip(os.sep)))
            if mode == 'dup':
                self.duplicate(fqn, new_name)
            else:
                self._setup(mode, fqn, new_name)

    def duplicate(self, name, new_name):
        new_name = self.generic_nn(new_name)
        self._setup_copy(name, new_name, False)

    def _setup(self, mode, original, new_name):
        '''mode can be "move", "copy", "overwrite"'''
        if mode == 'move' and original != dirname(new_name):
            return self._setup_move(original, new_name)
        overwrite = mode == 'overwrite'
        if mode == 'copy' or overwrite:
            return self._setup_copy(original, new_name, overwrite)

    def _setup_move(self, original, new_name):
        if not exists(new_name):
            self._init_thread('move', original, new_name)
        else:
            self.errors.update({new_name: original})

    def _setup_copy(self, original, new_name, overwrite):
        '''overwrite is either True or False'''
        def __dir_or_file(mode, new_name, overwrite):
            exist = isdir(new_name) if mode == 'dir' else isfile(new_name)
            if not exist or overwrite:
                self._init_thread(mode, original, new_name)
            else:
                self.errors.update({new_name: original})
        if isdir(original):
            __dir_or_file('dir', new_name, overwrite)
        else:
            __dir_or_file('file', new_name, overwrite)

    def _init_thread(self, mode, source_name, new_name):
        '''mode can be "move", "dir", "file"'''
        t = threading.Thread(target=self._do, args=(mode, source_name, new_name))
        t.setName(new_name)
        self.threads.append(t)

    def _do(self, mode, source_name, new_name):
        try:
            if mode == 'move':
                shutil.move(source_name, new_name)
            elif mode == 'dir':
                shutil.copytree(source_name, new_name)
            elif mode == 'file':
                shutil.copy2(source_name, new_name)
        except shutil.Error as e:
            m = e.args[0]
            if isinstance(m, list):
                sublime.error_message(
                    'FileBrowser:\n\n{0}'.format('\n'.join([i[-1] for i in m]))
                )
            else:
                sublime.error_message(f'FileBrowser:\n\n{e}')
        except Exception as e:  # just in case
            sublime.error_message(f'FileBrowser:\n\n{e}')
        else:
            if mode == 'move':
                retarget(source_name, new_name)

    def progress_bar(self, threads, i=0, dir=1):
        threads = [t for t in threads if t.is_alive()]
        if threads:
            # This animates a little activity indicator in the status area
            before = i % 8
            after = (7) - before
            if not after:  dir = -1
            if not before: dir = 1
            i += dir
            self.view.set_status(
                '__0FileBrowser__',
                'Please wait{0}…{1}Writing {2}'.format(
                    ' ' * before,
                    ' ' * after,
                    ', '.join([t.name for t in threads])
                )
            )
            sublime.set_timeout(lambda: self.progress_bar(threads, i, dir), 100)
            return
        else:
            self.view.erase_status('__0FileBrowser__')
            emit_event('watch_view', self.view.id())
            self.view.run_command(
                'dired_clear_copy_cut_list', {'clear_system': False}
            )

    def generic_nn(self, old_name):
        path, name = os.path.split(old_name)
        split_name = name.split('.')
        no_extension = len(split_name) == 1 or isdir(old_name)
        separator = self.view.settings().get('dired_dup_separator', ' — ')
        for i in itertools.count(2):
            if no_extension:
                cfp = "{1}{2}{0}".format(i, old_name, separator)
            else:
                # leading space may cause problems, e.g.
                # good: 'name — 2.ext'
                # good: '— 2.ext'
                # bad:  ' — 2.ext'
                fn, ext  = '.'.join(split_name[:-1]), split_name[-1]
                nn = '{0}{1}{2}.{3}'.format(fn, separator, i, ext)
                cfp = join(path, nn.lstrip())
            if not os.path.exists(cfp):
                break
        return cfp
