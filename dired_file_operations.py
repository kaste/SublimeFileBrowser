# coding: utf8

'''This module contains all commands for operations with files:
    create, delete, rename, copy, and move
'''

import os
import shutil
import tempfile
import itertools
import threading
from os.path import basename, dirname, isdir, isfile, exists, join

import sublime
from sublime import Region
from sublime_plugin import TextCommand

from .common import (
    DiredBaseCommand, display_path_separator, relative_path, emit_event,
    NT, PARENT_SYM, RENAME_SYNTAX)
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

        root = self.get_path()
        view = self.view
        selections = [(view.rowcol(r.a), view.rowcol(r.b)) for r in view.sel()]
        index = self.get_all()
        lines = view.substr(Region(0, view.size())).split('\n')
        if len(index) != len(lines):
            return sublime.error_message('Listing lines do not match the index')

        # A backslash is legal filename text on POSIX, not an editable separator.
        dir_sep = display_path_separator(view.settings()) if NT else os.sep
        before = []
        for row, entry in enumerate(index):
            if not entry or entry == PARENT_SYM:
                continue
            before.append(entry[len(root):])
            line = view.line(view.text_point(row, 0))
            prefix = view.substr(Region(line.a, self._get_name_point(line)))
            stem = entry.rstrip(os.sep)
            lines[row] = prefix + (basename(stem) or stem)
            if entry.endswith(os.sep):
                lines[row] += dir_sep

        emit_event('ignore_view', view.id())
        view.settings().set('rename', before)
        view.settings().set('dired_rename_mode', True)
        view.set_read_only(False)
        view.assign_syntax(RENAME_SYNTAX)
        view.replace(edit, Region(0, view.size()), '\n'.join(lines))
        self.set_ui_in_rename_mode(edit)
        view.sel().clear()
        for start, end in selections:
            # Browse rows are longer: a column in their stats may not exist here.
            view.sel().add(Region(view.text_point(*start, clamp_column=True),
                                  view.text_point(*end, clamp_column=True)))

        self.view.set_status(
            "__FileBrowser__",
            "[enter: Apply changes, escape: Discard changes]"
            + (
                ' ¡¡¡DO NOT RENAME DISKS!!! you can rename their children though'
                if path == 'ThisPC\\' else ''
            )
        )


class dired_rename_cancel(TextCommand, DiredBaseCommand):
    """Cancel rename mode"""
    def run(self, edit):
        emit_event('watch_view', self.view.id())
        self.view.settings().erase('rename')
        self.view.settings().set('dired_rename_mode', False)
        self.view.run_command('dired_refresh')


class dired_rename_commit(TextCommand, DiredBaseCommand):
    def run(self, edit):
        if not self.view.settings().has('rename'):
            self.view.run_command('dired_rename_cancel')
            return

        before = self.view.settings().get('rename')
        self.load_index()
        if self.view.rowcol(self.view.size())[0] + 1 != len(self.index):
            return sublime.error_message('You cannot add or remove lines')

        after = []
        expanded = {}  # Original relative directory -> final expanded directory.
        for row, entry in enumerate(self.index):
            if not entry or entry == PARENT_SYM:
                continue
            point = self.view.text_point(row, 0)
            line = self.view.line(point)
            kind = 'directory' if entry.endswith(os.sep) else 'file'
            if not self.view.match_selector(point, 'dired.item.' + kind):
                return sublime.error_message('Keep the entry icon before the name')
            start = self._get_name_point(line)
            name = self.view.substr(Region(start, line.b))
            if kind == 'directory' and name.endswith(('/', os.sep)):
                name = name[:-1]
            drive_root = not basename(entry.rstrip(os.sep))
            if drive_root and name != entry.rstrip(os.sep):
                return sublime.error_message('You cannot rename a disk')
            if name in ('', '.', '..') or (not drive_root and basename(name) != name):
                return sublime.error_message('Enter a single file or directory name')
            old = before[len(after)].rstrip(os.sep)
            new = name if drive_root else join(dirname(old), name)
            if kind == 'directory':
                new += os.sep
                if self.view.substr(start - 2) == '▾':
                    # Parents precede children in the index. Disk operations
                    # still need the old parent until its children are renamed.
                    parent = dirname(old)
                    expanded[old] = join(expanded.get(parent, parent), name)
            after.append(new)

        if len(set(after)) != len(after):
            return self.report_conflicts(before, after)

        self.apply_renames(before, after)

        self.view.settings().erase('rename')
        self.view.settings().set('dired_rename_mode', False)
        emit_event('watch_view', self.view.id())
        root = self.get_path()
        to_expand = [join(root, directory) + os.sep for directory in expanded.values()]
        self.view.run_command('dired_rescan', {'to_expand': to_expand})

    def report_conflicts(self, before, after):
        '''
        before  list of all filenames before enter rename mode
        after   list of all filenames upon commit rename

        Warn about conflicts and print original (before) and conflicting (after) names for
        each item which cause conflict.
        '''
        sublime.error_message('There are duplicate filenames (see details in console)')
        self.view.window().run_command("show_panel", {"panel": "console"})
        print(
            *(
                '\n   Original name: {0}\nConflicting name: {1}'.format(b, a)
                for (b, a) in zip(before, after) if b != a and a in before
            ),
            sep='\n',
            end='\n\n'
        )
        print('You can either resolve conflicts and apply changes or cancel renaming.\n')

    def apply_renames(self, before, after):
        '''args are the same as in self.report_conflicts
        If before and after differ, try to do actual rename for each pair
        Take into account directory symlinks on Unix-like OSes (they cannot be just renamed)
        In case of error, show message and exit skipping remain pairs
        '''
        # reverse order to allow renaming child and parent at the same time (tree view)
        diffs = list(reversed([(b, a) for (b, a) in zip(before, after) if b != a]))
        if not diffs:
            return sublime.status_message('Exit rename mode, no changes')

        path = self.path
        existing = set(before)
        window = self.view.window()

        while diffs:
            b, a = diffs.pop(0)

            if a in existing:
                # There is already a file with this name.  Give it a temporary name (in
                # case of cycles like "x->z and z->x") and put it back on the list.
                tmp = tempfile.NamedTemporaryFile(delete=False, dir=path).name
                os.unlink(tmp)
                diffs.append((tmp, a))
                a = tmp

            print('FileBrowser rename: {0} → {1}'.format(b, a))
            orig = join(path, b)
            if orig[-1] == '/' and os.path.islink(orig[:-1]):
                # last slash shall be omitted; file has no last slash,
                # thus it False and symlink to file shall be os.rename'd
                dest = os.readlink(orig[:-1])
                os.unlink(orig[:-1])
                os.symlink(dest, join(path, a)[:-1])
            else:
                try:
                    os.rename(orig, join(path, a))
                except OSError:
                    msg = (
                        'FileBrowser:\n\nError is occurred during renaming.\n'
                        'Please, fix it and apply changes or cancel renaming.\n\n'
                        '\t {0} → {1}\n\n'
                        'Don’t rename\n'
                        '  • non-existed file (cancel renaming to refresh)\n'
                        '  • file if you’re not owner'
                        '  • disk letter on Windows\n'.format(b, a)
                    )
                    sublime.error_message(msg)
                    return
            retarget(orig, join(path, a), window)
            existing.remove(b)
            existing.add(a)


def retarget(a, b, window=None):
    for w in [window] if window else sublime.windows():
        if view := w.find_open_file(a):
            view.retarget(b)
            return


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
    line_content = view.substr(line_region)
    return '▾' in line_content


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
