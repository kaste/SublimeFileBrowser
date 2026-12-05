'''Main module; launch and navigation related stuff'''
from __future__ import annotations
from collections import defaultdict
import os
from os.path import basename, dirname, isdir, exists, join
import sys
from textwrap import dedent
from datetime import datetime
import sublime
from sublime import Region
from sublime_plugin import EventListener, WindowCommand, TextCommand

from .common import (
    DiredBaseCommand, ListingItem, calc_width, display_path, emit_event, get_group, hijack_window,
    history_replace, set_proper_scheme, NT, PARENT_SYM, active_filter_query, filter_entries,
    BROWSE_SYNTAX, COMPACT_SYNTAX, listings, sync_view_watches, filter_snapshots,
    path_error, is_windows_directory_link, display_path_separator, empty_note)
from .sidebar_excludes import project_root_for_path, resolve_project_root
from . import prompt
from .show import show, create_dired_view, focus_rename_mode, retarget_dired_view
from .jumping import jump_names


ICON    = '𝌆'
SEPARATOR = '\u200b'
COMPACT_TAGS = {'H': '\u2061', 'E': '\u2062', 'HE': '\u2063', '': '\u2060'}
VISIBILITY_LABELS = {'H': 'hidden', 'E': 'excluded', 'HE': 'hidden, excluded'}
RESERVED_TAILS = tuple(COMPACT_TAGS.values())
STATS_PADDING = 2
MIN_NAME_COL_WIDTH = 10


def reuse_view():
    return sublime.load_settings('dired.sublime-settings').get('dired_reuse_view', False)


def plugin_loaded():
    if len(sublime.windows()) == 1 and len(sublime.windows()[0].views()) == 0:
        hijack_window()

    for w in sublime.windows():
        for v in w.views():
            if v.settings() and v.settings().get("dired_path"):
                v.run_command("dired_refresh")

    dfsobserver = 'FileBrowser.0_dired_fs_observer'
    if dfsobserver not in sys.modules or sys.modules[dfsobserver].Observer is None:
        print(dedent('''
            FileBrowser: watchdog is not importable; filesystem changes will not trigger refreshes.
            You can still manually refresh a dired view with `[r]`.
             • If you installed via Package Control, make sure to restart Sublime Text often enough
               to give it a chance to install the required dependencies.
             • If you installed manually, then refer the Readme on how to install dependencies as well.
        '''))  # noqa: E501

    settings = sublime.load_settings('dired.sublime-settings')
    autorefresh = settings.get('dired_autorefresh', None)

    def on_settings_change():
        nonlocal autorefresh
        current = settings.get('dired_autorefresh', None)
        if current != autorefresh:
            autorefresh = current
            for window in sublime.windows():
                for view in window.views():
                    view_settings = view.settings()
                    if view_settings.get('dired_path'):
                        if current is False and view_settings.get('dired_autorefresh'):
                            view_settings.erase('dired_autorefresh')
                        sync_view_watches(view)

    # The tag identifies this callback; it does not filter which setting changed.
    settings.add_on_change('dired_autorefresh', on_settings_change)


def plugin_unloaded():
    sublime.load_settings('dired.sublime-settings').clear_on_change('dired_autorefresh')


class dired(WindowCommand):
    """
    Open a dired view.  This is the main entrypoint/constructor.

    If `immediate` is set: open a dired view immediately. Usually highlight the
    file of the current view, fallback to an open folder or the users home
    directory as a last resort.  If `project` is also set: set the root
    directory to the best matching open folder.  Otherwise the root will be
    the directory of the view's file.  (In other words, you get either a flat,
    if `project: false`, or nested listing, if it is `true`.)

    If `immediate` is *not* set: open an input box to let the user type in the
    directory they want.  The input box implements a completion helper using
    `<tab>` to make this easier.  The input box is typically filled with the
    name of the directory of the active view's file, or a fallback.  If you
    set `project`, it is instead pre-filled with the folder attached to the
    window.  In case there are multiple folders open, the user gets prompted
    by a quick panel to choose a folder from.  In case there are *no* folders,
    show some fallbacks.
    """
    def run(self, immediate=False, project=False, single_pane=False, other_group=False):
        if immediate:
            fpath = self._get_current_fpath()
            if not fpath:
                path, goto = self._fallback_path(), ''

            elif project:
                path = resolve_project_root(self.window, dirname(fpath))
                if path:
                    goto = os.path.relpath(fpath, path)
                else:
                    path, goto = os.path.split(fpath)

            else:
                path, goto = os.path.split(fpath)

            view = show(
                self.window,
                path,
                goto=goto,
                single_pane=single_pane,
                other_group=other_group,
                record_history=True,
            )
            if view:
                view.settings().set('dired_sidebar_mode', bool(other_group))
            return

        if project:
            folders = self.window.folders()
            if len(folders) == 1:
                path = folders[0]
            else:
                self._show_folders_panel(folders, single_pane, other_group)
                return
        else:
            fpath = self._get_current_fpath()
            path = os.path.dirname(fpath) if fpath else self._fallback_path()

        prompt.start('Directory:', self.window, path, self._show, single_pane, other_group)

    def _get_current_fpath(self):
        view = self.window.active_view()
        return view.file_name() if view else None

    def _show_folders_panel(self, folders, single_pane, other_group):
        if not folders:
            fpath = self._get_current_fpath()
            if fpath:
                folders += [os.path.dirname(fpath)]
            folders += [os.path.expanduser('~')]

        names = [basename(f) for f in folders]
        longest_name = max([len(n) for n in names])
        for i, f in enumerate(folders):
            name     = names[i]
            offset   = ' ' * (longest_name - len(name) + 1)
            names[i] = '%s%s%s' % (name, offset, display_path(f))

        self.window.show_quick_panel(
            names,
            lambda i: self._show_folder(i, folders, single_pane, other_group),
            sublime.MONOSPACE_FONT
        )

    def _fallback_path(self) -> str:
        if view := self.window.active_view():
            if repo_path := view.settings().get("git_savvy.repo_path"):
                return repo_path

        if folders := self.window.folders():
            return folders[0]
        return os.path.expanduser('~')

    def _show_folder(self, index, folders, single_pane, other_group):
        if index != -1:
            path = folders[index]
            view = show(
                self.window,
                path,
                project_root=path if path in self.window.folders() else None,
                single_pane=single_pane,
                other_group=other_group,
                record_history=True,
            )
            if view:
                view.settings().set('dired_sidebar_mode', bool(other_group))

    def _show(self, path, single_pane, other_group):
        view = show(
            self.window,
            path,
            single_pane=single_pane,
            other_group=other_group,
            record_history=True,
        )
        if view:
            view.settings().set('dired_sidebar_mode', bool(other_group))


class dired_render_status(TextCommand, DiredBaseCommand):
    def run(self, edit):
        self.set_status()


class dired_rescan(TextCommand, DiredBaseCommand):
    """Reread the current tree, e.g. when the user presses r."""
    def run(self, edit, **args):
        path = self.get_path()
        if path is not None:
            listings.invalidate(path, subtree=True)
            snapshot = filter_snapshots.get(self.view.id())
            if snapshot:
                snapshot.clear()
            self.view.run_command('dired_refresh', args)


class dired_refresh(TextCommand, DiredBaseCommand):
    """
    Populates or repopulates a dired view.

    self.index is a representation of view lines
               list contains full path of each item in a view, except
               header ['', ''] and parent_dir [PARENT_SYM]
    self.index shall be updated according to view modifications (refresh,
    expand single directory, fold) and stored in view settings as 'dired_index'

    The main reason for index is access speed to item path because we can
        self.index[self.view.rowcol(region.a)[0]]
    to get full path, instead of grinding with substr thru entire view
    substr is slow: https://github.com/SublimeTextIssues/Core/issues/882
    """
    sels: tuple[list[str] | None, list[Region] | None] | None

    def run(self, edit, goto='', to_expand=None, toggle=None, reset_sels=None, auto_expand=0,
            select_first_match=False):
        """
        goto
            Optional path to put the cursor on; can be relative or absolute.
            If absolute, it must be under the current root. If it contains
            separators, parent directories are expanded (rooting relative
            paths under the current root).

        to_expand
            List of absolute directory paths (with trailing os.sep) that shall
            be expanded.

        toggle
            If true, marked/selected directories shall switch state,
            i.e. expand/collapse

        reset_sels
            If True, previous selections & marks shan’t be restored
        """
        if self.view.settings().get('dired_rename_mode'):
            return  # Do not replace editable names during a background refresh.
        settings = self.view.settings()
        syntax = BROWSE_SYNTAX if settings.get('dired_show_stats', False) else COMPACT_SYNTAX
        if settings.get('syntax') != syntax:
            self.view.assign_syntax(syntax)

        # after restart ST, callback seems to disappear, so reset callback on each refresh
        # for more reliability
        self.view.settings().clear_on_change('color_scheme')
        self.view.settings().add_on_change('color_scheme', lambda: set_proper_scheme(self.view))

        path = self.path
        if path == 'ThisPC\\':
            path = ''
        if path and not exists(path):
            if sublime.ok_cancel_dialog(
                (
                    'FileBrowser:\n\n'
                    'Directory does not exist:\n\n'
                    '\t{0}\n\nTry to go up?'.format(path)
                ),
                'Go'
            ):
                self.view.run_command('dired_up')
            return

        # Track expanded dirs via stored setting to survive filtering cycles
        stored_expanded = self.view.settings().get('dired_expanded_paths') or []
        # Normalize to list of strings
        if not isinstance(stored_expanded, list):
            stored_expanded = []
        self.expanded = expanded = list(dict.fromkeys(stored_expanded)) if not reset_sels else []
        self.show_hidden = self.view.settings().get('dired_show_hidden_files', True)
        self.show_system = self.view.settings().get('dired_show_system_files', True)

        if os.sep in goto:
            to_expand = self.expand_goto(to_expand, goto)

        if not reset_sels:
            self.load_index()
            self.sels = (self.get_selected(), list(self.view.sel()))
        else:
            # When resetting, clear selections and initialize index
            self.index = []
            self.sels = None
        self.populate_view(edit, path, goto, expanded, to_expand, toggle, auto_expand, select_first_match)

        sync_view_watches(self.view)

    def expand_goto(self, to_expand, goto):
        '''e.g. goto = "a/b/c/d", then to put cursor onto d, it should be
        to_expand = ["a/", "a/b/", "a/b/c/"] (items order in list dont matter)
        '''
        to_expand = to_expand or []
        root = self.get_path()
        if os.path.isabs(goto):
            if not goto.startswith(root):
                return to_expand

        if not os.path.isabs(goto):
            if not root:
                return to_expand
            goto = join(root, goto)

        while True:
            parent = dirname(goto)
            parent_ = parent.rstrip(os.sep) + os.sep
            if parent == goto or parent_ == root:
                break
            to_expand.append(parent_)
            goto = parent
        return list(dict.fromkeys(to_expand))

    def populate_view(self, edit, path, goto, expanded, to_expand, toggle, auto_expand, select_first_match):
        '''Called when we know that some directories were (or/and need to be) expanded'''
        root = path
        # `expanded` already contains absolute paths collected from settings
        if toggle and to_expand:
            merged = list(set(expanded + to_expand))
            expanded = [e for e in merged if not (e in expanded and e in to_expand)]
        else:
            expanded.extend(to_expand or [])
        self.expanded = expanded = existing_directories(expanded)

        s = self.view.settings()
        directory_prefix, term, extension = active_filter_query(s)

        # Phase 1: build the tree
        snapshot = filter_snapshots.get(self.view.id())
        if snapshot:
            entries, err = snapshot.walk(self.walkdir, root, expanded, directory_prefix)
        else:
            entries, err = self.walkdir(root, expanded=set(expanded), auto_expand=auto_expand, directory_prefix=directory_prefix)
        if err:
            self.view.run_command("dired_up")
            self.view.set_read_only(False)
            self.view.insert(
                edit,
                self.view.line(self.view.sel()[0]).b,
                '\t<%s>' % err
            )
            self.view.set_read_only(True)
            return

        # Phase 2: filter bottom-up
        filtered_entries, first_match = filter_entries(entries, term, extension, first_match_depth=len(directory_prefix))

        # Phase 3: render and build index
        show_stats = s.get('dired_show_stats', False)
        tab_setting = self.view.settings().get('tab_size')
        try:
            tab_size = int(tab_setting) if tab_setting else 4
        except (TypeError, ValueError):
            tab_size = 4

        rendered, new_index = format_items(
            filtered_entries,
            show_stats,
            tab_size,
            dir_sep=display_path_separator(s),
            visibility_labels=s.get('dired_visibility_labels', 'text'),
        )
        max_name_width = max((display_len for _, display_len, _, _ in rendered), default=0)
        max_size_width = max((len(size_part) for _, _, size_part, _ in rendered), default=0)
        name_width = max(max_name_width, MIN_NAME_COL_WIDTH) if show_stats else max_name_width
        lines = render_items(rendered, name_width, max_size_width, show_stats)

        if show_stats:
            s.set('dired_name_col_width', name_width)
            s.set('dired_size_col_width', max_size_width)
        else:
            s.erase('dired_name_col_width')
            s.erase('dired_size_col_width')

        self.update_status(refresh=True)
        self.index = new_index
        items = self.correcting_index(path, lines)
        root_files = any(not e.is_dir for e in entries if e.depth == 0)
        if path and not root_files and not directory_prefix:
            hint = self.hidden_hint(path)
            if hint:
                items.append(hint)
                self.index.append('')
        self.write(edit, items)
        if not goto and select_first_match and first_match:
            goto = first_match.full_path
        self.restore_selections(path, goto)
        if not lines:
            # Nothing to select; rest on the parent link, not on a hint.
            parents = self.view.find_by_selector('text.dired dired.item.parent_dir')
            self._add_sels([Region(parent.a) for parent in parents[:1]])
        self.refresh_mark_highlights()
        self.refresh_clipboard_highlights()
        # Persist expanded paths for future refreshes
        self.view.settings().set('dired_expanded_paths', self.expanded)
        self.view.run_command('dired_call_vcs', {'path': path})

    def set_title(self, path):
        '''Update name of tab and return tuple of two elements
            text    list of two unicode obj (will be inserted before filenames
                    in view) or empty list
            header  boolean, value of dired_header setting
            '''
        s = self.view.settings()
        header = s.get('dired_header', False)
        name = jump_names().get(path or self.path)
        display_path = _format_path_for_display(path or self.path, s)
        caption_base = f"★ → {display_path}" if name else display_path
        extras = ''
        # If filters are active, show them in the header, e.g. [*.py] [foo]
        if header:
            if s.get('dired_filter_enabled', True):
                ext = s.get('dired_filter_extension') or ''
                if ext:
                    extras += "  [*{0}]".format(ext)
                flt = s.get('dired_filter') or ''
                if flt:
                    extras += "  [{0}]".format(flt)
        caption_full = caption_base + extras
        if header:
            text = [caption_full, '—' * len(caption_full)]
        else:
            text = []
        if not path:
            title = '%s %s' % (ICON, name or 'This PC')
        else:
            norm_path = path.rstrip(os.sep)
            if self.view.settings().get('dired_show_full_path', False):
                title = '%s %s (%s)' % (
                    ICON,
                    name or basename(norm_path),
                    _format_path_for_display(norm_path, s),
                )
            else:
                title = '%s %s' % (ICON, name or basename(norm_path))
        self.view.set_name(title)
        return (text, header)

    def write(self, edit, fileslist):
        '''apply changes to view'''
        self.view.set_read_only(False)
        self.view.replace(edit, Region(0, self.view.size()), '\n'.join(fileslist))
        self.view.set_read_only(True)

        fileregion = self.fileregion()
        count = len(self.view.lines(fileregion)) if fileregion else 0
        self.view.settings().set('dired_count', count)
        self.view.settings().set('dired_index', self.index)
        # Update filter highlights (if any)
        self.update_filter_highlight()

    def correcting_index(self, path, fileslist):
        '''Add leading elements to self.index (if any), we need conformity of
        elements in self.index and line numbers in view
        Return list of unicode objects that ready to be inserted in view
        '''
        text, header = self.set_title(path)
        if path and (not fileslist or self.show_parent()):
            text.append(PARENT_SYM)
            self.index = [PARENT_SYM] + self.index
        if header:
            self.index = ['', ''] + self.index
        return text + fileslist

    def restore_selections(self, path, goto):
        '''Set cursor(s)'''
        if goto:
            if goto[-1] != os.sep:
                goto += (os.sep if isdir(join(path, goto)) else '')
            self.sels = ([goto.replace(path, '', 1)], None)
        self.restore_sels(self.sels)


# NAVIGATION #####################################################

class dired_delegate_call(TextCommand):
    def run(self, edit, command, args=None):
        if target_id := self.view.settings().get('dired_target_view_id'):
            target = sublime.View(target_id)
        else:
            window = self.view.window()
            if not window:
                return
            target = window.active_view()  # type: ignore[assignment]
            if not target:
                return
        target.run_command(command, args or {})


class dired_next_line(TextCommand, DiredBaseCommand):
    def run(self, edit, forward=None):
        self.move(forward, allow_header=True)


class dired_move(TextCommand, DiredBaseCommand):
    def run(self, edit, to="bof"):
        self.move_to_extreme(to)


class dired_select(TextCommand, DiredBaseCommand):
    '''Common command for opening file/directory in existing view'''
    def run(self, edit, new_view=False, other_group=None, and_close=0):
        '''
        new_view     if True, open directory in new view, rather than existing one
        other_group  if True, create a new group (if need) and open file in this group
        and_close    if True, close FileBrowser view after file was open
        '''
        if other_group is None:
            other_group = bool(self.view.settings().get('dired_sidebar_mode', False))

        self.load_index()
        filenames = (self.get_selected(full=True) if not new_view else
                     self.get_marked(full=True) or self.get_selected(full=True))

        window = self.view.window()
        assert window
        if self.goto_directory(filenames, window, new_view):
            return

        dired_view = self.view
        if other_group:
            self.focus_other_group(window)
        else:
            groups = window.num_groups()
            if groups > 1:
                dired_group = window.active_group()
                group = get_group(groups, dired_group)
                for other_view in window.views_in_group(group):
                    if other_view.settings().get("dired_preview_view"):
                        other_view.close()
                window.focus_view(dired_view)

        last_created_view = None
        for fqn in filenames or []:
            last_created_view = self.open_item(fqn, window, new_view)

        if and_close:
            window.focus_view(dired_view)
            window.run_command("close")
            if last_created_view:
                window.focus_view(last_created_view)

    def goto_directory(self, filenames, window: sublime.Window, new_view: bool):
        '''If reuse view is turned on and the only item is a directory, refresh the existing view'''
        if new_view and reuse_view():
            return False
        fqn = filenames[0]
        if len(filenames) == 1 and isdir(fqn):
            s = self.view.settings()
            # Clear any persisted marks when navigating into a directory
            s.set('dired_marked_paths', [])
            self.refresh_mark_highlights()
            # Disable active filter when traversing into a subdirectory
            s.set('dired_filter_enabled', False)
            remembered_child = s.get('dired_last_selection_by_dir', {}).get(fqn, '')
            show(
                window,
                fqn,
                reuse_view=self.view,
                goto=remembered_child,
                project_root=project_root_for_path(self.view, fqn),
                record_history=True,
            )
            return True
        elif fqn == PARENT_SYM:
            window.run_command("dired_up")
            return True
        return False

    def open_item(self, fqn, window, new_view) -> sublime.View | None:
        if isdir(fqn):
            show(window, fqn, ignore_existing=new_view, record_history=True,
                 project_root=project_root_for_path(self.view, fqn))
        elif exists(fqn):  # ignore 'item <error>'
            return window.open_file(fqn, sublime.FORCE_GROUP, group=-1)
        else:
            sublime.status_message(unavailable_item_message(fqn))
        return None

    def focus_other_group(self, window):
        '''call it when preview open in other group'''
        target_group = self._other_group(window, window.active_group())
        # set_view_index and focus are not very reliable
        # just focus target_group should do what we want
        window.focus_group(target_group)

    def _other_group(self, w, nag):
        '''
        creates new group if need and return index of the group where files
        shall be opened
        '''
        groups = w.num_groups()
        if groups == 1:
            width = calc_width(self.view)
            w.set_layout({
                "cols": [0.0, width, 1.0],
                "rows": [0.0, 1.0],
                "cells": [[0, 0, 1, 1], [1, 0, 2, 1]]
            })
        group = get_group(groups, nag)
        return group


class dired_preview(dired_select):
    '''Open file as a preview, so focus remains in FileBrowser view'''
    def run(self, edit):
        self.load_index()
        filenames = self.get_selected(full=True)

        if not filenames:
            return sublime.status_message('Nothing to preview')

        fqn = filenames[0]

        if isdir(fqn) or fqn == PARENT_SYM:
            # Preview directories by opening a dired view for the selected
            # folder in the "other" group, toggling it on repeated use.
            window = self.view.window()
            if not window:
                return

            # Resolve target directory path
            target_path = fqn if fqn != PARENT_SYM else self.get_path()
            if not target_path:
                return

            project_root = project_root_for_path(self.view, target_path)
            dired_view = self.view
            will_create_preview_group = window.num_groups() == 1
            group = self._other_group(window, window.active_group())

            open_views = window.views_in_group(group)
            # Find an existing preview container in the other group (file or dired).
            preview_view = next(
                (v for v in open_views if v.settings().get("dired_preview_container")),
                None
            )
            if preview_view and preview_view.settings().get('dired_rename_mode'):
                focus_rename_mode(window, preview_view)
                return

            # Toggle behavior: if the preview already shows this folder,
            # close that view instead of opening another one.
            if (
                preview_view
                and preview_view.settings().get('dired_path') == target_path
                and project_root_for_path(preview_view, target_path) == project_root
                and preview_view.score_selector(0, "text.dired") > 0
            ):
                window.focus_view(preview_view)
                preview_view.close()
                sublime.set_timeout(lambda: window.focus_view(dired_view))
                return

            # Otherwise, reuse the existing preview view if possible, or create one.
            close_empty_preview_group = (
                will_create_preview_group
                or (
                    open_views and all(
                        v.settings().get("dired_preview_view")
                        for v in open_views
                    )
                )
            )

            if preview_view is None:
                preview_view = create_dired_view(window)

            # Place the view in the target group
            window.set_view_index(preview_view, group, 0)

            # Mark as a preview view so the handler can manage empty panes
            preview_view.settings().set("dired_preview_view", True)
            preview_view.settings().set("dired_preview_container", True)
            preview_view.settings().set(
                "dired_close_empty_preview_pane", close_empty_preview_group)

            # Initialize/reuse as dired view rooted at target_path
            retarget_dired_view(preview_view, target_path, project_root=project_root)

            when_loaded(preview_view, lambda: window.focus_view(dired_view))
            return

        if exists(fqn):
            window = self.view.window()
            assert window
            dired_view = self.view
            will_create_preview_group = window.num_groups() == 1
            group = self._other_group(window, window.active_group())
            other_view = window.active_view_in_group(group)
            if (
                other_view
                and other_view.file_name() == fqn
                and other_view.settings().get("dired_preview_view")
            ):
                # We need to focus even when we close, otherwise Sublime
                # magically opens an empty/new view.  `set_timeout` for the
                # same reason.  TODO: Investigate in safe-mode.
                window.focus_view(other_view)
                other_view.close()
                sublime.set_timeout(lambda: window.focus_view(dired_view))
            else:
                open_views = window.views_in_group(group)
                close_empty_preview_group = (
                    will_create_preview_group
                    or (
                        open_views and all(
                            other_view.settings().get("dired_preview_view")
                            for other_view in open_views
                        )
                    )
                )
                other_view = window.open_file(fqn, sublime.FORCE_GROUP, group=group)
                other_view.settings().set("dired_preview_view", True)
                other_view.settings().set(
                    "dired_close_empty_preview_pane", close_empty_preview_group)
                for v in open_views:
                    if v != other_view and v.settings().get("dired_preview_view"):
                        v.close()
                when_loaded(other_view, lambda: window.focus_view(dired_view))
        else:
            sublime.status_message(unavailable_item_message(fqn))


views_yet_to_get_loaded = defaultdict(list)
preview_to_get_closed = {}


def when_loaded(view, handler):
    if view.is_loading():
        views_yet_to_get_loaded[view.id()].append(handler)
    else:
        handler()


class DiredRefreshOnFocus(EventListener):
    def on_activated(self, view):
        settings = view.settings()
        if not settings.get('dired_path') or settings.get('dired_rename_mode'):
            return
        if not settings.get('dired_autorefresh', True):
            return
        module = sys.modules.get(f'{__package__}.0_dired_fs_observer')
        if not getattr(module, 'observer', None):
            view.run_command('dired_rescan')


class PreviewViewHandler(EventListener):
    def on_load(self, view):
        callbacks = views_yet_to_get_loaded.pop(view.id(), [])
        for fn in callbacks:
            sublime.set_timeout(fn)

    def on_modified_async(self, view):
        if view.settings().get("dired_preview_view"):
            view.settings().erase("dired_preview_view")

    def on_pre_close(self, view):
        window = view.window()
        if (
            window
            and view.settings().get("dired_close_empty_preview_pane")
        ):
            group, _ = window.get_view_index(view)
            preview_to_get_closed[view.id()] = (window, group)

    def on_close(self, view):
        window, group = preview_to_get_closed.pop(view.id(), (None, None))
        if (window, group) == (None, None):
            return

        if window.num_groups() == 2 and len(window.views_in_group(group)) == 0:
            window.set_layout({"cols": [0.0, 1.0], "rows": [0.0, 1.0], "cells": [[0, 0, 1, 1]]})


class dired_move_horizontal(TextCommand, DiredBaseCommand):
    """Move within item names, or expand/collapse at navigation boundaries."""
    def run(self, edit, forward=True):
        self.load_index()
        has_header = self.index[:2] == ['', '']
        if has_header and all(
            self.view.rowcol(selection.b)[0] == 0
            for selection in self.view.sel()
        ):
            return self.move_in_header(forward)

        if not forward:
            return self.move_left()

        if all(self.on_hint(selection) for selection in self.view.sel()):
            return self.view.run_command('move', {'by': 'characters', 'forward': True})

        if any(not selection.empty() for selection in self.view.sel()):
            return self.move_right()

        selected = self.get_selected(parent=False, full=True)
        if (
            selected and all(not path.endswith(os.sep) for path in selected)
            or any(self.in_item_prefix(selection) for selection in self.view.sel())
        ):
            self.move_right()
        else:
            self.view.run_command('dired_expand')

    def on_hint(self, selection):
        line = self.view.line(selection.b)
        return self.view.match_selector(line.a, 'text.dired comment.hint.dired')

    def move_in_header(self, forward):
        first_row = next((row for row, path in enumerate(self.index) if path), None)
        at_eol = [
            selection for selection in self.view.sel()
            if selection.empty() and selection.a == self.view.line(0).b
        ]
        if not forward or not at_eol or first_row is None:
            return self.view.run_command('move', {'by': 'characters', 'forward': forward})

        self.move_cursors(forward=True, protected=at_eol)
        remaining = [selection for selection in self.view.sel() if selection not in at_eol]
        self.view.sel().clear()
        self.view.sel().add_all(remaining)
        self.view.sel().add(Region(self.view.text_point(first_row, 0)))
        self.view.show(self.view.sel()[-1])

    def move_right(self):
        selections = list(self.view.sel())
        prefix = [selection for selection in selections if self.in_item_prefix(selection)]
        protected = [
            selection for selection in selections
            if selection in prefix
            or selection.empty() and selection.a == self.view.line(selection).b
        ]
        self.move_cursors(forward=True, protected=protected)
        if prefix:
            remaining = [selection for selection in self.view.sel() if selection not in prefix]
            self.view.sel().clear()
            self.view.sel().add_all(remaining)
            self.view.sel().add_all([
                Region(self._get_name_point(self.view.line(selection))) for selection in prefix
            ])

    def move_left(self):
        selections = list(self.view.sel())
        at_bol = [
            selection for selection in selections
            if selection.empty() and selection.a == self.view.line(selection).a
        ]
        if at_bol:
            return self.move_up_from_bol(selections, at_bol)

        protected = [selection for selection in selections if self.at_name_start(selection)]
        if len(protected) == len(selections):
            return self.view.run_command('dired_fold')
        self.move_cursors(forward=False, protected=protected)

    def move_up_from_bol(self, selections, at_bol):
        first_row = next((row for row, path in enumerate(self.index) if path), None)
        to_header = [
            selection for selection in at_bol
            if self.index[:2] == ['', ''] and self.view.rowcol(selection.a)[0] == first_row
        ]
        other_bols = [selection for selection in at_bol if selection not in to_header]
        moved_up = [Region(self.view.line(0).b)] if to_header else []
        if other_bols:
            self.view.sel().clear()
            self.view.sel().add_all(other_bols)
            self.move(forward=False, allow_header=True)
            moved_up.extend(self.view.sel())

        remaining = [selection for selection in selections if selection not in at_bol]
        self.view.sel().clear()
        self.view.sel().add_all(remaining)
        protected = [selection for selection in remaining if self.at_name_start(selection)]
        self.move_cursors(forward=False, protected=protected)
        self.view.sel().add_all(moved_up)

    def move_cursors(self, forward, protected):
        movable = [selection for selection in self.view.sel() if selection not in protected]
        if not movable:
            return

        # Hold boundary cursors in place while the other cursors move normally.
        self.view.sel().clear()
        self.view.sel().add_all(movable)
        self.view.run_command('move', {'by': 'characters', 'forward': forward})
        self.view.sel().add_all(protected)

    def in_item_prefix(self, selection):
        return (
            self.at_name_start(selection)
            and selection.a < self._get_name_point(self.view.line(selection))
        )

    def at_name_start(self, selection):
        if not selection.empty():
            return False
        row = self.view.rowcol(selection.a)[0]
        path = self.index[row] if row < len(self.index) else ''
        return (
            path not in ('', PARENT_SYM)
            and selection.a <= self._get_name_point(self.view.line(selection))
        )


class dired_expand(TextCommand, DiredBaseCommand):
    '''Open directory(s) inline, aka treeview'''
    def run(self, edit, toggle=False):
        '''
        toggle  if True, state of directory(s) will be toggled (i.e. expand/collapse)
        '''
        self.load_index()
        # Marks should not influence expand; only actual selections count
        selected = self.get_selected(parent=False, full=True) or []

        paths = [p for p in selected if p.endswith(os.sep)]

        if len(paths) == 1:
            return self.expand_single_directory(edit, paths[0], toggle)
        elif paths:
            # working with several selections at once is very tricky, thus for reliability we should
            # recreate the entire tree, despite it is supposedly slower, but not really, because
            # one view.replace/insert() call is faster than multiple ones
            self.view.run_command('dired_refresh', {'to_expand': paths, 'toggle': toggle})
            return
        else:
            return sublime.status_message('Item cannot be expanded')

    def expand_single_directory(self, edit, path, toggle):
        '''Expand one directory is safe and fast, thus we do it here,
        but for many directories call refresh command'''
        # Capture current marks and selection (by path) for later restoration
        marked_paths = self.view.settings().get('dired_marked_paths') or []
        current_sel = list(self.view.sel())[0]

        # Use the index to find the exact line for `path`
        self.load_index()
        row_by_path = {p: i for i, p in enumerate(self.index) if p}
        row = row_by_path.get(path)
        if row is not None:
            pt = self.view.text_point(row, 0)
            line = self.view.line(pt)
        else:
            line = self.view.line(current_sel)
        self.sel = Region(line.a, line.a)
        line_content = self.view.substr(line)
        if line_content.lstrip().startswith('▾'):
            if toggle:
                self.view.run_command('dired_fold')
            return

        settings = self.view.settings()
        self.show_hidden = settings.get('dired_show_hidden_files', True)
        self.show_system = settings.get('dired_show_system_files', True)
        show_stats = settings.get('dired_show_stats', False)
        name_width_setting = settings.get('dired_name_col_width', 0)
        size_width_setting = settings.get('dired_size_col_width', 0)
        if show_stats:
            name_width_setting = max(name_width_setting, MIN_NAME_COL_WIDTH)
        tab_setting = self.view.settings().get('tab_size')
        try:
            tab_size = int(tab_setting) if tab_setting else 4
        except (TypeError, ValueError):
            tab_size = 4
        indentation_level = self.view.indentation_level(line.a)

        directory_prefix, term, extension = active_filter_query(settings)
        entries, err = self.walkdir(path, depth=indentation_level + 1, directory_prefix=directory_prefix)
        # Keep the parent's original stats or compact tag, not a reconstruction
        # of its metadata from display text. Only its icon and note can change.
        parent = line_content.replace('▸', '▾', 1)
        parent_width = 0
        if err or not entries:
            end = self._directory_label_end(line, path) - line.a
            note = err or empty_note(self.hidden_in_empty(path))
            label = parent[:end] + '\t<{}>'.format(note)
            parent_width = len(label.expandtabs(tab_size))
            if show_stats:
                padding = max(name_width_setting - parent_width, 0) + STATS_PADDING
                parent = label + ' ' * padding + SEPARATOR + parent.rpartition(SEPARATOR)[2]
            else:
                parent = label + parent[end:]

        entries, _ = filter_entries(entries, term, extension, first_match_depth=len(directory_prefix))
        rendered, new_index = format_items(
            entries,
            show_stats,
            tab_size,
            dir_sep=display_path_separator(settings),
            visibility_labels=settings.get('dired_visibility_labels', 'text'),
        )
        max_name_width = max((display_len for _, display_len, _, _ in rendered), default=0)
        max_size_width = max((len(size_part) for _, _, size_part, _ in rendered), default=0)
        desired_name_width = max(max_name_width, parent_width, MIN_NAME_COL_WIDTH)
        if show_stats and (
            desired_name_width > name_width_setting or max_size_width > size_width_setting
        ):
            expanded = set(settings.get('dired_expanded_paths') or [])
            expanded.add(path)
            settings.set('dired_expanded_paths', list(expanded))
            settings.set('dired_name_col_width', max(desired_name_width, name_width_setting))
            settings.set('dired_size_col_width', max(max_size_width, size_width_setting))
            self.view.run_command('dired_refresh')
            return
        children = render_items(rendered, name_width_setting, size_width_setting, show_stats)
        replacement = [parent] + children

        # Compute insert point for splicing children into the index
        insert_at = 1 + self.view.rowcol(line.a)[0]
        self.index = self.index[:insert_at] + new_index + self.index[insert_at:]
        self.view.settings().set('dired_index', self.index)

        dired_count = self.view.settings().get('dired_count', 0)
        self.view.settings().set('dired_count', dired_count + len(new_index))

        self.view.set_read_only(False)
        self.view.replace(edit, line, '\n'.join(replacement))
        self.view.set_read_only(True)

        # Persist expanded paths
        expanded = set(self.view.settings().get('dired_expanded_paths') or [])
        expanded.add(path)
        self.view.settings().set('dired_expanded_paths', list(expanded))

        # Re-expand subfolders previously expanded under this parent
        saved_sub_expansions = self.view.settings().get('dired_saved_sub_expansions') or {}
        sub_expanded = saved_sub_expansions.get(path) or []
        if sub_expanded:
            for sub in sorted(sub_expanded, key=lambda p: p.count(os.sep)):
                self.expand_single_directory(edit, sub, toggle=False)
            saved_sub_expansions.pop(path, None)
            self.view.settings().set('dired_saved_sub_expansions', saved_sub_expansions)

        # Restore marks
        self.view.settings().set('dired_marked_paths', marked_paths)
        self.refresh_mark_highlights()

        self.update_status(refresh=True)

        # Try to focus last selected child under this parent
        last_child = (self.view.settings().get('dired_last_child_by_parent') or {}).get(path)
        if last_child:
            child_rel = last_child.replace(self.path, '', 1)
            self.restore_sels(([child_rel], None))
        else:
            # Fallback to focusing the parent directory line
            self.restore_sels(([path.replace(self.path, '', 1)], [self.sel]))

        self.view.run_command("dired_draw_vcs_marker")
        self.update_filter_highlight()
        self.refresh_clipboard_highlights()
        if self.view.settings().get('dired_autorefresh', True):
            emit_event('add_paths', (self.view.id(), [path]))
        else:
            emit_event('stop_watch', self.view.id())


class dired_fold(TextCommand, DiredBaseCommand):
    '''
    This command used to fold/erase/shrink (whatever you like to call it) content
    of some [sub]directory (within current directory, see self.path).
    There are two cases when this command would be fired:
        1. User mean to collapse (key ←)
        2. User mean to expand   (key →)
    In first case we just erase region, however, we need to figure out which region to erase:
        (a) if cursor placed on directory item and next line(s) indented (representing content of
            the directory) — erase indented line(s);
        (b) next line is not indented, but the line of directory item is indented — erase directory
            item itself and all neighbours with the same indent;
        (c) cursor placed on file item which is indented — same as prev. (erase item and neighbours)
    In second case we need to decide if erasing needed or not:
        (a) if directory was expanded — do erase (as in 1.a), so then it’ll be filled again,
            basically it is like update/refresh;
        (b) directory was collapsed — do nothing.

    Very important, in case of actual modification of view, set valid dired_index setting
                    see DiredRefreshCommand docs for details
    '''
    sels: tuple[list[str] | None, list[Region] | None] | None

    def run(self, edit, update=None, index=None):
        '''
        update
            True when user mean to expand, i.e. no folding for collapsed directory even if indented
        index
            list returned by self.get_all(), kinda cache during DiredExpand.expand_single_directory

        Call self.fold method on each line (multiple selections/marks), restore marks and selections
        '''
        v = self.view
        self.update = update
        self.index  = index or self.get_all()
        # Marks should not influence collapse; only actual selections count
        sels = list(v.sel())

        last_child_by_parent = self.view.settings().get('dired_last_child_by_parent') or {}
        saved_sub_expansions = self.view.settings().get('dired_saved_sub_expansions') or {}
        expanded_paths = self.view.settings().get('dired_expanded_paths') or []

        base_path = self.get_path()
        parents = []
        lines = [v.line(s.a) for s in reversed(sels)]
        for line in lines:
            # Child path under the cursor before we modify the view
            child_full = self.get_fullpath_for(line)
            parent_line = self.fold(edit, line)
            if parent_line is not None:
                parent_rel = self.get_parent(parent_line, base_path)
                parents.append((parent_rel, Region(parent_line.a)))
                parent_full = base_path + parent_rel
                last_child_by_parent[parent_full] = child_full

                # Save which subfolders were expanded under this parent
                saved_sub_expansions[parent_full] = [
                    p for p in expanded_paths
                    if p.startswith(parent_full) and p != parent_full
                ]

        # If nothing was folded, keep selection and inform the user
        if not parents:
            return sublime.status_message('Nothing to collapse')

        # Persist mappings
        self.view.settings().set('dired_last_child_by_parent', last_child_by_parent)
        self.view.settings().set('dired_saved_sub_expansions', saved_sub_expansions)

        # Focus the parent directory
        names, line_starts = map(list, zip(*parents))
        sel_info = (names, line_starts)

        self.refresh_mark_highlights()
        self.restore_sels(sel_info)
        self.view.run_command("dired_draw_vcs_marker")
        self.refresh_clipboard_highlights()
        self.recreate_dired_expanded_paths_from_view()

    def fold(self, edit, line: Region) -> Region | None:
        '''
        line is a Region, on which folding is supposed to happen (or not).
        Returns the parent directory line region if a fold was performed, else None.
        '''
        line, indented_region, collapse = self.get_indented_region(line)
        if not indented_region:
            return None  # folding is not supposed to happen, so we exit
        self.apply_change_into_view(edit, line, indented_region, collapse)
        return line

    def get_indented_region(self, line):
        '''Return tuple:
            line
                Region which shall NOT be erased, can be equal to argument line or less if folding
                was called on indented file item or indented collapsed directory
            indented_region
                Region which shall be erased or blanked
            collapse
                True if indented_region shall be removed from the buffer, False
                if it shall be filled with spaces to preserve alignment.
        '''
        v = self.view
        path = self.get_fullpath_for(line)
        if path.endswith(os.sep):
            start = self._directory_label_end(line, path)
            suffix = v.substr(Region(start, line.b))
            # Sublime may have translated the note's leading tab to spaces.
            if suffix.lstrip(' \t').startswith('<'):
                show_stats = v.settings().get('dired_show_stats', False)
                if show_stats:
                    note = suffix.rpartition(SEPARATOR)[0].rstrip(' ')
                else:
                    note = suffix[:-1] if suffix.endswith(RESERVED_TAILS) else suffix
                return line, Region(start, start + len(note)), not show_stats

        current_region = v.indented_region(line.b)
        next_region    = v.indented_region(line.b + 2)

        is_dir     = 'directory' in v.scope_name(line.a)
        next_empty = next_region.empty()
        this_empty = current_region.empty()
        line_in_next = next_region.contains(line)
        this_in_next = next_region.contains(current_region)

        def __should_exit():
            collapsed_dir = self.update and (line_in_next or next_empty or this_in_next)
            item_in_root  = (not is_dir or next_empty) and this_empty
            return collapsed_dir or item_in_root

        if __should_exit():
            return (None, None, False)

        elif self.update or (is_dir and not next_empty and not line_in_next):
            indented_region = next_region

        elif not this_empty:
            indented_region = current_region
            line = v.line(indented_region.a - 2)

        else:
            return (None, None, False)

        return (line, indented_region, True)

    def apply_change_into_view(self, edit, line, indented_region, collapse):
        '''set count and index, track marks/selections, replace icon, and apply change'''
        v = self.view
        start_line = 1 + v.rowcol(line.a)[0]

        # do not set count & index on empty directory
        if collapse and not line.contains(indented_region):
            removed_count = len(v.lines(indented_region))
            dired_count = v.settings().get('dired_count', 0)
            v.settings().set('dired_count', int(dired_count) - removed_count)
            if indented_region.b == v.size():
                # MUST avoid new line at eof
                indented_region = Region(indented_region.a - 1, indented_region.b)

            end_line   = start_line + removed_count
            self.index = self.index[:start_line] + self.index[end_line:]
            v.settings().set('dired_index', self.index)

        name_point  = self._get_name_point(line)
        icon_region = Region(name_point - 2, name_point - 1)

        v.set_read_only(False)
        v.replace(edit, icon_region, '▸')
        # Apply the change to the indented region: either actually collapse
        # (remove it) or blank it out with spaces to preserve alignment.
        replacement = ''
        if not collapse:
            # Measure display columns so a literal tab keeps its original width.
            tab = v.settings().get('tab_size', 4)
            before = v.substr(Region(line.a, indented_region.a)).expandtabs(tab)
            through = v.substr(Region(line.a, indented_region.b)).expandtabs(tab)
            replacement = ' ' * (len(through) - len(before))
        v.replace(edit, indented_region, replacement)
        v.set_read_only(True)
        if self.view.settings().get('dired_autorefresh', True):
            emit_event('remove_path', (self.view.id(), self.index[start_line - 1]))
        else:
            emit_event('stop_watch', self.view.id())


class dired_up(TextCommand, DiredBaseCommand):
    def run(self, edit):
        path = self.path
        if path == 'ThisPC\\':
            self.view.run_command('dired_refresh')
            return

        remembered_selection = None
        if path:
            self.load_index()
            selections = self.get_selected(parent=False, full=False)
            if selections:
                remembered_selection = selections[0]

        parent = dirname(path.rstrip(os.sep))
        if not parent.endswith(os.sep):
            parent += os.sep
        if parent == path:
            if NT:
                parent = 'ThisPC\\'
            else:
                return

        s = self.view.settings()
        # Remember position
        if remembered_selection:
            data = s.get('dired_last_selection_by_dir', {})
            data[path] = remembered_selection
            s.set('dired_last_selection_by_dir', data)

        # Clear any persisted marks and disable active filter when navigating up
        s.set('dired_marked_paths', [])
        self.refresh_mark_highlights()
        s.set('dired_filter_enabled', False)

        view_for_reuse = (self.view if reuse_view() else None)
        goto = basename(path.rstrip(os.sep)) or path
        # Otherwise the cursor can't land on the folder we came from.
        reveal = self.hidden_in(parent, goto)
        if reveal and view_for_reuse:
            s.set('dired_show_hidden_files', True)
        view = show(
            self.view.window(),
            parent,
            reuse_view=view_for_reuse,
            project_root=project_root_for_path(self.view, parent),
            goto=goto,
            record_history=True,
        )
        if reveal and view and view != self.view:
            if not view.settings().get('dired_show_hidden_files', True):
                view.settings().set('dired_show_hidden_files', True)
                view.run_command('dired_refresh', {'goto': goto})

    def hidden_in(self, parent: str, name: str) -> bool:
        if parent == 'ThisPC\\':
            return False
        if self.view.settings().get('dired_show_hidden_files', True):
            return False
        names, error = self.list_directory(parent)
        visible = {os.path.normcase(n) for n in names}
        return not error and os.path.normcase(name) not in visible


class dired_goto(TextCommand, DiredBaseCommand):
    """
    Prompt for a new directory.
    """
    def run(self, edit):
        prompt.start('Goto:', self.view.window(), self.path, self.goto)

    def goto(self, path):
        show(self.view.window(), path, reuse_view=self.view, record_history=True,
             project_root=project_root_for_path(self.view, path))


# MARKING ###########################################################

class dired_history_back(TextCommand, DiredBaseCommand):
    """Navigate back to the previous directory state in history."""
    def run(self, edit):
        s = self.view.settings()
        history = s.get('dired_history', [])
        cursor = s.get('dired_history_cursor', 0)
        if cursor < 1:
            return sublime.status_message('No previous location')

        # Replace current entry with any edits before leaving
        history = history_replace(self.view)

        # Move back based on pre-snapshot position
        next_cursor = cursor - 1
        target = history[next_cursor]
        s.set('dired_history_cursor', next_cursor)
        self._apply_history_entry(target)


class dired_history_forward(TextCommand, DiredBaseCommand):
    """Navigate forward to the next directory state in history."""
    def run(self, edit):
        s = self.view.settings()
        history: list = s.get('dired_history', [])
        cursor = s.get('dired_history_cursor', 0)
        if cursor >= len(history) - 1:
            return sublime.status_message('No next location')

        # Replace current entry with any edits before leaving
        history = history_replace(self.view)

        # Move forward based on pre-snapshot position
        next_cursor = cursor + 1
        target = history[next_cursor]
        s.set('dired_history_cursor', next_cursor)
        self._apply_history_entry(target)


class dired_mark_extension(TextCommand, DiredBaseCommand):
    def run(self, edit):
        filergn = self.fileregion()
        if filergn.empty():
            return
        self.load_index()
        current_item = self.get_fullpath_for(self.view.line(self.view.sel()[0].a))
        _, ext = os.path.splitext(current_item)

        window = self.view.window()
        assert window
        pv = window.show_input_panel('Extension:', ext[1:], self.on_done, None, None)
        pv.run_command("select_all")

    def on_done(self, ext):
        ext = ext.strip()
        if not ext:
            return
        if not ext.startswith('.'):
            ext = '.' + ext
        # Mark all files matching the extension plus keep existing marks
        self.load_index()
        paths = set(self.view.settings().get('dired_marked_paths') or [])
        matches = [p for p in self.index if p and p != PARENT_SYM and p.endswith(ext)]
        paths.update(matches)
        self.view.settings().set('dired_marked_paths', sorted(paths))
        self.refresh_mark_highlights()
        self.update_status()


class dired_mark(TextCommand, DiredBaseCommand):
    """
    Marks or unmarks files.

    The mark can be set to True to mark a file, False to unmark a file, or 'toggle' to
    toggle the mark.

    By default only selected files are marked, but if markall is True all files are
    marked/unmarked and the selection is ignored.

    If there is no selection and mark is '*', the cursor is moved to the next line so
    successive files can be marked by repeating the mark key binding (e.g. 'm').
    """
    def run(self, edit, mark=True, markall=False, forward=True, move_cursor=True):
        assert mark in (True, False, 'toggle')

        # If there is no selection, move the cursor so the user can keep pressing 'm'
        # to mark or toggle successive files.
        should_move = (
            move_cursor
            and not markall
            and len(self.view.sel()) == 1
            and self.view.sel()[0].empty()
        )

        if should_move and not forward:
            self.move(forward)

        filergn = self.fileregion()
        if filergn.empty():
            return

        # Compute target paths
        self.load_index()
        if markall:
            targets = [p for p in self.index if p and p != PARENT_SYM]
        else:
            targets = self.get_selected(parent=False, full=True)

        paths = set(self.view.settings().get('dired_marked_paths') or [])

        if mark == 'toggle':
            for p in targets:
                if p in paths:
                    paths.discard(p)
                else:
                    paths.add(p)
        elif mark is True:
            paths.update(targets)
        else:  # mark is False
            if markall:
                paths.clear()
            else:
                for p in targets:
                    paths.discard(p)

        self.view.settings().set('dired_marked_paths', sorted(paths))
        self.refresh_mark_highlights()
        self.update_status()

        if should_move and forward:
            self.move(forward)


class dired_expand_all(TextCommand, DiredBaseCommand):
    def run(self, edit):
        # Expand all: behavior depends on filter state.
        # - If no filter is active, expand all visible directories.
        # - If a filter is active, expand one level deeper under currently
        #   expanded directories to surface matches from subfolders.
        # Ensure hidden-files preference is available for list operations
        # Ensure system-files preference is available for list operations
        s = self.view.settings()
        self.show_hidden = s.get('dired_show_hidden_files', True)
        self.show_system = s.get('dired_show_system_files', True)
        enabled = s.get('dired_filter_enabled', True)
        filter_active = enabled and (s.get('dired_filter') or s.get('dired_filter_extension'))
        expanded_paths = s.get('dired_expanded_paths') or []
        expanded_set = set(expanded_paths)

        def is_dot_dir(path: str) -> bool:
            return os.path.basename(path.rstrip(os.sep)).startswith('.')

        if not filter_active:
            self.load_index()
            dir_paths = [
                p for p in self.index
                if p and p.endswith(os.sep)
                if p not in expanded_set
                if not is_dot_dir(p)
            ]
            if not dir_paths:
                return sublime.status_message('No directories to expand')
            self.view.run_command('dired_refresh', {'to_expand': dir_paths, 'toggle': False})
            return

        # Filter active: expand children of already expanded directories
        # If nothing is expanded yet, start from the current root path
        if not expanded_paths:
            expanded_paths = [self.path]
        to_expand = set()
        for parent in expanded_paths:
            names, _ = self.list_directory(parent)
            for nm in names:
                # Build child path and normalize to dir-with-trailing-sep
                if parent:
                    child = join(parent, nm)
                    if isdir(child):
                        child_dir = child.rstrip(os.sep) + os.sep
                    else:
                        continue
                else:
                    # ThisPC root on Windows: names like "C:"; synthesize a
                    # directory path with a trailing separator
                    child_dir = nm.rstrip(os.sep) + os.sep
                if not is_dot_dir(child_dir) and child_dir not in expanded_set:
                    to_expand.add(child_dir)

        if not to_expand:
            return sublime.status_message('No child directories to expand')

        self.view.run_command('dired_refresh', {'to_expand': sorted(to_expand), 'toggle': False})


class dired_collapse_all(TextCommand, DiredBaseCommand):
    def run(self, edit):
        s = self.view.settings()
        # Collapse the deepest expanded directories (one level up)
        expanded = s.get('dired_expanded_paths') or []
        if not expanded:
            return sublime.status_message('No directories to collapse')

        def depth(p: str) -> int:
            return p.rstrip(os.sep).count(os.sep)

        # Find the maximum depth among expanded paths
        max_depth = max((depth(p) for p in expanded), default=-1)

        # Directly update the persisted expanded set and trigger a full
        # refresh. This is robust in the presence of live filters and
        # view/index drift.
        new_expanded = [p for p in expanded if depth(p) < max_depth]
        if len(new_expanded) == len(expanded):
            return sublime.status_message('Nothing to collapse')
        s.set('dired_expanded_paths', new_expanded)
        self.view.run_command('dired_refresh')


# OTHER #############################################################

class dired_toggle_hidden_files(TextCommand, DiredBaseCommand):
    def run(self, edit):
        settings = self.view.settings()
        show = settings.get('dired_show_hidden_files', True)
        settings.set('dired_show_hidden_files', not show)
        snapshot = filter_snapshots.get(self.view.id())
        if snapshot:
            snapshot.clear()

        # Stay on the current entry, or the closest one above it that is
        # still listed; from the parent link or a hint, go to the first entry.
        # An entry that H just hid is remembered: pressing H again without
        # moving returns to it.
        index, row = settings.get('dired_index') or [], self.cursor_row()
        here_and_above = [p for p in reversed(index[:row + 1]) if is_entry(p)]
        on_entry = row < len(index) and is_entry(index[row])
        hidden_from = settings.get('dired_hidden_from') or {}
        settings.erase('dired_hidden_from')
        unmoved = hidden_from.get('at') == [self.path, self.cursor_point()]
        self.view.run_command('dired_refresh')

        index, row = settings.get('dired_index') or [], self.cursor_row()
        if unmoved and hidden_from['entry'] in index:
            return self.go_to(index, hidden_from['entry'])
        if on_entry and index[row:row + 1] == here_and_above[:1]:
            return  # the refresh kept the cursor on its entry

        entries = [p for p in index if is_entry(p)]
        candidates = here_and_above if on_entry else []
        target = next((p for p in candidates if p in entries), None)
        target = target or next(iter(entries), None)
        if target:
            self.go_to(index, target)
        if on_entry:
            settings.set('dired_hidden_from', {
                'entry': here_and_above[0],
                'at': [self.path, self.cursor_point()],
            })

    def go_to(self, index: list[str], entry: str) -> None:
        line = self.view.line(self.view.text_point(index.index(entry), 0))
        self._add_sels([Region(self._get_name_point(line))])

    def cursor_row(self) -> int:
        return self.view.rowcol(self.cursor_point())[0]

    def cursor_point(self) -> int:
        selections = self.view.sel()
        return selections[0].b if selections else 0


def is_entry(indexed: str) -> bool:
    return indexed not in ('', PARENT_SYM)


class dired_toggle_system_files(TextCommand):
    def run(self, edit):
        # Toggle for files with the 'system' attribute (Windows).
        #   Files with 'hidden+system' are only shown if show_hidden is On.
        show = self.view.settings().get('dired_show_system_files', True)
        self.view.settings().set('dired_show_system_files', not show)
        self.view.run_command('dired_refresh')


# MOUSE INTERACTIONS #################################################

class dired_doubleclick(TextCommand, DiredBaseCommand):
    def run_(self, _, args):
        view = self.view
        s = view.settings()
        if s.get("dired_path"):
            if 'directory' in view.scope_name(view.sel()[0].a):
                view.run_command("dired_expand", {"toggle": True})
            else:
                view.run_command("dired_select", {"other_group": True})


def unavailable_item_message(path):
    try:
        os.stat(os.path.normpath(path))
    except OSError as error:
        message = path_error(path, error)
        if message:
            return message
        if not isinstance(error, (FileNotFoundError, NotADirectoryError)):
            return str(error)
    return 'File does not exist ({0})'.format(basename(path.rstrip(os.sep)) or path)


def existing_directories(paths):
    """Deduplicate directory paths and discard paths removed since the last refresh."""
    return list(dict.fromkeys(path for path in paths if isdir(path) or directory_link_remains(path)))


def directory_link_remains(path):
    if NT:
        try:
            return is_windows_directory_link(os.lstat(os.path.normpath(path)))
        except OSError:
            pass
    return False


def format_stats(entry: ListingItem, show_stats: bool, date_format='%d.%m.%Y %H:%M'):
    if not show_stats:
        return '', ''
    if entry.is_dir:
        size_part = 'DIR'
    elif entry.size is not None:
        size_part = f"{entry.size:,}".replace(",", ".")
    else:
        return '', ''
    if isinstance(entry.mtime, float):
        timestamp = datetime.fromtimestamp(entry.mtime).strftime(date_format)
    else:
        timestamp = entry.mtime or ''
    return size_part, timestamp


def _format_path_for_display(path: str, settings) -> str:
    value = (settings.get('dired_display_path_separator') or 'native').lower()
    if value in ('posix', 'unix', '/'):
        return path.replace('\\', '/')
    if value in ('windows', 'nt', '\\'):
        return path.replace('/', '\\')
    return path


def format_items(items, show_stats, tab_size, dir_sep: str, visibility_labels: str):
    rendered = []
    new_index = []
    for e in items:
        indent = '\t' * e.depth
        if e.is_dir:
            icon = '▾' if e.expanded else '▸'
            note = f'\t<{e.note}>' if e.note else ''
            base_line = f"{indent}{icon} {e.name}{dir_sep}{note}"
        else:
            base_line = f"{indent}≡ {e.name}"
        display_len = len(base_line.expandtabs(tab_size))
        size_part, timestamp = format_stats(e, show_stats)
        flags = ('H' if e.hidden else '') + ('E' if e.excluded else '')
        if show_stats:
            suffix = f'  {timestamp}' if timestamp else ''
            if flags:
                if visibility_labels == 'none':
                    label = COMPACT_TAGS[flags]
                elif visibility_labels == 'short':
                    label = flags
                else:
                    label = VISIBILITY_LABELS[flags]
                suffix += f' {label}'
        else:
            suffix = COMPACT_TAGS[flags] if flags or e.name.endswith(RESERVED_TAILS) else ''
        rendered.append((base_line, display_len, size_part, suffix))
        new_index.append(e.full_path)
    return rendered, new_index


def render_items(items, name_width, size_width, show_stats):
    lines = []
    for base_line, display_len, size_part, suffix in items:
        if show_stats:
            padding = max(name_width - display_len + STATS_PADDING, STATS_PADDING)
            size_aligned = size_part.rjust(size_width)
            base_line += f"{' ' * padding}{SEPARATOR}{size_aligned}"
        lines.append(base_line + suffix)
    return lines
