# coding: utf8
import sublime
from sublime import status_message, ok_cancel_dialog, load_settings, save_settings, Region
from sublime_plugin import ListInputHandler, TextCommand, WindowCommand
import os
from os.path import isdir, basename

from .common import DiredBaseCommand, display_path
from .dired_misc import open_in_new_window
from .lib.utils import directory_key
from .show import show


def load_jump_points():
    return load_settings('dired.sublime-settings').get('dired_jump_points', {})


def save_jump_points(points, reverse=False):
    if reverse:
        points = dict((n, t) for t, n in points.items())
    load_settings('dired.sublime-settings').set('dired_jump_points', points)
    save_settings('dired.sublime-settings')


def jump_points():
    sorted_jp = sorted(load_jump_points().items(), key=lambda x: x[0].lower())
    return sorted_jp


def jump_targets():
    return load_jump_points()


def jump_names():
    return {t: n for n, t in load_jump_points().items()}


class dired_jump(WindowCommand):
    handler = None

    def run(self, bookmark=None, new_window=False):
        if bookmark is None:
            self.window.run_command('show_overlay', {
                'overlay': 'command_palette', 'command': 'dired_jump',
                'args': {'new_window': new_window},
            })
            return

        handler, self.handler = self.handler, None
        target = load_jump_points().get(bookmark)
        if not target:
            return

        if new_window == 'auto':  # Older custom key bindings.
            smart = load_settings('dired.sublime-settings').get('dired_smart_jump', False)
            new_window = not smart or bool(self.window.views())
        jump_to(self.window, bookmark, target, new_window or bool(handler and handler.ctrl))

    def input_description(self):
        return 'Jump To Folder'

    def input(self, args):
        if 'bookmark' not in args:
            self.handler = JumpPointInputHandler(self.window.active_view())
            return self.handler
        return None


class JumpPointInputHandler(ListInputHandler):
    def __init__(self, view):
        self.view = view
        self.ctrl = False

    def name(self):
        return 'bookmark'

    def placeholder(self):
        return ''

    def list_items(self):
        points = jump_points()
        if not points:
            hint = 'No jump points. Press P in a browser to add one.'
            return [sublime.ListInputItem(hint, None)]

        width = max(len(name) for name, _ in points)
        items = [
            sublime.ListInputItem(f'{name:<{width}}  {display_path(path)}', name)
            for name, path in points
        ]
        return items, self.initial_index(points)

    def initial_index(self, points):
        path = self.view and self.view.settings().get('dired_path')
        if not path:
            return 0

        current = directory_key(path)
        origin = self.view.settings().get('dired_jump_origin')
        targets = [directory_key(path) for _, path in points]
        if origin != current and origin in targets:
            return targets.index(origin)
        return next((i for i, target in enumerate(targets) if target != current), 0)

    def preview(self, value):
        return '[ctrl+enter] to open in a new window' if value else ''

    def want_event(self):
        return True

    def validate(self, value, event=None):
        return value is not None

    def confirm(self, value, event=None):
        self.ctrl = (event or {}).get('modifier_keys', {}).get('ctrl', False)


def jump_to(window, name, target, new_window):
    if not isdir(target):
        msg = f"Can't jump to '{name} → {target}'.\n\nRemove that jump point?"
        if ok_cancel_dialog(msg):
            points = load_jump_points()
            points.pop(name, None)
            save_jump_points(points)
            view = window.active_view()
            if view and view.settings().get('dired_path'):
                view.run_command('dired_refresh')
        return False

    if new_window:
        open_in_new_window([target])
    else:
        browse_jump(window, target)
    return True


def browse_jump(window, target):
    view = browser_for_jump(window, target)
    origin = view and directory_key(view.settings().get('dired_path'))
    browser = show(window, target, reuse_view=view, record_history=True)
    if browser and origin and origin != directory_key(target):
        browser.settings().set('dired_jump_origin', origin)


def browser_for_jump(window, target):
    view = window.active_view()
    if view and view.settings().get('dired_path'):
        return view

    key = directory_key(target)
    browsers = [v for v in window.views() if v.settings().get('dired_path')]
    matching = next((v for v in browsers
                     if directory_key(v.settings().get('dired_path')) == key), None)
    return matching or next((v for v in browsers
                             if not v.settings().get('dired_rename_mode')), None)


class dired_edit_jump_point(TextCommand, DiredBaseCommand):
    def run(self, edit, item=False):
        self.names = jump_names()
        self.project_path = item and item[1] or self.path
        self.item = item
        name = item and item[0] or self.names.get(self.project_path)
        if not name:
            prompt = 'Create jump point:'
            name = basename(self.project_path.rstrip(os.sep))
        else:
            prompt = 'Edit jump point (clear to Remove):'
        self.view.window().show_input_panel(prompt, name, self.edit_jump_point, None, None)

    def edit_jump_point(self, name):
        if name:  # edit or create jump point
            for t, n in self.names.items():
                if n == name:
                    msg = "The jump point with name '{0}' is already exists ({1})\n\n".format(n, t)
                    msg += "Do you want to overwrite it?"
                    if ok_cancel_dialog(msg):
                        del self.names[t]
                    else:
                        return
            self.names[self.project_path] = name
            status_message("Jump point for this directory was set to '{0}'".format(name))
        elif self.project_path in self.names:
            del self.names[self.project_path]
            status_message("Jump point for this directory was removed")
        else:
            status_message("Jump point wasn't created")
            return
        save_jump_points(self.names, reverse=True)
        if self.item:
            self.view.run_command('dired_jump_list', {"reuse": True})
        else:
            self.view.run_command('dired_refresh')


class dired_jump_list_render(TextCommand):
    def run(self, edit):
        self.view.erase(edit, Region(0, self.view.size()))
        self.view.insert(edit, 0, self.render())
        self.view.sel().clear()
        pt = self.view.text_point(3, 0)
        self.view.sel().clear()
        self.view.sel().add(Region(pt, pt))
        self.view.set_read_only(True)

    def render(self):
        self.view_width = 79
        self.col_padding = 2
        self.jump_points = [[n, t] for n, t in jump_points()]
        self.names = [n for n, t in jump_points()]
        content = "Jump to…\n" + "—" * self.view_width + "\n\n"

        if len(self.names) > 0:
            self.max_len_names = max([len(n) for n, _ in jump_points()])
            self.view.settings().set('dired_project_count', len(self.names))
        else:
            content += "Jump list is empty!\n\nAdd a folder to your jump list by pressing P (shift + p)\nwhile you are browsing that folder in FileBrowser"

        for p in self.jump_points:
            content += '★ {0}→{1}\n'.format(self.display_name(p[0]), self.display_path(p[1]))
        return content

    def display_name(self, name):
        return name + " " * (self.max_len_names - len(name) + self.col_padding)

    def display_path(self, folder):
        display = display_path(folder)
        label_characters = self.view_width - 4 - (self.col_padding*2) - self.max_len_names
        if len(display) > label_characters:
            chars = int(label_characters/2)
            display = display[:chars] + "…" + display[-chars:]
        return " " * self.col_padding + display


class dired_jump_list(TextCommand):
    def run(self, edit, reuse=False):
        if reuse:
            view = self.view
            view.set_read_only(False)
        else:
            view = self.view.window().new_file()

        view.set_name("FileBrowser: Jump List")
        view.set_scratch(True)
        view.assign_syntax('Packages/FileBrowser/dired_jumplist.sublime-syntax')
        view.settings().set('line_numbers', False)
        view.settings().set('draw_centered', True)
        view.run_command('dired_jump_list_render')
        sublime.active_window().focus_view(view)


class dired_project_next_line(TextCommand, DiredBaseCommand):
    def run(self, edit, forward=None):
        assert forward in (True, False), 'forward must be set to True or False'

        count = self.view.settings().get('dired_project_count', 0)
        files = Region(self.view.text_point(3, 0), self.view.text_point(count + 3 - 1, 0))

        if files.empty():
            return

        pt = self.view.sel()[0].a
        line = self.next_line(forward, pt, files)

        self.view.sel().clear()
        self.view.sel().add(Region(line.a, line.a))


class dired_project_select(TextCommand):
    def run(self, edit):
        pt = self.view.sel()[0].a
        row, col = self.view.rowcol(pt)
        points = [[n, t] for n, t in jump_points()]
        current_project = [points[row - 3][1]]
        settings = load_settings('dired.sublime-settings')
        smart_jump = settings.get('dired_smart_jump', False)
        if smart_jump and len(self.view.window().views()) == 1:
            show(self.view.window(), current_project[0], record_history=True)
        else:
            self.view.run_command("dired_open_in_new_window", {"project_folder": current_project})

        self.view.close()


class dired_project_edit_jump_point(TextCommand):
    def run(self, edit):
        pt = self.view.sel()[0].a
        row, _ = self.view.rowcol(pt)
        points = [[n, t] for n, t in jump_points()]
        current_project = points[row - 3]
        self.view.run_command("dired_edit_jump_point", {"item": current_project})
