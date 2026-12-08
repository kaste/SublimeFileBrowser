import os
from os.path import join, expanduser

import sublime
from sublime import Region
from sublime_plugin import TextCommand

from .lib.common import DiredBaseCommand
from .lib.prompt import choose_directory_completion, is_directory, validate_directory


class dired_complete(TextCommand, DiredBaseCommand):
    """
    An internal command executed when the user has pressed Tab in our directory prompt.
    """
    def run(self, edit):
        content, path, prefix = self.get_content()
        if not validate_directory(path or content):
            return

        completions, error = self.get_completions(path, prefix)
        if error:
            return  # content of path is unavailable (access, permission, etc.)
        if not completions:
            return sublime.status_message('No matches')

        new_content = self.get_new_content(path, prefix, completions)

        if new_content:
            self.fill_prompt(edit, new_content)
        else:
            choose_directory_completion(self.view, path, completions)

    def fill_prompt(self, edit, new_content):
        self.view.replace(edit, Region(0, self.view.size()), new_content)
        eol = self.view.size()
        self.view.sel().clear()
        self.view.sel().add(Region(eol, eol))
        return

    def get_content(self):
        content = expanduser(self.view.substr(Region(0, self.view.size())))
        path, prefix = (content, '') if is_directory(content) else os.path.split(content)
        return (content, path, prefix)

    def get_completions(self, path, prefix):
        '''return tuple (completion(list, may be empty), error(boolean))'''
        # The input panel isn't the listing: use the active view's tree context.
        window = self.view.window() or sublime.active_window()
        context_view = window.active_view() or self.view
        self.show_hidden = context_view.settings().get('dired_show_hidden_files', True)
        self.show_system = context_view.settings().get('dired_show_system_files', True)
        dirs, error = self.list_only_dirs(path, context_view=context_view)
        if error:
            sublime.error_message(
                'FileBrowser:\n\n'
                ' Content is unavailable\n\n'
                '\t{0}\n\n\t{1}'
                .format(path, error)
            )
            return ([], True)
        completions = [n for n in dirs if n.upper().startswith(prefix.upper())]
        return (completions, False)

    def get_new_content(self, path, prefix, completions):
        common = os.path.commonprefix([f.upper() for f in completions])
        if len(completions) == 1:
            new_content = join(path, completions[0]) + os.sep
        elif common and common > prefix:
            new_content = join(path, common)
        else:
            new_content = ''
        return new_content
