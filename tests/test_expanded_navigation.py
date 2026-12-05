import os
import tempfile

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser.show import retarget_dired_view


class ExpandedNavigationTest(DeferrableViewTestCase):
    def test_down_enters_scoped_child_with_spaces_preference(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        folder = os.path.join(directory.name, 'folder')
        child = os.path.join(folder, 'child.txt')
        os.mkdir(folder)
        with open(child, 'w'):
            pass

        self.view.assign_syntax('Packages/FileBrowser/dired.sublime-syntax')
        self.view.settings().set('dired_autorefresh', False)
        self.view.settings().set('git_path', False)
        self.view.settings().set('hg_path', False)
        # Model a global spaces preference without changing the tester's preferences.
        key = 'translate_tabs_to_spaces'
        settings = sublime.load_settings('dired.sublime-settings')
        self.view.settings().set(key, settings.get(key, True))
        retarget_dired_view(self.view, directory.name, goto='folder')
        self.view.run_command('dired_expand')
        yield lambda: child in self.view.settings().get('dired_index')

        name = self.view.find('child.txt', 0, sublime.LITERAL).a
        self.assertTrue(self.view.match_selector(name, 'dired.item.file string.name.file.dired'),
                        self.view.scope_name(name))
        self.view.run_command('dired_next_line', {'forward': True})
        self.assertEqual(list(self.view.sel()), [sublime.Region(name)])
