import os
import tempfile
from unittest import mock

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser import jumping
from FileBrowser.show import create_dired_view, retarget_dired_view


class JumpPanelTest(DeferrableViewTestCase):
    def test_enter_alternates_between_the_last_two_jump_points(self):
        retarget_dired_view(self.browser, self.points['B'])
        self.open_panel()
        self.pick(2)  # B -> C, rather than the default A

        for name in ('B', 'C', 'B'):
            index = self.open_panel()
            self.pick(index)
            self.assertEqual(self.browser.settings().get('dired_path'), self.points[name])

    def test_first_jump_skips_current_folder_and_cancel_preserves_return_point(self):
        retarget_dired_view(self.browser, self.points['A'])
        self.assertEqual(self.open_panel(), 1)
        self.pick(1)

        self.points['Z'] = self.points.pop('A')
        self.assertEqual(self.open_panel(), 2)
        self.pick(-1)
        self.assertEqual(self.open_panel(), 2)

        del self.points['Z']
        self.assertEqual(self.open_panel(), 1)  # Only C differs from the current B.

    def setUp(self):
        super().setUp()
        root = tempfile.TemporaryDirectory()
        self.addCleanup(root.cleanup)
        self.points = {name: os.path.join(root.name, name, '') for name in 'ABC'}
        for path in self.points.values():
            os.mkdir(path)

        points = mock.patch.object(jumping, 'load_jump_points', return_value=self.points)
        points.start()
        self.addCleanup(points.stop)
        panel = mock.patch.object(sublime.Window, 'show_quick_panel')
        self.panel = panel.start()
        self.addCleanup(panel.stop)

        self.browser = create_dired_view(self.window)
        self.addCleanup(self.browser.close)
        self.browser.settings().set('dired_autorefresh', False)
        self.browser.settings().set('git_path', False)
        self.browser.settings().set('hg_path', False)

    def open_panel(self):
        self.browser.run_command('dired_jump')
        return self.panel.call_args.kwargs['selected_index']

    def pick(self, index):
        self.panel.call_args.args[1](index)
