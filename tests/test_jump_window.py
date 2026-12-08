import os
import tempfile
from unittest import mock

import sublime
from unittesting import DeferrableTestCase

from FileBrowser import dired_misc
from FileBrowser.lib import jump_points


class JumpWindowTest(DeferrableTestCase):
    def test_select_foregrounds_the_project_with_its_browser(self):
        yield from self.check_jump('left')

    def test_select_foregrounds_the_project_even_without_a_browser(self):
        yield from self.check_jump(False)

    def check_jump(self, placement):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        before = {w.id() for w in sublime.windows()}
        self.addCleanup(self.close_new_windows, before)
        sublime.run_command('new_window')
        source, = (w for w in sublime.windows() if w.id() not in before)
        existing = before | {source.id()}
        points = {'Target': os.path.join(folder.name, '')}

        activate = sublime.Window.bring_to_front
        with mock.patch.object(jump_points, 'load', return_value=points), \
                mock.patch.object(dired_misc, 'CallVCS'), \
                mock.patch.object(dired_misc, 'sublime', wraps=sublime) as api, \
                mock.patch.object(sublime.Window, 'bring_to_front', autospec=True,
                                  side_effect=activate) as front:
            api.active_window.return_value = source
            api.load_settings.return_value = {'dired_open_on_jump': placement}
            source.new_file().run_command('dired_jump_list')
            jump_list = source.active_view()
            jump_list.run_command('dired_project_select')

            yield lambda: any(w.id() not in existing and w.folders()
                              for w in sublime.windows())
            target, = (w for w in sublime.windows() if w.id() not in existing)
            yield lambda: front.called
            front.assert_called_with(target)
            yield lambda: sublime.active_window() == target
            self.assertNotIn(jump_list, source.views())
            self.assertEqual(len(target.folders()), 1)
            self.assertTrue(os.path.samefile(target.folders()[0], folder.name))
            self.assertEqual(self.browser_paths(source), [])
            paths = self.browser_paths(target)
            if placement:
                self.assertEqual(len(paths), 1)
                self.assertTrue(os.path.samefile(paths[0], folder.name))
            else:
                self.assertEqual(paths, [])

    def browser_paths(self, window):
        return [path for view in window.views()
                if (path := view.settings().get('dired_path'))]

    def close_new_windows(self, existing):
        for window in sublime.windows():
            if window.id() not in existing:
                window.run_command('close_window')
