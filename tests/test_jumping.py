import os
import tempfile
from unittest import mock

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser import jumping
from FileBrowser.lib import jump_points
from FileBrowser.lib.show import create_dired_view, retarget_dired_view


class JumpPanelTest(DeferrableViewTestCase):
    def test_enter_alternates_between_the_last_two_jump_points(self):
        retarget_dired_view(self.browser, self.points['B'])
        self.open_panel()
        self.pick('C')

        for name in ('B', 'C', 'B'):
            self.pick(self.open_panel())
            self.assertEqual(self.browser.settings().get('dired_path'), self.points[name])

    def test_first_jump_skips_current_folder_and_cancel_preserves_return_point(self):
        retarget_dired_view(self.browser, self.points['A'])
        self.assertEqual(self.open_panel(), 'B')
        self.pick('B')

        self.points['Z'] = self.points.pop('A')
        self.assertEqual(self.open_panel(), 'Z')
        self.command.handler.cancel()
        self.assertEqual(self.open_panel(), 'Z')

        del self.points['Z']
        self.assertEqual(self.open_panel(), 'C')

    def test_picker_text_includes_the_path_and_starts_with_an_empty_prompt(self):
        self.points['Work'] = self.points.pop('B')
        handler = self.command.input({})
        items, _ = handler.list_items()
        self.assertEqual(self.command.input_description(), 'Jump To Folder')
        self.assertEqual(handler.placeholder(), '')
        self.assertEqual(items[0].text, 'A     ' + jumping.display_path(self.points['A']))
        self.assertEqual(items[-1].text, 'Work  ' + jumping.display_path(self.points['Work']))
        self.assertEqual(items[-1].value, 'Work')

    def test_ctrl_enter_requests_a_new_window_without_retargeting(self):
        retarget_dired_view(self.browser, self.points['A'])
        self.open_panel()
        self.assertEqual(self.command.handler.preview('B'),
                         '[ctrl+enter] to open in a new window')
        with mock.patch.object(jumping, 'open_in_new_window') as launch:
            self.pick('B', ctrl=True)
        launch.assert_called_once_with([self.points['B']])
        self.assertEqual(self.browser.settings().get('dired_path'), self.points['A'])

    def test_palette_enter_from_editor_reuses_a_browser_without_changing_project(self):
        retarget_dired_view(self.browser, self.points['C'])
        editor = self.window.new_file()
        self.addCleanup(editor.close)
        folders = self.window.folders()
        self.window.run_command('dired_jump')
        yield 100
        self.window.run_command('select')
        yield lambda: self.browser.settings().get('dired_path') == self.points['A']
        self.assertEqual(self.window.active_view(), self.browser)
        self.assertFalse(editor.settings().has('dired_path'))
        self.assertEqual(self.window.folders(), folders)

    def test_enter_from_editor_opens_a_browser_when_none_exists(self):
        self.browser.close()
        editor = self.window.new_file()
        self.addCleanup(editor.close)
        self.open_panel()
        self.pick('C')
        browser = self.window.active_view()
        self.assertNotEqual(browser, editor)
        self.addCleanup(browser.close)
        self.assertEqual(browser.settings().get('dired_path'), self.points['C'])
        self.assertFalse(editor.settings().has('dired_path'))

    def test_list_help_is_not_an_entry_and_ctrl_enter_browses_locally(self):
        retarget_dired_view(self.browser, self.points['C'])
        self.browser.run_command('dired_jump_list')
        listing = self.window.active_view()
        self.addCleanup(lambda: listing.close() if listing.is_valid() else None)
        footer = listing.find('^--$', 0)
        self.assertNotEqual(footer.a, -1)
        row, _ = listing.rowcol(footer.a)
        self.assertEqual(row, 10)  # row 5 + five newlines
        for offset, text in enumerate((
            '--',
            '',
            '  [enter]      to open the path in a new window',
            '  [ctrl+enter] to just open a Browser here',
            '  [P]          to rename the short name',
        )):
            pt = listing.text_point(row + offset, 0)
            self.assertEqual(listing.substr(listing.line(pt)), text)
            if text:
                self.assertTrue(listing.match_selector(pt, 'comment - dired.item.projects'))
        listing.run_command('dired_project_select', {'new_window': False})
        self.assertEqual(self.window.active_view(), self.browser)
        self.assertEqual(self.browser.settings().get('dired_path'), self.points['A'])

    def setUp(self):
        super().setUp()
        root = tempfile.TemporaryDirectory()
        self.addCleanup(root.cleanup)
        self.points = {name: os.path.join(root.name, name, '') for name in 'ABC'}
        for path in self.points.values():
            os.mkdir(path)

        points = mock.patch.object(jump_points, 'load', return_value=self.points)
        points.start()
        self.addCleanup(points.stop)
        # Newly opened browsers would otherwise launch VCS processes in the fixture.
        vcs = mock.patch('FileBrowser.dired_misc.CallVCS')
        vcs.start()
        self.addCleanup(vcs.stop)

        self.command = jumping.dired_jump(self.window)
        self.browser = create_dired_view(self.window)
        self.addCleanup(lambda: self.browser.close() if self.browser.is_valid() else None)
        self.browser.settings().set('dired_autorefresh', False)

    def open_panel(self):
        handler = self.command.input({})
        items, index = handler.list_items()
        return items[index].value

    def pick(self, name, ctrl=False):
        self.command.handler.confirm(name, {'modifier_keys': {'ctrl': ctrl}})
        self.command.run(bookmark=name)
