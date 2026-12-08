import os
from pathlib import Path
import tempfile
from unittest.mock import patch

import sublime
from unittesting import DeferrableTestCase

from FileBrowser.lib.show import create_dired_view, retarget_dired_view


class HiddenHintsTest(DeferrableTestCase):
    def test_expanded_folder_counts_what_it_hides(self):
        self.tree('cache/a.pyc', 'cache/b.pyc', 'void/', 'keep.py')
        retarget_dired_view(self.view, str(self.root))
        to_expand = [self.dir('cache'), self.dir('void')]
        self.view.run_command('dired_refresh', {'to_expand': to_expand})
        self.assertIn('<2 hidden>', self.line_of('cache'))
        self.assertIn('<empty>', self.line_of('void'))

        # Expanding a single row says the same.
        retarget_dired_view(self.view, str(self.root), goto='cache')
        self.view.run_command('dired_expand')
        self.assertIn('<2 hidden>', self.line_of('cache'))

    def test_listing_without_visible_files_says_what_h_would_add(self):
        for tree, hint in [
            (['src/', 'a.pyc', 'b.pyc'], '(2 files hidden - press H to show)'),
            (['src/', 'a.pyc', '__pycache__/'], '(2 entries hidden - press H to show)'),
            (['src/', '__pycache__/'], None),
            (['src/', 'a.pyc', 'keep.py'], None),
        ]:
            with self.subTest(tree=tree):
                root = Path(tempfile.mkdtemp(dir=self.root))
                self.tree(*tree, root=root)
                retarget_dired_view(self.view, str(root))
                hints = [self.view.substr(r) for r in self.hint_regions()]
                self.assertEqual(hints, [hint] if hint else [])
                if hint:
                    self.assertEqual(self.settings.get('dired_index')[-1], '')

    def test_entering_a_folder_whose_entries_are_all_hidden_shows_them(self):
        self.tree('__pycache__/a.pyc', '__pycache__/b.pyc', 'keep.py')
        pycache = self.root / '__pycache__'
        retarget_dired_view(self.view, str(self.root))
        self.assertFalse(self.settings.get('dired_show_hidden_files'))

        retarget_dired_view(self.view, str(pycache))
        self.assertTrue(self.settings.get('dired_show_hidden_files'))
        self.assertIn(str(pycache / 'a.pyc'), self.settings.get('dired_index'))

        # Hiding them again on purpose sticks, and says what is hidden.
        self.view.run_command('dired_toggle_hidden_files')
        self.assertFalse(self.settings.get('dired_show_hidden_files'))
        hints = [self.view.substr(r) for r in self.hint_regions()]
        self.assertEqual(hints, ['(2 files hidden - press H to show)'])
        parent, = self.view.find_by_selector('dired.item.parent_dir')
        self.assertEqual(list(self.view.sel()), [sublime.Region(parent.a)])

        # From the parent link, showing them goes to the first entry.
        self.view.run_command('dired_toggle_hidden_files')
        self.assertEqual(self.selected(), str(pycache / 'a.pyc'))

    def test_right_moves_within_the_hint(self):
        self.tree('a.pyc')
        retarget_dired_view(self.view, str(self.root))
        self.view.run_command('dired_toggle_hidden_files')
        hint, = self.hint_regions()
        self.view.sel().clear()
        self.view.sel().add(hint.a)
        with patch('sublime.status_message') as status:
            self.view.run_command('dired_move_horizontal', {'forward': True})
        self.assertEqual(list(self.view.sel()), [sublime.Region(hint.a + 1)])
        status.assert_not_called()

    def test_toggling_h_keeps_the_entry_or_the_closest_one_above(self):
        self.tree('a.py', 'b.pyc', 'c.py')
        self.settings.set('dired_show_hidden_files', True)
        retarget_dired_view(self.view, str(self.root), goto='c.py')
        self.view.run_command('dired_toggle_hidden_files')
        self.assertEqual(self.selected(), str(self.root / 'c.py'))

        self.view.run_command('dired_toggle_hidden_files')
        retarget_dired_view(self.view, str(self.root), goto='b.pyc')
        self.view.run_command('dired_toggle_hidden_files')
        self.assertEqual(self.selected(), str(self.root / 'a.py'))

    def test_toggling_h_twice_returns_to_the_entry_it_hid(self):
        self.tree('a.py', 'b.pyc', 'c.py')
        self.settings.set('dired_show_hidden_files', True)
        retarget_dired_view(self.view, str(self.root), goto='b.pyc')
        self.view.run_command('dired_toggle_hidden_files')
        self.view.run_command('dired_toggle_hidden_files')
        self.assertEqual(self.selected(), str(self.root / 'b.pyc'))

        # Unless the cursor moved in between.
        self.view.run_command('dired_toggle_hidden_files')
        self.view.run_command('dired_next_line', {'forward': True})
        self.view.run_command('dired_toggle_hidden_files')
        self.assertEqual(self.selected(), str(self.root / 'c.py'))

    def test_going_up_from_a_hidden_folder_shows_it_in_the_parent(self):
        self.tree('__pycache__/a.pyc', 'keep.py', 'other/')
        pycache = self.root / '__pycache__'
        retarget_dired_view(self.view, str(pycache))
        self.settings.set('dired_show_hidden_files', False)

        self.view.run_command('dired_up')
        self.assertEqual(self.settings.get('dired_path'), str(self.root) + os.sep)
        self.assertTrue(self.settings.get('dired_show_hidden_files'))
        self.assertEqual(self.selected(), str(pycache) + os.sep)

        # Leaving a visible folder leaves the setting alone.
        self.settings.set('dired_show_hidden_files', False)
        retarget_dired_view(self.view, str(self.root / 'other'))
        self.view.run_command('dired_up')
        self.assertFalse(self.settings.get('dired_show_hidden_files'))

    def setUp(self):
        super().setUp()
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        # Listings start git in their directory. On Windows, a running process
        # keeps its working directory from being deleted.
        vcs = patch('FileBrowser.dired_misc.CallVCS')
        vcs.start()
        self.addCleanup(vcs.stop)
        existing = {w.id() for w in sublime.windows()}
        sublime.run_command('new_window')
        self.window, = (w for w in sublime.windows() if w.id() not in existing)
        self.addCleanup(self.window.run_command, 'close_window')
        self.view = create_dired_view(self.window)
        self.settings = self.view.settings()
        self.settings.set('dired_autorefresh', False)
        self.settings.set('dired_show_hidden_files', False)
        self.settings.set('dired_hidden_files_patterns', ['*.pyc', '__pycache__'])
        self.settings.set('dired_header', False)

    def tree(self, *paths, root=None):
        for path in paths:
            target = (root or self.root) / path
            if path.endswith('/'):
                target.mkdir(parents=True, exist_ok=True)
            else:
                target.parent.mkdir(parents=True, exist_ok=True)
                target.touch()

    def dir(self, name):
        return str(self.root / name) + os.sep

    def line_of(self, name):
        row = self.settings.get('dired_index').index(self.dir(name))
        return self.view.substr(self.view.line(self.view.text_point(row, 0)))

    def hint_regions(self):
        return self.view.find_by_selector('comment.hint.dired')

    def selected(self):
        row = self.view.rowcol(self.view.sel()[0].b)[0]
        return self.settings.get('dired_index')[row]
