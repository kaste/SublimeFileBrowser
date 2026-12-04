import os
from pathlib import Path
import tempfile
from unittest.mock import patch

import sublime
from unittesting import DeferrableTestCase

from FileBrowser.show import create_dired_view, retarget_dired_view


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
