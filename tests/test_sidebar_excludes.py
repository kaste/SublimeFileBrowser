import os
from pathlib import Path
import tempfile
from unittest.mock import patch

import sublime
from unittesting import DeferrableTestCase

from FileBrowser.common import DiredBaseCommand, FilterSnapshot, filter_snapshots
from FileBrowser.prompt import dired_complete
from FileBrowser.show import create_dired_view, retarget_dired_view


class SidebarExcludesTest(DeferrableTestCase):
    def test_folder_patterns_use_complete_names_and_path_components(self):
        yield from self.project({'path': str(self.root)})
        self.patterns('folder_exclude_patterns', [
            '.Trash-*', 'FDIR?', 'build[12]', 'old*cache', 'part/leaf/', 'pdir/item/*',
            '//anchor/out', '//star/*/cache', '//dbl/**/cache', '//q/a?b',
            self.absolute_pattern('absolute/cache'),
        ])
        hidden = [
            '.Trash-13', 'n/FDIRa', 'build[12]', 'n/part/leaf', 'pdir/item/child',
            'anchor/out', 'star/a/b/cache', 'dbl/a/cache', 'q/axb', 'absolute/cache', 'old-cache',
        ]
        visible = [
            'n/FDIRab', 'build1', 'n/xpart/leaf', 'n/part/leaf_extra', 'pdir/item',
            'n/anchor/out', 'star/cache', 'dbl/cache', 'q/a/b', 'n/absolute/cache', 'old/cache',
        ]
        for path in hidden + visible:
            (self.root / path).mkdir(parents=True, exist_ok=True)
        files = ['n/.Trash-13', 'pdir/item/direct.py', 'n/part/leaf/in.py']
        for path in files:
            (self.root / path).touch()
        rows = self.walk(self.root)
        for path in hidden + files[-1:]:
            self.assertNotIn(path, rows)
        for path in visible + files[:2]:
            self.assertIn(path, rows)

    def test_folder_sources_context_and_relative_project_paths(self):
        key = 'folder_exclude_patterns'
        yield from self.assert_sources_and_roots(key, directories=True)

    def test_entering_a_nested_row_keeps_the_outer_tree_rules(self):
        inner = self.root / 'inner'
        for name in ['private', 'public']:
            (inner / name).mkdir(parents=True)
        yield from self.project(
            {'path': str(self.root), 'folder_exclude_patterns': ['private']},
            {'path': str(inner), 'folder_exclude_patterns': ['public']},
        )
        retarget_dired_view(self.view, str(self.root), goto='inner')
        self.view.run_command('dired_expand')
        public = str(inner / 'public') + os.sep
        private = str(inner / 'private') + os.sep
        self.assertIn(public, self.settings.get('dired_index'))
        self.assertNotIn(private, self.settings.get('dired_index'))
        self.view.run_command('dired_select')
        self.assertEqual(self.settings.get('dired_path'), str(inner) + os.sep)
        self.assertIn(public, self.settings.get('dired_index'))
        self.assertNotIn(private, self.settings.get('dired_index'))

        panel = self.window.show_input_panel('Directory:', '', None, None, None)
        self.assertEqual(dired_complete(panel).get_completions(str(inner), ''), (['public'], False))
        self.window.run_command('hide_panel', {'cancel': True})

        retarget_dired_view(self.view, str(inner))
        self.assertIn(private, self.settings.get('dired_index'))
        self.assertNotIn(public, self.settings.get('dired_index'))

    def test_hidden_toggle_keeps_listing_index_and_completion_consistent(self):
        self.patterns('folder_exclude_patterns', ['.Trash-*', '//src/generated'])
        yield from self.project({'path': str(self.root)})
        self.settings.set('dired_hidden_files_patterns', 'scratch[0-9]')
        for path in ['.Trash-4', 'scratch1', 'scratchA', 'src/generated']:
            (self.root / path).mkdir(parents=True)
        hit = self.root / 'src/generated/hit.py'
        hit.touch()
        src = str(self.root / 'src') + os.sep
        retarget_dired_view(self.view, str(self.root))
        self.view.run_command('dired_refresh', {'to_expand': [src]})
        generated = str(hit.parent) + os.sep
        self.assertNotIn(generated, self.settings.get('dired_index'))
        self.assertEqual(self.command.list_only_dirs(src), ([], ''))

        # A focused filter panel may already have cached the hidden-off tree.
        filter_snapshots[self.view.id()] = FilterSnapshot()
        self.addCleanup(filter_snapshots.pop, self.view.id(), None)
        self.view.run_command('dired_refresh')
        self.view.run_command('dired_toggle_hidden_files')
        self.assertIn(generated, self.settings.get('dired_index'))
        self.assertEqual(self.command.list_only_dirs(src), (['generated'], ''))
        filter_snapshots.pop(self.view.id())
        self.view.run_command('dired_refresh', {'to_expand': [generated]})
        self.assertIn(str(hit), self.settings.get('dired_index'))
        self.view.run_command('dired_toggle_hidden_files')
        index = self.settings.get('dired_index')
        self.assertNotIn(generated, index)
        self.assertNotIn(str(hit), index)
        self.assertNotIn(str(self.root / '.Trash-4') + os.sep, index)
        self.assertNotIn(str(self.root / 'scratch1') + os.sep, index)
        self.assertIn(str(self.root / 'scratchA') + os.sep, index)

    def setUp(self):
        super().setUp()
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        existing = {w.id() for w in sublime.windows()}
        sublime.run_command('new_window')
        self.window, = (w for w in sublime.windows() if w.id() not in existing)
        self.addCleanup(self.window.run_command, 'close_window')
        self.view = create_dired_view(self.window)
        self.settings = self.view.settings()
        self.settings.set('dired_autorefresh', False)
        self.settings.set('dired_show_hidden_files', False)
        self.settings.set('dired_hidden_files_patterns', [])
        self.settings.set('binary_file_patterns', [])
        self.command = DiredBaseCommand()
        self.command.view = self.view

    def assert_sources_and_roots(self, key, *, directories):
        outer, inner = self.root / 'app', self.root / 'app/nested'
        sibling, outside = self.root / 'app2', self.root / 'app3'
        names = {'global', 'outer', 'inner', 'sibling', 'anchored', 'project-setting', 'syntax', 'view'}
        for root in [inner, sibling, outside]:
            for name in names:
                path = root / 'src' / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.mkdir() if directories else path.touch()
        self.patterns(key, ['global', '//src/anchored'])
        folders = [{'path': str(r), 'name': r.name.upper(), key: [n]} for r, n in
                   [(sibling, 'sibling'), (inner, 'inner'), (outer, 'outer')]]
        data = {'folders': folders, 'settings': {key: ['project-setting']}}
        self.window.set_project_data(data)
        yield lambda: self.settings.get(key) == ['project-setting'] and len(self.window.folders()) == 3
        self.patterns(key, ['syntax'], 'dired.sublime-settings')
        yield lambda: self.settings.get(key) == ['syntax']
        self.settings.set(key, ['view'])

        # project_data preserves relative paths; window.folders returns absolute roots.
        for folder in folders:
            folder['path'] = os.path.relpath(folder['path'], self.root)
        with patch.object(sublime.Window, 'project_file_name', return_value=str(self.root / 'p.sublime-project')), \
                patch.object(sublime.Window, 'project_data', return_value=data):
            for tree, root, excluded in [
                (outer, inner, {'global', 'outer'}),
                (inner / 'src', inner, {'global', 'inner', 'anchored'}),
                (sibling, sibling, {'global', 'sibling', 'anchored'}),
                (outside, outside, {'global'}),
                (self.root, inner, {'global', 'outer'}),
            ]:
                self.settings.set('dired_path', str(tree) + os.sep)
                items, error = self.command.list_directory(str(root / 'src'))
                self.assertEqual(error, '')
                self.assertEqual(set(items), names - excluded, (tree, root))

    def patterns(self, key, values, resource='Preferences.sublime-settings'):
        settings = sublime.load_settings(resource)
        if settings.has(key):
            self.addCleanup(settings.set, key, settings.get(key))
        else:
            self.addCleanup(settings.erase, key)
        settings.set(key, values)

    def project(self, *folders):
        self.window.set_project_data({'folders': list(folders)})
        yield lambda: len(self.window.folders()) == len(folders)

    def walk(self, directory):
        entries, error = self.command.walkdir(str(directory), auto_expand=6)
        self.assertEqual(error, '')
        return {Path(row.full_path).relative_to(directory).as_posix() for row in entries}

    def absolute_pattern(self, path):
        # Sublime spells C:\Users as /C/Users.
        drive, rest = os.path.splitdrive((self.root / path).as_posix())
        return '/' + drive.rstrip(':') + rest if drive else rest
