import os
from pathlib import Path
import tempfile
from unittest.mock import patch

import sublime
from unittesting import DeferrableTestCase

from FileBrowser.lib.common import DiredBaseCommand, FilterSnapshot, filter_snapshots
from FileBrowser.prompt import dired_complete
from FileBrowser.lib.show import create_dired_view, retarget_dired_view


class SidebarExcludesTest(DeferrableTestCase):
    def test_folder_patterns_use_complete_names_and_path_components(self):
        yield from self.project({'path': str(self.root)})
        self.patterns('folder_exclude_patterns', [
            'Trash-*', 'FDIR?', 'build[12]', 'old*cache', 'part/leaf/', 'pdir/item/*',
            '//anchor/out', '//star/*/cache', '//dbl/**/cache', '//q/a?b',
            self.absolute_pattern('absolute/cache'),
        ])
        hidden = [
            'Trash-13', 'n/FDIRa', 'build[12]', 'n/part/leaf', 'pdir/item/child',
            'anchor/out', 'star/a/b/cache', 'dbl/a/cache', 'q/axb', 'absolute/cache', 'old-cache',
        ]
        visible = [
            'n/FDIRab', 'build1', 'n/xpart/leaf', 'n/part/leaf_extra', 'pdir/item',
            'n/anchor/out', 'star/cache', 'dbl/cache', 'q/a/b', 'n/absolute/cache', 'old/cache',
        ]
        for path in hidden + visible:
            (self.root / path).mkdir(parents=True, exist_ok=True)
        files = ['n/Trash-13', 'pdir/item/direct.py', 'n/part/leaf/in.py']
        for path in files:
            (self.root / path).touch()
        rows = self.walk(self.root)
        for path in hidden + files[-1:]:
            self.assertNotIn(path, rows)
        for path in visible + files[:2]:
            self.assertIn(path, rows)

    def test_folder_rule_matching_the_project_folder_hides_its_folders(self):
        app = self.root / 'outer' / 'app'
        (app / 'sub' / 'deep').mkdir(parents=True)
        (app / 'file.py').touch()
        yield from self.project({'path': str(app)})
        self.patterns('folder_exclude_patterns', ['outer/app'])

        # Sublime's sidebar shows only the files here, too.
        self.assertEqual(self.command.list_directory(str(app)), (['file.py'], ''))
        self.assertEqual(self.command.list_directory(str(app / 'sub')), ([], ''))

    def test_folder_sources_context_and_relative_project_paths(self):
        key = 'folder_exclude_patterns'
        yield from self.assert_sources_and_roots(key, directories=True)

    def test_file_patterns_distinguish_components_anchors_and_directory_targets(self):
        app = self.root / 'app'
        app.mkdir()
        yield from self.project({'path': str(app)})
        self.patterns('file_exclude_patterns', [
            '*.pyc', 'b[ae]r.py', 'unit?.log', 'mid/at', self.root.name + '/app/above.py',
            './dot.py', '//anchor/x.py', self.absolute_pattern('app/abs.py'), '//exact/qend',
            '//tree/qend/', 'part/leaf/', 'trfile.py/', '//star/*/e.py', '//dbl/**/e.py',
            '//q/a?b', 'Case.py', 'data*.bin',
        ])
        hidden = [
            'pkg/module.pyc', 'b[ae]r.py', 'unit3.log', 'n/mid/at/in.py', 'other/mid/at',
            'above.py', 'anchor/x.py', 'abs.py', 'tree/qend/in.py', 'n/part/leaf/in.py',
            'star/a/e.py', 'star/a/b/e.py', 'dbl/a/e.py', 'dbl/a/b/e.py', 'q/axb', 'Case.py',
            'data-2025.bin', 'exact/qend/in.py',
        ]
        visible = [
            'pkg/module.py', 'dir.pyc/in.py', 'bar.py', 'unit34.log', 'xmid/at/in.py',
            'mid/at_extra/in.py', 'n/above.py', 'dot.py', 'n/anchor/x.py', 'n/abs.py',
            'n/tree/qend/in.py', 'part/leaf', 'trfile.py', 'star/e.py',
            'dbl/e.py', 'q/a/b', 'data/keep.bin',
        ]
        if sublime.platform() == 'linux':
            visible.append('case.py')
        for path in hidden + visible:
            (app / path).parent.mkdir(parents=True, exist_ok=True)
            (app / path).touch()
        rows = self.walk(app)
        for path in hidden:
            self.assertNotIn(path, rows)
        directories = ['dir.pyc', 'other/mid', 'exact/qend', 'tree/qend', 'n/part/leaf']
        for path in visible + directories:
            self.assertIn(path, rows)

    def test_file_sources_context_and_relative_project_paths(self):
        yield from self.assert_sources_and_roots('file_exclude_patterns', directories=False)

    def test_hidden_toggle_restores_excluded_files_and_folders_to_the_index(self):
        self.patterns('file_exclude_patterns', ['*.pyc'])
        self.patterns('folder_exclude_patterns', ['build'])
        for directory in ['build', 'cache.pyc']:
            (self.root / directory).mkdir()
        for file in ['cache.pyc/build', 'cache.pyc/drop.pyc', 'drop.pyc', 'keep.py']:
            (self.root / file).touch()
        retarget_dired_view(self.view, str(self.root), goto='cache.pyc' + os.sep + 'build')

        def indexed():
            return {Path(row).relative_to(self.root).as_posix() for row in
                    self.settings.get('dired_index') if os.path.isabs(row)}

        visible = {'keep.py', 'cache.pyc', 'cache.pyc/build'}
        self.assertEqual(indexed(), visible)
        self.view.run_command('dired_toggle_hidden_files')
        self.assertEqual(indexed(), visible | {'build', 'drop.pyc', 'cache.pyc/drop.pyc'})
        self.view.run_command('dired_toggle_hidden_files')
        self.assertEqual(indexed(), visible)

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

        before_goto = self.settings.get('dired_index')
        with patch.object(sublime.Window, 'show_input_panel', wraps=self.window.show_input_panel) as prompt:
            self.view.run_command('dired_goto')
        _, value, submit, _, _ = prompt.call_args.args
        self.assertEqual(value, str(inner) + os.sep)
        self.window.run_command('hide_panel', {'cancel': True})
        submit(value)
        self.assertEqual(self.settings.get('dired_index'), before_goto)

        retarget_dired_view(self.view, str(inner))
        self.assertIn(private, self.settings.get('dired_index'))
        self.assertNotIn(public, self.settings.get('dired_index'))

    def test_editor_sidebar_uses_inner_root_in_either_declaration_order(self):
        outer, inner = self.nested_folders()
        editor = self.window.open_file(str(self.inner / 'main.py'))
        yield lambda: not editor.is_loading()
        for folders in [(outer, inner), (inner, outer)]:
            yield from self.project(*folders)
            yield lambda: self.window.folders() == [f['path'] for f in folders]
            self.window.focus_view(editor)
            self.window.run_command('dired', {'immediate': True, 'single_pane': True,
                                              'project': True, 'other_group': 'left'})
            listing = self.window.active_view()
            with self.subTest(folders=folders):
                self.assert_inner_listing(listing)

    def test_direct_single_pane_open_matches_a_fresh_open(self):
        yield from self.project(*self.nested_folders())
        editor = self.window.open_file(str(self.inner / 'main.py'))
        yield lambda: not editor.is_loading()
        self.view.close()
        args = {'immediate': True, 'single_pane': True}
        self.window.run_command('dired', args)
        listing = self.window.active_view()
        self.assert_inner_listing(listing)
        fresh_index = listing.settings().get('dired_index')

        retarget_dired_view(listing, str(self.root), goto=os.path.join('inner', 'main.py'))
        self.assertIn(str(self.inner / 'outer-only.py'), listing.settings().get('dired_index'))
        self.window.focus_view(editor)
        self.window.run_command('dired', args)
        self.assertEqual(self.window.active_view(), listing)
        self.assertEqual(listing.settings().get('dired_index'), fresh_index)

    def test_choosing_same_directory_as_project_root_records_history(self):
        yield from self.project(*self.nested_folders())
        retarget_dired_view(self.view, str(self.root), goto='inner')
        self.view.run_command('dired_select')
        self.assertEqual(self.settings.get('dired_path'), str(self.inner) + os.sep)
        before_choice = self.settings.get('dired_index')
        with patch.object(sublime.Window, 'show_quick_panel') as panel:
            self.window.run_command('dired', {'project': True, 'single_pane': True})
        choose_folder = panel.call_args.args[1]
        choose_folder(self.window.folders().index(str(self.inner)))
        self.assert_inner_listing(self.view)

        self.view.run_command('dired_history_back')
        self.assertEqual(self.settings.get('dired_index'), before_choice)
        self.view.run_command('dired_history_forward')
        self.assert_inner_listing(self.view)

    def test_same_directory_preview_toggles_only_in_the_same_tree(self):
        yield from self.project(*self.nested_folders())
        sub = self.inner / 'sub'
        sub.mkdir()
        for name in ['outer-only.py', 'inner-only.py']:
            (sub / name).touch()
        retarget_dired_view(self.view, str(self.root), goto=os.path.join('inner', 'sub'))
        self.view.run_command('dired_preview')
        preview, = (v for v in self.window.views() if v.settings().get('dired_preview_container'))
        self.assertIn(str(sub / 'outer-only.py'), preview.settings().get('dired_index'))

        retarget_dired_view(self.view, str(self.inner), goto='sub')
        self.view.run_command('dired_preview')
        self.assertIn(preview, self.window.views())
        self.assertIn(str(sub / 'inner-only.py'), preview.settings().get('dired_index'))
        self.assertNotIn(str(sub / 'outer-only.py'), preview.settings().get('dired_index'))
        self.view.run_command('dired_preview')
        self.assertNotIn(preview, self.window.views())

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
        self.settings.set('dired_hidden_files_patterns', [])
        self.settings.set('binary_file_patterns', [])
        self.command = DiredBaseCommand()
        self.command.view = self.view

    def nested_folders(self):
        self.inner = self.root / 'inner'
        self.inner.mkdir()
        for name in ['main.py', 'outer-only.py', 'inner-only.py']:
            (self.inner / name).touch()
        return [
            {'path': str(self.root), 'file_exclude_patterns': ['inner-only.py']},
            {'path': str(self.inner), 'file_exclude_patterns': ['outer-only.py']},
        ]

    def assert_inner_listing(self, view):
        self.assertEqual(view.settings().get('dired_path'), str(self.inner) + os.sep)
        self.assertIn(str(self.inner / 'inner-only.py'), view.settings().get('dired_index'))
        self.assertNotIn(str(self.inner / 'outer-only.py'), view.settings().get('dired_index'))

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
        expected = names - {'global', 'sibling', 'anchored'}
        self.assertEqual(set(self.command.list_directory(str(sibling / 'src'))[0]), expected)
        self.patterns(key, ['syntax'], 'dired.sublime-settings')
        yield lambda: self.settings.get(key) == ['syntax']
        self.assertEqual(set(self.command.list_directory(str(sibling / 'src'))[0]), expected)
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
                self.settings.set('dired_show_hidden_files', True)
                entries, error = self.command.walkdir(str(root / 'src'))
                self.assertEqual(error, '')
                self.assertEqual({e.name for e in entries if e.excluded}, excluded)
                self.settings.set('dired_show_hidden_files', False)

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
