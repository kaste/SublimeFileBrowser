import json
from pathlib import Path
import plistlib
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser import listing_color_schemes as schemes
from FileBrowser.show import create_dired_view, retarget_dired_view


class ListingSchemeTest(DeferrableViewTestCase):
    def test_jump_list_inherits_the_editor_scheme_and_keeps_an_override_on_reuse(self):
        editor = self.window.new_file()
        self.addCleanup(editor.close)
        editor.run_command('dired_jump_list')
        jump_list, = (v for v in self.window.views() if v.name() == 'FileBrowser: Jump List')
        self.addCleanup(jump_list.close)

        self.assertEqual(jump_list.syntax().scope, 'text.dired_jump_list')
        self.assertEqual(jump_list.settings().get('color_scheme'),
                         editor.settings().get('color_scheme'))

        jump_list.settings().set('color_scheme', 'Breakers.sublime-color-scheme')
        jump_list.run_command('dired_jump_list', {'reuse': True})
        self.assertEqual(jump_list.settings().get('color_scheme'), 'Breakers.sublime-color-scheme')

    def test_refreshed_dired_view_respects_a_buffer_scheme_override(self):
        view = create_dired_view(self.window)
        self.addCleanup(view.close)
        # A Git status process can keep its working directory locked on Windows.
        with patch('FileBrowser.dired_misc.CallVCS'), tempfile.TemporaryDirectory() as directory:
            retarget_dired_view(view, directory)
            settings = view.settings()
            override = next(name + schemes.EXTENSION for name in ('Celeste', 'Mariana')
                            if name + schemes.EXTENSION != settings.get('color_scheme'))
            settings.set('color_scheme', override)
            yield 0  # Let view settings listeners run.
            self.assertEqual(settings.get('color_scheme'), override)

    def test_open_listings_drive_generation_and_follow_project_changes(self):
        light = 'Celeste' + schemes.EXTENSION
        dark = 'Mariana' + schemes.EXTENSION
        other = 'Breakers' + schemes.EXTENSION

        existing = {w.id() for w in sublime.windows()}
        sublime.run_command('new_window')
        window, = (w for w in sublime.windows() if w.id() not in existing)
        self.addCleanup(window.run_command, 'close_window')
        self.assertIsNone(window.project_file_name())
        window.set_project_data({'settings': {
            'color_scheme': 'auto',
            'light_color_scheme': light,
            'dark_color_scheme': dark,
        }})

        with tempfile.TemporaryDirectory() as tmp, \
                patch.object(schemes, 'output_directory', return_value=Path(tmp)), \
                patch.object(schemes, '_used', {}), patch.object(schemes, '_ready', set()), \
                patch.object(schemes, '_defaults', (light,)):
            root = Path(tmp)
            view = create_dired_view(window)
            self.addCleanup(lambda: view.close() if view.is_valid() else None)
            yield lambda: (root / light).exists() and (root / dark).exists()
            self.assertEqual(view.settings().get('color_scheme'), 'auto')

            stamp = (root / light).stat().st_mtime_ns
            window.set_project_data({'settings': {'color_scheme': other}})
            yield lambda: (root / other).exists()
            self.assertEqual(schemes._used[view.id()], {light, dark, other})

            window.set_project_data({'settings': {'color_scheme': light}})
            yield lambda: view.settings().get('color_scheme') == light
            self.assertEqual((root / light).stat().st_mtime_ns, stamp)
            self.assertTrue((root / other).exists())

            view.close()
            yield lambda: not (root / other).exists()
            self.assertEqual(set(root.iterdir()), {root / light})

    def test_sublime_merges_defaults_but_prefers_a_rule_in_the_base_tmtheme(self):
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp:
            directory = Path(tmp)
            name = directory.name + '_FileBrowser'
            source = 'Packages/User/{0}/{1}.tmTheme'.format(directory.name, name)
            base = directory / (name + '.tmTheme')
            base.write_bytes(plistlib.dumps({'name': name, 'settings': [
                {'settings': {'foreground': '#aabbcc', 'background': '#001122',
                              'line_diff_added': '#070'}},
                {'scope': 'item.modified.dired', 'settings': {'foreground': '#f09609'}},
                {'scope': 'text.dired string', 'settings': {'foreground': '#66bb88'}},
                {'scope': 'dired.marked.file', 'settings': {'foreground': '#6b8'}},
            ]}))
            yield lambda: source in sublime.find_resources(base.name)
            self.view.settings().set('color_scheme', source)
            self.view.assign_syntax('Packages/FileBrowser/dired.sublime-syntax')
            native_mark = self.view.style_for_scope('dired.marked.file')
            self.assertEqual(native_mark['foreground'], '#66bb88')
            self.assertNotIn('background', native_mark)

            filename = name + schemes.EXTENSION
            content = self.render(source, {'modified': '#fff'})
            schemes.synchronize(directory / 'generated', {filename: content})

            def fg(scope):
                return self.view.style_for_scope(scope)['foreground']

            yield lambda: fg('item.untracked.dired') == '#007700'
            self.assertEqual(fg('item.modified.dired'), '#f09609')  # scheme > setting
            self.assertEqual(fg('text.dired dired.item.file string.name.file.dired'), '#66bb88')
            self.assertEqual(fg('item.untracked.other'), '#aabbcc')  # no leakage
            self.assertEqual(self.view.style_for_scope('dired.marked.file'), native_mark)
            directory_mark = self.view.style_for_scope('dired.marked.directory')
            self.assertEqual(directory_mark['background'], '#66bb88')
            self.assertEqual(self.view.settings().get('color_scheme'), source)
            # A separate, hand-written JSON customization beats the generated
            # extension too; it doesn't have to replace the base tmTheme.
            (directory / filename).write_text(json.dumps({'rules': [
                {'scope': 'item.untracked.dired', 'foreground': '#ffeecc'},
            ]}))
            yield lambda: fg('item.untracked.dired') == '#ffeecc'
            content = self.render(source, {'modified': '#fff'})
            schemes.synchronize(directory / 'generated', {filename: content})
            yield lambda: 'background' not in self.view.style_for_scope('item.untracked.dired')
            self.assertEqual(fg('item.untracked.dired'), '#ffeecc')
            self.assertEqual(self.view.style_for_scope('dired.marked.directory'), directory_mark)

    def test_visibility_styles_names_and_stats_but_not_icons_or_slashes(self):
        # The directory rules use One Dark's existing selectors; files exercise
        # package fallbacks with the same H-over-E precedence.
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp:
            directory = Path(tmp)
            name = directory.name + '_visibility'
            source = 'Packages/User/{0}/{1}.tmTheme'.format(directory.name, name)
            rules = [{'settings': {'foreground': '#dddddd', 'background': '#222222'}}]
            for flag, color in [('dired.fileattr.hidden', '#66bbff'),
                                ('dired.excluded', '#68717d')]:
                scopes = [flag + ' string.name.directory' + suffix
                          for suffix in ('.dired', '.stats.dired')]
                if flag == 'dired.excluded':
                    scopes = [s + ' - dired.fileattr.hidden' for s in scopes]
                rules.append({'scope': ', '.join(scopes), 'settings': {'foreground': color}})
            (directory / (name + '.tmTheme')).write_bytes(plistlib.dumps({'settings': rules}))
            yield lambda: source in sublime.find_resources(name + '.tmTheme')
            overrides = {'hidden': '#abcdef', 'excluded': '#123456'}
            content = self.render(source, overrides)
            schemes.synchronize(directory / 'generated', {name + schemes.EXTENSION: content})

            self.view.assign_syntax(schemes.BROWSE_SYNTAX)
            text = '\n'.join(label + '  \u200b42' + suffix
                             for label in ('▸ folder/', '≡ sample.py')
                             for suffix in ('', ' H', ' E', ' HE'))
            self.view.run_command('append', {'characters': text})

            def color(row, col):
                scope = self.view.scope_name(self.view.text_point(row, col))
                return self.view.style_for_scope(scope)['foreground']

            yield lambda: color(5, 2) == '#abcdef'
            for row, expected in [(1, '#66bbff'), (2, '#68717d'), (3, '#66bbff'),
                                  (5, '#abcdef'), (6, '#123456'), (7, '#abcdef')]:
                with self.subTest(row=row):
                    baseline = 0 if row < 4 else 4
                    self.assertEqual(color(row, 2), expected)
                    self.assertEqual(color(row, 15), expected)  # stats
                    self.assertEqual(color(row, 0), color(baseline, 0))
                    if row < 4:
                        self.assertEqual(color(row, 8), color(0, 8))  # slash
                    else:
                        self.assertEqual(color(row, 9), expected)  # extension

    def test_bundled_browse_scheme_styles_visibility(self):
        source = 'Packages/FileBrowser/dired.hidden-tmTheme'
        self.view.assign_syntax(schemes.COMPACT_SYNTAX)
        self.view.settings().set('color_scheme', source)
        self.view.run_command('append', {'characters': '≡ sample.py\u2063\n▸ folder/\u2062'})

        def color(row, col):
            scope = self.view.scope_name(self.view.text_point(row, col))
            return self.view.style_for_scope(scope)['foreground']

        self.assertEqual(color(0, 2), '#53718e')
        self.assertEqual(color(0, 9), '#53718e')
        self.assertEqual(color(1, 2), '#747d86')
        self.assertNotEqual(color(1, 8), '#747d86')

    def test_scope_override_samples_each_scheme_before_deriving_mark_colors(self):
        for name in ('Celeste', 'Mariana'):
            source = name + schemes.EXTENSION
            content = self.render(source, {'file': {'foreground': 'scope(markup.changed)'},
                                           'copied': {'background': 'scope(markup.changed)'}})
            rules = json.loads(content[len(schemes.HEADER):])['rules']
            expected = self.view.style_for_scope('markup.changed')['foreground']
            file, = (r for r in rules if r['name'] == 'FileBrowser: file')
            self.assertEqual(file['foreground'], expected)
            marked, = (r for r in rules if sublime.score_selector('dired.marked.file', r['scope']))
            self.assertEqual(marked['background'], expected)
            copied, = (r for r in rules if r['name'] == 'FileBrowser: copied')
            self.assertEqual(copied['background'], expected)

    def test_breakers_keeps_normal_text_but_styles_listing_tokens_and_regions(self):
        source = 'Breakers.sublime-color-scheme'
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp:
            contents = self.render(source, {
                'file': {'foreground': '#427351', 'background': '#fff', 'font_style': 'italic'},
                'marked': {'foreground': 'background()', 'background': '#fff'},
                'rename': '#a23b35',
            })
            yellowish = self.view.style()['yellowish']
            schemes.synchronize(Path(tmp), {'Breakers' + schemes.EXTENSION: contents})
            self.view.assign_syntax('Packages/FileBrowser/dired.sublime-syntax')
            text = 'Root\n——[RENAME MODE]——\n≡ sample.txt\u200b 42'
            self.view.run_command('append', {'characters': text})
            style = self.view.style_for_scope
            yield lambda: style('item.modified.dired')['foreground'] == yellowish
            expected_colors = [('sample', '#427351'), ('.txt', '#427351'), ('RENAME', '#a23b35')]
            for text, expected in expected_colors:
                scope = self.view.scope_name(self.view.find(text, 0, sublime.LITERAL).a)
                self.assertEqual(style(scope)['foreground'], expected, scope)
            # Edited names take the color of the [RENAME MODE] label.
            self.assertEqual(style('dired.renamed')['background'], '#a23b35')
            name = style(self.view.scope_name(self.view.find('sample', 0).a))
            self.assertEqual(name['background'], '#ffffff')
            self.assertTrue(name['italic'])
            marked = style('dired.marked.file')
            self.assertEqual(marked['foreground'], self.view.style()['background'])
            self.assertEqual(marked['background'], '#ffffff')
            self.assertNotEqual(style('text.plain')['foreground'], '#427351')

    def test_sublime_evaluates_expressions_in_names_and_derived_region_colors(self):
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp:
            directory = Path(tmp)
            filename = directory.name + schemes.EXTENSION
            source = 'Packages/User/{}/{}'.format(directory.name, filename)
            (directory / filename).write_text(json.dumps({
                'variables': {'--greenish': '#00c800'},
                'globals': {'background': '#000000', 'foreground': '#ffffff'},
                'rules': [{'scope': 'test.sample', 'foreground': '#c8c8c8'}],
            }))
            yield lambda: source in sublime.find_resources(filename)
            content = self.render(source, {
                'file': 'color(scope(test.sample) blend(background() 50%))',
                'directory': {'foreground': 'var(--greenish)'},
            })
            schemes.synchronize(directory / 'generated', {filename: content})

            style = self.view.style_for_scope
            yield lambda: style('dired.marked.file').get('background') == '#646464'
            self.assertEqual(style('dired.cut.file')['foreground'], '#464646')
            self.assertEqual(style('dired.marked.directory')['background'], '#00c800')
            self.assertEqual(style('dired.cut.directory')['foreground'], '#008c00')

    def render(self, source, overrides):
        return schemes.render(self.view, source, [overrides])


class SchemeFilesTest(unittest.TestCase):
    def test_style_layers_run_from_shared_to_scheme_specific(self):
        overrides = {'*': {'file': '#aaa', 'modified': '#333'},
                     'One Dark (SL)': {'modified': '#f80'}}
        self.assertEqual(schemes.style_layers(overrides, 'One Dark (SL)'),
                         [overrides['*'], overrides['One Dark (SL)']])
        self.assertEqual(schemes.style_layers(overrides, 'Breakers'), [overrides['*']])

    def test_save_resamples_sources_but_not_the_generated_extension(self):
        output = schemes.output_directory()
        filename = 'Example' + schemes.EXTENSION
        listener = schemes.DiredColorSchemeListener()

        with patch.object(schemes, '_ready', {'Example'}), \
                patch.object(schemes.sublime, 'set_timeout') as schedule:
            def save(path):
                listener.on_post_save(SimpleNamespace(file_name=lambda: str(path)))

            save(output / filename)
            schedule.assert_not_called()

            for source in (output.parent / filename, output / 'Example.tmTheme'):
                save(source)
                schedule.assert_called_once()
                schedule.reset_mock()

    def test_shared_previews_generate_once_and_survive_until_last_user_closes(self):
        syntax = 'Packages/FileBrowser/dired.sublime-syntax'
        settings = {'syntax': syntax, 'color_scheme': 'Mariana' + schemes.EXTENSION}
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        root = Path(directory.name)

        with patch.object(schemes, '_used', {}), patch.object(schemes, '_ready', set()), \
                patch.object(schemes, '_defaults', ()), \
                patch.object(schemes, 'output_directory', return_value=root), \
                patch.object(schemes, 'render', return_value=schemes.HEADER + '{}') as render:
            watchers = [
                SimpleNamespace(sources=None, view=SimpleNamespace(
                    id=lambda i=i: i, settings=lambda: settings))
                for i in range(4)
            ]
            for name in ('Mariana', 'Breakers', 'Mariana'):
                settings['color_scheme'] = name + schemes.EXTENSION
                for watcher in watchers:
                    schemes.ListingSchemeWatcher.on_settings_changed(watcher)

            self.assertEqual(render.call_count, 2)
            self.assertEqual(len(schemes._used), 4)
            for history in schemes._used.values():
                expected = {name + schemes.EXTENSION for name in ('Mariana', 'Breakers')}
                self.assertEqual(history, expected)
            schemes._used.pop(0)
            schemes.prune_unused()
            self.assertEqual(len(list(root.iterdir())), 2)

    def test_highlight_setting_rewrites_only_visibility_rules_in_cached_scheme(self):
        filename = 'Mariana' + schemes.EXTENSION
        settings = {'color_scheme': filename}
        visibility = {'FileBrowser: hidden', 'FileBrowser: excluded'}

        with tempfile.TemporaryDirectory() as tmp, \
                patch.object(schemes.sublime, 'load_settings', return_value=settings), \
                patch.object(schemes, 'output_directory', return_value=Path(tmp)), \
                patch.multiple(schemes, _ready=set(), _used={}, _defaults=(),
                               _overrides=None, _highlight_visibility=True):
            def rules():
                schemes.settings_changed()
                content = (Path(tmp) / filename).read_text(encoding='utf-8')
                return json.loads(content[len(schemes.HEADER):])['rules']

            default = rules()
            self.assertTrue(visibility.issubset({r['name'] for r in default}))
            settings['dired_highlight_hidden_and_excluded'] = False
            self.assertEqual(rules(), [r for r in default if r['name'] not in visibility])
            del settings['dired_highlight_hidden_and_excluded']
            self.assertEqual(rules(), default)

    def test_rules_only_extension_does_not_keep_an_uninstalled_base_alive(self):
        name = 'Example'
        filename = name + schemes.EXTENSION
        customization = '// Generated by another plugin\n' + json.dumps({
            'rules': [{'scope': 'comment', 'foreground': '#123456'}],
        })
        for suffix in ('.tmTheme', schemes.EXTENSION):
            with self.subTest(suffix=suffix), tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)
                base = root / 'Base' / (name + suffix)
                foreign = root / 'Foreign' / filename
                output = root / 'User' / 'FileBrowser'
                for directory in (base.parent, foreign.parent, output):
                    directory.mkdir(parents=True)
                if suffix == '.tmTheme':
                    base.write_bytes(plistlib.dumps({'settings': [
                        {'settings': {'foreground': '#abcdef'}},
                    ]}))
                else:
                    base.write_text('{"globals": {"foreground": "#abcdef"}}')
                foreign.write_text(customization)
                handwritten = output / ('Handwritten' + schemes.EXTENSION)
                handwritten.write_text('{}')

                def resources(pattern):
                    return ['Packages/' + p.relative_to(root).as_posix()
                            for p in root.rglob(pattern)]

                def path(resource):
                    return root / resource[len('Packages/'):]

                source = 'Packages/Base/' + base.name
                with patch.multiple(schemes.sublime, find_resources=resources,
                                    load_resource=lambda r: path(r).read_text(),
                                    load_binary_resource=lambda r: path(r).read_bytes()), \
                        patch.object(schemes, 'render', return_value=schemes.HEADER + '{}'), \
                        patch.object(schemes, 'output_directory', return_value=output), \
                        patch.multiple(schemes, _used={1: {source}}, _defaults=(), _ready=set()):
                    schemes.ensure_schemes({source})
                    self.assertTrue((output / filename).is_file())
                    base.unlink()
                    schemes.prune_unused()
                    schemes.ensure_schemes({source})
                    self.assertEqual(list(output.iterdir()), [handwritten])
                    self.assertEqual(handwritten.read_text(), '{}')
                    self.assertEqual(foreign.read_text(), customization)
                    self.assertNotIn(name, schemes._ready)

    def test_generated_extension_does_not_keep_an_uninstalled_scheme_alive(self):
        name = 'Sone (alt)' + schemes.EXTENSION
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            schemes.synchronize(root, {name: schemes.HEADER + '{}'})

            def resources(pattern):
                return ['Packages/User/FileBrowser/' + name] if pattern == name else []

            with patch.object(schemes.sublime, 'find_resources', side_effect=resources), \
                    patch.object(schemes.sublime, 'load_resource') as load, \
                    patch.object(schemes, 'output_directory', return_value=root), \
                    patch.object(schemes, '_defaults', (name,)), \
                    patch.object(schemes, '_used', {1: {name}}), \
                    patch.object(schemes, '_ready', {schemes.scheme_name(name)}):
                schemes.prune_unused()
                self.assertFalse((root / name).exists())
                self.assertFalse(schemes._ready)
                load.assert_not_called()

    def test_base_requires_nonempty_global_settings_not_variables_or_scoped_styles(self):
        for globals_ in ({}, ['not a mapping']):
            content = json.dumps({'globals': globals_, 'variables': {'ink': '#abcdef'}})
            with patch.object(schemes.sublime, 'load_resource', return_value=content):
                self.assertFalse(schemes.declares_global_settings('Example' + schemes.EXTENSION))

        content = plistlib.dumps({'settings': [
            {'scope': 'comment', 'settings': {'foreground': '#abcdef'}},
            {'settings': {}},
            {'settings': ['not a mapping']},
        ]})
        with patch.object(schemes.sublime, 'load_binary_resource', return_value=content):
            self.assertFalse(schemes.declares_global_settings('Example.tmTheme'))

    def test_handwritten_case_alias_is_not_replaced(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            foreign = root / ('mariana' + schemes.EXTENSION)
            foreign.write_text('custom')
            destination = root / ('Mariana' + schemes.EXTENSION)
            aliases_foreign = destination.exists()
            content = schemes.HEADER + '{}'

            schemes.synchronize(root, {destination.name: content})

            self.assertEqual(foreign.read_text(), 'custom')
            self.assertEqual(destination.read_text(), 'custom' if aliases_foreign else content)

    def test_prune_respects_the_filesystems_case_for_kept_schemes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            listed = root / ('mariana' + schemes.EXTENSION)
            keep = root / ('Mariana' + schemes.EXTENSION)
            content = schemes.HEADER + '{}'
            schemes.synchronize(root, {listed.name: content})
            aliases_listed = keep.exists()
            if not aliases_listed:
                schemes.synchronize(root, {keep.name: content})

            schemes.prune_generated(root, {keep.name})

            self.assertTrue(keep.is_file(), 'pruned the requested scheme')
            self.assertEqual(listed.exists(), aliases_listed)

    def test_only_generated_files_are_replaced_or_pruned(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            foreign = root / ('Custom' + schemes.EXTENSION)
            foreign.write_text('{}')
            generated = root / ('Example' + schemes.EXTENSION)
            wanted = {generated.name: schemes.HEADER + '{}', foreign.name: schemes.HEADER + '{}'}
            schemes.synchronize(root, wanted)
            stamp = generated.stat().st_mtime_ns
            schemes.synchronize(root, wanted)
            self.assertEqual(generated.stat().st_mtime_ns, stamp)
            self.assertEqual(foreign.read_text(), '{}')
            schemes.prune_generated(root, set())
            self.assertEqual(list(root.iterdir()), [foreign])
