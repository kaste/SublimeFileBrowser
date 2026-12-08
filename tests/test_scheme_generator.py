import json
from pathlib import Path
import plistlib
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import Mock, patch

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser import scheme_generator as schemes
from FileBrowser.lib.show import create_dired_view, retarget_dired_view


class SchemeGeneratorTest(DeferrableViewTestCase):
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

    def test_open_dired_views_drive_generation_and_follow_project_changes(self):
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
                patch.object(schemes, '_used', {}), \
                patch.multiple(schemes, _defaults=(light,), _verified={}, write_manifest=Mock()):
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

    def test_same_turn_write_and_activation_wait_for_sublime_to_reload_the_probe_style(self):
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp, \
                tempfile.TemporaryDirectory() as output:
            base = Path(tmp) / (Path(tmp).name + schemes.EXTENSION)
            source = 'Packages/User/{}/{}'.format(base.parent.name, base.name)
            generated = Path(output) / base.name

            def change_color(color, padding=''):
                base.write_text(json.dumps({
                    'globals': {'foreground': color, 'background': '#222222'},
                }) + padding)

            def generated_ink():
                content = generated.read_text()[len(schemes.HEADER):]
                return next(r['foreground'] for r in json.loads(content)['rules']
                            if r['name'] == 'FileBrowser: colorblind')

            change_color('#010203')
            yield lambda: source in sublime.find_resources(base.name)
            settings = {'color_scheme': source}
            watcher = SimpleNamespace(view=SimpleNamespace(settings=lambda: settings))
            with patch.multiple(schemes, _verified={}, _pending={}, _used={1: {source}},
                                output_directory=lambda: Path(output), write_manifest=Mock()):
                activate = schemes.DiredSchemeWatcher.on_activated
                activate(watcher)
                self.assertEqual(generated_ink(), '#010203')
                change_color('#abcdef', '\n')  # Distinct size even on coarse filesystems.
                activate(watcher)  # No intervening event-loop turn.
                self.assertIn(base.stem, schemes._pending)
                self.assertEqual(generated_ink(), '#010203')
                yield lambda: base.stem not in schemes._pending
                self.assertEqual(generated_ink(), '#abcdef')

    def test_colliding_tmthemes_keep_the_last_requested_palette_until_released(self):
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp, \
                tempfile.TemporaryDirectory() as output:
            directory = Path(tmp)
            name = directory.name
            base = name + '.tmTheme'
            colors = ['#abcdef', '#123456']
            sources = []
            for subdir, color in zip(('A', 'Z'), colors):
                path = directory / subdir / base
                path.parent.mkdir()
                path.write_bytes(plistlib.dumps({'settings': [{'settings': {
                    'foreground': color, 'background': '#000000',
                }}]}))
                sources.append('Packages/User/{}/{}/{}'.format(name, subdir, base))
            early, late = sources
            yield lambda: set(sources).issubset(sublime.find_resources(base))
            generated = Path(output) / (name + schemes.EXTENSION)

            def generated_ink():
                content = generated.read_text()[len(schemes.HEADER):]
                return next(r['foreground'] for r in json.loads(content)['rules']
                            if r['name'] == 'FileBrowser: colorblind')

            a, z = (SimpleNamespace(view=v) for v in (self.view, self.window.new_file()))
            self.addCleanup(z.view.close)
            a.view.settings().set('color_scheme', early)
            z.view.settings().set('color_scheme', late)
            used = {a.view.id(): {early}, z.view.id(): {late}}
            with patch.multiple(schemes, _verified={}, _pending={}, _requested={},
                                _defaults=(late,), _used=used,
                                _overrides=None, _highlight_visibility=True,
                                output_directory=lambda: Path(output), write_manifest=Mock()):
                activate = schemes.DiredSchemeWatcher.on_activated
                activate(z)
                self.assertEqual(generated_ink(), colors[1])
                activate(a)  # The lexically first path was requested last.
                yield lambda: generated_ink() == colors[0]

                settings = {'color_scheme': late, 'dired_color_overrides': {'*': {}}}
                with patch.object(schemes.sublime, 'load_settings', return_value=settings):
                    schemes.settings_changed()
                self.assertNotIn(name, schemes._pending)
                self.assertEqual(generated_ink(), colors[0])

                save = SimpleNamespace(file_name=lambda: str(directory / 'Z' / base))
                schemes.DiredColorSchemeListener().on_post_save(save)
                self.assertEqual(schemes._pending[name][0], early)
                yield lambda: name not in schemes._pending
                self.assertEqual(generated_ink(), colors[0])

                schemes.DiredSchemeWatcher.on_close(a)
                yield lambda: generated_ink() == colors[1]
                self.assertNotIn(early, schemes._requested)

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

    def test_edited_name_marker_follows_the_authored_rename_label_unless_styled(self):
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp:
            directory = Path(tmp)
            filename = directory.name + schemes.EXTENSION
            source = 'Packages/User/{}/{}'.format(directory.name, filename)
            base = directory / filename
            scheme = {
                'globals': {'foreground': '#ffffff', 'background': '#000000'},
                'rules': [{
                    'scope': 'text.dired.rename header.dired punctuation.definition.rename_mode',
                    'foreground': '#f08123',
                }],
            }
            base.write_text(json.dumps(scheme))
            yield lambda: source in sublime.find_resources(filename)
            self.view.assign_syntax(schemes.RENAME_SYNTAX)
            self.view.run_command('append', {'characters': 'Root\n——[RENAME MODE]——\n'})
            label = self.view.scope_name(self.view.find('RENAME MODE', 0).a)
            style = self.view.style_for_scope

            def install(overrides):
                contents = self.render(source, overrides)
                schemes.synchronize(directory / 'generated', {filename: contents})

            install({'rename': '#123456'})
            yield lambda: style('dired.renamed').get('background') == '#f08123'
            self.assertEqual(style('dired.renamed')['foreground'], style(label)['foreground'])

            install({'rename': None, 'renamed': {'background': '#abcd01'}})
            yield lambda: style('dired.renamed')['background'] == '#abcd01'
            self.assertEqual(style('dired.renamed')['foreground'], style(label)['foreground'])

            scheme['rules'].append({'scope': 'dired.renamed', 'foreground': '#fab321'})
            base.write_text(json.dumps(scheme))
            yield lambda: style('dired.renamed')['foreground'] == '#fab321'
            install({'renamed': {'background': '#abcd01'}})
            yield lambda: 'background' not in style('dired.renamed')
            self.assertEqual(style('dired.renamed')['foreground'], '#fab321')

    def test_omitted_name_foregrounds_derive_marks_cut_and_stats_from_string(self):
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp:
            directory = Path(tmp)
            filename = directory.name + schemes.EXTENSION
            source = 'Packages/User/{}/{}'.format(directory.name, filename)
            (directory / filename).write_text(json.dumps({
                'globals': {'foreground': '#ffffff', 'background': '#000000'},
                'variables': {'strings': '#c8c8c8'},
                'rules': [
                    {'scope': 'string', 'foreground': '#123456'},
                    {'scope': 'string', 'foreground': 'var(strings)', 'background': '#204080'},
                    {'scope': 'string.name.directory', 'font_style': 'italic'},
                ],
            }))
            yield lambda: source in sublime.find_resources(filename)
            self.view.assign_syntax(schemes.BROWSE_SYNTAX)
            self.view.run_command('append', {'characters': '≡ file\u200b 42\n▸ dir/\u200b 24'})
            style = self.view.style_for_scope

            def color(text):
                return style(self.view.scope_name(self.view.find(text, 0).a))['foreground']

            def install(overrides):
                contents = self.render(source, overrides)
                schemes.synchronize(directory / 'generated', {filename: contents})
                return contents

            install({'file': {'foreground': '#123456', 'background': '#120034'},
                     'directory': '#abcdef'})
            yield lambda: color('file') == '#123456' and color('dir') == '#abcdef'
            self.assertEqual(style('dired.marked.file')['foreground'], self.view.style()['background'])
            self.assertEqual(style('dired.marked.directory')['background'], color('dir'))

            overrides = {'file': None, 'directory': {'foreground': None, 'font_style': 'bold'}}
            contents = install(overrides)
            yield lambda: color('file') == '#c8c8c8' and color('dir') == '#c8c8c8'
            for kind, name in [('file', 'file'), ('directory', 'dir')]:
                self.assertEqual(style('dired.marked.' + kind)['foreground'], self.view.style()['background'])
                self.assertEqual(style('dired.marked.' + kind)['background'], color(name))
                self.assertEqual(style('dired.cut.' + kind)['foreground'], '#8c8c8c')
            self.assertEqual(color('42'), '#787878')
            self.assertEqual(color('24'), '#858585')
            self.assertEqual(self.render(source, overrides), contents)

    def test_name_ink_uses_native_order_for_equally_specific_foregrounds(self):
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp:
            directory = Path(tmp)
            filename = directory.name + schemes.EXTENSION
            base = directory / (directory.name + '.tmTheme')
            source = 'Packages/User/{}/{}'.format(directory.name, base.name)
            base.write_bytes(plistlib.dumps({'settings': [
                {'settings': {'foreground': '#ffffff', 'background': '#000000'}},
                {'scope': 'text string', 'settings': {'foreground': '#a0a0a0'}},
            ]}))
            yield lambda: source in sublime.find_resources(base.name)
            output = schemes.output_directory() / filename
            self.addCleanup(lambda: output.unlink() if output.exists() else None)
            scope = 'text.dired dired.item.file string.name.file.dired'
            style = self.view.style_for_scope

            def install():
                contents = self.render(source, {'file': '#123456'})
                schemes.synchronize(output.parent, {filename: contents})

            install()
            yield lambda: style(scope)['foreground'] == '#123456'
            self.assertEqual(style('dired.marked.file')['background'], style(scope)['foreground'])

            (directory / filename).write_text(json.dumps({
                'rules': [{'scope': 'text string', 'foreground': '#c8c8c8'}],
            }))
            yield lambda: style(scope)['foreground'] == '#c8c8c8'
            install()
            yield lambda: style('dired.marked.file')['background'] == style(scope)['foreground']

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
        return schemes.render(self.view, source, [overrides], schemes.scheme_inputs(source))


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

        with patch.multiple(schemes, _defaults=(filename,), _pending={}), \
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

        with patch.object(schemes, '_used', {}), \
                patch.multiple(schemes, _defaults=(), _verified={}, write_manifest=Mock()), \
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
                    schemes.DiredSchemeWatcher.on_settings_changed(watcher)

            self.assertEqual(render.call_count, 2)
            self.assertEqual(len(schemes._used), 4)
            for history in schemes._used.values():
                expected = {name + schemes.EXTENSION for name in ('Mariana', 'Breakers')}
                self.assertEqual(history, expected)
            schemes._used.pop(0)
            schemes.ensure_schemes(schemes.held_sources(), prune=True)
            self.assertEqual(len(list(root.iterdir())), 2)

    def test_highlight_setting_rewrites_only_visibility_rules_in_cached_scheme(self):
        filename = 'Mariana' + schemes.EXTENSION
        settings = {'color_scheme': filename}
        visibility = {'FileBrowser: hidden', 'FileBrowser: excluded'}

        with tempfile.TemporaryDirectory() as tmp, \
                patch.object(schemes.sublime, 'load_settings', return_value=settings), \
                patch.object(schemes, 'output_directory', return_value=Path(tmp)), \
                patch.multiple(schemes, _verified={}, write_manifest=Mock(),
                               _used={}, _defaults=(), _overrides=None, _highlight_visibility=True):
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
                                    packages_path=lambda: str(root),
                                    load_resource=lambda r: path(r).read_text(),
                                    load_binary_resource=lambda r: path(r).read_bytes()), \
                        patch.object(schemes, 'read_scheme', wraps=schemes.read_scheme) as read, \
                        patch.object(schemes, 'render', return_value=schemes.HEADER + '{}'), \
                        patch.object(schemes, 'output_directory', return_value=output), \
                        patch.multiple(schemes, _used={1: {source}}, _defaults=(),
                                       _verified={}, _pending={}, write_manifest=Mock()), \
                        patch.object(schemes.sublime, 'set_timeout') as schedule:
                    schemes.ensure_schemes({source})
                    self.assertTrue((output / filename).is_file())
                    self.assertEqual(sum(c.args == (source,) for c in read.call_args_list), 1)
                    read.reset_mock()
                    schemes.ensure_schemes({source}, prune=True)
                    read.assert_not_called()
                    base.unlink()
                    schemes.ensure_schemes(schemes.held_sources(), prune=True)
                    schedule.call_args.args[0]()  # Confirm the base removal.
                    schemes.ensure_schemes({source})
                    self.assertEqual(list(output.iterdir()), [handwritten])
                    self.assertEqual(handwritten.read_text(), '{}')
                    self.assertEqual(foreign.read_text(), customization)
                    self.assertNotIn(name, schemes._verified)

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
                    patch.multiple(schemes, _used={1: {name}}, _verified={}):
                schemes.ensure_schemes(schemes.held_sources(), prune=True)
                self.assertFalse((root / name).exists())
                self.assertFalse(schemes._verified)
                load.assert_not_called()

    def test_base_requires_nonempty_global_settings_not_variables_or_scoped_styles(self):
        for globals_ in ({}, ['not a mapping']):
            data = {'globals': globals_, 'variables': {'ink': '#abcdef'}}
            self.assertFalse(schemes.declares_global_settings('Example' + schemes.EXTENSION, data))

        data = {'settings': [
            {'scope': 'comment', 'settings': {'foreground': '#abcdef'}},
            {'settings': {}},
            {'settings': ['not a mapping']},
        ]}
        self.assertFalse(schemes.declares_global_settings('Example.tmTheme', data))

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


class SchemeGeneratorCacheTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.output = self.root / 'User' / 'FileBrowser'
        self.manifest = self.root / 'Cache' / 'FileBrowser' / 'listing-schemes.json'
        self.light = 'Light' + schemes.EXTENSION
        self.dark = 'Dark' + schemes.EXTENSION
        self.other = 'Other' + schemes.EXTENSION
        self.fingerprints = dict.fromkeys((self.light, self.dark, self.other), 'original')
        self.fingerprint = Mock(side_effect=lambda s, package: self.fingerprints[s])
        self.schedule = Mock()
        self.base = Mock(return_value=True)
        self.render = Mock(return_value=schemes.HEADER + '{}')
        self.window = Mock()
        self.prefs = {'color_scheme': self.light}
        prefs = Mock(get=self.prefs.get)
        self.settings = {'syntax': schemes.COMPACT_SYNTAX, 'color_scheme': 'auto',
                         'light_color_scheme': self.light, 'dark_color_scheme': self.dark}
        settings = Mock(get=self.settings.get)
        self.view = SimpleNamespace(id=lambda: 1, settings=lambda: settings)

        for p in (patch.multiple(schemes, _enabled=True, _verified={}, _pending={},
                                 _used={}, _restored={}, _defaults=(), _overrides=None,
                                 _highlight_visibility=True, render=self.render,
                                 has_base_scheme=self.base,
                                 fingerprint_source=self.fingerprint,
                                 dired_views=lambda: [self.view],
                                 output_directory=lambda: self.output,
                                 manifest_path=lambda: self.manifest),
                  patch.multiple(schemes.sublime, load_settings=lambda n: prefs,
                                 set_timeout=self.schedule, active_window=lambda: self.window)):
            p.start()
            self.addCleanup(p.stop)

    def test_startup_prewarms_unique_defaults_and_views_then_reuses_only_verified_outputs(self):
        schemes.plugin_loaded()
        self.assertEqual(self.render.call_count, 2)
        self.assertEqual(self.fingerprint.call_count, 2)
        schemes.ensure_schemes([self.other])  # Not configured after restart.
        schemes.plugin_unloaded()
        self.base.reset_mock()
        self.window.reset_mock()

        schemes.plugin_loaded()
        self.base.assert_not_called()  # Includes the startup prune.
        self.window.create_output_panel.assert_not_called()
        self.assertEqual({p.name for p in self.output.iterdir()}, {self.light, self.dark})
        self.assertEqual(schemes._used, {1: {self.light, self.dark}})
        schemes.plugin_unloaded()
        with patch.object(schemes, 'write_manifest') as save:
            schemes.plugin_loaded()
            save.assert_not_called()

        schemes.plugin_unloaded()
        (self.output / self.dark).unlink()
        self.render.reset_mock()
        schemes.plugin_loaded()
        self.assertEqual([c.args[1] for c in self.render.call_args_list], [self.dark])

    def test_restored_listeners_skip_only_their_unchanged_startup_tuple(self):
        views = [SimpleNamespace(id=lambda i=i: i, settings=self.view.settings) for i in range(5)]
        with patch.object(schemes, 'dired_views', return_value=views):
            schemes.plugin_loaded()
            self.assertEqual(self.fingerprint.call_count, 2)  # Unique auto pair across all five.
            self.fingerprint.reset_mock()
            watchers = [schemes.DiredSchemeWatcher(v) for v in views[:-1]]
            self.fingerprint.assert_not_called()
            watchers[0].on_activated()
            self.assertEqual(self.fingerprint.call_count, 2)

            self.settings['dark_color_scheme'] = self.other  # Changed before attachment.
            self.fingerprint.reset_mock()
            schemes.DiredSchemeWatcher(views[-1])
            self.assertCountEqual([c.args[0] for c in self.fingerprint.call_args_list],
                                  [self.light, self.other])

    def test_syntax_acquisition_and_activation_recheck_only_current_auto_pair(self):
        self.prefs['color_scheme'] = self.other
        schemes.plugin_loaded()
        schemes._used[1].add(self.other)
        self.fingerprints[self.dark] = 'external edit'
        self.fingerprints[self.other] = 'also changed'
        self.fingerprint.reset_mock()
        self.render.reset_mock()
        output_time = (self.output / self.dark).stat().st_mtime_ns

        new_view = SimpleNamespace(id=lambda: 2, settings=self.view.settings)
        watcher = schemes.DiredSchemeWatcher(new_view)
        self.render.assert_not_called()
        self.assertCountEqual([c.args[0] for c in self.fingerprint.call_args_list],
                              [self.light, self.dark])
        self.schedule.call_args.args[0]()
        self.assertEqual([c.args[1] for c in self.render.call_args_list], [self.dark])
        self.fingerprint.reset_mock()
        self.render.reset_mock()
        self.fingerprints[self.light] = 'edited before activation'
        watcher.on_activated()
        self.assertCountEqual([c.args[0] for c in self.fingerprint.call_args_list],
                              [self.light, self.dark])
        self.render.assert_not_called()
        self.schedule.call_args.args[0]()
        self.assertEqual([c.args[1] for c in self.render.call_args_list], [self.light])

        self.assertEqual((self.output / self.dark).stat().st_mtime_ns, output_time)
        with patch.object(schemes, 'write_atomic') as write:
            watcher.on_activated()  # Unchanged bytes still advance the input record.
            write.assert_not_called()
        self.assertEqual(self.render.call_count, 1)

        self.fingerprint.reset_mock()
        watcher.on_settings_changed()
        self.fingerprint.assert_not_called()
        self.settings['color_scheme'] = self.other  # Return to a warm preview.
        watcher.on_settings_changed()
        self.fingerprint.assert_called_once_with(self.other, 'FileBrowser')
        self.schedule.call_args.args[0]()
        self.assertEqual(self.render.call_args.args[1], self.other)

    def test_changed_again_restarts_delay_and_close_does_not_resurrect_a_preview(self):
        schemes.plugin_loaded()
        self.schedule.assert_not_called()
        watcher = schemes.DiredSchemeWatcher(self.view)
        self.render.reset_mock()
        self.base.reset_mock()
        self.fingerprints[self.dark] = 'first edit'
        watcher.on_activated()
        watcher.on_activated()
        self.assertEqual(self.schedule.call_count, 1)
        confirm, delay = self.schedule.call_args.args
        self.assertEqual(delay, 300)

        self.fingerprints[self.dark] = 'second edit without another activation'
        confirm()
        self.assertEqual(self.schedule.call_count, 2)
        self.base.assert_not_called()
        later = self.schedule.call_args.args[0]
        watcher.on_close()
        confirm()
        later()
        self.render.assert_not_called()
        self.assertFalse((self.output / self.dark).exists())

        (self.output / self.light).unlink()
        schemes.ensure_schemes([self.light])
        self.assertTrue((self.output / self.light).exists())
        self.assertEqual(self.schedule.call_count, 2)

    def test_untrusted_or_changed_inputs_cannot_prewarm(self):
        schemes.plugin_loaded()
        schemes.plugin_unloaded()
        self.manifest.write_bytes(b'{\xff')
        self.render.reset_mock()
        schemes.plugin_loaded()
        self.assertEqual(self.render.call_count, 2)

        schemes.plugin_unloaded()
        with patch.object(schemes, 'RENDERER_VERSION', -1):
            schemes.plugin_loaded()
        self.assertEqual(self.render.call_count, 4)

        schemes.plugin_unloaded()
        self.prefs['dired_highlight_hidden_and_excluded'] = False
        self.fingerprints[self.light] = None
        self.render.reset_mock()
        with patch.object(schemes, 'write_atomic', side_effect=PermissionError):
            schemes.plugin_loaded()  # Optional cache; generated bytes are unchanged.
            self.assertEqual(self.render.call_count, 2)
            self.render.reset_mock()
            schemes.ensure_schemes([self.light, self.dark])
            self.assertEqual([c.args[1] for c in self.render.call_args_list], [self.light])
        self.assertNotIn('Light', schemes._verified)
