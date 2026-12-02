import json
import os
from pathlib import Path
import plistlib
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser import listing_color_schemes as schemes
from FileBrowser.show import create_dired_view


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

        listing_views = schemes.listing_views

        def test_listings():
            return (v for v in listing_views() if v.window() == window)

        with patch.object(schemes, 'listing_views', test_listings), \
                patch.object(schemes, '_previous', None), \
                patch.object(schemes, 'synchronize') as sync:
            def generated():
                return set(sync.call_args[0][1]) if sync.called else set()

            view = create_dired_view(window)
            self.addCleanup(lambda: view.close() if view.is_valid() else None)
            view.settings().set('dired_path', sublime.packages_path() + os.sep)
            yield lambda: {light, dark} <= generated()
            self.assertEqual(view.settings().get('color_scheme'), 'auto')

            window.set_project_data({'settings': {'color_scheme': other}})
            yield lambda: other in generated()
            self.assertNotIn(light, generated())

            view.close()
            yield lambda: other not in generated()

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
            ]}))
            yield lambda: source in sublime.find_resources(base.name)
            self.view.settings().set('color_scheme', source)
            self.view.assign_syntax('Packages/FileBrowser/dired.sublime-syntax')
            filename = name + schemes.EXTENSION
            content = schemes.render(self.view, source, {'modified': '#fff'})
            schemes.synchronize(directory / 'generated', {filename: content})

            def fg(scope):
                return self.view.style_for_scope(scope)['foreground']

            yield lambda: fg('item.untracked.dired') == '#007700'
            self.assertEqual(fg('item.modified.dired'), '#f09609')  # scheme > setting
            self.assertEqual(fg('text.dired dired.item.file string.name.file.dired'), '#66bb88')
            self.assertEqual(fg('item.untracked.other'), '#aabbcc')  # no leakage
            marked = self.view.style_for_scope('dired.marked.file')
            self.assertEqual(marked['background'], '#66bb88')
            self.assertEqual(self.view.settings().get('color_scheme'), source)
            # A separate, hand-written JSON customization beats the generated
            # extension too; it doesn't have to replace the base tmTheme.
            (directory / filename).write_text(json.dumps({'rules': [
                {'scope': 'item.untracked.dired', 'foreground': '#ffeecc'},
            ]}))
            yield lambda: fg('item.untracked.dired') == '#ffeecc'

    def test_scope_override_samples_each_scheme_before_deriving_mark_colors(self):
        for name in ('Celeste', 'Mariana'):
            source = name + schemes.EXTENSION
            content = schemes.render(self.view, source, {'file': 'scope(markup.changed)'})
            rules = json.loads(content[len(schemes.HEADER):])['rules']
            expected = self.view.style_for_scope('markup.changed')['foreground']
            file, = (r for r in rules if r['name'] == 'FileBrowser: file')
            self.assertEqual(file['foreground'], expected)
            marked, = (r for r in rules if sublime.score_selector('dired.marked.file', r['scope']))
            self.assertEqual(marked['background'], expected)

    def test_breakers_keeps_normal_text_but_styles_listing_tokens_and_regions(self):
        source = 'Breakers.sublime-color-scheme'
        with tempfile.TemporaryDirectory(dir=Path(sublime.packages_path()) / 'User') as tmp:
            contents = schemes.render(self.view, source, {'file': '#427351', 'rename': '#a23b35'})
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
            self.assertNotEqual(style('text.plain')['foreground'], '#427351')


class SchemeFilesTest(unittest.TestCase):
    def test_per_scheme_settings_win_over_shared_values(self):
        overrides = {'*': {'file': '#aaa', 'modified': '#333'},
                     'One Dark (SL)': {'modified': '#f80'}}
        expected = {'file': '#aaa', 'modified': '#f80'}
        self.assertEqual(schemes.overrides_for(overrides, 'One Dark (SL)'), expected)
        self.assertEqual(schemes.overrides_for(overrides, 'Breakers'), overrides['*'])

    def test_discovery_includes_listings_in_other_windows_but_not_editors_or_hidden_schemes(self):
        def view(**settings):
            return SimpleNamespace(settings=lambda: settings)

        def window(*views):
            return SimpleNamespace(views=lambda: views)

        syntax = 'Packages/FileBrowser/dired.sublime-syntax'
        first = window(
            view(syntax=syntax, color_scheme='One.tmTheme'),
            view(color_scheme='Editor.tmTheme'),
            view(dired_path='/a/', color_scheme='Prompt.tmTheme'),
        )
        second = window(
            view(dired_path='/b/', syntax=syntax, color_scheme='auto',
                 light_color_scheme='Two.tmTheme', dark_color_scheme='One.tmTheme'),
            view(dired_path='/c/', syntax=syntax, color_scheme='Packages/FileBrowser/dired.hidden-tmTheme'),
        )
        with patch.object(schemes.sublime, 'windows', return_value=[first, second]):
            self.assertEqual(schemes.source_schemes(), ('One.tmTheme', 'Two.tmTheme'))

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
            schemes.synchronize(root, {})
            self.assertEqual(list(root.iterdir()), [foreign])
