import os
import tempfile
from pathlib import Path
from types import SimpleNamespace
from unittest import TestCase, mock

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser.lib import common
from FileBrowser.lib.common import BROWSE_SYNTAX, COMPACT_SYNTAX, FilterSnapshot, ListingItem
from FileBrowser.dired import COMPACT_TAGS, SEPARATOR, format_items, render_items
from FileBrowser.lib.show import retarget_dired_view
from FileBrowser.status import update_visibility_status


class PlatformVisibilityTest(TestCase):
    def test_only_platform_hidden_and_system_flags_apply(self):
        info = SimpleNamespace(st_file_attributes=0x1004, st_flags=0x8000)
        with mock.patch.object(common, 'NT', True):
            self.assertEqual(common.platform_visibility('.dot', info), (False, True))
            info.st_file_attributes |= 2
            self.assertEqual(common.platform_visibility('both', info), (True, True))
        with mock.patch.object(common, 'NT', False), mock.patch.object(common, 'OSX', True):
            self.assertEqual(common.platform_visibility('flagged', info), (True, False))
            self.assertEqual(common.platform_visibility('.dot', None), (True, False))
        with mock.patch.object(common, 'NT', False), mock.patch.object(common, 'OSX', False):
            self.assertEqual(common.platform_visibility('plain', info), (False, False))
            self.assertEqual(common.platform_visibility('.dot', None), (True, False))


class VisibilityLayoutTest(DeferrableViewTestCase):
    def test_only_final_compact_tag_is_metadata(self):
        self.check_layout(False)

    def test_stats_classify_only_the_generated_column(self):
        self.check_layout(True)

    def test_stats_with_short_labels(self):
        self.check_layout(True, 'short')

    def test_stats_without_visible_labels(self):
        self.check_layout(True, 'none')

    def check_layout(self, stats, labels='text'):
        self.view.assign_syntax(BROWSE_SYNTAX if stats else COMPACT_SYNTAX)
        items = [
            ListingItem(name, name, directory, None, None, 1, False, '', hidden, excluded)
            for name in ['ending H', 'ending HE', 'literal' + SEPARATOR + '  HE',
                         'literal' + SEPARATOR + ' hidden, excluded',
                         *(f'file.{tag}{tag}' for tag in COMPACT_TAGS.values())]
            for hidden, excluded in [(False, False), (True, False), (False, True), (True, True)]
            for directory in (False, True)
        ]
        formatted, _ = format_items(items, stats, 3, '/', labels)
        lines = render_items(formatted, 30, 3, stats)
        self.view.run_command('append', {'characters': '\n'.join(lines)})
        selectors = ('dired.fileattr.hidden', 'dired.excluded')
        matches = [self.view.find_by_selector(s) for s in selectors]
        for row, item in enumerate(items):
            with self.subTest(item=item):
                point = self.view.text_point(row, 3)
                kind = 'directory' if item.is_dir else 'file'
                scope = 'string.name.{}.dired'.format(kind)
                name = self.view.extract_scope(point)
                self.assertEqual(name.a, point)
                for offset in range(len(item.name)):
                    self.assertTrue(self.view.match_selector(point + offset, scope))
                for expected, regions in zip((item.hidden, item.excluded), matches):
                    self.assertEqual(any(r.contains(point) for r in regions), expected)
                line = lines[row]
                flags = ('H' if item.hidden else '') + ('E' if item.excluded else '')
                end = self.view.line(point).b
                if item.is_dir:
                    self.assertTrue(self.view.match_selector(point + len(item.name),
                                                             'punctuation.definition.directory.slash'))
                if stats:
                    self.assertEqual(line.count(SEPARATOR), 1 + item.name.count(SEPARATOR))
                    label = flags
                    if labels == 'text':
                        label = ', '.join(s for s, active in [('hidden', item.hidden),
                                                              ('excluded', item.excluded)] if active)
                    elif labels == 'none' and flags:
                        label = COMPACT_TAGS[flags]
                    size = 'DIR' if item.is_dir else ''
                    self.assertEqual(line.rpartition(SEPARATOR)[2].strip(),
                                     ' '.join(s for s in (size, label) if s))
                    self.assertTrue(self.view.match_selector(end - 1, 'string.name.' + kind + '.stats'))
                else:
                    label = '\t' + ('▸ ' if item.is_dir else '≡ ') + item.name
                    if item.is_dir:
                        label += '/'
                    tagged = flags or item.name.endswith(tuple(COMPACT_TAGS.values()))
                    self.assertEqual(line, label + (COMPACT_TAGS[flags] if tagged else ''))
                    if tagged:
                        self.assertFalse(self.view.match_selector(end - 1, 'string.name'))

    def test_status_describes_only_the_current_row_with_labels_off(self):
        self.view.assign_syntax(BROWSE_SYNTAX)
        settings = self.view.settings()
        settings.set('dired_path', os.sep)
        settings.set('dired_show_stats', True)
        settings.set('dired_visibility_labels', 'none')
        lines = ['≡ file' + SEPARATOR + '1 ' + COMPACT_TAGS[flags]
                 for flags in ('H', 'E', 'HE')]
        lines.append('≡ ordinary' + SEPARATOR + '1')
        self.view.run_command('append', {'characters': '\n'.join(lines)})
        for row, expected in enumerate(('Hidden', 'Matches an exclude pattern',
                                        'Hidden · Matches an exclude pattern', '')):
            self.select(self.view.text_point(row, 2))
            update_visibility_status(self.view)
            self.assertEqual(self.view.get_status('__FileBrowser_visibility__'), expected)

    def test_expand_fold_and_filter_snapshot_preserve_parent_and_child_flags(self):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'excluded' + SEPARATOR + '  HE')
            folder.mkdir()
            child = folder / 'child.X'
            child.touch()
            settings = self.view.settings()
            self.view.assign_syntax(BROWSE_SYNTAX)
            settings.set('dired_autorefresh', False)
            settings.set('dired_show_hidden_files', True)
            settings.set('dired_hidden_files_patterns', ['excluded*', '*.X'])
            settings.set('dired_show_stats', False)
            parent = str(folder) + os.sep
            retarget_dired_view(self.view, root, goto=folder.name)
            for stats in (False, True):
                settings.set('dired_show_stats', stats)
                self.view.run_command('dired_refresh', {'goto': folder.name})
                self.assertNotIn(str(child), settings.get('dired_index'))
                self.view.run_command('dired_expand')
                index = settings.get('dired_index')
                for path, prefix in [(parent, 2), (str(child), 3)]:
                    pt = self.view.text_point(index.index(path), 0)
                    self.assertTrue(self.view.match_selector(pt + prefix, 'dired.excluded'))
                    self.select(pt)
                    self.view.run_command('dired_move_horizontal', {'forward': True})
                    self.assertEqual(self.view.sel()[0].b, pt + prefix)
                self.view.run_command('dired_fold')
                self.assertNotIn(str(child), settings.get('dired_index'))
                self.assertTrue(self.view.match_selector(self.view.sel()[0].b, 'dired.excluded'))

            snapshot = FilterSnapshot()
            snapshot.depth = 1
            common.filter_snapshots[self.view.id()] = snapshot
            self.addCleanup(common.filter_snapshots.pop, self.view.id(), None)
            for query in ('ch', 'cX'):
                settings.set('dired_filter', query)
                self.view.run_command('dired_refresh')
                index = settings.get('dired_index')
                pt = self.view.text_point(index.index(str(child)), 3)
                self.assertTrue(self.view.match_selector(pt, 'dired.excluded string.name.file.dired'))
                hits = self.view.get_regions('dired_filter_hits')
                self.assertIn(pt, [r.a for r in hits])

    def test_expanding_and_folding_a_nested_empty_directory(self):
        with tempfile.TemporaryDirectory() as root:
            parent = Path(root, 'fsmonitor-daemon')
            empty = parent / ('cookies' + SEPARATOR)
            empty.mkdir(parents=True)
            (parent / 'hooks').mkdir()
            # Keep the stats column wide enough for an in-place expansion.
            (parent / 'a file with a name wider than the empty note.txt').touch()

            self.view.assign_syntax(BROWSE_SYNTAX)
            settings = self.view.settings()
            settings.set('dired_autorefresh', False)
            settings.set('dired_show_hidden_files', True)
            settings.set('dired_hidden_files_patterns', ['cookies*'])
            settings.set('dired_display_path_separator', 'windows')
            for stats in (True, False):
                for spaces in (True, False):
                    with self.subTest(stats=stats, spaces=spaces):
                        settings.set('dired_show_stats', stats)
                        settings.set('translate_tabs_to_spaces', spaces)
                        self.check_empty_expansion(parent, empty, stats, spaces)

    def check_empty_expansion(self, parent, empty, stats, spaces):
        view = self.view
        settings = view.settings()
        parent_path, empty_path = (str(p) + os.sep for p in (parent, empty))
        retarget_dired_view(view, str(parent.parent), goto=str(empty),
                            expanded=[parent_path])
        index = settings.get('dired_index')
        row = index.index(empty_path)
        point = view.text_point(row, 0)
        before = view.substr(sublime.Region(0, view.size()))
        collapsed = view.substr(view.line(point))
        self.assertIn('▸ ' + empty.name, collapsed)

        view.run_command('dired_expand')
        self.assertEqual(settings.get('dired_index'), index)
        self.assertEqual(set(settings.get('dired_expanded_paths')), {parent_path, empty_path})
        line = view.substr(view.line(point))
        self.assertIn('▾ ' + empty.name + '\\', line)
        self.assertIn((' ' if spaces else '\t') + '<empty>', line)
        self.assertTrue(view.match_selector(point + line.index('<empty>'),
                                            'dired.excluded string.error.dired'))
        if stats:
            self.assertEqual(line.rpartition(SEPARATOR)[2], collapsed.rpartition(SEPARATOR)[2])
        else:
            self.assertTrue(line.endswith(COMPACT_TAGS['E']))

        for name, kind in [('fsmonitor-daemon', 'directory'), ('hooks', 'directory'),
                           ('a file', 'file')]:
            pt = view.find(name, 0, sublime.LITERAL).a
            self.assertTrue(view.match_selector(pt, f'string.name.{kind}.dired - dired.excluded'),
                            name)

        view.run_command('dired_fold')
        self.assertEqual(settings.get('dired_index'), index)
        self.assertEqual(set(settings.get('dired_expanded_paths')), {parent_path})
        self.assertEqual(view.substr(sublime.Region(0, view.size())), before)

    def test_fold_preserves_a_literal_slash_like_note_in_the_directory_name(self):
        if os.name == 'nt':
            self.skipTest('Backslash is a path separator on Windows')
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'dir\\\t<literal>')
            folder.mkdir()
            self.view.assign_syntax(BROWSE_SYNTAX)
            settings = self.view.settings()
            settings.set('dired_autorefresh', False)
            settings.set('dired_show_hidden_files', True)
            settings.set('dired_hidden_files_patterns', ['dir*'])
            settings.set('dired_visibility_labels', 'text')
            retarget_dired_view(self.view, root, goto=folder.name)
            for stats in (True, False):
                settings.set('dired_show_stats', stats)
                self.view.run_command('dired_refresh', {'goto': folder.name})
                point = self.view.sel()[0].b
                self.view.run_command('dired_expand')
                self.assertTrue(self.view.match_selector(point + len(folder.name) - 1,
                                                         'string.name.directory.dired'))
                self.view.run_command('dired_fold')
                line = self.view.substr(self.view.line(point))
                self.assertTrue(line.startswith('▸ ' + folder.name + os.sep), repr(line))
                self.assertNotIn('<empty>', line)
                self.assertTrue(line.endswith(' excluded' if stats else COMPACT_TAGS['E']))
                self.assertIn(str(folder) + os.sep, settings.get('dired_index'))

    def select(self, point):
        self.view.sel().clear()
        self.view.sel().add(sublime.Region(point))

    def setUp(self):
        super().setUp()
        # A VCS process running in the fixture prevents its removal on Windows.
        vcs = mock.patch('FileBrowser.dired_misc.CallVCS')
        vcs.start()
        self.addCleanup(vcs.stop)
