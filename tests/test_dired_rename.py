import os
import tempfile
from pathlib import Path
from unittest import mock

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser import dired_file_operations as operations
from FileBrowser.common import BROWSE_SYNTAX, COLUMN_SEP, SEGMENT_SEP
from FileBrowser.show import retarget_dired_view, show


class DiredRenameTest(DeferrableViewTestCase):
    def setUp(self):
        # Listings start git in their directory. On Windows, a running process
        # keeps its working directory from being deleted.
        vcs = mock.patch('FileBrowser.dired_misc.CallVCS')
        vcs.start()
        self.addCleanup(vcs.stop)

    def test_edit_only_indexed_names_and_restore_stats(self):
        self.check_names(True, commit=True)

    def test_cancel_discards_edit_with_stats_off(self):
        self.check_names(False, commit=False)

    def check_names(self, stats, commit):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'folder.name')
            folder.mkdir()
            empty = folder / 'empty'
            empty.mkdir()
            child = folder / ' child.\u200bHE\u2063'
            child.touch()
            settings = self.view.settings()
            self.view.assign_syntax(BROWSE_SYNTAX)
            settings.set('dired_autorefresh', False)
            settings.set('dired_header', True)
            settings.set('dired_display_path_separator', 'windows')
            settings.set('dired_show_stats', stats)
            retarget_dired_view(self.view, root)
            expanded = [str(d) + os.sep for d in (folder, empty)]
            self.view.run_command('dired_refresh', {'to_expand': expanded})
            index = settings.get('dired_index')
            row = index.index(str(child))
            self.view.sel().clear()
            # One character into the name; Rename rows show it after '\t≡ '.
            self.view.sel().add(sublime.Region(self.name_point(row) + 1))
            self.view.run_command('dired_rename')
            self.assertEqual(self.view.rowcol(self.view.sel()[0].b), (row, 4))
            self.assertEqual(settings.get('dired_index'), index)
            self.assertEqual(set(settings.get('dired_expanded_paths')), set(expanded))
            self.assertEqual(self.line(row), '\t≡ ' + child.name)
            self.assertEqual(self.line(index.index(expanded[0])), '▾ folder.name' + os.sep)
            self.assertEqual(self.line(index.index(expanded[1])), '	▾ empty' + os.sep)
            self.assertIn('[RENAME MODE]', self.line(1))
            self.assertIn('Discard changes', self.view.get_status('__FileBrowser__'))
            self.assertTrue(self.view.match_selector(self.view.text_point(row, 0) + 10,
                                                     'string.name.file.dired'))
            self.assertEqual(settings.get('dired_show_stats'), stats)
            self.view.run_command('insert', {'characters': 'new.'})
            command = 'dired_rename_commit' if commit else 'dired_rename_cancel'
            self.view.run_command(command)
            target = child.with_name(' new.' + child.name[1:]) if commit else child
            self.assertTrue(target.is_file())
            self.assertIn(str(target), settings.get('dired_index'))
            self.assertEqual(settings.get('dired_show_stats'), stats)
            # The three stats columns are back, or still off; the name brings
            # a COLUMN_SEP of its own.
            stats_columns = self.line(row).count(COLUMN_SEP) - target.name.count(COLUMN_SEP)
            self.assertEqual(stats_columns, 3 if stats else 0)

    def test_caret_in_the_stats_column_stays_on_its_row(self):
        with tempfile.TemporaryDirectory() as root:
            for name in ('a', 'b'):
                Path(root, name).touch()
            self.view.assign_syntax(BROWSE_SYNTAX)
            settings = self.view.settings()
            settings.set('dired_autorefresh', False)
            settings.set('dired_show_stats', True)
            retarget_dired_view(self.view, root)
            row = settings.get('dired_index').index(str(Path(root, 'a')))
            end = self.view.line(self.view.text_point(row, 0)).b
            self.view.sel().clear()
            self.view.sel().add(sublime.Region(end))
            self.view.run_command('dired_rename')
            self.assertEqual(self.view.rowcol(self.view.sel()[0].b), (row, len('≡ a')))
            self.view.run_command('dired_rename_cancel')

    def test_undo_at_entry_never_restores_decorated_names(self):
        self.check_undo(edit_name=False)

    def test_undo_an_edit_then_commit_preserves_the_original_filename(self):
        self.check_undo(edit_name=True)

    def check_undo(self, edit_name):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root)
            original = folder / 'file.\u200bHE\u2062'
            original.touch()
            self.view.assign_syntax(BROWSE_SYNTAX)
            settings = self.view.settings()
            settings.set('dired_autorefresh', False)
            settings.set('dired_show_hidden_files', True)
            settings.set('dired_hidden_files_patterns', ['*'])
            retarget_dired_view(self.view, root, goto=original.name)
            for stats in (True, False):
                settings.set('dired_show_stats', stats)
                self.view.run_command('dired_refresh', {'goto': original.name})
                row = settings.get('dired_index').index(str(original))
                naked = '≡ ' + original.name
                if stats:
                    self.assertNotEqual(self.line(row), naked)
                self.view.run_command('dired_rename')
                if edit_name:
                    self.view.run_command('insert', {'characters': 'changed.'})
                    self.assertEqual(self.line(row), '≡ changed.' + original.name)
                self.view.run_command('undo')
                self.assertEqual(self.line(row), naked)
                self.view.run_command('dired_rename_commit')
                self.assertEqual(list(folder.iterdir()), [original])
                self.assertFalse(settings.get('dired_rename_mode'))

    def test_renaming_expanded_ancestor_keeps_nested_rows_visible(self):
        with tempfile.TemporaryDirectory() as root:
            outer = Path(root, 'outer')
            inner = outer / 'inner'
            inner.mkdir(parents=True)
            (inner / 'f').touch()
            self.view.assign_syntax(BROWSE_SYNTAX)
            settings = self.view.settings()
            settings.set('dired_autorefresh', False)
            retarget_dired_view(self.view, root, goto='outer')
            expanded = [str(d) + os.sep for d in (outer, inner)]
            self.view.run_command('dired_refresh', {'to_expand': expanded, 'goto': 'outer'})
            self.assertIn(str(inner / 'f'), settings.get('dired_index'))
            self.view.run_command('dired_rename')
            self.view.run_command('insert', {'characters': 'x'})
            self.view.run_command('dired_rename_commit')
            new_outer = Path(root, 'xouter')
            new_inner = new_outer / 'inner'
            self.assertTrue((new_inner / 'f').is_file())
            self.assertEqual(set(settings.get('dired_expanded_paths')),
                             {str(d) + os.sep for d in (new_outer, new_inner)})
            self.assertIn(str(new_inner / 'f'), settings.get('dired_index'))

    def test_can_omit_the_directory_separator(self):
        with tempfile.TemporaryDirectory() as root:
            original = Path(root, 'folder')
            original.mkdir()
            self.view.assign_syntax(BROWSE_SYNTAX)
            self.view.settings().set('dired_autorefresh', False)
            retarget_dired_view(self.view, root, goto='folder')
            self.view.run_command('dired_rename')
            row = self.view.settings().get('dired_index').index(str(original) + os.sep)
            start = self.view.text_point(row, 2)
            self.view.sel().clear()
            self.view.sel().add(sublime.Region(start, self.view.line(start).b))
            self.view.run_command('insert', {'characters': 'renamed'})
            self.view.run_command('dired_rename_commit')
            self.assertTrue(Path(root, 'renamed').is_dir())
            self.assertFalse(original.exists())

    def test_refuse_added_line_at_eof(self):
        with tempfile.TemporaryDirectory() as root:
            Path(root, 'file').touch()
            self.view.assign_syntax(BROWSE_SYNTAX)
            self.view.settings().set('dired_autorefresh', False)
            retarget_dired_view(self.view, root)
            self.view.run_command('dired_rename')
            self.view.run_command('append', {'characters': '\n'})
            with mock.patch.object(sublime, 'error_message') as error:
                self.view.run_command('dired_rename_commit')
            error.assert_called_once_with('You cannot add or remove lines')
            self.view.run_command('dired_rename_cancel')

    def test_refuse_edits_made_against_another_listing(self):
        with tempfile.TemporaryDirectory() as root:
            a, b = str(Path(root, 'a')), str(Path(root, 'b'))
            for path in (a, b):
                Path(path).touch()
            self.view.assign_syntax(BROWSE_SYNTAX)
            settings = self.view.settings()
            settings.set('dired_autorefresh', False)
            retarget_dired_view(self.view, root, goto='a')
            self.view.run_command('dired_rename')

            index = settings.get('dired_index')
            swapped = [{a: b, b: a}.get(path, path) for path in index]
            parent = os.path.dirname(root) + os.sep
            for key, value in (('dired_index', swapped), ('dired_path', parent)):
                original = settings.get(key)
                settings.set(key, value)
                # The index is cached per buffer change.
                self.view.run_command('insert', {'characters': 'x'})
                with mock.patch.object(sublime, 'error_message') as error:
                    self.view.run_command('dired_rename_commit')
                self.assertIn('listing changed', error.call_args.args[0])
                self.assertTrue(settings.get('dired_rename_mode'))
                settings.set(key, original)

            self.assertEqual(sorted(os.listdir(root)), ['a', 'b'])
            self.view.run_command('insert', {'characters': 'x'})
            self.view.run_command('dired_rename_commit')
            self.assertEqual(sorted(os.listdir(root)), ['b', 'xxxa'])

    def test_swapped_rows_keep_their_entries(self):
        with tempfile.TemporaryDirectory() as root:
            for name in ('a', 'b', 'c'):
                Path(root, name).write_text(name)
            self.enter(root, 'b')
            self.view.run_command('swap_line_up')
            self.view.run_command('insert', {'characters': 'x'})
            self.view.run_command('dired_rename_commit')
            self.assertFalse(self.view.settings().get('dired_rename_mode'))
            self.assertEqual({p.name: p.read_text() for p in Path(root).iterdir()},
                             {'a': 'a', 'xb': 'b', 'c': 'c'})

    def test_refuse_a_row_moved_to_another_folder(self):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'folder')
            folder.mkdir()
            Path(folder, 'child').touch()
            self.enter(root, 'folder', expand=[str(folder) + os.sep])
            row = self.view.settings().get('dired_index').index(str(folder / 'child'))
            self.view.sel().clear()
            self.view.sel().add(self.view.line(self.view.text_point(row, 0)).b)
            self.view.run_command('swap_line_up')
            with mock.patch.object(sublime, 'error_message') as error:
                self.view.run_command('dired_rename_commit')
            error.assert_called_once_with('You cannot move an entry to another folder')
            self.assertTrue(self.view.settings().get('dired_rename_mode'))
            self.assertTrue(Path(folder, 'child').exists())

    def test_refuse_a_row_cut_and_pasted_elsewhere(self):
        with tempfile.TemporaryDirectory() as root:
            for name in ('a', 'b', 'c'):
                Path(root, name).write_text(name)
            self.enter(root, 'a')
            self.view.run_command('cut')
            row = self.view.settings().get('dired_index').index(str(Path(root, 'c')))
            self.view.sel().clear()
            self.view.sel().add(self.view.text_point(row, 2))
            self.view.run_command('paste')
            with mock.patch.object(sublime, 'error_message') as error:
                self.view.run_command('dired_rename_commit')
            error.assert_called_once_with('You cannot add or remove lines')
            self.assertEqual(sorted(os.listdir(root)), ['a', 'b', 'c'])

    def test_only_names_are_editable(self):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'folder')
            folder.mkdir()
            Path(folder, 'child').touch()
            self.enter(root, 'folder', expand=[str(folder) + os.sep])
            index = self.view.settings().get('dired_index')
            folder_row = index.index(str(folder) + os.sep)
            child_row = index.index(str(folder / 'child'))
            self.assertEqual(self.line(child_row), '\t≡ child')

            def at(row, column, end_column=None):
                start = self.view.text_point(row, column)
                end = start if end_column is None else self.view.text_point(row, end_column)
                return sublime.Region(start, end)

            cases = [
                ('heading', [at(0, 1)], False),
                ('indent', [at(child_row, 0)], False),
                ('icon', [at(child_row, 2)], False),
                ('icon and name', [at(child_row, 1, 4)], False),
                ('name start', [at(child_row, 3)], True),
                ('name end', [at(child_row, 8)], True),
                ('carets in two names', [at(folder_row, 2), at(child_row, 5)], True),
                ('two rows', [sublime.Region(at(folder_row, 3).a, at(child_row, 5).a)], False),
            ]
            for label, regions, editable in cases:
                with self.subTest(label):
                    self.view.sel().clear()
                    self.view.sel().add_all(regions)
                    operations.protect_rename_layout(self.view)
                    self.assertEqual(self.view.is_read_only(), not editable)

    def test_mark_edited_names(self):
        with tempfile.TemporaryDirectory() as root:
            for name in ('a', 'b'):
                Path(root, name).touch()
            self.enter(root, 'b')
            row = self.view.settings().get('dired_index').index(str(Path(root, 'b')))
            self.assertEqual(self.view.get_regions(operations.CHANGED_NAMES), [])

            self.view.run_command('insert', {'characters': 'x'})
            changed = self.view.get_regions(operations.CHANGED_NAMES)
            self.assertEqual([self.view.substr(r) for r in changed], ['xb'])
            self.assertEqual(self.view.rowcol(changed[0].a)[0], row)

            self.view.run_command('undo')
            self.assertEqual(self.view.get_regions(operations.CHANGED_NAMES), [])
            self.view.run_command('insert', {'characters': 'x'})
            self.view.run_command('dired_rename_cancel')
            self.assertEqual(self.view.get_regions(operations.CHANGED_NAMES), [])

    def test_annotate_only_rows_commit_would_refuse(self):
        with tempfile.TemporaryDirectory() as root:
            Path(root, 'folder').mkdir()
            for name in ('folder/child', 'a', 'b', 'c', 'd'):
                Path(root, name).touch()
            self.enter(root, 'a', expand=[str(Path(root, 'folder')) + os.sep])
            self.view.run_command('insert', {'characters': 'x'})
            self.assertEqual(self.refused(), {})

            self.type_name('b', '')
            self.type_name('c', 'xa')
            self.type_name('d', 'e/f')
            self.go_to('child')
            self.view.run_command('swap_line_up')
            self.assertEqual(self.refused(), {
                self.row_of('child'): 'moved to another folder',
                self.row_of('xa'): 'duplicate name',
                self.row_of('xa', last=True): 'duplicate name',
                self.row_of(''): 'empty name',
                self.row_of('e/f'): 'not a single name',
            })

            self.view.run_command('dired_rename_cancel')
            self.assertEqual(self.view.get_regions(operations.REFUSED_ROWS), [])

    def test_annotate_the_row_a_cut_row_collapsed_into(self):
        with tempfile.TemporaryDirectory() as root:
            for name in ('a', 'b'):
                Path(root, name).touch()
            self.enter(root, 'a')
            self.view.run_command('cut')
            self.assertEqual(self.refused(), {self.row_of('b'): 'a row was cut here'})
            self.view.run_command('dired_rename_cancel')

    def test_opening_a_folder_in_a_rename_view_only_focuses_it(self):
        with tempfile.TemporaryDirectory() as root:
            Path(root, 'a').touch()
            Path(root, 'sub').mkdir()
            self.enter(root, 'a')
            self.view.run_command('insert', {'characters': 'x'})
            buffer = self.view.substr(sublime.Region(0, self.view.size()))

            opened = show(self.window, str(Path(root, 'sub')), reuse_view=self.view)
            self.assertIsNone(opened)
            self.assertTrue(self.view.settings().get('dired_rename_mode'))
            self.assertEqual(self.view.settings().get('dired_path'), root + os.sep)
            self.assertEqual(self.view.substr(sublime.Region(0, self.view.size())), buffer)
            self.view.run_command('dired_rename_cancel')

    def test_edit_extensions_in_a_listing_filtered_by_extension(self):
        with tempfile.TemporaryDirectory() as root:
            for name in ('one.txt', 'two.txt', 'one.md'):
                Path(root, name).write_text(name)
            self.view.assign_syntax(BROWSE_SYNTAX)
            settings = self.view.settings()
            settings.set('dired_autorefresh', False)
            retarget_dired_view(self.view, root, goto='one.txt')
            self.view.run_command('dired_filter_by_extension')
            self.assertNotIn(str(Path(root, 'one.md')), settings.get('dired_index'))
            self.view.run_command('dired_rename')

            def change_extensions(old, new):
                index = settings.get('dired_index')
                self.view.sel().clear()
                for name in ('one.txt', 'two.txt'):
                    row = index.index(str(Path(root, name)))
                    self.view.sel().add(self.view.line(self.view.text_point(row, 0)).b)
                operations.protect_rename_layout(self.view)
                for _ in old:
                    self.view.run_command('left_delete')
                self.view.run_command('insert', {'characters': new})

            change_extensions('txt', 'md')
            with mock.patch.object(sublime, 'error_message') as error:
                self.view.run_command('dired_rename_commit')
            self.assertIn('Destination already exists', error.call_args.args[0])
            self.assertTrue(settings.get('dired_rename_mode'))

            change_extensions('md', 'rst')
            self.view.run_command('dired_rename_commit')
            self.assertFalse(settings.get('dired_rename_mode'))
            self.assertEqual({p.name: p.read_text() for p in Path(root).iterdir()},
                             {'one.rst': 'one.txt', 'two.rst': 'two.txt', 'one.md': 'one.md'})

    def enter(self, root, goto, expand=()):
        self.view.assign_syntax(BROWSE_SYNTAX)
        self.view.settings().set('dired_autorefresh', False)
        retarget_dired_view(self.view, root, goto=goto)
        if expand:
            self.view.run_command('dired_refresh', {'to_expand': list(expand), 'goto': goto})
        self.view.run_command('dired_rename')

    def line(self, row):
        return self.view.substr(self.view.line(self.view.text_point(row, 0)))

    def name_point(self, row):
        """Where a listing row's name starts: after its third SEGMENT_SEP."""
        text = self.line(row)
        column = -1
        for _ in range(3):
            column = text.index(SEGMENT_SEP, column + 1)
        return self.view.text_point(row, column + 1)

    def refused(self):
        """Map the row of each annotated name to its reason."""
        entries = self.view.settings().get('rename')['entries']
        names = operations.shown_names(self.view, entries)
        refused = operations.refused_rows(self.view, entries, names)
        self.assertEqual(self.view.get_regions(operations.REFUSED_ROWS),
                         [name for name, _ in refused])
        return {self.view.rowcol(name.a)[0]: reason for name, reason in refused}

    def row_of(self, name, last=False):
        rows = [
            row
            for row in range(self.view.rowcol(self.view.size())[0] + 1)
            if (prefix := operations.RENAME_ROW_PREFIX.match(self.line(row)))
            and self.line(row)[prefix.end():] == name
        ]
        return rows[-1 if last else 0]

    def go_to(self, name):
        line = self.view.line(self.view.text_point(self.row_of(name), 0))
        self.view.sel().clear()
        self.view.sel().add(line.b)

    def type_name(self, name, new_name):
        line = self.view.line(self.view.text_point(self.row_of(name), 0))
        self.view.sel().clear()
        self.view.sel().add(sublime.Region(line.b - len(name), line.b))
        self.view.run_command('left_delete')
        self.view.run_command('insert', {'characters': new_name})
