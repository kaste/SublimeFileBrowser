import os
import tempfile
from pathlib import Path
from unittest import skipIf
from unittest.mock import patch

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser import dired_file_operations as operations
from FileBrowser.lib.common import BROWSE_SYNTAX
from FileBrowser.lib.show import retarget_dired_view


class RenameCollisionTest(DeferrableViewTestCase):
    def setUp(self):
        # Listings start git in their directory. On Windows, a running process
        # keeps its working directory from being deleted.
        vcs = patch('FileBrowser.dired_misc.CallVCS')
        vcs.start()
        self.addCleanup(vcs.stop)

    def test_refuses_filtered_destination_before_moving_any_row(self):
        with tempfile.TemporaryDirectory() as root:
            deep = Path(root, 'outer', 'a', 'b', 'c')
            deep.mkdir(parents=True)
            visible = deep / 'visible.txt'
            hidden = deep / 'hidden.txt'
            other = deep / 'z-last.txt'
            first = deep / 'a-first.txt'
            for path in (first, visible, hidden, other):
                path.write_text(path.name)
            self.enter(root, visible)
            self.assertNotIn(str(hidden), self.index())
            self.rename(first, 'first-moved')
            self.rename(other, 'last-moved')
            self.rename(visible, hidden.name)
            with patch.object(operations, 'emit_event') as event, \
                    patch.object(operations, 'retarget') as retarget:
                self.assert_refused(hidden.name, preserved=hidden)
                event.assert_not_called()
                retarget.assert_not_called()
            self.assertEqual(self.contents(deep), {
                path.name: path.name for path in (first, visible, hidden, other)
            })
            self.view.run_command('undo')
            self.assertIn(visible.name, self.row_text(visible))
            self.view.run_command('dired_rename_cancel')
            self.assertFalse(self.view.settings().get('dired_rename_mode'))
            self.assertIn(str(other), self.index())

    def test_directory_link_meets_hidden_dangling_link(self):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'folder')
            folder.mkdir()
            link = folder.with_name('link')
            hidden = folder.with_name('hidden')
            try:
                link.symlink_to(folder.name, target_is_directory=True)
                hidden.symlink_to('absent')
            except OSError as error:
                self.skipTest(f'Symlinks unavailable: {error}')
            self.enter(root, link)
            self.rename(link, hidden.name + os.sep)
            self.assert_refused(hidden.name)
            self.assertEqual(os.readlink(hidden), 'absent')
            self.assertEqual(os.readlink(link), folder.name)
            self.rename(link, 'renamed')
            self.commit()
            self.assertEqual(os.readlink(link.with_name('renamed')), folder.name)
            self.assertTrue(folder.is_dir())

    def test_rotates_nested_siblings_before_renaming_parent(self):
        with tempfile.TemporaryDirectory() as root:
            parent = Path(root, 'outer', 'deep')
            parent.mkdir(parents=True)
            for name in 'abc':
                (parent / name).write_text(name)
            self.enter(root, parent / 'a')
            self.rename(parent, 'renamed' + os.sep)
            for source, target in zip('abc', 'bca'):
                self.rename(parent / source, target)
            self.commit()
            renamed = parent.with_name('renamed')
            self.assertEqual(self.contents(renamed), {'b': 'a', 'c': 'b', 'a': 'c'})
            self.assertIn(str(renamed / 'a'), self.index())
            self.assertFalse(parent.exists())

    def test_swap_through_directory_link_retargets_open_buffer(self):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'folder')
            folder.mkdir()
            alias = Path(root, 'alias')
            try:
                alias.symlink_to(folder, target_is_directory=True)
            except OSError as error:
                self.skipTest(f'Symlinks unavailable: {error}')
            a, b = alias / 'a', alias / 'b'
            a.write_text('contents of a')
            b.write_text('contents of b')
            self.view = self.window.new_file()
            self.view.set_scratch(True)
            self.addCleanup(self.view.close)
            editor = self.window.open_file(str(a))
            try:
                yield lambda: not editor.is_loading()
                self.assertEqual(editor.file_name(), str(a))
                self.enter(alias, a)
                self.rename(a, 'b')
                self.rename(b, 'a')
                self.commit()
                self.assertEqual(editor.file_name(), str(b))
                self.assertEqual(editor.substr(sublime.Region(0, editor.size())),
                                 b.read_text())
                self.assertEqual(self.contents(folder), {'a': 'contents of b',
                                                         'b': 'contents of a'})
            finally:
                editor.close()

    def test_renamed_directory_retargets_buffers_below_it(self):
        with tempfile.TemporaryDirectory() as tmp:
            # Buffers are matched by spelling. Spell the root like Sublime
            # does, e.g. not as RUNNER~1 on Windows.
            root = os.path.realpath(tmp)
            folder = Path(root, 'folder')
            (folder / 'deep').mkdir(parents=True)
            files = [folder / 'a', folder / 'deep' / 'b']
            for file in files:
                file.write_text(file.name)
            self.view = self.window.new_file()
            self.view.set_scratch(True)
            self.addCleanup(self.view.close)
            editors = [self.window.open_file(str(file)) for file in files]
            try:
                yield lambda: not any(editor.is_loading() for editor in editors)
                self.enter(root, folder)
                self.rename(folder, 'renamed' + os.sep)
                self.commit()
                renamed = Path(root, 'renamed')
                self.assertEqual([editor.file_name() for editor in editors],
                                 [str(renamed / 'a'), str(renamed / 'deep' / 'b')])
            finally:
                for editor in editors:
                    editor.close()

    def test_swaps_a_directory_and_file(self):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'folder')
            file = Path(root, 'file')
            folder.mkdir()
            (folder / 'child').write_text('child contents')
            file.write_text('file contents')
            self.enter(root, file)
            self.rename(folder, file.name + os.sep)
            self.rename(file, folder.name)
            self.commit()
            self.assertEqual(self.contents(file), {'child': 'child contents'})
            self.assertEqual(folder.read_text(), 'file contents')
            self.assertEqual(set(os.listdir(root)), {'folder', 'file'})

    def test_file_and_directory_cannot_share_a_new_destination(self):
        with tempfile.TemporaryDirectory() as root:
            folder = Path(root, 'folder')
            folder.mkdir()
            file = Path(root, 'file')
            file.write_text('file')
            self.enter(root, file)
            self.rename(folder, 'same' + os.sep)
            self.rename(file, 'same')
            self.assert_refused('same')
            self.assertTrue(folder.is_dir())
            self.assertEqual(file.read_text(), 'file')

    def test_rejects_ambiguous_spellings_for_two_new_targets(self):
        with tempfile.TemporaryDirectory() as root:
            paths = [Path(root, name) for name in ('one', 'two')]
            for path in paths:
                path.write_text(path.name)
            self.enter(root, paths[0])
            self.rename(paths[0], 'new')
            self.rename(paths[1], 'NEW')
            self.assert_refused('Rename them separately')
            self.assertEqual(self.contents(Path(root)), {'one': 'one', 'two': 'two'})

    def test_case_only_rename_is_not_a_hardlink_collision(self):
        with tempfile.TemporaryDirectory() as root:
            source = Path(root, 'source')
            source.write_text('contents')
            hidden = source.with_name('hidden')
            os.link(source, hidden)
            alias = 'HIDDEN' if hidden.with_name('HIDDEN').exists() else 'hidden'
            self.enter(root, source)
            self.rename(source, alias)
            self.assert_refused(alias)
            self.assertEqual(set(os.listdir(root)), {'source', 'hidden'})
            self.rename(source, 'SOURCE')
            self.commit()
            self.assertEqual(set(os.listdir(root)), {'SOURCE', 'hidden'})
            self.assertTrue(os.path.samefile(hidden, source.with_name('SOURCE')))

    def test_case_distinct_hardlink_is_not_a_case_only_rename(self):
        with tempfile.TemporaryDirectory() as root:
            source = Path(root, 'source')
            target = source.with_name('SOURCE')
            source.write_text('contents')
            if target.exists():
                self.skipTest('Requires distinct directory entries for source and SOURCE')
            self.enter(root, source)
            os.link(source, target)  # On disk, but absent from the editable rows.
            self.rename(source, target.name)
            self.assert_refused(target.name)
            self.assertTrue(os.path.samefile(source, target))
            self.assertEqual(self.contents(Path(root)), {
                'source': 'contents', 'SOURCE': 'contents',
            })

    def test_last_minute_destination_is_not_replaced(self):
        with tempfile.TemporaryDirectory() as root:
            source = Path(root, 'source')
            source.write_text('original')
            self.enter(root, source)
            self.rename(source, 'target')
            move = operations.rename_no_replace

            def race(src, dst):
                Path(dst).write_text('new arrival')
                move(src, dst)

            with patch.object(operations, 'rename_no_replace', race):
                self.assert_refused('target')
            self.assertEqual(self.contents(Path(root)), {
                'source': 'original', 'target': 'new arrival',
            })

    @skipIf(os.name == 'nt', 'Windows uses a no-replace os.rename')
    def test_refuses_rename_without_no_replace_primitive(self):
        with tempfile.TemporaryDirectory() as root:
            source = Path(root, 'source')
            source.write_text('contents')
            self.enter(root, source)
            self.rename(source, 'target')
            with patch('ctypes.CDLL', return_value=object()):
                self.assert_refused('Use another filesystem or file manager')
            self.assertEqual(self.contents(Path(root)), {'source': 'contents'})

    @skipIf(os.name == 'nt', 'Windows uses a no-replace os.rename')
    def test_without_no_replace_primitive_rename_mode_is_not_entered(self):
        with tempfile.TemporaryDirectory() as root:
            Path(root, 'source').write_text('contents')
            with patch('ctypes.CDLL', return_value=object()), \
                    patch.object(sublime, 'error_message') as error:
                self.enter(root, 'source')
            self.assertIn('Use another file manager', error.call_args.args[0])
            self.assertFalse(self.view.settings().get('dired_rename_mode'))
            self.assertTrue(self.view.is_read_only())

    def test_interrupted_swap_reports_moves_and_rescans(self):
        with tempfile.TemporaryDirectory() as root:
            a = Path(root, 'a')
            b = Path(root, 'b')
            a.write_text('original a')
            b.write_text('original b')
            self.enter(root, a)
            self.rename(a, 'b')
            self.rename(b, 'a')
            completed = []
            move = operations.rename_no_replace

            def stop_after_first_move(src, dst):
                if completed:
                    raise PermissionError('Access denied')
                move(src, dst)
                completed.append((src, dst))

            with patch.object(operations, 'rename_no_replace', stop_after_first_move), \
                    patch.object(operations, 'print', create=True) as log, \
                    patch.object(sublime, 'error_message') as error, \
                    patch.object(operations, 'emit_event') as event:
                self.view.run_command('dired_rename_commit')
            self.assertIn('console', error.call_args.args[0])
            self.assertIn('Access denied', error.call_args.args[0])
            self.assertFalse(self.view.settings().get('dired_rename_mode'))
            event.assert_called_once_with('watch_view', self.view.id())
            (src, dst), = completed
            # Removing the suffix finishes the interrupted move.
            target = b.name if Path(src).name == a.name else a.name
            self.assertRegex(Path(dst).name, f'^{target}-[0-9a-f]{{8}}$')
            self.assertIn(src, log.call_args.args[0])
            self.assertIn(dst, log.call_args.args[0])
            self.assertNotIn(src, self.index())
            # Moves use the resolved parent, e.g. a long name for RUNNER~1.
            other = b if Path(src).name == a.name else a
            self.assertEqual(self.contents(Path(root)), {
                other.name: 'original ' + other.name,
                Path(dst).name: 'original ' + Path(src).name,
            })

    def test_stages_of_long_names_fit_the_name_limit(self):
        with tempfile.TemporaryDirectory() as root:
            a, b = Path(root, 'a' * 250), Path(root, 'b' * 250)
            try:
                a.write_text('a')
                b.write_text('b')
            except OSError as error:  # e.g. Windows without long path support
                self.skipTest(f'Long names unavailable: {error}')
            moves = operations.plan_renames(root, [a.name, b.name], [b.name, a.name])
            stages = {Path(move.target).name for move in moves[:2]}
            self.assertEqual({len(stage) for stage in stages}, {255})
            self.assertEqual({stage[:246] for stage in stages}, {a.name[:246], b.name[:246]})
            for move in moves:
                operations.rename_no_replace(move.source, move.target)
            self.assertEqual(self.contents(Path(root)), {a.name: 'b', b.name: 'a'})

    def commit(self):
        with patch.object(sublime, 'error_message') as error:
            self.view.run_command('dired_rename_commit')
        error.assert_not_called()
        self.assertFalse(self.view.settings().get('dired_rename_mode'))

    def enter(self, root, goto):
        self.view.assign_syntax(BROWSE_SYNTAX)
        settings = self.view.settings()
        settings.set('dired_autorefresh', False)
        settings.set('dired_show_hidden_files', False)
        settings.set('dired_hidden_files_patterns', ['hidden*'])
        retarget_dired_view(self.view, str(root), goto=str(goto))
        self.view.run_command('dired_rename')

    def index(self):
        return self.view.settings().get('dired_index')

    def row_text(self, path):
        row = self.index().index(str(path) + (os.sep if path.is_dir() else ''))
        return self.view.substr(self.view.line(self.view.text_point(row, 0)))

    def rename(self, path, new_name):
        row = self.index().index(str(path) + (os.sep if path.is_dir() else ''))
        line = self.view.line(self.view.text_point(row, 0))
        start = line.a + len(self.view.substr(line).split(' ', 1)[0]) + 1
        self.view.sel().clear()
        self.view.sel().add(sublime.Region(start, line.b))
        self.view.run_command('insert', {'characters': new_name})

    def assert_refused(self, message, preserved=None):
        buffer = self.view.substr(sublime.Region(0, self.view.size()))
        with patch.object(sublime, 'error_message') as error:
            self.view.run_command('dired_rename_commit')
        if preserved:
            self.assertEqual(preserved.read_text(), preserved.name)
        self.assertTrue(self.view.settings().get('dired_rename_mode'))
        self.assertEqual(self.view.substr(sublime.Region(0, self.view.size())), buffer)
        error.assert_called_once()
        self.assertIn(message, error.call_args.args[0])

    def contents(self, folder):
        return {p.name: p.read_text() for p in folder.iterdir()}
