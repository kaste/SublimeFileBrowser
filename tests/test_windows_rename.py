import ctypes
import os
import tempfile
from pathlib import Path
from unittest import TestCase, skipUnless

from FileBrowser.lib.rename import plan_renames, rename_no_replace


@skipUnless(os.name == 'nt', 'Requires native Windows directory-entry lookup')
class WindowsRenameTest(TestCase):
    def test_short_name_belongs_to_a_different_hardlink(self):
        long = self.root / 'kelvinlong.txt'
        long.write_text('contents')
        short = self.short_name(long)
        if short != 'KELVIN~1.TXT':
            self.skipTest(f'Requires generated short names: got {short!r}')
        hardlink = self.root / '\u212aELVIN~1.TXT'
        os.link(long, hardlink)
        with self.assertRaisesRegex(ValueError, 'Destination already exists'):
            self.plan([hardlink.name], [short])
        self.assertEqual(set(os.listdir(self.root)), {long.name, hardlink.name})

    def test_case_only_rename_preserves_other_links(self):
        source = self.root / 'name'
        source.write_text('contents')
        other = self.root / 'other'
        os.link(source, other)
        self.apply(self.plan(['name'], ['NAME']))
        self.assertTrue(os.path.samefile(other, self.root / 'NAME'))
        self.assertEqual(set(os.listdir(self.root)), {'NAME', 'other'})

    def test_destination_created_as_hardlink_after_preflight(self):
        source = self.root / 'source'
        target = self.root / 'target'
        source.write_text('contents')
        moves = self.plan(['source'], ['target'])
        os.link(source, target)
        with self.assertRaises(FileExistsError):
            self.apply(moves)
        self.assertTrue(os.path.samefile(source, target))
        self.assertEqual(source.stat().st_nlink, 2)

    def test_only_refuses_short_name_if_first_move_actually_claims_it(self):
        a, b = self.root / 'a', self.root / 'b'
        a.write_text('first')
        b.write_text('second')
        long = self.root / 'longfilename.txt'
        short = self.root / 'LONGFI~1.TXT'

        first, second = self.plan(['a', 'b'], [long.name, short.name])
        self.apply([first])
        if short.exists():  # Short-name generation depends on the volume.
            with self.assertRaises(FileExistsError):
                self.apply([second])
            self.assertEqual(b.read_text(), 'second')
            self.assertTrue(os.path.samefile(long, short))
        else:
            self.apply([second])
            self.assertEqual(short.read_text(), 'second')
        self.assertEqual(long.read_text(), 'first')

    def test_tilde_target_alongside_unrelated_long_name(self):
        (self.root / 'a').write_text('first')
        (self.root / 'b').write_text('second')
        self.apply(self.plan(['a', 'b'], ['longfilename.txt', 'OTHER~1.TXT']))
        self.assertEqual((self.root / 'longfilename.txt').read_text(), 'first')
        self.assertEqual((self.root / 'OTHER~1.TXT').read_text(), 'second')

    def test_short_aliases_in_different_parents_do_not_conflict(self):
        other = self.root / 'other'
        other.mkdir()
        (other / 'a').write_text('first')
        (self.root / 'b').write_text('second')
        self.apply(self.plan(['other\\a', 'b'], ['other\\longfilename.txt',
                                                'LONGFI~1.TXT']))
        self.assertEqual((other / 'longfilename.txt').read_text(), 'first')
        self.assertEqual((self.root / 'LONGFI~1.TXT').read_text(), 'second')

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)

    def plan(self, before, after):
        return plan_renames(str(self.root), before, after)

    def apply(self, moves):
        for move in moves:
            rename_no_replace(move.source, move.target)

    def short_name(self, path):
        buffer = ctypes.create_unicode_buffer(32768)
        size = ctypes.windll.kernel32.GetShortPathNameW(str(path), buffer, len(buffer))
        self.assertTrue(0 < size < len(buffer))
        return os.path.basename(buffer.value)
