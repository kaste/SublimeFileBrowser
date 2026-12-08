import os

from unittesting import DeferrableViewTestCase

from FileBrowser.lib.common import DiredBaseCommand


class ListingRegionTest(DeferrableViewTestCase):
    def test_draw_and_clear_file_and_directory_regions(self):
        self.view.run_command('append', {'characters': '▸ dir/\n≡ file.txt'})
        self.view.assign_syntax('Packages/FileBrowser/dired.sublime-syntax')
        paths = ['dir' + os.sep, 'file.txt']
        self.view.settings().set('dired_index', paths)
        self.view.settings().set('dired_marked_paths', paths)
        cmd = DiredBaseCommand()
        cmd.view = self.view
        cmd.refresh_mark_highlights()
        cmd.refresh_clipboard_highlights(copied=paths[:1], cut=paths)
        for key, value in [('marked', 'file.txt'), ('marked_directories', 'dir/'),
                           ('copied', 'dir/'), ('cut', 'file.txt'), ('cut_directories', 'dir/')]:
            self.assertEqual([self.view.substr(r) for r in self.view.get_regions(key)], [value])
        self.view.settings().set('dired_marked_paths', [])
        cmd.refresh_mark_highlights()
        cmd.refresh_clipboard_highlights(copied=[], cut=[])
        for key in ('marked', 'marked_directories', 'copied', 'cut', 'cut_directories'):
            self.assertEqual(self.view.get_regions(key), [])
