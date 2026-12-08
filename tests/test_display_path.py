import os
from unittest import TestCase, mock

from FileBrowser.lib.common import display_path


class DisplayPathTest(TestCase):
    def test_only_abbreviates_the_home_directory_and_its_children(self):
        home = os.path.abspath(os.path.join(os.sep, 'Users', 'Ann'))
        child = os.path.join('MyProject', 'Src', '')
        sibling = os.path.join(home + 'a', child)
        with mock.patch('os.path.expanduser', return_value=home):
            self.assertEqual(display_path(sibling), sibling)
            self.assertEqual(display_path(home), '~')
            self.assertEqual(display_path(home + os.sep), '~' + os.sep)
            self.assertEqual(display_path(os.path.join(home, child)),
                             os.path.join('~', child))

            other_case = os.path.join(home.swapcase(), child)
            expected = os.path.join('~', child) if os.name == 'nt' else other_case
            self.assertEqual(display_path(other_case), expected)

    def test_home_can_be_a_filesystem_root(self):
        root = os.path.abspath(os.sep)
        with mock.patch('os.path.expanduser', return_value=root):
            self.assertEqual(display_path(os.path.join(root, 'Src')),
                             os.path.join('~', 'Src'))
