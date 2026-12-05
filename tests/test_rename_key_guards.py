import re
from unittest import TestCase

import sublime


class RenameKeyGuardsTest(TestCase):
    def test_backspace_and_delete_keep_indents_and_icons(self):
        blocked_before = {'backspace': ['  ', '  ≡ ', '▸ '], 'delete': ['  ', '  ≡']}
        allowed_before = {'backspace': ['≡  ', '≡ a', '≡ a≡ '], 'delete': ['≡ ', '≡ a≡']}
        for key, guard in self.guards():
            for text in blocked_before[key]:
                self.assertTrue(guard.search(text), (key, text))
            for text in allowed_before[key]:
                self.assertFalse(guard.search(text), (key, text))

    def guards(self):
        keymap = sublime.decode_value(
            sublime.load_resource('Packages/FileBrowser/Default.sublime-keymap'))
        for binding in keymap:
            for context in binding.get('context', []):
                if context['key'] == 'preceding_text':
                    yield binding['keys'][0], re.compile(context['operand'])
