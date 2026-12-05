import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser import listing_color_schemes as schemes
from FileBrowser.common import BROWSE_SYNTAX, RENAME_SYNTAX


class DiredSyntaxTest(DeferrableViewTestCase):
    def test_listing_rows_end_their_names_before_the_stats(self):
        self.view.assign_syntax(BROWSE_SYNTAX)
        self.show('Root', '———————', '⠤', '▸ dir/\t<empty>  ​ DIR', '≡ a.txt ​ 42')
        self.assertScope('dir', 'string.name.directory.dired')
        self.assertScope('<empty>', 'string.error.dired')
        self.assertScope('42', 'string.name.file.stats.dired')
        self.assertScope('.txt', 'string.name.file.extension.dired')

    def test_rename_rows_are_names_up_to_the_end(self):
        self.view.assign_syntax(RENAME_SYNTAX)
        self.show('Root', '——[RENAME MODE]——', '⠤', '▸ a<b>​c/', '≡ d​e <f>')
        self.assertScope('RENAME MODE', 'punctuation.definition.rename_mode.dired')
        for text in ('a<b>', 'c'):
            self.assertScope(text, 'text.dired.rename string.name.directory.dired')
        self.assertScope('/', 'punctuation.definition.directory.slash.dired')
        for text in ('d', 'e <f>'):
            self.assertScope(text, 'text.dired.rename string.name.file.dired')

    def test_rename_views_take_the_listing_colors(self):
        self.view.assign_syntax(RENAME_SYNTAX)
        self.assertTrue(schemes.is_listing(self.view.settings()))

    def show(self, *rows):
        self.view.run_command('append', {'characters': '\n'.join(rows)})

    def find(self, text):
        return self.view.find(text, 0, sublime.LITERAL).a

    def assertScope(self, text, selector):
        point = self.find(text)
        self.assertTrue(self.view.match_selector(point, selector),
                        f'{text!r}: {self.view.scope_name(point)}')
