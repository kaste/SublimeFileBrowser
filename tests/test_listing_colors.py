import unittest

import sublime

from FileBrowser.lib.listing_colors import listing_rules


class ListingRulesTest(unittest.TestCase):
    def test_background_sample_depends_on_field_and_region(self):
        style = {'foreground': 'background()', 'background': 'background()'}
        syntax = self.style('directory', overrides={'directory': style})
        region = self.style('marked', overrides={'marked': style})
        self.assertEqual(syntax['background'], '#002130')
        self.assertEqual(region['background'], '#002131')
        self.assertEqual(region['foreground'], '#002130')

        blend = 'color(var(--greenish) blend(background() 50%))'
        region = self.style('marked', overrides={'marked': {'background': blend}})
        self.assertEqual(region['background'], 'color(var(--greenish) blend(#002130 50%))')

    def test_partial_styles_cascade_per_property(self):
        shared = {'marked': {'background': '#fff', 'font_style': 'bold'}}
        named = {'marked': {'foreground': '#123', 'background': None}}
        rules = listing_rules(PALETTE, {}, [shared, named])
        for rule in rules:
            if rule['name'] == 'FileBrowser: marked':
                self.assertEqual(rule['foreground'], '#123')
                self.assertEqual(rule['background'], '#fff')
                self.assertEqual(rule['font_style'], 'bold')

    def test_modified_uses_gutter_then_resolved_yellowish(self):
        for gutter, overrides, expected in [
            ({}, {}, '#f9ae58'),
            ({'line_diff_modified': '#3ae9'}, {}, '#3ae9'),
            ({'line_diff_modified': 'var(diff)'}, {'modified': '#f80'}, '#f80'),
            ({'line_diff_modified': 'var(diff)'}, {'modified': None}, 'var(diff)'),
        ]:
            self.assertEqual(self.style('modified', gutter, overrides)['foreground'], expected)

    def test_colorblind_marker_uses_text_contrast_unless_customized(self):
        scope = 'item.colorblind.dired'

        def matching(layers, **kwargs):
            return [r for r in listing_rules(PALETTE, {}, layers, **kwargs)
                    if sublime.score_selector(scope, r['scope'])]

        default, = matching([])
        self.assertEqual(default['foreground'], PALETTE['foreground'])
        self.assertEqual(default['background'], PALETTE['background'])

        overrides = [{'colorblind': '#f80'}]
        custom, = matching(overrides)
        self.assertEqual(custom['foreground'], '#f80')
        self.assertFalse(matching(overrides, scheme_styles_region=lambda s: s == scope))

    def test_mark_inverts_entry_ink_and_cut_retains_its_hue(self):
        rules = listing_rules(PALETTE, {}, [{'file': '#6b8', 'directory': '#6bf'}])
        for kind, name in [('file', '#6b8'), ('directory', '#6bf')]:
            mark = 'dired.marked.' + kind
            marked, = (r for r in rules if sublime.score_selector(mark, r['scope']))
            self.assertEqual((marked['foreground'], marked['background']), ('#002130', name))
            cut, = (r for r in rules if sublime.score_selector('dired.cut.' + kind, r['scope']))
            self.assertEqual(cut['foreground'], 'color({} blend(#002130 70%))'.format(name))
            self.assertNotEqual(cut['background'], PALETTE['background'])

    def test_fallbacks_are_private_and_lose_to_existing_selectors(self):
        for role, scope, custom, unrelated in [
            ('modified', 'item.modified.dired', 'item.modified.dired', 'item.modified.other'),
            ('copied', 'dired.copied', 'dired.copied, dired.cut', 'dired.cut'),
            ('directory', 'text.dired dired.item.directory string.name.directory.dired',
             'text.dired string', 'text.plain string.name.directory'),
            ('file_stats', 'text.dired dired.item.file string.name.file.stats.dired',
             'string.name.file.stats', 'text.dired dired.item.file string.name.file.dired'),
        ]:
            selector = self.style(role)['scope']
            score = sublime.score_selector(scope, selector)
            self.assertGreater(score, 0)
            self.assertGreater(sublime.score_selector(scope, custom), score)
            self.assertFalse(sublime.score_selector(unrelated, selector))

    def test_hint_is_dimmed_italic_text_unless_customized(self):
        hint = self.style('hint')
        self.assertEqual(hint['foreground'], 'color(#a6b2c0 blend(#002130 50%))')
        self.assertEqual(hint['font_style'], 'italic')
        scope = 'text.dired comment.hint.dired'
        self.assertGreater(sublime.score_selector(scope, hint['scope']), 0)
        self.assertGreater(sublime.score_selector(scope, hint['scope']),
                           sublime.score_selector(scope, 'comment'))
        self.assertEqual(self.style('hint', overrides={'hint': {'font_style': ''}})['font_style'], '')

    def style(self, role, gutter=None, overrides=None):
        rules = listing_rules(PALETTE, gutter or {}, [overrides or {}])
        return next(r for r in rules if r['name'] == 'FileBrowser: ' + role)


PALETTE = dict(background='#002130', foreground='#a6b2c0', greenish='#80b979',
               bluish='#6699cc', purplish='#c695c6', redish='#ec5f66', yellowish='#f9ae58')
