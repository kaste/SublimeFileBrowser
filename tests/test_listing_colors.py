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

    def test_overlapping_flags_resolve_to_one_role(self):
        rules = listing_rules(PALETTE, {}, [])
        for flags, expected in [
            ('dired.hidden', 'hidden'),
            ('dired.fileattr.system', 'system'),
            ('dired.hidden dired.fileattr.system', 'hidden+system'),
        ]:
            for name in ('string.name.file.dired',
                         'string.name.file.dired string.name.file.extension.dired',
                         'string.name.directory.dired'):
                kind = name.split('.')[2]
                scope = f'text.dired dired.item.{kind} {flags} {name}'
                matched = {r['name'] for r in rules if r['name'] in FLAG_RULES
                           and sublime.score_selector(scope, r['scope'])}
                self.assertEqual(matched, {'FileBrowser: ' + expected}, scope)

    def test_flags_outrank_the_schemes_own_name_colors(self):
        rules = listing_rules(PALETTE, {}, [])
        prefix = 'text.dired dired.item.file dired.hidden '
        for name in ('string.name.file.dired',
                     'string.name.file.dired string.name.file.extension.dired'):
            scope = prefix + name
            hidden = max(sublime.score_selector(scope, r['scope'])
                         for r in rules if r['name'] == 'FileBrowser: hidden')
            for selector in ('string', 'string.name.file.dired', 'text.dired string',
                             'string.name.file.extension', self.style('file')['scope']):
                self.assertGreater(hidden, sublime.score_selector(scope, selector),
                                   (name, selector))

    def test_flags_leave_the_stats_alone(self):
        scope = 'text.dired dired.item.file dired.hidden string.name.file.stats.dired'
        flagged = [r['name'] for r in listing_rules(PALETTE, {}, [])
                   if r['name'] in FLAG_RULES | {'FileBrowser: link'}
                   and sublime.score_selector(scope, r['scope'])]
        self.assertEqual(flagged, [])

    def test_flags_dim_the_name_color_of_their_kind(self):
        rules = listing_rules(PALETTE, {}, [{'file': '#6b8', 'directory': '#6bf'}])
        for kind, name in [('file', '#6b8'), ('directory', '#6bf')]:
            hidden, = (r for r in rules if r['name'] == 'FileBrowser: hidden'
                       and 'string.name.' + kind in r['scope'])
            self.assertEqual(hidden['foreground'], 'color({} blend(#002130 65%))'.format(name))

        # Light backgrounds keep more of the name color to match the contrast.
        light = dict(PALETTE, background='#fcfdfd', foreground='#333333')
        hidden = next(r for r in listing_rules(light, {}, [{'file': '#6b8'}])
                      if r['name'] == 'FileBrowser: hidden')
        self.assertEqual(hidden['foreground'], 'color(#6b8 blend(#fcfdfd 80%))')

    def test_system_shifts_each_kind_to_its_cool_neighbor(self):
        rules = listing_rules(PALETTE, {}, [{'file': '#6b8', 'directory': '#6bf'}])
        for kind, hue, name in [('file', '#5fb3b3', '#6b8'), ('directory', '#c695c6', '#6bf')]:
            system, = (r for r in rules if r['name'] == 'FileBrowser: system'
                       and 'string.name.' + kind in r['scope'])
            self.assertEqual(system['foreground'], 'color({} blend({} 60%))'.format(hue, name))

    def test_hidden_system_dims_the_system_style(self):
        rules = listing_rules(PALETTE, {}, [{'file': '#6b8', 'directory': '#6bf'}])
        for kind in ('file', 'directory'):
            system, both = (
                next(r for r in rules if r['name'] == 'FileBrowser: ' + role
                     and 'string.name.' + kind in r['scope'])
                for role in ('system', 'hidden+system'))
            self.assertEqual(both['foreground'],
                             'color({} blend(#002130 65%))'.format(system['foreground']))

        # It has no key of its own and follows the system override.
        overrides = {'system': {'foreground': '#f80', 'font_style': 'bold'},
                     'hidden+system': {'foreground': '#fff'}}
        both = self.style('hidden+system', overrides=overrides)
        self.assertEqual(both['foreground'], 'color(#f80 blend(#002130 65%))')
        self.assertEqual(both['font_style'], 'bold')

    def test_scheme_flag_rules_replace_ours_but_keep_precedence(self):
        for styled, ours in [('dired.fileattr.system', 'hidden'), ('dired.hidden', 'system')]:
            rules = listing_rules(PALETTE, {}, [],
                                  scheme_styles_flag=lambda flag: flag == styled)
            names = {r['name'] for r in rules}
            self.assertNotIn('FileBrowser: ' + styled.split('.')[-1], names)
            self.assertNotIn('FileBrowser: hidden+system', names)
            # The scheme's rule still wins on items with both flags.
            scope = 'text.dired dired.item.file dired.hidden dired.fileattr.system string.name.file.dired'
            self.assertFalse(any(sublime.score_selector(scope, r['scope'])
                                 for r in rules if r['name'] == 'FileBrowser: ' + ours), styled)

    def test_links_are_italic_and_keep_their_color(self):
        link = self.style('link')
        self.assertEqual(link['font_style'], 'italic')
        self.assertNotIn('foreground', link)
        self.assertEqual(self.style('link', overrides={'link': '#f80'})['foreground'], '#f80')

    def style(self, role, gutter=None, overrides=None):
        rules = listing_rules(PALETTE, gutter or {}, [overrides or {}])
        return next(r for r in rules if r['name'] == 'FileBrowser: ' + role)


FLAG_RULES = {'FileBrowser: ' + role for role in ('hidden', 'system', 'hidden+system')}

PALETTE = dict(background='#002130', foreground='#a6b2c0', greenish='#80b979',
               bluish='#6699cc', purplish='#c695c6', cyanish='#5fb3b3', redish='#ec5f66', yellowish='#f9ae58')
