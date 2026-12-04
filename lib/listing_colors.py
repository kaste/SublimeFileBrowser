"""Build fallback color scheme rules for directory listings."""
from __future__ import annotations

import re


SCHEME_SAMPLE = re.compile(r'(?<![\w.-])(?:scope\(([^()]*)\)|background\(\))')


def listing_rules(palette, gutter, layers, punctuation_base='text punctuation', *,
                  name_inks=None, scope_foreground=None, scheme_styles_region=None,
                  scheme_styles_flag=None):
    paper, ink = palette['background'], palette['foreground']
    light = brightness(paper) > brightness(ink)
    green, blue = palette['greenish'], palette['bluish']
    surface = adjacent_background(paper)
    rules = []

    def rule(role, selector, foreground=None, region_background=None, font_style=None):
        style = {}
        if foreground is not None:  # e.g. links only set a font style
            style['foreground'] = foreground
        if region_background is not None:
            style['background'] = region_background
        if font_style is not None:
            style['font_style'] = font_style
        style.update(style_overrides(role, layers, paper, scope_foreground,
                                     region=region_background is not None))
        rules.append({'name': 'FileBrowser: ' + role, 'scope': selector, **style})
        return style.get('foreground')

    def region(role, scope, foreground, background):
        # Sublime merges properties, so a less specific background would still
        # affect a scheme's foreground-only add_regions style.
        if not scheme_styles_region or not scheme_styles_region(scope):
            rule(role, fallback(scope.split('.')[0], scope), foreground, background)

    def punctuation(token):
        return fallback(punctuation_base, 'text.dired punctuation.definition.' + token + '.dired')

    names = {}
    for kind, hue, strength in [('file', green, 60), ('directory', blue, 200 / 3)]:
        target = 'text.dired string.name.' + kind
        default_ink = mix(hue, ink, 60) if light else hue
        fg = rule(kind, fallback('text string', target + '.dired'), default_ink)

        # Derive stats and marks from the scheme's own name color if it has one.
        entry = names[kind] = (name_inks or {}).get(kind, fg)
        stats = fallback('text string', target + '.stats.dired')
        rule(kind + '_stats', stats, mix(entry, paper, strength))
        region('marked', 'dired.marked.' + kind, paper, entry)
        region('cut', 'dired.cut.' + kind, mix(entry, paper, 70), surface)

    # Flags from the hidden column, each name shows one of them:
    #   hidden          the name color, dimmed
    #   system          a hue of its own
    #   hidden+system   the system color, dimmed like hidden
    # Blending toward a light background loses contrast faster, so keep more ink.
    # System shifts each name to its cool neighbor: green to cyan, blue to purple.
    # Purple would cancel green out to grey.
    system_hues = {'file': palette['cyanish'], 'directory': palette['purplish']}
    dim = 80 if light else 65
    # The extension is nested in the name. Rules on its own scope, even a plain
    # "string", outrank ones on the name, so it needs a selector of its own.
    # Stats keep their dimmed name color.
    flag_targets = {
        'file': ('string.name.file.dired', 'string.name.file.extension.dired'),
        'directory': ('string.name.directory.dired',),
    }

    def flag_selector(flags, kind, without=''):
        # Not fallback(): a flag must beat the name color, even the scheme's own.
        return ', '.join('text.dired {} {}{}'.format(flags, target, without and ' - ' + without)
                         for target in flag_targets[kind])

    # A scheme that styles the flag itself keeps its rule.
    styles_hidden = bool(scheme_styles_flag and scheme_styles_flag('dired.hidden'))
    styles_system = bool(scheme_styles_flag and scheme_styles_flag('dired.fileattr.system'))
    if not styles_hidden:
        for kind in flag_targets:
            rule('hidden', flag_selector('dired.hidden', kind, 'dired.fileattr.system'),
                 mix(names[kind], paper, dim))
    if not styles_system:
        for kind in flag_targets:
            rule('system', flag_selector('dired.fileattr.system', kind, 'dired.hidden'),
                 mix(system_hues[kind], names[kind], 60))
            if styles_hidden:
                continue
            # No role of its own: the system style, overrides included, dimmed.
            both = dict(rules[-1], name='FileBrowser: hidden+system',
                        scope=flag_selector('dired.hidden dired.fileattr.system', kind))
            both['foreground'] = mix(both['foreground'], paper, dim)
            rules.append(both)

    # Links combine with any of the above, so only set the font style.
    if not (scheme_styles_flag and scheme_styles_flag('dired.link')):
        rule('link', ', '.join('text.dired dired.link ' + target
                               for targets in flag_targets.values() for target in targets),
             font_style='italic')

    folder = names['directory']
    symbols = map(punctuation, ('directory.symbol', 'file.symbol', 'directory.slash'))
    symbol_ink = folder if light else mix(blue, palette['purplish'], 45)
    symbol = rule('symbol', ', '.join(symbols), symbol_ink)
    rename = rule('rename', punctuation('rename_mode'), palette['redish'])
    region('renamed', 'dired.renamed', rename, rename)
    hint = fallback('text comment', 'text.dired comment.hint.dired')
    rule('hint', hint, mix(ink, paper, 50), font_style='italic')

    copied = mix(symbol, ink if light else mix(folder, '#fff', 55), 40)
    region('copied', 'dired.copied', copied, surface)

    for role, key, hue in [
        ('modified', 'line_diff_modified', 'yellowish'),
        ('untracked', 'line_diff_added', 'greenish'),
    ]:
        region(role, 'item.{}.dired'.format(role), gutter.get(key) or palette[hue], surface)

    # On the exact view background Sublime fills the empty marker with ink.
    region('colorblind', 'item.colorblind.dired', ink, paper)
    return rules


def style_overrides(role, layers, paper, scope_foreground, *, region):
    properties = {}
    for layer in layers:
        style = layer.get(role)
        if isinstance(style, str):  # Original foreground-only setting.
            style = {'foreground': style}
        if not isinstance(style, dict):
            continue

        for key in ('foreground', 'background', 'font_style'):
            value = style.get(key)
            if isinstance(value, str):
                properties[key] = value.strip()

    def sample(match):
        return paper if match[1] is None else scope_foreground(match[1].strip())

    for key in ('foreground', 'background'):
        if key not in properties:
            continue
        if region and key == 'background' and properties[key] == 'background()':
            properties[key] = adjacent_background(paper)
        else:
            properties[key] = SCHEME_SAMPLE.sub(sample, properties[key])
    return properties


def adjacent_background(paper):
    # add_regions draws the foreground as a fill on the exact view background.
    return paper[:5] + '{:02x}'.format(int(paper[5:7], 16) ^ 1) + paper[7:]


def fallback(base, target):
    # A - (A - B) matches A AND B, but only A contributes to Sublime's
    # selector score. Thus even a rule in the *base* tmTheme wins over our
    # later extension: e.g. item.modified.dired scores higher than item.
    return '{} - ({} - {})'.format(base, base, target)


def mix(first, second, first_percent):
    # Operands can themselves be color() or var() expressions from an override.
    return 'color({} blend({} {:g}%))'.format(first, second, first_percent)


def brightness(color):
    r, g, b = (int(color[i:i + 2], 16) for i in (1, 3, 5))
    return .2126 * r + .7152 * g + .0722 * b
