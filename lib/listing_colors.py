"""Default color rules for the directory listing (not the Jump List or Help)."""
from __future__ import annotations

import re


def listing_rules(palette, gutter, overrides, punctuation_base='text punctuation'):
    """Build fallback rules. A real dired selector always beats a fallback."""
    overrides = {
        k: v
        for k, v in overrides.items()
        if isinstance(v, str)
        and re.fullmatch(r'#(?:[0-9a-fA-F]{3,4}|[0-9a-fA-F]{6}|[0-9a-fA-F]{8})', v)
    }

    paper, ink = palette['background'], palette['foreground']
    light = brightness(paper) > brightness(ink)
    green, blue = palette['greenish'], palette['bluish']

    file = overrides.get('file', mix(green, ink, .6) if light else green)
    folder = overrides.get('directory', mix(blue, ink, .6) if light else blue)
    symbol = overrides.get('symbol', folder if light else mix(blue, palette['purplish'], .45))
    copy = mix(symbol, ink if light else mix(folder, '#fff', .55), .4)

    # add_regions uses the foreground as a fill if its background is identical
    # to the view background. One RGB step gives us colored text without a tile.
    surface = '#{:06x}'.format(int(paper[1:7], 16) ^ 1)

    def rule(role, selector, fg, bg=None):
        return {
            'name': 'FileBrowser: ' + role,
            'scope': selector,
            'foreground': overrides.get(role, fg),
            **({'background': bg} if bg else {}),
        }

    rules = []
    for kind, name, strength in [('file', file, .6), ('directory', folder, 2 / 3)]:
        for role, token, color in [
            (kind, 'dired', name),
            (kind + '_stats', 'stats.dired', mix(name, paper, strength)),
        ]:
            target = 'text.dired string.name.{}.{}'.format(kind, token)
            rules.append(rule(role, fallback('text string', target), color))

        for state, fg, bg in [
            ('marked', paper, name),
            ('cut', mix(name, paper, .7), surface),
        ]:
            scope = 'dired.{}.{}'.format(state, kind)
            rules.append(rule(state, fallback('dired', scope), fg, bg))

    def punctuation(token):
        return fallback(punctuation_base, 'text.dired punctuation.definition.' + token + '.dired')

    symbols = map(punctuation, ('directory.symbol', 'file.symbol', 'directory.slash'))
    rules.append(rule('symbol', ', '.join(symbols), symbol))
    rules.append(rule('rename', punctuation('rename_mode'), palette['redish']))
    rules.append(rule('copied', fallback('dired', 'dired.copied'), copy, surface))

    for role, key, hue in [
        ('modified', 'line_diff_modified', 'yellowish'),
        ('untracked', 'line_diff_added', 'greenish'),
    ]:
        selector = fallback('item', 'item.{}.dired'.format(role))
        rules.append(rule(role, selector, gutter.get(key) or palette[hue], surface))

    return rules


def fallback(base, target):
    # A - (A - B) matches A AND B, but only A contributes to Sublime's
    # selector score. Thus even a rule in the *base* tmTheme wins over our
    # later extension: e.g. item.modified.dired scores higher than item.
    return '{} - ({} - {})'.format(base, base, target)


def mix(first, second, weight):
    return '#' + ''.join('{:02x}'.format(round(a * weight + b * (1 - weight)))
                         for a, b in zip(rgb(first), rgb(second)))


def brightness(color):
    r, g, b = rgb(color)
    return .2126 * r + .7152 * g + .0722 * b


def rgb(color):
    digits = color[1:]
    if len(digits) in (3, 4):
        digits = ''.join(c * 2 for c in digits)
    return tuple(int(digits[i:i + 2], 16) for i in (0, 2, 4))
