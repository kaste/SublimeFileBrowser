"""Build fallback color scheme rules for dired views."""
from __future__ import annotations

import re


STYLE_PROPERTIES = ('foreground', 'background', 'font_style')
SCHEME_SAMPLE = re.compile(r'(?<![\w.-])(?:scope\(([^()]*)\)|background\(\))')


def compute_scheme_rules(
    palette, gutter, layers, punctuation_base='text punctuation', *,
    displayed_style=None, scope_foreground=None, scheme_styles_region=None,
    highlight_visibility=True,
) -> list[dict[str, str]]:
    paper, ink = palette['background'], palette['foreground']
    light = brightness(paper) > brightness(ink)
    green, blue = palette['greenish'], palette['bluish']
    surface = adjacent_background(paper)
    rules: list[dict[str, str]] = []

    def rule(role, selector, foreground, region_background=None, font_style=None, *,
             displayed_scope=None):
        style = dict(foreground=foreground, background=region_background, font_style=font_style)
        style.update(style_overrides(role, layers, paper, scope_foreground,
                                     region=region_background is not None))
        style = {k: v for k, v in style.items() if v is not None}
        if style:
            rules.append({'name': 'FileBrowser: ' + role, 'scope': selector, **style})
        if displayed_scope and displayed_style:
            return displayed_style(displayed_scope, selector, style)
        return style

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
        name = rule(
            kind, fallback('text string', target + '.dired'), default_ink,
            displayed_scope=f'text.dired dired.item.{kind} string.name.{kind}.dired')

        entry = names[kind] = name.get('foreground', ink)
        stats = fallback('text string', target + '.stats.dired')
        rule(kind + '_stats', stats, mix(entry, paper, strength))
        region('marked', 'dired.marked.' + kind, paper, entry)
        region('cut', 'dired.cut.' + kind, mix(entry, paper, 70), surface)

    if highlight_visibility:
        base = 'dired string.name'
        hidden = fallback(base, 'text.dired dired.fileattr.hidden string.name')
        excluded = fallback(base, 'text.dired dired.excluded string.name')
        rule('hidden', hidden, mix(blue, ink, 55))
        rule('excluded', excluded + ' - dired.fileattr.hidden', mix(ink, paper, 60))

    folder = names['directory']
    symbols = map(punctuation, ('directory.symbol', 'file.symbol', 'directory.slash'))
    symbol_ink = folder if light else mix(blue, palette['purplish'], 45)
    symbol = rule('symbol', ', '.join(symbols), symbol_ink).get('foreground', ink)
    label = rule(
        'rename', punctuation('rename_mode'), palette['redish'],
        displayed_scope='text.dired.rename header.dired punctuation.definition.rename_mode.dired')
    rename = label.get('foreground', ink)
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


def style_overrides(role, layers, paper, scope_foreground, *, region) -> dict[str, str | None]:
    properties: dict[str, str | None] = {}
    for layer in layers:
        if role not in layer:
            continue
        style = layer[role]
        if style is None:
            properties = dict.fromkeys(STYLE_PROPERTIES)
            continue
        if isinstance(style, str):  # Original foreground-only setting.
            style = {'foreground': style}
        if not isinstance(style, dict):
            continue

        for key in STYLE_PROPERTIES:
            if key not in style:
                continue
            value = style[key]
            if value is None:
                properties[key] = None
            elif isinstance(value, str):
                properties[key] = value.strip()

    def sample(match):
        return paper if match[1] is None else scope_foreground(match[1].strip())

    for key in ('foreground', 'background'):
        value = properties.get(key)
        if value is None:
            continue
        if region and key == 'background' and value == 'background()':
            properties[key] = adjacent_background(paper)
        else:
            properties[key] = SCHEME_SAMPLE.sub(sample, value)
    return properties


def adjacent_background(paper: str) -> str:
    # add_regions draws the foreground as a fill on the exact view background.
    return paper[:5] + '{:02x}'.format(int(paper[5:7], 16) ^ 1) + paper[7:]


def fallback(base: str, target: str) -> str:
    # A - (A - B) matches A AND B, but only A contributes to Sublime's
    # selector score. Thus even a rule in the *base* tmTheme wins over our
    # later extension: e.g. item.modified.dired scores higher than item.
    return '{} - ({} - {})'.format(base, base, target)


def mix(first: str, second: str, first_percent: float) -> str:
    # Operands can themselves be color() or var() expressions from an override.
    return 'color({} blend({} {:g}%))'.format(first, second, first_percent)


def brightness(color: str) -> float:
    r, g, b = (int(color[i:i + 2], 16) for i in (1, 3, 5))
    return .2126 * r + .7152 * g + .0722 * b
