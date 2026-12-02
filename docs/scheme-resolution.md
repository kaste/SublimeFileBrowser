# Which color scheme does a view use?

## FileBrowser runtime check (Sublime Text 4215, Linux)

In the same window, compare a real listing from `create_dired_view(window)` with `window.create_output_panel(..., unlisted=True)` after assigning `dired.sublime-syntax` to the panel. With Mariana in Preferences, the results immediately after syntax assignment were:

| Project | User dired syntax setting | Listing | Output panel |
| --- | --- | --- | --- |
| Breakers | — | Breakers | Mariana |
| Breakers | Monokai | Monokai | Monokai |
| `auto` (light: Celeste) | — | `auto`, rendered Celeste | Mariana |
| Monokai | `auto` (light: Celeste) | `auto`, rendered Celeste | `auto`, rendered Celeste |

The host reported light appearance. We checked the rendered background against explicit scheme swatches, not just the setting string. In a separate mixed case the project set `auto` and dark to Breakers, and the syntax set only light to Celeste: the listing returned `auto`, Celeste and Breakers for the three keys, and rendered Celeste. The panel missed the project settings even after waiting. We did not simulate an OS appearance change.

Use the actual listing to discover scheme names and the panel to sample a *known* scheme, including the inactive half of `auto`. The syntax that matters is the listing's, not the source file from which the user invoked FileBrowser.

## Documentation

**Setting precedence.** For `color_scheme`, the [settings reference](https://www.sublimetext.com/docs/settings.html#settings-files) gives this order, lowest to highest: default preferences → platform defaults → user preferences → project settings → package syntax settings → user syntax settings → buffer-specific settings. A syntax setting therefore wins over a project setting for the same key. The docs [use `color_scheme` as the buffer-specific override example](https://www.sublimetext.com/docs/settings.html#changing-settings-with-a-key-binding); the API says changes to [`view.settings()`](https://www.sublimetext.com/docs/api_reference.html#sublime.View.settings) are private to that view.

**Automatic selection.** The shipped `Packages/Default/Preferences.sublime-settings` (build 4175) says `color_scheme: "auto"` switches between `light_color_scheme` and `dark_color_scheme` based on operating system appearance, consistent with the [ST4 release notes](https://www.sublimetext.com/blog/articles/sublime-text-4). The [documented way to read an applied setting](https://www.sublimetext.com/docs/settings.html#troubleshooting) is `view.settings().get(key)`. The docs do **not** say that reading `color_scheme` expands `"auto"` to a resource, or specify which settings object the automatic selector reads its light/dark variants from.

**Resolved value versus rendered colors.** No documented API was found that returns the resolved scheme name or path **for a given view**. [`sublime.ui_info()`](https://www.sublimetext.com/docs/api_reference.html#sublime.ui_info) takes no view argument. The shipped `Packages/Default/ui.py` (build 4175, `CustomizeColorSchemeCommand`) reads its `color_scheme.resolved_value` and handles a bare filename as well as a path. The API reference documents the top-level `color_scheme` key, not that nested key or any guarantee it reflects a particular view’s overrides. For actual colors rather than scheme identity, [`view.style()`](https://www.sublimetext.com/docs/api_reference.html#sublime.View.style) returns the view’s global style, and [`view.style_for_scope(scope)`](https://www.sublimetext.com/docs/api_reference.html#sublime.View.style_for_scope) returns its style for a scope.
