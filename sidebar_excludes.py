"""Sublime sidebar exclude settings, scoped to a FileBrowser listing."""
from __future__ import annotations

from functools import lru_cache
import os
import re
from typing import Callable, Iterable, NamedTuple

import sublime


class SidebarExcludes:
    """Read settings once per listing, not once per entry in a recursive walk."""

    def __init__(self, view: sublime.View):
        window = view.window()
        self.roots = _roots(window)
        self.tree_path = view.settings().get('dired_path')
        self.preferred_root = view.settings().get('dired_project_root')
        self.folders = _folder_settings(window)
        preferences = sublime.load_settings('Preferences.sublime-settings')
        self.folder_patterns = _patterns(preferences, 'folder_exclude_patterns')
        self.file_patterns = _patterns(preferences, 'file_exclude_patterns')

    def for_directory(self, directory: str) -> Callable[[str, bool], bool]:
        directory = directory_key(os.path.abspath(directory))
        root = _listing_root(self.roots, directory, self.tree_path, self.preferred_root)
        folder = self.folders.get(root, {})
        folder_patterns = (
            self.folder_patterns + _patterns(folder, 'folder_exclude_patterns')
        )
        file_patterns = self.file_patterns + _patterns(folder, 'file_exclude_patterns')
        folder_match = _compile_patterns(folder_patterns, root, is_dir=True)
        file_match = _compile_patterns(file_patterns, root, is_dir=False)
        prefix = _pattern_path(directory)

        def excludes(name: str, is_dir: bool) -> bool:
            matcher = folder_match if is_dir else file_match
            return bool(matcher.search(prefix + os.path.normcase(name)))

        return excludes


def project_root_for_path(view: sublime.View, path: str) -> str | None:
    """Carry a selected row's tree context into directory navigation."""
    settings = view.settings()
    return resolve_project_root(
        view.window(),
        path,
        tree_path=settings.get('dired_path'),
        preferred_root=settings.get('dired_project_root'),
    )


def resolve_project_root(
    window: sublime.Window | None,
    path: str,
    *,
    tree_path: str | None = None,
    preferred_root: str | None = None,
) -> str | None:
    """Resolve a navigation destination, keeping the declared folder's spelling."""
    roots = _roots(window)
    preferred_key = directory_key(preferred_root) if preferred_root else None
    key = _listing_root(roots, directory_key(path), tree_path, preferred_key)
    return roots[key] if key else None


def _listing_root(roots: Iterable[str], directory: str, tree_path: str | None,
                  preferred_root: str | None) -> str | None:
    candidates = [r for r in roots if directory.startswith(r)]
    if not candidates:
        return None
    if preferred_root in candidates:
        return preferred_root
    if tree_path:
        tree = '' if tree_path == 'ThisPC\\' else directory_key(tree_path)
        if directory.startswith(tree):
            at_view_root = [r for r in candidates if tree.startswith(r)]
            # Keep the view root's context, or enter the first root on the way down.
            if at_view_root:
                return max(at_view_root, key=len)
            return min(candidates, key=len)
    return max(candidates, key=len)


def _roots(window: sublime.Window | None) -> dict[str, str]:
    return {directory_key(root): root for root in window.folders()} if window else {}


def _folder_settings(window: sublime.Window | None) -> dict[str, dict]:
    if not window:
        return {}
    project = window.project_file_name()
    folders = {}
    for folder in (window.project_data() or {}).get('folders', []):
        path = folder.get('path')
        if not path:
            continue
        if not os.path.isabs(path):
            if not project:
                continue
            path = os.path.join(os.path.dirname(project), path)
        folders[directory_key(path)] = folder
    return folders


def directory_key(path: str) -> str:
    # The trailing separator makes containment tests component-aware, even at drive roots.
    return os.path.join(os.path.normcase(os.path.normpath(path)), '')


def _patterns(settings, key: str) -> tuple[str, ...]:
    values = settings.get(key)
    if not isinstance(values, list):
        return ()
    return tuple(p for p in values if isinstance(p, str) and p)


@lru_cache(maxsize=256)
def _compile_patterns(patterns: tuple[str, ...], root: str | None, *, is_dir: bool):
    parsed = (_parse_pattern(pattern) for pattern in patterns)
    alternatives = [
        _pattern_regex(pattern, root, is_dir=is_dir)
        for pattern in parsed
        if pattern and (pattern.start != 'project' or root is not None)
    ]
    return re.compile('|'.join(alternatives) or r'(?!)', re.DOTALL)


class _Pattern(NamedTuple):
    """A Sublime file pattern, taken apart.

    `start` says where the match begins: `name` (no slash: the entry's name),
    `anywhere` (at any path component), `absolute` (/...) or `project` (//...).
    `body` is the glob in between, and `contents` is set for a trailing slash.
    """
    start: str
    body: str
    contents: bool


def _parse_pattern(pattern: str) -> _Pattern | None:
    if os.name == 'nt':  # as os.path.normcase, which folds case only there
        pattern = pattern.lower()

    if pattern.startswith('//'):
        start, body = 'project', pattern[2:]
    elif pattern.startswith('/'):
        start, body = 'absolute', pattern[1:]
    elif '/' in pattern:
        start, body = 'anywhere', pattern
    else:
        start, body = 'name', pattern

    contents = body.endswith('/')
    body = body.rstrip('/')
    if not body:
        return None  # a bare / or // would hide everything
    return _Pattern(start, body, contents)


def _pattern_regex(pattern: _Pattern, root: str | None, *, is_dir: bool) -> str:
    start = {
        'name': r'(?:\A|/)',
        'anywhere': r'(?:\A|/)',
        'absolute': r'\A/',
        'project': r'\A' + re.escape(_pattern_path(root or '')),
    }[pattern.start]

    # Unanchored path patterns match complete components anywhere in the
    # path. Anchored paths and bare names must end at the entry itself.
    if pattern.contents:
        # Directory targets can contain a file but cannot be the file itself.
        end = r'(?=/|\Z)' if is_dir else '/'
    elif pattern.start == 'anywhere':
        end = r'(?=/|\Z)'
    else:
        end = r'\Z'

    # A name never contains a slash; in a path, * crosses directories.
    star = '[^/]*' if pattern.start == 'name' else '.*'
    body = re.sub(r'\*+', '*', pattern.body)  # ** is just another spelling of *
    body = re.escape(body).replace(r'\*', star).replace(r'\?', '[^/]')
    return start + body + end


def _pattern_path(directory: str) -> str:
    # Sublime spells C:\Users as /C/Users in absolute patterns.
    drive, rest = os.path.splitdrive(directory)
    if drive.endswith(':'):
        drive = '/' + drive[:-1]
    return (drive + rest).replace(os.sep, '/')
