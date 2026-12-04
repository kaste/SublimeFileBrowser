"""Sublime sidebar exclude settings, scoped to a FileBrowser listing."""
from __future__ import annotations

from functools import lru_cache
import os
import re
from typing import Callable, Iterable, NamedTuple, TypeVar

import sublime

from .lib.utils import directory_key

# os.path.normcase folds case only on Windows.
FOLD_CASE = os.name == 'nt'
E = TypeVar('E')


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
        self._rules_by_root: dict[str | None, tuple[_Rules, _Rules]] = {}

    def visible(self, directory: str, entries: list[E]) -> list[E]:
        """Return the entries of `directory` that no rule excludes.

        This is the innermost loop of a deep walk. Rules that are all plain
        names, as Sublime's defaults are, get a spelled-out fast path.
        """
        key = root = None
        if self.roots:
            key = directory_key(os.path.abspath(directory))
            root = _listing_root(self.roots, key, self.tree_path, self.preferred_root)
        dirs, files = self._rules(root)
        fold = str.lower if FOLD_CASE else str

        if not (dirs.slow or files.slow):
            d_names, d_starts, d_ends = dirs.names, dirs.starts, dirs.ends
            f_names, f_starts, f_ends = files.names, files.starts, files.ends
            return [
                e for e in entries
                if not (
                    (n := fold(e.name)) in d_names
                    or n.startswith(d_starts)
                    or n.endswith(d_ends)
                    if e.is_dir else
                    (n := fold(e.name)) in f_names
                    or n.startswith(f_starts)
                    or n.endswith(f_ends)
                )
            ]

        path = _pattern_path(key or directory_key(os.path.abspath(directory)))
        return [
            e for e in entries
            if not (dirs if e.is_dir else files).excludes(path, fold(e.name))
        ]

    def _rules(self, root: str | None) -> tuple[_Rules, _Rules]:
        if root not in self._rules_by_root:
            folder = self.folders.get(root, {})
            folder_patterns = (
                self.folder_patterns + _patterns(folder, 'folder_exclude_patterns')
            )
            file_patterns = (
                self.file_patterns + _patterns(folder, 'file_exclude_patterns')
            )
            self._rules_by_root[root] = (
                _compile_patterns(folder_patterns, root, is_dir=True),
                _compile_patterns(file_patterns, root, is_dir=False),
            )
        return self._rules_by_root[root]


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


def _patterns(settings, key: str) -> tuple[str, ...]:
    values = settings.get(key)
    if not isinstance(values, list):
        return ()
    return tuple(p for p in values if isinstance(p, str) and p)


@lru_cache(maxsize=256)
def _compile_patterns(
    patterns: tuple[str, ...], root: str | None, *, is_dir: bool
) -> _Rules:
    parsed = [
        pattern
        for pattern in map(_parse_pattern, patterns)
        if pattern and (pattern.start != 'project' or root is not None)
    ]

    # Typical names are literal (.git) or one star at either end (*.pyc,
    # .Trash-*): set lookups and str methods are much faster than a regex.
    exact, prefixes, suffixes, other = set(), [], [], []
    for glob in (p.body for p in parsed if p.start == 'name'):
        glob = re.sub(r'\*+', '*', glob)
        head, star, tail = glob.partition('*')
        if '?' in glob or '*' in tail or (head and tail):
            other.append(_glob(glob, star='[^/]*'))
        elif not star:
            exact.add(glob)
        elif head:
            prefixes.append(head)
        else:
            suffixes.append(tail)

    paths = [
        _pattern_regex(p, root, is_dir=is_dir)
        for p in parsed
        if p.start != 'name'
    ]
    other_regex, path_regex = _union(other), _union(paths)
    return _Rules(
        frozenset(exact),
        tuple(prefixes),
        tuple(suffixes),
        other_regex.fullmatch if other_regex else None,
        path_regex.search if path_regex else None,
    )


class _Rules(NamedTuple):
    """Compiled patterns: name tests first, as only the rest needs the path."""
    names: frozenset[str]
    starts: tuple[str, ...]
    ends: tuple[str, ...]
    other_names: Callable[[str], object] | None
    paths: Callable[[str], object] | None

    @property
    def slow(self) -> bool:
        return bool(self.other_names or self.paths)

    def excludes(self, directory: str, name: str) -> bool:
        return (
            name in self.names
            or name.startswith(self.starts)
            or name.endswith(self.ends)
            or bool(self.other_names and self.other_names(name))
            or bool(self.paths and self.paths(directory + name))
        )


def _union(alternatives: list[str]) -> re.Pattern | None:
    return re.compile('|'.join(alternatives), re.DOTALL) if alternatives else None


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
    if FOLD_CASE:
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
        'anywhere': r'(?:\A|/)',
        'absolute': r'\A/',
        'project': r'\A' + re.escape(_pattern_path(root or '')),
    }[pattern.start]

    # A path pattern covers that path and everything below it; the leading
    # / or // only says where the path starts. For files, a trailing slash
    # covers only the files below.
    if pattern.contents and not is_dir:
        end = '/'
    else:
        end = r'(?=/|\Z)'

    # In a path, * crosses directories.
    return start + _glob(pattern.body, star='.*') + end


def _glob(body: str, *, star: str) -> str:
    body = re.sub(r'\*+', '*', body)  # ** is just another spelling of *
    return re.escape(body).replace(r'\*', star).replace(r'\?', '[^/]')


def _pattern_path(directory: str) -> str:
    # Sublime spells C:\Users as /C/Users in absolute patterns.
    drive, rest = os.path.splitdrive(directory)
    if drive.endswith(':'):
        drive = '/' + drive[:-1]
    return (drive + rest).replace(os.sep, '/')
