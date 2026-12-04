"""Plan basename edits against directory entries, not the filtered listing."""

from __future__ import annotations

import errno
import os
import sys
import unicodedata
from collections import defaultdict
from os.path import basename, dirname, join
from typing import Iterator, NamedTuple
from uuid import uuid4

if os.name == 'nt':
    from .windows_rename import directory_entry_name, rename_if_absent


class RenameMove(NamedTuple):
    source: str
    target: str
    editor_parent: str


def plan_renames(root: str, before: list[str], after: list[str]) -> list[RenameMove]:
    groups: dict[str, dict[str, str]] = defaultdict(dict)
    editor_parents = {}
    destinations = set()
    for old, new in zip(before, after):
        new = new.rstrip(os.sep)
        old = old.rstrip(os.sep)
        if new in destinations:
            raise ValueError(f'Duplicate rename destination: {join(root, new)}')
        destinations.add(new)
        if old == new:
            continue
        if dirname(old) != dirname(new):
            raise ValueError(f'Cannot move an entry to another directory: {new}')
        old = join(root, old)
        # Resolve only the parent: the final entry may itself be a symlink.
        parent = os.path.realpath(dirname(old))
        source = basename(old)
        if source in groups[parent]:
            raise ValueError(f'The same entry was edited twice: {old}')
        target = basename(new)
        if os.name == 'nt' and _reserved_windows_name(target):
            raise ValueError(f'Not a regular Windows entry name: {target}')
        groups[parent][source] = target
        editor_parents[parent, source] = dirname(old)

    moves = []
    # Finish each sibling group, including its stages, before moving its parent.
    parents = set()
    for parent in sorted(groups, key=len, reverse=True):
        info = os.stat(parent)
        identity = info.st_dev, info.st_ino
        if identity in parents:
            raise ValueError(f'Two paths refer to the same edited directory: {parent}')
        parents.add(identity)
        for source, target in _plan_siblings(parent, groups[parent]):
            # Keep the listing's spelling (possibly through a symlink) across
            # staging, so we retarget the editor buffer opened under that name.
            editor_parent = editor_parents[parent, basename(source)]
            editor_parents[parent, basename(target)] = editor_parent
            moves.append(RenameMove(source, target, editor_parent))
    return moves


def _reserved_windows_name(name: str) -> bool:
    if hasattr(os.path, 'isreserved'):
        return os.path.isreserved(name)
    from pathlib import PureWindowsPath
    return (PureWindowsPath(name).is_reserved() or name.endswith(('.', ' '))
            or any(ord(ch) < 32 or ch in '<>:"|?*' for ch in name))


def _plan_siblings(parent: str, changes: dict[str, str]) -> Iterator[tuple[str, str]]:
    entries = set(os.listdir(parent))
    destinations = set()
    new_names = {}
    needs_stage = set()
    for source, target in changes.items():
        if source not in entries:
            raise ValueError(f'Source no longer present: {join(parent, source)}')
        path = join(parent, target)
        entry = _occupied_name(parent, target, entries)
        if entry is not None:
            if entry not in changes:
                raise ValueError(f'Destination already exists: {path}')
            needs_stage.add(source)
        else:
            # With neither spelling present, their distinctness on this volume
            # cannot be tested by lookup. Do not probe by creating files.
            key = _name_key(target)
            if key in new_names and target != new_names[key]:
                raise ValueError(
                    f'{path} and {new_names[key]} may be the same name. '
                    'Rename them separately on a case-sensitive filesystem.')
            new_names[key] = target
        destination = target if entry is None else entry
        if destination in destinations:
            raise ValueError(f'Duplicate rename destination: {path}')
        destinations.add(destination)

    # Defer moves to occupied names. Temporary names are siblings, reserved
    # against the plan, and claimed only by a no-replace rename at execution.
    reserved = {_name_key(name) for name in entries | set(changes.values())}
    deferred = []
    for source, target in changes.items():
        dest = join(parent, target)
        if source in needs_stage:
            stage = _stage_name(target, reserved)
            reserved.add(_name_key(stage))
            deferred.append((join(parent, stage), dest))
            dest = join(parent, stage)
        yield join(parent, source), dest
    yield from deferred


def _stage_name(target: str, reserved: set[str]) -> str:
    # Name a stage after its destination. If the batch stops before the
    # final move, removing the suffix finishes that move by hand.
    # On Windows, the stage may get a generated short name. A target typed
    # as that short name is then refused by the no-replace rename.
    while True:
        suffix = '-' + uuid4().hex[:8]
        stem = target
        while _name_length(stem + suffix) > 255:
            stem = stem[:-1]
        stage = stem + suffix
        if _name_key(stage) not in reserved:
            return stage


def _name_length(name: str) -> int:
    # The usual limit counts UTF-16 code units on Windows, bytes elsewhere.
    if os.name == 'nt':
        return len(name.encode('utf-16-le')) // 2
    return len(os.fsencode(name))


def _occupied_name(parent: str, target: str, entries: set[str]) -> str | None:
    if target in entries:
        return target
    if os.name == 'nt':
        return directory_entry_name(join(parent, target))
    try:
        info = os.lstat(join(parent, target))
    except FileNotFoundError:
        return None

    # A lookup using another spelling succeeded. Inode equality alone would
    # also match a *different* directory entry hardlinked to the same file.
    key = _name_key(target)
    aliases = [name for name in entries if _name_key(name) == key]
    if len(aliases) == 1:
        name = aliases[0]
        if os.path.samestat(info, os.lstat(join(parent, name))):
            return name
    raise ValueError(f'Cannot distinguish occupied destination: {join(parent, target)}')


def _name_key(name: str) -> str:
    return unicodedata.normalize('NFD', name.casefold())


def no_replace_rename_available() -> bool:
    """Tell whether the system offers a rename that never replaces.

    A filesystem can still refuse that rename for a particular move.
    """
    return os.name == 'nt' or _native_no_replace_rename() is not None


def rename_no_replace(source: str, target: str) -> None:
    if os.name == 'nt':
        rename_if_absent(source, target)
        return

    import ctypes
    rename = _native_no_replace_rename()
    if rename is None:
        result = -1
        ctypes.set_errno(errno.ENOSYS)
    else:
        result = rename(os.fsencode(source), os.fsencode(target))

    if result == 0:
        return
    code = ctypes.get_errno()
    if code in (errno.ENOSYS, errno.ENOTSUP, errno.EINVAL):
        raise OSError(code, 'No safe no-replace rename available for this '
                      'operation. Use another filesystem or file manager.', target)
    raise OSError(code, os.strerror(code), target)


def _native_no_replace_rename():
    import ctypes
    libc = ctypes.CDLL(None, use_errno=True)
    if sys.platform == 'linux' and hasattr(libc, 'renameat2'):
        # AT_FDCWD, RENAME_NOREPLACE
        return lambda src, dst: libc.renameat2(-100, src, -100, dst, 1)
    if sys.platform == 'darwin' and hasattr(libc, 'renamex_np'):
        # RENAME_EXCL
        return lambda src, dst: libc.renamex_np(src, dst, 4)
    return None
