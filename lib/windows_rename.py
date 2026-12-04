"""Windows directory-entry lookup and collision checks for batch Rename."""

import ctypes
import errno
import os
from ctypes import wintypes
from typing import Optional


_kernel32 = ctypes.WinDLL('kernel32', use_last_error=True)
_kernel32.FindFirstFileW.argtypes = [wintypes.LPCWSTR,
                                     ctypes.POINTER(wintypes.WIN32_FIND_DATAW)]
_kernel32.FindFirstFileW.restype = wintypes.HANDLE
_kernel32.FindClose.argtypes = [wintypes.HANDLE]
_kernel32.FindClose.restype = wintypes.BOOL


def directory_entry_name(path: str) -> Optional[str]:
    # cFileName is the long entry name even when path used its short alias.
    # Unlike a file ID, it distinguishes different hardlinks to the same file.
    data = wintypes.WIN32_FIND_DATAW()
    handle = _kernel32.FindFirstFileW(path, ctypes.byref(data))
    if handle == wintypes.HANDLE(-1).value:
        error = ctypes.get_last_error()
        if error == 2:  # ERROR_FILE_NOT_FOUND
            return None
        raise ctypes.WinError(error)
    try:
        return data.cFileName
    finally:
        _kernel32.FindClose(handle)


def rename_if_absent(source: str, target: str) -> None:
    # MoveFileExW without REPLACE_EXISTING can still collapse two hardlinks.
    # Refuse any entry visible now. A hardlink to source created between this
    # lookup and the move can still cost the source name (not its contents).
    try:
        os.lstat(target)
    except FileNotFoundError as error:
        if error.winerror != 2:
            raise
    else:
        raise FileExistsError(errno.EEXIST, os.strerror(errno.EEXIST), target)
    os.rename(source, target)
