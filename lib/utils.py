"""Small helpers shared across FileBrowser modules."""
from __future__ import annotations

import os


def directory_key(path: str) -> str:
    """Spell a directory so that equal paths compare equal.

    The trailing separator makes `startswith` containment tests respect path
    components, even at drive roots.
    """
    return os.path.join(os.path.normcase(os.path.normpath(path)), '')
