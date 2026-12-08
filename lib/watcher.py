"""Deliver view events to the optional filesystem watcher while it is loaded."""
from typing import Callable, Optional


_post: Optional[Callable[[str, object], None]] = None


def set_handler(post):
    global _post
    _post = post


def is_active():
    return _post is not None


def emit_event(event_type: str, payload: object):
    post = _post
    if post is not None:
        post(event_type, payload)
