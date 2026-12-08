import os
from os.path import expanduser


map_window_to_ctx = {}


def start(msg, window, path, callback, *args):
    """
    Starts the prompting process.
    """
    if not (path.endswith(os.sep) or path == os.sep):
        path += os.sep
    path = expanduser(path)
    map_window_to_ctx[window.id()] = PromptContext(msg, path, callback, *args)
    window.run_command('dired_prompt')


class PromptContext:
    def __init__(self, msg, path, callback, *args):
        self.msg = msg
        # The path we are completing. This is updated as the user types, so it will be an
        # invalid path at times.
        self.path = path
        self.callback = callback
        self.args = args
