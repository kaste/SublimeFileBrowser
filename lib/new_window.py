import subprocess

import sublime

from .common import NT, OSX


def open_in_new_window(files, cwd=None):
    executable_path = sublime.executable_path()
    if OSX:
        app_path = executable_path[:executable_path.rfind(".app/") + 5]
        executable_path = app_path + "Contents/SharedSupport/bin/subl"
    # Dispatch to the window opened by -n, independently of current focus.
    items = [executable_path, '-n', '--command', 'dired_finish_open_in_new_window']
    subprocess.Popen(items + files, cwd=None if NT else cwd)
