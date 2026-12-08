import os

import sublime


# Only open input panels can dispatch Tab completion.
_prompts = {}


def prompt_for_directory(window, message, initial_path, on_done):
    """Ask for a directory and pass its absolute path to on_done."""
    if not initial_path.endswith(os.sep):
        initial_path += os.sep
    _DirectoryPrompt(window, message, on_done).show(os.path.expanduser(initial_path))


def choose_directory_completion(panel, directory, names):
    prompt = _prompts.get(panel.id())
    if prompt is None:
        return

    # The quick panel replaces the input panel. Keep this particular prompt
    # alive until the user picks a name or dismisses the picker.
    def selected(index):
        if index >= 0:
            prompt.show(os.path.join(directory, names[index], ''))

    prompt.window.show_quick_panel(names, selected)


class _DirectoryPrompt:
    def __init__(self, window, message, on_done):
        self.window = window
        self.message = message
        self.on_done = on_done

    def show(self, path):
        def close():
            _prompts.pop(panel_id, None)

        def submit(value):
            close()
            if validate_directory(value):
                self.on_done(os.path.abspath(value))
            else:
                self.show(path)

        panel = self.window.show_input_panel(self.message, path, submit, None, close)
        panel_id = panel.id()
        _prompts[panel_id] = self
        panel.settings().set('dired_prompt', True)


def validate_directory(path):
    if is_directory(path):
        return True
    sublime.error_message('FileBrowser:\n\nDirectory doesn’t exist:\n%s' % path)
    return False


def is_directory(path):
    if os.name == 'nt' and path in ('\\', '/'):
        return False
    return os.path.isdir(path)
