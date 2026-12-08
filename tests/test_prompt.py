import os
import tempfile
from unittest.mock import Mock, patch

import sublime
from unittesting import DeferrableViewTestCase

from FileBrowser.lib.prompt import choose_directory_completion, prompt_for_directory


class DirectoryPromptTest(DeferrableViewTestCase):
    def test_submit_passes_an_absolute_directory(self):
        window = Mock()
        done = Mock()
        prompt_for_directory(window, 'Directory:', '.', done)

        message, path, submit, _, _ = window.show_input_panel.call_args.args
        self.assertEqual((message, path), ('Directory:', '.' + os.sep))
        submit('.')
        done.assert_called_once_with(os.path.abspath('.'))
        choose_directory_completion(window.show_input_panel.return_value, '.', ['old'])
        window.show_quick_panel.assert_not_called()

    def test_cancel_unregisters_the_panel_without_submitting(self):
        window = Mock()
        done = Mock()
        prompt_for_directory(window, 'Directory:', '.', done)

        cancel = window.show_input_panel.call_args.args[4]
        cancel()
        choose_directory_completion(window.show_input_panel.return_value, '.', ['old'])
        window.show_quick_panel.assert_not_called()
        done.assert_not_called()

    def test_invalid_directory_retries_without_losing_the_callback(self):
        window = Mock()
        done = Mock()
        with tempfile.TemporaryDirectory() as root:
            prompt_for_directory(window, 'Goto:', root, done)
            submit = window.show_input_panel.call_args.args[2]
            with patch.object(sublime, 'error_message') as error:
                submit(os.path.join(root, 'missing'))
            error.assert_called_once()
            done.assert_not_called()

            self.assertEqual(window.show_input_panel.call_count, 2)
            message, path, retry, _, _ = window.show_input_panel.call_args.args
            self.assertEqual((message, path), ('Goto:', root + os.sep))
            retry(root)
            done.assert_called_once_with(root)

    def test_tab_picker_reopens_the_prompt_at_the_chosen_directory(self):
        done = Mock()
        self.addCleanup(self.window.run_command, 'hide_panel', {'cancel': True})
        with tempfile.TemporaryDirectory() as root:
            for name in ('one', 'two'):
                os.mkdir(os.path.join(root, name))

            panels = []
            show_input_panel = self.window.show_input_panel

            def open_panel(*args):
                panels.append(show_input_panel(*args))
                return panels[-1]

            with patch.object(sublime.Window, 'show_quick_panel') as picker, \
                    patch.object(sublime.Window, 'show_input_panel', side_effect=open_panel) as show:
                prompt_for_directory(self.window, 'Directory:', root, done)
                self.assertTrue(panels[-1].settings().get('dired_prompt'))
                panels[-1].run_command('dired_complete')
                choices, select = picker.call_args.args
                self.assertCountEqual(choices, ['one', 'two'])
                self.window.run_command('hide_panel', {'cancel': True})
                select(choices.index('two'))

                chosen = os.path.join(root, 'two')
                message, path, submit, _, _ = show.call_args.args
                self.assertEqual((message, path), ('Directory:', chosen + os.sep))
                done.assert_not_called()
                submit(path)
                done.assert_called_once_with(chosen)
