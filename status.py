from sublime_plugin import EventListener

from .lib import status


def plugin_unloaded():
    status.stop()


class StatusViewListener(EventListener):
    def on_selection_modified(self, view):
        update_visibility_status(view)

    def on_modified(self, view):
        update_visibility_status(view)

    def on_close(self, view):
        status.forget(view)


def update_visibility_status(view):
    settings = view.settings()
    if not settings.get('dired_path'):
        return

    key = '__FileBrowser_visibility__'
    if (settings.get('dired_show_stats') and not settings.get('dired_rename_mode')
            and settings.get('dired_visibility_labels') == 'none' and view.sel()):
        point = view.line(view.sel()[0].b).a
        reasons = [
            reason for scope, reason in (
                ('dired.fileattr.hidden', 'Hidden'),
                ('dired.excluded', 'Matches an exclude pattern'),
            ) if view.match_selector(point, scope)
        ]
        if reasons:
            view.set_status(key, ' · '.join(reasons))
            return
    view.erase_status(key)
