from sublime import load_settings, save_settings


def load():
    return load_settings('dired.sublime-settings').get('dired_jump_points', {})


def save(points, reverse=False):
    if reverse:
        points = {name: target for target, name in points.items()}
    load_settings('dired.sublime-settings').set('dired_jump_points', points)
    save_settings('dired.sublime-settings')


def sorted_points():
    return sorted(load().items(), key=lambda item: item[0].lower())


def jump_names():
    return {target: name for name, target in load().items()}
