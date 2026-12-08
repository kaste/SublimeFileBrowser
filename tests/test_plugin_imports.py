import ast
from importlib.util import resolve_name
from pathlib import Path
from unittest import TestCase


class PluginImportTest(TestCase):
    def test_production_modules_do_not_import_root_plugins(self):
        root = Path(__file__).resolve().parents[1]
        plugins = {p.stem for p in root.glob('*.py') if p.name != '__init__.py'}
        self.assertIn('dired', plugins)

        violations = []
        for path in sorted([*root.glob('*.py'), *(root / 'lib').rglob('*.py')]):
            relative = path.relative_to(root)
            package = '.'.join(('FileBrowser', *relative.parent.parts))
            tree = ast.parse(path.read_text(encoding='utf-8'), filename=str(relative))
            for node in ast.walk(tree):
                for name in imported_names(node, package):
                    parts = name.split('.')
                    if parts[0] == 'FileBrowser':
                        parts = parts[1:]
                    if parts and parts[0] in plugins:
                        violations.append(f'{relative}:{node.lineno} imports {name}')

        self.assertFalse(violations, '\n'.join(violations))


def imported_names(node, package):
    if isinstance(node, ast.Import):
        yield from (alias.name for alias in node.names)
    elif isinstance(node, ast.ImportFrom):
        source = resolve_name('.' * node.level + (node.module or ''), package)
        if source == 'FileBrowser':  # from . import sibling
            yield from (f'{source}.{alias.name}' for alias in node.names)
        else:
            yield source
