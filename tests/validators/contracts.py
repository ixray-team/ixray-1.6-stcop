"""Static checks for assembled LTX, literal module names and XMLOverride targets."""
from pathlib import PurePosixPath
import re
from xml.etree import ElementTree as ET


def lua_modules(files):
    modules = {}
    for path, text in files.items():
        name = PurePosixPath(path.replace('\\', '/')).stem.lower()
        if name in modules:
            raise ValueError(f'{path}: duplicate module {name}, also {modules[name][0]}')
        text = re.sub(r'--\[\[.*?\]\]', '', text, flags=re.S)
        exports = set(re.findall(r'(?m)^\s*function\s+([a-zA-Z_]\w*)\s*\(', text))
        exports.update(re.findall(r'(?m)^\s*([a-zA-Z_]\w*)\s*=\s*function\b', text))
        modules[name] = path, exports
    return modules


def require_function(modules, source, function):
    module, _, name = function.rpartition('.')
    if name not in modules.get(module.lower(), ('', ()))[1]:
        raise ValueError(f'{source}: missing function {function}')


def ltx_parents(files):
    sections = set()
    links = []
    for path, text in files.items():
        for number, line in enumerate(text.splitlines(), 1):
            match = re.match(r'\s*\[([^\]]+)\]\s*(?::\s*(.*))?', line.split(';', 1)[0])
            if not match:
                continue
            sections.add(match[1].strip())
            for parent in (match[2] or '').split(','):
                if parent.strip():
                    links.append((path, number, parent.strip()))
    for path, number, parent in links:
        if parent not in sections:
            raise ValueError(f'{path}:{number}: missing parent {parent}')
    return sections


def xml_targets(base, patch, source):
    def visit(siblings, node, path):
        name = node.tag
        selector = node.get('id')
        path += '/' + name + (f'[@id="{selector}"]' if selector is not None else '')
        found = [n for n in siblings if n.tag == name and (selector is None or n.get('id') == selector)]
        mode = node.get('override', '').lower()
        if mode not in ('', 'add', 'replace', 'remove'):
            raise ValueError(f'{source}:{path}: unknown mode {mode}')
        if mode == 'add':
            if selector is not None and found:
                raise ValueError(f'{source}:{path}: duplicate id')
            return
        if not found:
            raise ValueError(f'{source}:{path}: missing target')
        if len(found) > 1:
            raise ValueError(f'{source}:{path}: ambiguous target')
        if not mode:
            for child in node:
                visit(found[0], child, path)

    visit([ET.fromstring(base)], ET.fromstring(patch), '')
