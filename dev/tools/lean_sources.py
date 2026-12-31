"""Index theorem names in the repository's Lean source conventions.

This is a textual inventory, not elaboration. Only explicit theorem/lemma
commands in ordinary namespaces are supported. Line hints can go stale.
"""
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LEAN = ROOT / "dev/lean"
TOKEN = re.compile(r'/-|-/|--|"|\\.')
PREFIX = re.compile(r"^(?:(?:@\[[^\]]*\]|private|protected|public|noncomputable|meta)\s+)+")
NAME = r"[\w.']+"
SCOPE = re.compile(rf"(namespace|section|end)(?:\s+({NAME}))?$")
DECLARATION = re.compile(rf"(?:theorem|lemma)\s+({NAME})(?=\s|[:({{\[]|$)")


def code_lines(lines):
    """Keep line positions while ignoring nested comments and string literals."""
    depth = 0
    quoted = False
    for line in lines:
        start = 0
        code = []
        for match in TOKEN.finditer(line):
            token = match[0]
            if depth:
                if token == '/-':
                    depth += 1
                elif token == '-/':
                    depth -= 1
                    start = match.end()
            elif quoted:
                if token == '"':
                    quoted = False
                    start = match.end()
            elif token == '--':
                line = line[:match.start()]
                break
            elif token in ('/-', '"'):
                code.append(line[start:match.start()])
                depth = int(token == '/-')
                quoted = token == '"'
        if not depth and not quoted:
            code.append(line[start:])
        yield ' '.join(code).strip()


def declarations(lines):
    """Map full source names to the declaring lines (zero-based)."""
    names = {}
    scopes = []
    for index, line in enumerate(code_lines(lines)):
        line = PREFIX.sub('', line)
        if scope := SCOPE.fullmatch(line):
            kind, name = scope.groups()
            if kind == 'end':
                if scopes:
                    scopes.pop()
            else:
                scopes.append(name if kind == 'namespace' else '')
        elif declaration := DECLARATION.match(line):
            name = declaration[1]
            if name.startswith('_root_.'):
                name = name.removeprefix('_root_.')
            else:
                name = '.'.join(filter(None, [*scopes, name]))
            names[name] = index
    return names


def locate(row, sources, root=ROOT):
    """Resolve an atlas entry against the specified file, independent of line hints."""
    path = (root / row['file']).resolve()
    if (Path(row['file']).is_absolute() or not path.is_relative_to(root / 'dev/lean')
            or path.suffix != '.lean' or not path.is_file()):
        raise ValueError(f"missing Lean source {row['file']!r} for {row['theorem']}")
    if path not in sources:
        lines = path.read_text(encoding='utf-8').splitlines()
        sources[path] = lines, declarations(lines)
    lines, names = sources[path]
    if row['theorem'] not in names:
        raise ValueError(f"missing declaration {row['theorem']} in {row['file']} (map line {row['line']})")
    return lines, names[row['theorem']]


def check_sources(entries, root=ROOT):
    sources = {}
    issues = []
    for location, row in entries:
        if row['proof_marker']:
            continue
        try:
            locate(row, sources, root)
        except ValueError as error:
            issues.append(f"{location}: {row['family']} / {row['regime']}: {error}")
    return issues


def check_uniqueness(rows, folder=LEAN / 'UnivariateML'):
    """The supplemental uniqueness CSV omits the common UnivariateML prefix."""
    required = {key: 'UnivariateML.' + row['theorem'] for key, row in rows.items() if row['theorem']}
    available = set()
    for path in folder.rglob('*.lean'):
        available.update(declarations(path.read_text(encoding='utf-8').splitlines()))
    return [f'{family} / {held}: missing uniqueness declaration {name}'
            for (family, held), name in required.items() if name not in available]
