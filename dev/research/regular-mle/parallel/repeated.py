"""Find verbatim Lean proof bodies across modules. Run on the current source tree."""
from collections import defaultdict
from itertools import combinations
from pathlib import Path
import argparse
import re

ROOT = Path(__file__).resolve().parents[3] / 'lean' / 'Asymptotics'
DECL = re.compile(r"^(?:@\[.*?\]\s*)?(?:(?:private|public|protected|noncomputable)\s+)*(?:theorem|lemma)\s+([^\s:({\[]+)")
NEST = re.compile(r'/-|-/')
DELIM = re.compile(r'/-|-/|--|"(?:[^"\\]|\\.)*"')


def lines(path):
    depth = 0
    for num, line in enumerate(path.read_text().splitlines(), 1):
        start = 0
        code = ''
        while True:
            m = (NEST if depth else DELIM).search(line, start)
            if not m:
                if not depth:
                    code += line[start:]
                break
            if not depth:
                code += line[start:m.start()]
            start = m.end()
            token = m.group()
            if token == '--':
                break
            if token == '/-':
                depth += 1
            elif token == '-/':
                depth -= 1
                assert depth >= 0, (path,num)
            else:
                code += token
        if code.strip():
            yield num, code.rstrip()
    assert depth == 0, path


def proofs(path):
    name = None
    for n, line in [*lines(path), (0, 'end')]:
        if not line[0].isspace():
            if name and len(body) >= 8:
                yield name, first, tuple(body)
            m = DECL.match(line)
            name = m and m.group(1)
            first, body, active = n, [], False
        if name:
            if active:
                body.append(line.strip())
            elif line.endswith(':= by'):
                active = True


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--check', action='store_true', help='validate the reviewed pairs in repeats.md')
    parser.add_argument('--all', action='store_true', help='show every pair, including source locations')
    args = parser.parse_args()
    paths = sorted(ROOT.rglob('*.lean'))
    groups = defaultdict(list)
    for path in paths:
        mod = path.relative_to(ROOT).with_suffix('').as_posix()
        for name, first, body in proofs(path):
            groups[body].append((mod, name, first))

    pair_hits = defaultdict(list)
    n_groups = repeated = 0
    for body, copies in groups.items():
        mods = defaultdict(list)
        for mod, name, first in copies:
            mods[mod].append(f'{name}@{first}')
        if len(mods) < 2:
            continue
        n_groups += 1
        repeated += len(body) * (len(mods) - 1)
        for a, b in combinations(sorted(mods), 2):
            pair_hits[a, b].append((len(body), mods[a], mods[b]))

    print(f'{len(paths)} files, {sum(map(len, groups.values()))} eligible bodies, '
          f'{n_groups} shared bodies, {repeated} repeated lines beyond first module')
    scores = {p: (len(hits), sum(h[0] for h in hits)) for p,hits in pair_hits.items()}
    order = sorted(scores, key=lambda p: (-scores[p][1], p))
    for pair in order if args.all else order[:15]:
        print(*pair, *scores[pair])
        if args.all:
            for k, left, right in sorted(pair_hits[pair], reverse=True):
                print(' ', k, ','.join(left), ','.join(right))
    if args.check:
        rows = re.findall(r'^\| `([\w/]+)` \| `([\w/]+)` \| (\d+) \| (\d+) \|$',
                          Path(__file__).with_name('repeats.md').read_text(), re.M)
        assert rows, 'missing reviewed pairs'
        for a, b, n, k in rows:
            if scores.get((a,b), (0, 0)) != (int(n), int(k)):
                raise SystemExit(f'Review {a}, {b}. Current result {scores.get((a,b))}')
        print(f'{len(rows)} reviewed pairs verified')


if __name__ == '__main__':
    main()
