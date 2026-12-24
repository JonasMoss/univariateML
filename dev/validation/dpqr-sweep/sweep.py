#!/usr/bin/env python3
"""Random sweep of every base family's d/p/q. See README.md.

  sweep.py --seed 7                         default run, about five minutes
  sweep.py --seed 7 --budget 60 gamma beta  two families, one minute
  sweep.py --rev 195bd8076                  the library of another commit
  sweep.py --case 7/gamma/mixed/12          one whole case again
  sweep.py --replay pgamma 2.0 3.0 1.0 1 0  one call again, with the referee
"""
import argparse
import collections
import io
import json
import math
import random
import statistics
import subprocess
import sys
import tarfile
import time
from pathlib import Path

import checks
import driver
import points

REGIME_NAMES = {'ordinary': 'ordinary parameters', 'mixed': 'one extreme parameter', 'extreme': 'all parameters extreme'}
# Shares of the time budget: internal checks, verdicts on flags, blind audit.
SHARES = (.4, .4, .2)


def options():
    a = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    a.add_argument('ids', nargs='*', help='families (default: all)')
    a.add_argument('--seed', default=None, help='any text; default: a random one, printed')
    a.add_argument('--budget', type=float, default=300, help='seconds, compilation excluded (default 300)')
    a.add_argument('--cases', type=int, help='stop after this many cases per family and regime instead of by time')
    a.add_argument('--limit', type=float, default=1, help='CPU seconds one call may take (default 1)')
    a.add_argument('--root', type=Path, default=driver.ROOT, help='checkout whose headers are tested')
    a.add_argument('--rev', help='test the headers of this commit instead')
    a.add_argument('--build', type=Path, default=driver.ROOT/'build/dpqr-sweep', help='build and output directory')
    a.add_argument('--out', type=Path, help='findings as JSON lines (default: BUILD/findings-SEED.jsonl)')
    a.add_argument('--case', help='rerun one case: seed/family/regime/index')
    a.add_argument('--replay', nargs=argparse.REMAINDER, metavar='CALL', help='evaluate one call in both builds and judge it (last option)')
    a.add_argument('--no-referee', action='store_true', help='internal checks only')
    return a.parse_args()


def extract(rev, build):
    out = build/('rev-'+subprocess.check_output(['git', '-C', driver.ROOT, 'rev-parse', '--short=12', rev+'^{commit}'], text=True).strip())
    if not out.exists():
        data = subprocess.check_output(['git', '-C', driver.ROOT, 'archive', rev, 'univariateML-cpp/include'])
        tmp = out.with_suffix('.tmp')
        tarfile.open(fileobj=io.BytesIO(data)).extractall(tmp, filter='data')
        tmp.replace(out)
    return out


class Sweep:
    def __init__(self, o):
        root = extract(o.rev, o.build) if o.rev else o.root.resolve()
        self.metas = driver.families(root)
        self.o, self.missing, self.drivers = o, {}, []
        for double in (False, True):
            exe, self.missing = driver.build(root, self.metas, o.build, double)
            self.drivers.append(driver.Driver(exe, o.limit))
        self.ids = o.ids or [i for i in self.metas if i not in self.missing]
        for id in self.ids:
            if id not in self.metas or id in self.missing: sys.exit(f'{id}: {self.missing.get(id, "unknown family")}')
        self.groups = collections.OrderedDict()  # (family, regime, check) -> record
        self.audit, self.counts, self.spent = [], collections.Counter(), collections.Counter()

    def case(self, seed, id, regime, index):
        for d in self.drivers: d.left = math.inf if self.o.case else 3*self.o.limit
        r, theta, probs = points.case(seed, id, regime, index, self.metas[id]['params'])
        flags, seen = checks.run(*self.drivers, id, self.metas[id], regime, r, theta, probs)
        for d in self.drivers: d.left = math.inf
        name = f'{seed}/{id}/{regime}/{index}'
        hints = sorted({c[1] for c, v in seen.items() if c[0][0] == 'p' and driver.number(v)})
        for f in flags:
            g = self.groups.setdefault((id, regime, f.check), dict(count=0, cases=set(), examples=[]))
            g['count'] += 1
            g['cases'].add(name)
            # The first example, and the two with the largest scores.
            g['examples'].append(dict(case=name, score=f.score, calls=f.calls, hints=hints))
            if len(g['examples']) > 3:
                g['examples'].remove(min(g['examples'][1:], key=lambda e: e['score']))
        self.counts[regime] += 1
        self.counts['calls'] += len(seen)
        # Two calls per case are drawn for the audit, whatever the checks said.
        flagged = {c for f in flags for c in f.calls}
        pool = [c for c, v in seen.items() if driver.number(v) and c not in flagged]
        for c in random.Random(name).sample(pool, min(2, len(pool))):
            self.audit.append((name, c, hints))
        return flags, seen

    def internal(self, seed, end):
        spent = collections.Counter()
        index = 0
        while True:
            for id in self.ids:
                # Slow families wait until the others have had as much time.
                if spent[id] > 1+2*statistics.median(spent[i] for i in self.ids) and len(self.ids) > 1 and not self.o.cases: continue
                for regime in points.REGIMES:
                    start = time.monotonic()
                    self.case(seed, id, regime, self.counts[id, regime])
                    self.counts[id, regime] += 1
                    spent[id] += time.monotonic()-start
                    self.spent = spent
                if not self.o.cases and time.monotonic() > end: return
            index += 1
            if self.o.cases and index >= self.o.cases: return

    def values(self, call):
        return dict(zip(('native', 'double'), (d([call])[0] for d in self.drivers)))

    def slow(self, call):
        """A call over the limit again, with ten times the limit."""
        times = {}
        for build, d in zip(('native', 'double'), self.drivers):
            patient = driver.Driver(d.exe, 10*self.o.limit)
            v = patient([call])[0]
            times[build] = f'{patient.slowest[call[0]][0]:.1f} s' if not isinstance(v, str) else (
                f'no answer in {10*self.o.limit:g} s' if v == 'HANG' else 'crashed')
            patient.close()
        return dict(call=driver.text(call), values={}, verdict=times, error={})

    def judge(self, example, check, judged):
        import referee
        out = []
        for call in example['calls'][:5]:
            if call not in judged:
                judged[call] = (self.slow(call) if 'hang' in check or 'crash' in check else
                                referee.judge(call, self.values(call), example['hints']))
            out.append(judged[call])
            if judged[call]['verdict'].get('native') == 'error': break
        return out

    def verdicts(self, end):
        """Judge one example of every group, then second and third ones."""
        judged = {}
        for turn in range(3):
            for (id, regime, check), g in self.groups.items():
                if len(g['examples']) <= turn or 'NaN' in check: continue
                if turn and any(b == 'error' for e in g['examples'][:turn] for j in e.get('judged', []) for b in j['verdict'].values()): continue
                if time.monotonic() > end and not self.o.cases: return
                g['examples'][turn]['judged'] = self.judge(g['examples'][turn], check, judged)

    def blind(self, end):
        """The referee on calls that raised no flag, in family rotation."""
        import referee
        queues = collections.OrderedDict()
        for item in self.audit: queues.setdefault(item[1][0][1:], []).append(item)
        slow = collections.Counter()
        turn = 0
        while queues:
            for id in list(queues):
                q = queues[id]
                if not q or slow[id] > 2:
                    del queues[id]
                    continue
                name, call, hints = q.pop(0)
                if time.monotonic() > end and not self.o.cases or self.o.cases and turn >= self.o.cases: return
                start = time.monotonic()
                j = referee.judge(call, self.values(call), hints, seconds=3)
                missed = str(j['verdict'].get('referee')).startswith('misses')
                self.counts['audited' if j['verdict'].get('native') else 'audit undecided'] += 1
                slow[id] += time.monotonic()-start > 2.5
                wrong = [b for b in ('native', 'double') if j['verdict'].get(b, 'ok') == 'error']
                if wrong or missed:
                    key = (id, name.split('/')[-2], f'{call[0][0]}: audit')
                    g = self.groups.setdefault(key, dict(count=0, cases=set(), examples=[]))
                    g['count'] += 1
                    g['cases'].add(name)
                    if len(g['examples']) < 3:
                        g['examples'].append(dict(case=name, score=math.inf, calls=(call,), hints=hints, judged=[j]))
            turn += 1


def verdict(group, check):
    """One word for a group, from its judged examples."""
    if 'NaN' in check: return 'refused'
    words = [(b, v) for e in group['examples'] for j in e.get('judged', []) for b, v in j['verdict'].items()]
    if 'hang' in check: return 'hang' if any(v.startswith('no answer') for _, v in words) else 'slow' if words else 'not judged'
    if 'crash' in check: return 'crash'
    if ('native', 'error') in words: return 'ERROR'
    if ('double', 'error') in words: return 'ERROR (double build)'
    if any(v.startswith('conditioning') for _, v in words): return 'conditioning'
    if any(v.startswith('misses') for _, v in words): return 'suspect'
    if any(b == 'referee' for b, _ in words): return 'undecided'
    return 'within contract' if words else 'not judged'


ORDER = ('ERROR', 'crash', 'hang', 'ERROR (double build)', 'suspect', 'undecided', 'not judged', 'slow', 'conditioning', 'within contract', 'refused')


def show(j):
    line = f"      {j['call']}  ->  "+', '.join(f'{k} {v}' for k, v in j['values'].items())
    if j.get('exact'): line += f", exact {j['exact']}"
    line += '  ['+', '.join(f'{k}: {v}'+(f" x{j['error'][k]}" if j.get('error', {}).get(k) else '') for k, v in j['verdict'].items())
    if j.get('source') == 'direct': line += '; direct'
    if j.get('second opinion'): line += f"; second opinion: {j['second opinion']}"
    return line+']'


def report(s, seed, out):
    rows = [(ORDER.index(verdict(g, k[2])), verdict(g, k[2]), k, g) for k, g in s.groups.items()]
    for regime in points.REGIMES:
        print(f'\n== {REGIME_NAMES[regime]}: {s.counts[regime]} cases')
        mine = sorted((r for r in rows if r[2][1] == regime), key=lambda r: (r[0], r[2]))
        tally = collections.Counter(r[1] for r in mine)
        print('   classes (family and check): '+(', '.join(f'{tally[w]} {w}' for w in ORDER if tally[w]) or 'none'))
        for _, word, (id, _, check), g in mine:
            if word in ('conditioning', 'within contract', 'refused'): continue
            print(f"   {word}: {id}, {check} ({g['count']} flags in {len(g['cases'])} cases)")
            best = next((e for e in g['examples'] if any(v == 'error' for j in e.get('judged', []) for v in j['verdict'].values())), g['examples'][0])
            print(f"      --case {best['case']}")
            for j in best.get('judged', []):
                if word.startswith('ERROR') and 'error' not in j['verdict'].values(): continue
                print(show(j))
            if not best.get('judged'):
                for c in best['calls'][:3]: print('      '+driver.text(c))
        for _, word, (id, _, check), g in mine:
            if word == 'refused':
                call = g['examples'][0]['calls'][0]
                print(f"   refused: {id}, {check} ({g['count']} flags in {len(g['cases'])} cases), e.g. {driver.text(call)}")
        for word in ('conditioning', 'within contract'):
            some = collections.defaultdict(list)
            for r in mine:
                if r[1] == word: some[r[2][0]].append(r[3]['count'])
            if some: print(f'   {word}: '+', '.join(f'{i} {sum(c)}' for i, c in some.items()))
    print(f"\n{s.counts['calls']} calls in each build. Audit: {s.counts['audited']} unflagged values judged, "
          f"{s.counts['audit undecided']} undecided.")
    slow = sorted(((v[0], driver.text(v[1])) for v in s.drivers[0].slowest.values()), reverse=True)[:3]
    print('slowest answers: '+'; '.join(f'{t:.2f} s {c}' for t, c in slow))
    print('most time: '+', '.join(f'{i} {t:.0f} s' for i, t in s.spent.most_common(6)))
    for id, why in s.missing.items(): print(f'NOT COVERED: {id}: {why}')
    out.parent.mkdir(parents=True, exist_ok=True)
    with out.open('w') as f:
        for _, word, (id, regime, check), g in sorted(rows, key=lambda r: (r[0], r[2])):
            f.write(json.dumps(dict(verdict=word, family=id, regime=regime, check=check, flags=g['count'], cases=len(g['cases']),
                                    examples=[dict(case=e['case'], score=e['score'] if e['score'] < math.inf else None,
                                                   calls=[driver.text(c) for c in e['calls']], judged=e.get('judged')) for e in g['examples']]))+'\n')
    print('all classes and calls:', out)
    return int(bool(s.missing) or any(r[0] <= ORDER.index('ERROR (double build)') for r in rows))


def main():
    o = options()
    o.build = o.build.resolve()
    seed = o.seed or str(random.SystemRandom().randrange(10**6))
    if o.case: o.ids = [o.case.split('/')[-3]]
    if o.replay:
        o.replay = ' '.join(o.replay)
        o.ids = [driver.parse(o.replay)[0][1:]]
    s = Sweep(o)
    if o.replay:
        import referee
        call = driver.parse(o.replay)
        v = s.values(call)
        print(show(referee.judge(call, v, seconds=120)))
        return 0
    if o.case:
        seed, id, regime, index = o.case.rsplit('/', 3)
        flags, seen = s.case(seed, id, regime, int(index))
        for f in flags:
            print(f'{f.check}: {f.score:.3g} times the tolerance')
            for c in f.calls: print(f'   {driver.text(c)} = {seen.get(c)}')
        s.o.cases = 1
        s.verdicts(math.inf)
        return report(s, seed.replace('/', '_'), o.out or o.build/'findings-case.jsonl')
    print(f'seed {seed}, {len(s.ids)} families, '+(f'{o.cases} cases per family and regime' if o.cases else f'{o.budget:g} s'), flush=True)
    start = time.monotonic()
    share = (1, 0, 0) if o.no_referee else SHARES
    s.internal(seed, start+share[0]*o.budget)
    if not o.no_referee:
        s.verdicts(start+(share[0]+share[1])*o.budget)
        s.blind(max(start+o.budget, time.monotonic()+share[2]*o.budget))
    return report(s, seed, o.out or o.build/f'findings-{seed}.jsonl')


if __name__ == '__main__':
    sys.exit(main())
