"""Join the A–D and X settings with the raw-kernel proof audit. No proof automation."""
from collections import Counter
import csv
import io
import json
from pathlib import Path
import sys

base = Path(__file__).resolve().parent
source = base.parent / 'asymptotics-coverage'


def read(path):
    with path.open(encoding='utf8', newline='') as stream:
        return list(csv.DictReader(stream))


def key(r):
    return r['family'], r.get('held', r.get('regime')), r['free'], r['point']


def index(rows):
    out = {key(r): r for r in rows}
    assert len(out) == len(rows)
    return out


def save(name, text):
    path = base / name
    if '--check' in sys.argv:
        if path.read_text(encoding='utf8') != text:
            raise SystemExit(f'Regenerate {name}')
    else:
        path.write_text(text, encoding='utf8')


groups = {}
labels = {}
for line in (base / 'raw_groups.txt').read_text().splitlines():
    code, label, families = line.split('|')
    labels[code] = label
    for f in families.split():
        assert f not in groups
        groups[f] = code

outside = {'support-change': 'X2', 'face-finite-information': 'X3',
           'lattice-cell': 'X4', 'lattice-face': 'X5', 'incompatible': 'X6'}
reasons = dict(X1='Rank loss or singular chart', X2='Nonstandard local geometry',
               X3='Active face', X4='Integer recovery', X5='Coupled lattice and face',
               X6='Incompatible truth')


def route(r):
    f, free = r['family'], r['continuous_coordinates']
    if f == 'cmp':
        if free == 'lambda+nu':
            return 'Envelope', 'Exponential vertices for both statistics'
        return 'Elementary', 'Ordered single statistic with a fixed carrier'
    if f == 'dgamma':
        if free == 'rate':
            return 'Pfaffian', 'Fixed-shape gamma CDF differences'
        return 'Envelope', 'Gamma bin with varying shape'
    if f == 'nbinom' and free == 'prob':
        return 'Elementary', 'Fixed size as carrier'
    if f in {'nbinom', 'bnbinom', 'yulesimon'}:
        return 'Envelope', 'Summable gamma-ratio derivative bound'
    if f in {'pig', 'skellam'}:
        return 'Envelope', 'Latent count gradient'
    if f == 'st':
        return 'Analytic', 'Joint Student CDF on a compact argument box'
    if f == 'nig':
        return 'Pfaffian', 'Positive Bessel K1 and its logarithmic derivative'
    if f in {'sn', 'emg', 'bhatt', 'dnorm'}:
        return 'Pfaffian', 'Normal CDF'
    if f in {'cmb', 'bbinom', 'binom'}:
        return 'Finite', 'Fixed finite observation cell'
    if f in {'foldnorm', 'dweibull'}:
        return 'Elementary', 'Finite sum or survival difference'
    if r['route'] == 'E':
        return 'Elementary', 'Ordered statistics with fixed carrier'
    if r['route'] == 'T':
        return 'Elementary', 'Student power kernel'
    assert r['route'] in 'LPBJWQ'
    return 'Elementary', r['proof']


local = index(read(source / 'coverage.csv'))
global_rows = index(read(source / 'global.csv'))
pool = index(read(base / 'coverage.csv'))
windows = index(read(base / 'windows.csv'))
assert local.keys() == global_rows.keys() and len(local) == 1049
assert pool.keys() == windows.keys() and len(pool) == 422
assert set(groups) == {r['family'] for r in pool.values()}
# The chapter points to the subsequence classification used in recovery.md.
slices = read(base.parent / 'law-closure' / 'slices.csv')
chapters = {(s['family'], s['held'], s['free']): s['chapter'] for s in slices}
assert len(chapters) == len(slices)
rows = []
for k, x in local.items():
    g = global_rows[k]
    f, held, free, point = k
    r = pool.get(k, {})
    w = windows.get(k, {})
    kind = x['local_type']
    assert bool(r) == (kind in ('regular', 'nonsmooth-DQM'))
    if r:
        code = groups[f]
        proof, reason = route(r)
        recovery = 'Ordinary'
        if f == 'bnbinom' and {'beta', 'size'} <= set(free.split('+')):
            recovery = 'Swap labels'
        if r['comparison'] == 'Within cell':
            assert f in ('bbinom', 'cmb') and 'size=1' in point
            recovery = 'Recover size 1'
        assert r['comparison'] == w['comparison'] and r['global_verdict'] == g['global_verdict']
        assert r['conditions'] == w['conditions']
    else:
        code = 'X1' if kind.startswith('singular') else outside[kind]
        proof, reason = 'Outside', reasons[code]
        recovery = 'Outside'
    rows.append(dict(group=code, setting=labels[code], family=f, held=held, free=free,
                     point=point, local_type=kind, dimension=r.get('dimension', ''),
                     proof=proof, argument=reason, recovery=recovery, chapter=chapters[k[:3]] if r else '', original_route=r.get('route', ''),
                     conditions=r.get('conditions', ''), comparison=r.get('comparison', ''),
                     law_certificate=w.get('certificate', ''), window_proof=w.get('proof', ''),
                     global_verdict=g['global_verdict'], scope=g['scope'], regular_row=w.get('row', '')))
rows.sort(key=lambda x: x['group'])
out = io.StringIO()
writer = csv.DictWriter(out, fieldnames=list(rows[0]), lineterminator='\n')
writer.writeheader()
writer.writerows(rows)
save('raw_table.csv', out.getvalue())

paths = ['Elementary', 'Finite', 'Analytic', 'Pfaffian', 'Envelope', 'Outside']
table = ['# Raw-kernel audit by setting', '',
         '[Proofs and scope](raw.md) · [All masks and truths](raw_table.csv)', '',
         'The first four columns count written selector arguments. Envelope uses a separate smooth bound. '
         'Unbounded is a cross-cutting global verdict included in the total.', '',
         '| ID | Setting | ' + ' | '.join(paths) + ' | Total | Unbounded | Families |',
         '|---|---|' + '---:|' * 8 + '---|']
for code in [*labels, 'All']:
    part = [r for r in rows if code == 'All' or r['group'] == code]
    c = Counter(r['proof'] for r in part)
    names = sorted({r['family'] for r in part})
    families = ' '.join(names) if code[0] in 'ABCD' and code != 'All' else str(len(names))
    fields = [code, labels.get(code, 'Total'), *(str(c[p]) for p in paths), str(len(part)),
              str(sum(r['global_verdict'] == 'unbounded' for r in part)), families]
    table.append('| ' + ' | '.join(fields) + ' |')
save('raw_summary.md', '\n'.join(table) + '\n')
for p in paths + ['Selectors']:
    part = [r for r in rows if r['proof'] in (paths[:4] if p == 'Selectors' else [p])]
    print(p, len(part), len({r['family'] for r in part}), Counter(r['comparison'] for r in part),
          Counter(r['dimension'] for r in part))

print('Written recovery audit', Counter((r['recovery'], r['comparison']) for r in rows))
template = (base / 'raw_template.html').read_text(encoding='utf8')
payload = json.dumps(rows, ensure_ascii=False).replace('<', r'\u003c')
save('raw_table.html', template.replace('__ROWS__', payload))
