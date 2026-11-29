"""Markdown tables from bench-native.txt, bench-double.txt and dc-bound.txt."""
from pathlib import Path
here = Path(__file__).resolve().parent
dc = {l.split()[0]: int(l.split()[2]) for l in open(here / 'dc-bound.txt')}
def rows(f):
    out = {}
    for l in open(here / f):
        t = l.split()
        out[t[0]] = dict(k=int(t[1]), m=int(t[2]), fit=int(float(t[3])), fitc=t[4] == '1', fast=t[5] == '1',
                         size=int(t[6]), models=int(t[7]), coeffs=int(t[8]), pieces=int(t[9]), points=int(t[10]),
                         heights=int(t[11]), units=int(t[12]), ft=float(t[13]), old=t[14] == '1', olde=int(t[15]),
                         ot=float(t[16]))
    return out
nat, dbl = rows('bench-native.txt'), rows('bench-double.txt')
print('| Sample | k | m | current fit (certified?) native / double | certified size | models | pieces | points | units | time | old scan evaluations | old time | forced in monotone model |')
print('|---|---:|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|')
for name, r in nat.items():
    d = dbl[name]
    assert d['size'] == r['size'] and d['fast'] and r['fast'], name
    old = '%s%s' % ('{:,}'.format(r['olde']), '' if r['old'] else ' (incomplete)')
    fitcol = '%s (%s) / %s (%s)' % ('{:,}'.format(r['fit']), 'yes' if r['fitc'] else 'no', '{:,}'.format(d['fit']), 'yes' if d['fitc'] else 'no')
    print('| %s | %d | %s | %s | %s | %d | %d | %d | %d | %.2g s | %s | %.2g s | %s |' % (
        name.replace('_', ' '), r['k'], '{:,}'.format(r['m']), fitcol, '{:,}'.format(r['size']), r['models'], r['pieces'],
        r['points'], r['units'], r['ft'], old, r['ot'], '{:,}'.format(dc[name]) if name in dc else '-'))
print()
print('double-only units:', ', '.join('%s %d' % (k, v['units']) for k, v in dbl.items()))
