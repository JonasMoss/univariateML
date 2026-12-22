#!/usr/bin/env python3
"""Recompute the stored log tails of truth tables at their own points.

Usage: refresh_tails.py [--write] ID...

Full generation (`quality truth`) also searches quantiles, integrates the
density and needs a dossier. This pass only re-evaluates `ref.tails(x)` for the
rows a table already has, so it also covers the modifier fixtures, which keep
their mathematical route but no longer have a dossier. Densities, quantiles,
points and metadata are left alone. Without --write it only reports.
"""
import argparse
import inspect
import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT/'dev/validation'))
from quality import truth as T  # noqa: E402

FOLDERS = (T.DISTS, ROOT/'univariateML-cpp/tests/modifiers/fixtures')


def refresh(folder):
    path = folder/'truth.json'
    table = json.loads(path.read_text())
    route = T.module_at(folder/'truth.py')
    needs_density = len(inspect.signature(route.build).parameters) == 2
    meta = T.read(folder)[0] if (folder/'README.md').exists() and needs_density else None
    if meta and 'params' not in meta: meta = None  # modifier fixture
    skipped = 0
    refs, zeros, moved, large = {}, 0, 0, []
    for row in table['values']:
        # An exact zero probability is structural; a truncated series would
        # replace it with its residue (zmlogarithmic at p0=0).
        # Its complement is then exactly 1, also when the route is unavailable.
        if '-Inf' in row[3:5]:
            other = 4 if row[3] == '-Inf' else 3
            if row[other] != '-Inf' and float(row[other]) != 0:
                moved += 1
                large.append((row[0], row[1], row[other], 0.0))
                row[other] = 0.0
            continue
        index, x = row[0], T.number(row[1])
        if index not in refs:
            theta = dict(zip(table['parameter_names'], map(float, table['parameters'][index])))
            t = {k: T.number(v) for k, v in theta.items()}
            args = (t, T.declarative(folder, meta, theta, route) if meta else None) if needs_density else (t,)
            try:
                refs[index] = route.build(*args)
                refs[index].tails(x)
            except TypeError as error:
                if meta or 'NoneType' not in str(error): raise
                refs[index] = None  # this route calls the missing density
        if refs[index] is None:
            skipped += 1
            continue
        new = [T.encode(v) for v in refs[index].tails(x)]
        for old, value in zip(row[3:5], new):
            if float(old) == float(value): continue
            if float(old) == 0: zeros += 1
            else: moved += 1
            if abs(float(old)-float(value)) > 1e-15*abs(float(old)) and float(old) != 0 or abs(float(value)) > 1e-20:
                large.append((index, row[1], old, value))
        row[3:5] = new
    return path, table, zeros, moved, large, skipped


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument('--write', action='store_true')
    parser.add_argument('--digits', type=int, default=250,
                        help='working precision; 80 is too low where a route subtracts from 1')
    parser.add_argument('ids', nargs='+')
    args = parser.parse_args()
    for id in args.ids:
        folder = next(f/id for f in FOLDERS if (f/id/'truth.json').exists())
        with T.mp.workdps(args.digits):
            path, table, zeros, moved, large, skipped = refresh(folder)
        if skipped:
            print(f'{id}: {skipped} rows skipped, their route needs a dossier density')
        print(f'{id}: {zeros} stored zeros filled, {moved} other changes, '
              f'{len(large)} of them notable {large[:3]}', flush=True)
        if args.write and zeros+moved:
            path.write_text(json.dumps(table, indent=2, allow_nan=False)+'\n')


if __name__ == '__main__':
    main()
