#!/usr/bin/env python3
"""Optimize an alternating increment margin at three pre-tail offsets."""
import argparse
import json
from pathlib import Path
from time import perf_counter

import numpy as np


def search(m):
    # One low observation, at 0 or 1. Base mass at m-1, with a tunable
    # fraction at m. Four-level variants split the base mass at m-2.
    p = np.linspace(.057, .096, 100)
    offsets = np.array([0, 1, 2, 3, 4, 5, 7, 9, 12, 16, 24, 32, 48, 64,
                        96, 128, 192, 256, 384, 512])
    s = offsets[None, None, :]
    best = None
    trials = 0
    clusters = (((0,1),), ((1,1),), ((0,1),(1,1)),
                ((0,2),(1,1)), ((0,1),(m//3,1)), ((1,1),(m//2,2)))
    for lows in clusters:
        low_first = sum(c*(m-x) for x,c in lows)
        low_second = sum(c*(m-x)**2 for x,c in lows)
        low_count = sum(c for _,c in lows)
        effective = low_first-low_count
        n = np.arange(int(effective/.51), int(effective/.499)+1)[:,None,None]
        top = np.maximum(1,np.rint(n*p[None,:,None]))
        for extra in (0, 1, 3, 9):
            base = n-low_count-top-extra
            delta = (low_first+base+2*extra)/n

            def logratio(y):
                return np.log1p((delta-y)/(s+y+1))

            def entropy(y):
                return (s+y)*np.log1p(1/(s+y))

            atomic = top*logratio(0)+base*logratio(1)+extra*logratio(2)
            for low,count in lows:
                atomic += count*logratio(m-low)
            values = atomic/n + entropy(delta)-entropy(m)
            weighted = values*(s+1)
            later = np.maximum.accumulate(weighted[..., ::-1], axis=2)[..., ::-1]
            margin = np.minimum(weighted[..., :1], np.minimum(
                -weighted[..., 1:-1], later[..., 2:]))
            gap = m-delta-((low_second+base+4*extra)/n-delta**2)
            margin = np.where(gap > 0, margin, -np.inf)
            i, j, k = np.unravel_index(margin.argmax(), margin.shape)
            objectives = [float(margin[i,j,k]), float(values[i,j,0]),
                          float(values[i,j,k+1])]
            t = k+2 + weighted[i,j,k+2:].argmax()
            if best is None or objectives[0] > best["margin"]:
                counts = [*lows,(m-2,extra),(m-1,int(base[i,j,0])),
                          (m,int(top[i,j,0]))]
                best = dict(margin=objectives[0], sample=[row for row in counts if row[1]],
                            offsets=[0, int(offsets[k+1]), int(offsets[t])],
                            increments=objectives[1:]+[float(values[i,j,t])])
            trials += n.size*p.size
    return best, trials


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    start = perf_counter()
    saved = json.loads(args.output.read_text()) if args.output.exists() else {}
    progress = saved.get("chunks", {})
    previous_elapsed = saved.get("elapsed", 0)
    for m in list(range(100, 1000, 25))+[1000, 1250, 1500, 1750, 2000, 2500,
                                         3000, 4000, 5000, 7500, 10000, 15000]:
        if str(m) in progress:
            continue
        best, count = search(m)
        progress[str(m)] = dict(nomination=best, proposals=count)
        elapsed = previous_elapsed+perf_counter()-start
        out = dict(chunks=progress, elapsed=elapsed)
        tmp = args.output.with_suffix('.tmp')
        tmp.write_text(json.dumps(out,indent=2)+'\n')
        tmp.replace(args.output)
    rows = [chunk["nomination"] for chunk in progress.values()]
    trials = sum(chunk["proposals"] for chunk in progress.values())
    print('best', max(rows,key=lambda r:r["margin"]), 'trials', trials)


if __name__ == '__main__':
    main()
