#!/usr/bin/env python3
"""Nominate small samples with three or four levels and mean deficit >= 1."""
import argparse
import itertools
import json
from pathlib import Path
from time import perf_counter

import numpy as np


def support(n):
    """One main cluster and one or two rare low levels, with a high outlier cluster."""
    for j, top, rare in itertools.product(range(1,9),range(1,max(2,n//5+1)),range(1,7)):
        if top+rare >= n:
            continue
        for adjustable, at, another in ((0,j,0), (1,j+1,1), (1,j-1,1), (2,j+1,2)):
            if n-top-rare-adjustable < 1 or at == 0:
                continue
            base = n-top-rare-adjustable
            for r in range(1,n):
                total = n*j+r
                num = total-base*j-adjustable*at
                d, rem = divmod(num,rare)
                if rem or d <= max(j,at):
                    continue
                ys = (0,j,at,d)
                cs = (top,base,another,rare)
                p = sum((j-y)*c for y,c in zip(ys,cs) if y < j)
                q = sum(c for y,c in zip(ys,cs) if y > j)
                b = 2*p*n-(n-r)**2
                c_bound = 3*sum(c*(total-n*y)**2 for y,c in zip(ys,cs) if y < j)
                if b < 0 < b+max(r-q,0)**2 and c_bound < n**3:
                    yield ys,cs


def entropy_loss(t):
    return 1-t*np.log1p(1/t)


def rank(n, row):
    ys,counts = np.array(row).transpose(1,0,2)
    first = np.sum(ys*counts,axis=1)
    second = np.sum(ys**2*counts,axis=1)
    delta = first/n
    start = np.maximum(ys.max(axis=1),(n*(first+second)-first**2)//(n*n)+1)
    base = -entropy_loss(delta)+(counts*np.log((delta[:,None]+1)/(ys+1))).sum(axis=1)/n
    probe = np.maximum(start, np.floor(.5/np.maximum(-base,1e-7)).astype(np.int64))
    widths = np.array([0,1,2,3,4,8,16,32,64,128,256,512,-1,-2,-3])
    maxima = np.maximum(start[:,None],np.concatenate(
        (start[:,None]+widths[:-3],probe[:,None]+widths[-3:]),axis=1))
    s = np.array([0,1,2,3,4,5,6,8,10,12,16,20,24,32,48,64,96,128,256])
    shift = s[None,:,None]+ys[:,None,:]+1
    base = ((counts[:,None,:]*np.log1p((delta[:,None,None]-ys[:,None,:])/shift)).sum(axis=2)/n
            -entropy_loss(s[None,:]+delta[:,None]))
    inc = (base[:,None,:]+entropy_loss(s[None,None,:]+maxima[:,:,None]))*(s+1)
    later = np.maximum.accumulate(inc[...,::-1],axis=-1)[...,::-1]
    endpoint = np.minimum(-inc[...,0],later[...,1])
    dip = np.minimum(inc[...,:1],np.minimum(-inc[...,1:-1],later[...,2:]))
    results = []
    for objective, ii in [(endpoint,0),(dip,1)]:
        choice = np.unravel_index(objective.argmax(),objective.shape)
        i,k = choice[:2]
        m = int(maxima[i,k])
        offsets = [0,int(s[1+inc[i,k,1:].argmax()])]
        if ii:
            t = choice[2]+1
            offsets = [0,int(s[t]),int(s[t+1+inc[i,k,t+1:].argmax()])]
        sample = sorted([int(m-y),int(c)] for y,c in zip(ys[i],counts[i]) if c)
        results.append(dict(margin=float(objective[choice]), sample=sample, offsets=offsets))
    return results, maxima.size


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root',type=Path)
    args = parser.parse_args()
    args.root.mkdir(parents=True,exist_ok=True)
    for n in range(2,95):
        output = args.root/f'{n:03d}.json'
        if output.exists():
            continue
        start = perf_counter()
        row = list(support(n))
        rankings, trials = rank(n,row) if row else ([],0)
        result = dict(n=n, shapes=len(row), shifts_tested=trials,
                      float_nominations=rankings, seconds=perf_counter()-start)
        tmp = output.with_suffix('.tmp')
        tmp.write_text(json.dumps(result)+'\n')
        tmp.replace(output)
        for candidate in rankings:
            if candidate['margin'] > 0:
                print(candidate,flush=True)


if __name__ == '__main__':
    main()
