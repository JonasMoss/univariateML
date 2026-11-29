#!/usr/bin/env python3
"""Check the remaining mean-deficit >= 1 shapes at small n, for all shifts."""
import argparse
from collections import Counter
from fractions import Fraction
from itertools import product
from math import comb
from pathlib import Path
from time import perf_counter
import json


def partitions(total, limit, parts):
    if not total:
        yield ()
    elif parts:
        for a in range(min(limit,total),(total+parts-1)//parts-1,-1):
            for rest in partitions(total-a,a,parts-1):
                yield (a,*rest)


def nonnegative_cubic(b, depth=0):
    if min(b) >= 0:
        return True
    if depth == 8 or b[0] < 0 or b[3] < 0:
        return False
    a,c,d,e = b
    middle = a+3*c+3*d+e
    return (nonnegative_cubic((8*a,4*(a+c),2*(a+2*c+d),middle),depth+1)
            and nonnegative_cubic((middle,2*(c+2*d+e),4*(d+e),8*e),depth+1))


def fourth_primitive(n, c, total):
    delta = Fraction(total,n)
    largest = max(c)
    start = delta-1
    b_delta = sum(Fraction(f,n)*max(0,y-delta) for y,f in c.items())-Fraction(1,2)
    target = delta+max(0,b_delta)*n/c[largest]
    if target > largest-1:
        return False

    def box(a,b):
        # Power coefficients after replacing u by a+(b-a)*t.
        width = b-a
        atom = [0]*5
        for y,f in c.items():
            if y <= a:
                for i in range(4):
                    atom[i] += 4*Fraction(f,n)*comb(3,i)*(a-y)**(3-i)*width**i
        for i in range(5):
            atom[i] -= comb(4,i)*(a-delta+1)**(4-i)*width**i
            if a >= delta:
                atom[i] += comb(4,i)*(a-delta)**(4-i)*width**i
        return all(sum(atom[i]*Fraction(comb(k,i),comb(4,i))
                       for i in range(k+1)) >= 0 for k in range(5))

    cuts = sorted({start,delta,target,*(Fraction(y) for y in c if start < y < target)})
    return all(box(a,b) for a,b in zip(cuts,cuts[1:]))


def higher_primitive(n,c,total):
    delta = Fraction(total,n)
    largest = max(c)
    start = delta-1
    b_delta = sum(Fraction(f,n)*max(0,y-delta) for y,f in c.items())-Fraction(1,2)
    decreasing = delta+max(0,b_delta)*n/c[largest]

    def value(rank,u):
        return (rank*sum(Fraction(f,n)*max(0,u-y)**(rank-1) for y,f in c.items())
                -(u-delta+1)**rank+max(0,u-delta)**rank)

    def box(rank,a,b):
        width = b-a
        atom = [0]*(rank+1)
        for y,f in c.items():
            if y <= a:
                for i in range(rank):
                    atom[i] += rank*Fraction(f,n)*comb(rank-1,i)*(a-y)**(rank-1-i)*width**i
        for i in range(rank+1):
            atom[i] -= comb(rank,i)*(a-delta+1)**(rank-i)*width**i
            if a >= delta:
                atom[i] += comb(rank,i)*(a-delta)**(rank-i)*width**i
        return all(sum(atom[i]*Fraction(comb(k,i),comb(rank,i))
                       for i in range(k+1)) >= 0 for k in range(rank+1))

    for offset in (0,Fraction(1,64),Fraction(1,16),Fraction(1,4),Fraction(1,2),1,2):
        target = decreasing+offset
        if target > largest-1:
            break
        cuts = sorted({start,delta,target,
                       *(Fraction(y) for y in c if start < y < target)})
        for rank in range(4,9):
            # The previous primitive can only cross from positive to negative
            # beyond target. The current one inherits that property if its
            # value at target is nonnegative or if its slope is negative there.
            if value(rank,target) >= 0:
                if all(box(rank,a,b) for a,b in zip(cuts,cuts[1:])):
                    return rank
            elif value(rank-1,target) >= 0:
                break
    return 0


def candidate_shapes(n):
    # Any possible third crossing must obey both primitive screens.
    for total in range(n+1,n*n):
        if 3*total**2 >= n**3:
            break
        j,r = divmod(total,n)
        if r < 2 or (n-r)**2 <= 2*n*j:
            continue
        for below in product(range(1,n), *(range(n) for _ in range(j-1))):
            lower = sum(below)
            p = sum((j-y)*f for y,f in enumerate(below))
            gap = 2*n*p-(n-r)**2
            if gap >= 0 or 3*sum(f*(total-n*y)**2 for y,f in enumerate(below)) >= n**3:
                continue
            for q in range(1,min(n-lower,r-1)+1):
                if gap+(r-q)**2 <= 0:
                    break
                for parts in partitions(r+p,r+p,q):
                    if len(parts) != q:
                        continue
                    c = Counter(y+j for y in parts)
                    c.update({y:f for y,f in enumerate(below) if f})
                    if n-lower-q:
                        c[j] = n-lower-q
                    yield total,j,r,p,q,c


def sweep(n):
    possibilities = []
    checked = screened = fourth = 0
    for total,j,r,p,q,c in candidate_shapes(n):
        checked += 1
        square = sum(f*(j-y)**2 for y,f in c.items() if y <= j)
        weight = n-q
        t = n-r
        p0 = 3*n*n*square-t**3
        p1 = 6*n*p*r-3*t*t*r
        p2 = 3*(weight-t)*r*r
        p3 = -r**3
        bernstein = (3*p0,3*p0+p1,3*p0+2*p1+p2,3*(p0+p1+p2+p3))
        if nonnegative_cubic(bernstein):
            continue
        end = p0+p1+p2+p3
        if end < 0:
            signs = [v > 0 for v in bernstein if v]
            changes = sum(a != b for a,b in zip(signs,signs[1:]))
            tail = max(0,2*sum(f*(n*y-total) for y,f in c.items() if y > j)-n*n)
            last_weight = c[max(c)]
            if int(p0 < 0)+changes <= 1 and 4*last_weight*end+3*tail**2 <= 0:
                continue
        screened += 1
        if fourth_primitive(n,c,total):
            fourth += 1
        else:
            possibilities.append(sorted(c.items()))
    return dict(n=n, b_test_survivors=checked, c_test_survivors=screened,
                fourth_primitive_certified=fourth, remaining=possibilities)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('output',type=Path)
    parser.add_argument('--max-n',type=int,default=24)
    parser.add_argument('--tightened',type=Path)
    args = parser.parse_args()
    result = json.loads(args.output.read_text()) if args.output.exists() else []
    result = [row for row in result if row['n'] <= args.max_n]
    assert [row['n'] for row in result] == list(range(2,2+len(result)))
    for n in range(2+len(result),args.max_n+1):
        start = perf_counter()
        row = sweep(n)
        row['seconds'] = perf_counter()-start
        result.append(row)
        tmp = args.output.with_suffix('.tmp')
        tmp.write_text(json.dumps(result,indent=2)+'\n')
        tmp.replace(args.output)
        print(n,row['b_test_survivors'],len(row['remaining']),flush=True)
    print([(r['n'],len(r['remaining'])) for r in result])
    if args.tightened is not None:
        tightened = []
        for row in result:
            n = row['n']
            rank_counts = Counter()
            unresolved = []
            for pairs in row['remaining']:
                sample = dict(pairs)
                total = sum(y*c for y,c in pairs)
                rank = higher_primitive(n,sample,total)
                if rank:
                    rank_counts[rank] += 1
                else:
                    unresolved.append(pairs)
            tightened.append(dict(n=n,certified_by_rank=dict(rank_counts),remaining=unresolved))
        args.tightened.write_text(json.dumps(tightened,indent=2)+'\n')
        print('after higher primitives',[(r['n'],len(r['remaining'])) for r in tightened])


if __name__ == '__main__':
    main()
