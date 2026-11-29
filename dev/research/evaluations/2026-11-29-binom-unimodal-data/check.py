#!/usr/bin/env python3
"""TASK-577 certified ordinary-binomial size-profile search."""
import argparse
from collections import Counter, defaultdict
from decimal import Decimal, localcontext
from fractions import Fraction as Q
from functools import lru_cache
from itertools import combinations_with_replacement, groupby
import json
from math import ceil, comb
from pathlib import Path
from time import perf_counter

from mpmath import iv
import numpy as np

SCALE = 1 << 56
iv.dps = 45


def sign(low, high):
    if low > 0:
        return 1
    if high < 0:
        return -1
    return 0


def iv_sign(x):
    return sign(x.a, x.b)


def interval(q):
    return iv.mpf(q.numerator) / q.denominator


def log_floor(k):
    # Decimal.ln is correctly rounded to nearest. Subtract a bound on
    # that rounding, then truncate the positive scaled result downward.
    if k == 1:
        return 0
    with localcontext() as ctx:
        ctx.prec = 32
        return int((Decimal(k).ln() - Decimal('1e-25')) * SCALE)


def log_table(last):
    return np.fromiter((0 if k == 0 else log_floor(k)
                        for k in range(last + 1)), np.uint64, count=last + 1)


def moments(x):
    n = len(x)
    total = sum(x)
    gap = total * total + n * (total - sum(k*k for k in x))
    second = sum(k*(k-1)*(2*k-1)//6 for k in x)
    third = sum((k*(k-1)//2)**2 for k in x)
    return total, gap, second, third


def bounds(n, m, total, gap, second, third):
    """Negative score from T. Poisson witness A and a safe C_upper."""
    mu = Q(total, n)
    g = Q(gap, n*n)
    p2, p3 = Q(second, n), Q(third, n)
    r = m - 1
    b2 = max(0, p2 - mu**3/3)
    lo, hi = r, max(m, r + 1 + int(2*p2/g))
    while hi-lo > 1:
        z = (lo+hi)//2
        if b2/z + p3/(z*(z-r)) < g/2:
            hi = z
        else:
            lo = z
    a = max(m, r + ceil(2*p2/g))
    cutoff_upper = max(a+1, ceil(max(mu, 4*a*mu**2/g))+1)
    return hi, a, cutoff_upper


def iv_increment(counts, n, mu, z):
    def entropy(t):
        t = iv.mpf(t)
        return (t-mu)*iv.ln(t-mu) - t*iv.ln(t)

    return (sum(c*iv.ln(iv.mpf(z+1)/(z+1-k)) for k, c in counts.items())
            + n*(entropy(z+1)-entropy(z)))


def poisson_gap(counts, n, mu, z):
    return (sum(c*iv.ln(iv.mpf(z-j)/z)
                for k, c in counts.items() for j in range(1, k))
            + n*((z-mu)*iv.ln((z-mu)/z)+mu))


def exact_compare(counts, n, total, a, b):
    """Compare profiled likelihoods at a and b via integer numerators."""
    def parts(z):
        p_num = total
        q_num = n*z-total
        numerator = p_num**total * q_num**(n*z-total)
        for k, c in counts.items():
            numerator *= comb(z, k)**c
        return numerator, (n*z)**(n*z)

    a_num, a_den = parts(a)
    b_num, b_den = parts(b)
    lhs, rhs = a_num*b_den, b_num*a_den
    return (lhs > rhs) - (lhs < rhs)


def direct_group(rows, n, m, total, logs):
    """Yield each row's interval signs for m <= N < T."""
    peak = max(row[1] for row in rows)
    z = np.arange(m, peak, dtype=np.uint64)
    if z.size:
        a = n*(z+1)-total
        b = n*z-total
        common = (a*logs[a] - b*logs[b] - n*((z+1)*logs[z+1]-z*logs[z])
                  - n*logs[n])
        common_low_error = 4*(b+n*(z+1)+n)
        common_high_error = 4*(a+n*z)
        by_x = (logs[z+1] - logs[z+1 - np.arange(m+1, dtype=np.uint64)[:, None]])
    for x, tail, _, _ in rows:
        size = tail-m
        if not size:
            yield ()
            continue
        center = common[:size].copy()
        for k in x:
            center += by_x[k, :size]
        # The unsigned products and sums above are exact modulo 2**64.
        # The proof bounds the final signed center to the int64 range.
        center = center.view(np.int64)
        low = center-common_low_error[:size].astype(np.int64)-4*n
        high = center+common_high_error[:size].astype(np.int64)+4*n
        yield np.sign(low)*(low > 0) + np.sign(high)*(high < 0)


def runs(values, start, tail):
    """Run-length encode signs; terminal -1 applies on the entire ray."""
    if isinstance(values, np.ndarray):
        assert len(values) == tail-start
        changes = np.flatnonzero(values[1:] != values[:-1])+1
        out = ([[start, int(values[0])]] if len(values) else [])
        out.extend([start+int(i), int(values[i])] for i in changes)
        if not out or out[-1][1] != -1:
            out.append([tail, -1])
        return out
    out = []
    for direction, same in groupby(values):
        out.append([start, int(direction)])
        start += sum(1 for _ in same)
    assert start == tail
    if not out or out[-1][1] != -1:
        out.append([tail, -1])
    return out


def multiply_linear(poly, a):
    return [p*a+q for p, q in zip(poly+[0], [0]+poly)]


def derivative_basis(n, m, total):
    """Numerator of the total score derivative in t=N-m."""
    product = [1]
    for a in range(1, m+1):
        product = multiply_linear(multiply_linear(product, a), a)
    basis = [[0]*len(product)]
    for j in range(m):
        # Exact monic synthetic division by (t+m-j)^2.
        quotient = product.copy()
        for _ in range(2):
            for i in range(len(quotient)-2, -1, -1):
                quotient[i] -= (m-j)*quotient[i+1]
            assert quotient[0] == 0
            quotient = quotient[1:]
        term = multiply_linear(quotient, m)
        term = [p*n for p in multiply_linear(term, m)]
        for i, p in enumerate(multiply_linear(quotient, m)):
            term[i] -= total*p
        basis.append([a+b for a, b in zip(basis[-1], term)])
    return [n*total*p for p in product], basis


def variations(poly):
    signs = [1 if p > 0 else -1 for p in poly if p]
    return sum(a != b for a, b in zip(signs, signs[1:]))


def score(counts, n, mu, z):
    return sum(c*sum(1/(z-j) for j in range(k)) for k, c in counts.items()) + n*iv.ln(1-mu/z)


def continuous_cover(counts, n, mean, tail):
    """A certified partition into root-free boxes and simple root brackets."""
    m = max(counts)
    mu = interval(mean)
    c = [sum(num for k, num in counts.items() if k > j) for j in range(m)]
    gap = interval(mean - sum(num*(k-mean)**2 for k, num in counts.items())/n)
    weighted_squares = [(j, c[j]*j*j) for j in range(1, m)]

    @lru_cache(maxsize=None)
    def point(q):
        z = interval(q)
        log_ratio = -iv.ln(1-mu/z)
        # The atom sums are rational at each endpoint. Truncate each
        # summand on the same binary grid, then enclose the sum.
        unit = 1 << 100
        atom_floor = derivative_floor = 0
        numerator, denominator = q.numerator, q.denominator
        for j, weight in weighted_squares:
            divisor = numerator-j*denominator
            scaled = weight*denominator*unit
            atom_floor += scaled//divisor
            derivative_floor += scaled*denominator//(divisor*divisor)
        atom = iv.mpf([atom_floor, atom_floor+m-1])/unit
        uniform = n*(z*z*log_ratio-z*mu-mu*mu/2)
        atom_d = iv.mpf([derivative_floor, derivative_floor+m-1])/unit
        uniform_d = n*(z*mu/(z-mu)-2*z*log_ratio+mu)
        h = -n*gap/2 + atom - uniform
        return atom, uniform, atom_d, uniform_d, h

    def visit(a, b, depth):
        atom_a, uniform_a, ad_a, ud_a, ha = point(a)
        atom_b, uniform_b, ad_b, ud_b, hb = point(b)
        lo = -n*gap/2 + atom_b-uniform_a
        hi = -n*gap/2 + atom_a-uniform_b
        if iv_sign(lo) > 0 or iv_sign(hi) < 0:
            return
        lo_d = -ad_a+ud_b
        hi_d = -ad_b+ud_a
        sa, sb = iv_sign(ha), iv_sign(hb)
        if sa and sb and (iv_sign(lo_d) > 0 or iv_sign(hi_d) < 0):
            if sa != sb:
                roots.append([str(a), str(b), sa, sb])
            return
        width = interval(b-a)
        if iv_sign(ha+width*min(0, lo_d.a)) > 0 or iv_sign(ha+width*max(0, hi_d.b)) < 0:
            return
        if depth == 28:
            unresolved.append([str(a), str(b)])
            return
        mid = (a+b)/2
        visit(a, mid, depth+1)
        visit(mid, b, depth+1)

    roots, unresolved = [], []
    if tail > m:
        visit(Q(m), Q(tail), 0)
    return roots, unresolved, point.cache_info().currsize


def targeted_samples():
    out = {(0,)+(100,)*(n-1) for n in (178, 179, 180)}
    wang = (1, 4, 4, 4)
    # L1 distance at most two in the sorted observations.
    out.update(x for x in combinations_with_replacement(range(7), 4)
               if sum(abs(a-b) for a, b in zip(x, wang)) <= 2)
    # Two point clusters, including the range of endpoint deficits that
    # generated the counterexamples.
    for m in (21, 30, 40, 50, 60, 70, 80, 90, 100, 120, 150, 200, 250):
        for k in (0, 1, m//4, m//2, m-2, m-1):
            for d in (Q(1, 2), Q(11, 20), Q(14, 25), Q(57, 100), Q(3, 5)):
                n = round((m-k)/d)
                for nn in range(max(2, n-2), n+3):
                    out.add((k,)+(m,)*(nn-1))
    # Two separated clusters, with the upper cluster on two levels.
    for m in (30, 60, 100, 150):
        for k in (0, m//4, m//2):
            for b in (1, 2):
                for upper in (1, 3):
                    n = round(Q(b*(m-k)+upper, 1)/Q(14, 25))
                    out.add((k,)*b+(m-1,)*upper+(m,)*(n-b-upper))
    # Tiny positive mean-variance gaps. For x in {0,m}, choosing
    # n=b*m-1 and b zeros gives slight overdispersion; b*m+1 is below.
    for m in (5, 10, 20, 30, 50, 100, 150, 250):
        for b in (1, 2, 4):
            n = b*m+1
            out.add((0,)*b+(m,)*(n-b))
    return sorted(out, key=lambda x: (len(x), x))


def histogram(x):
    return sorted(Counter(x).items())


def record_issues(x, sign_runs, result):
    if any(s == 0 for _, s in sign_runs):
        result["integer_unresolved"].append([histogram(x), sign_runs])
    decided = [s for _, s in sign_runs if s]
    if any(a == -1 and b == 1 for a, b in zip(decided, decided[1:])):
        result["integer_reversals"].append([histogram(x), sign_runs])


def fresh_result():
    return dict(integer_unresolved=[], integer_reversals=[],
                continuous_unresolved=[], continuous_reversals=[])


def inspect_continuous(x, tail, result):
    roots, pending, used = continuous_cover(Counter(x), len(x), Q(sum(x), len(x)), tail)
    if pending:
        result["continuous_unresolved"].append([histogram(x), pending])
    if any(sa == -1 and sb == 1 for _, _, sa, sb in roots):
        result["continuous_reversals"].append([histogram(x), roots])
    return used


def exhaustive(min_n, max_n, max_x):
    result = fresh_result()
    result["strata"] = []
    before = perf_counter()
    for n in range(min_n, max_n+1):
        start = perf_counter()
        groups = defaultdict(list)
        for x in combinations_with_replacement(range(max_x+1), n):
            if x[0] == x[-1]:
                continue
            total, gap, p2, p3 = moments(x)
            if gap > 0:
                groups[x[-1], total].append((x, *bounds(n, x[-1], total, gap, p2, p3)))
        maximum_tail = max(tail for rows in groups.values() for _, tail, _, _ in rows)
        logs = log_table(n*(maximum_tail+1))
        assert n*max(n*max_x, max_x+1).bit_length()*SCALE + 16*n*(maximum_tail+2) < 2**63
        direct = continuous_special = boxes = fallback = 0
        max_cutoff = 0
        for (m, total), rows in groups.items():
            constant, basis = derivative_basis(n, m, total)
            for (x, tail, _, cutoff), signs in zip(rows, direct_group(rows, n, m, total, logs)):
                if 0 in signs:
                    counts = Counter(x)
                    mu = interval(Q(total, n))
                    for index in np.flatnonzero(signs == 0):
                        fallback += 1
                        signs[index] = iv_sign(iv_increment(counts, n, mu, m+int(index)))
                record_issues(x, runs(signs, m, tail), result)
                direct += tail-m
                max_cutoff = max(max_cutoff, cutoff)
                numerator = [a-sum(basis[k][i] for k in x) for i, a in enumerate(constant)]
                assert next(p for p in reversed(numerator) if p) > 0
                if variations(numerator) > 1:
                    continuous_special += 1
                    boxes += inspect_continuous(x, tail, result)
        entry = dict(n=n, multisets=comb(max_x+n, n),
                     underdispersed=sum(map(len, groups.values())),
                     maximum_tail=maximum_tail, maximum_cutoff_bound=max_cutoff,
                     direct=direct, iv_fallback=fallback,
                     continuous_subdivided=continuous_special, continuous_points=boxes,
                     seconds=round(perf_counter()-start, 3))
        print(entry, flush=True)
        result["strata"].append(entry)
    result["seconds"] = round(perf_counter()-before, 3)
    return result


def targets():
    result = fresh_result()
    start = perf_counter()
    direct = used = 0
    result["samples"] = []
    groups = defaultdict(list)
    for x in targeted_samples():
        total, gap, p2, p3 = moments(x)
        if gap > 0:
            groups[len(x), x[-1], total].append(
                (x, *bounds(len(x), x[-1], total, gap, p2, p3)))
    # Direct interval checks are quick for ordinary cases. For the large
    # near-boundary cases, a certified continuous partition can also sign
    # every interval [N,N+1] outside the root brackets.
    for (n, m, total), rows in groups.items():
        for x, tail, a, cutoff in rows:
            counts = Counter(x)
            mean = Q(total, n)
            mu = interval(mean)
            roots, pending, cost = continuous_cover(counts, n, mean, tail)
            used += cost
            if pending:
                result["continuous_unresolved"].append([histogram(x), pending])
            if any(sa == -1 and sb == 1 for _, _, sa, sb in roots):
                result["continuous_reversals"].append([histogram(x), roots])
            left_sign = iv_sign(score(counts, n, mu, iv.mpf(m)))
            cells = sorted([(Q(lo), Q(hi), sb) for lo, hi, _, sb in roots]
                           + [(Q(lo), Q(hi), None) for lo, hi in pending])
            signs = []
            current = left_sign
            active = 0
            for z in range(m, tail):
                while active < len(cells) and cells[active][1] <= z:
                    right_sign = cells[active][2]
                    current = (iv_sign(score(counts, n, mu, iv.mpf(z)))
                               if right_sign is None else right_sign)
                    active += 1
                if current and (active == len(cells) or cells[active][0] >= z+1):
                    signs.append(current)
                else:
                    signs.append(iv_sign(iv_increment(counts, n, mu, z)))
                    direct += 1
            sign_runs = runs(signs, m, tail)
            record_issues(x, sign_runs, result)
            result["samples"].append(dict(counts=histogram(x), gap=str(Q(moments(x)[1], n*n)),
                                          negative_from=tail, witness=a, cutoff_bound=cutoff,
                                          signs=sign_runs, continuous_roots=roots))
            if len(result["samples"]) % 100 == 0:
                print(f"Targeted samples checked: {len(result['samples'])}", flush=True)
    result.update(seconds=round(perf_counter()-start, 3), direct=direct,
                  continuous_points=used)
    return result


def interval_strings(v, scale=10**14):
    scaled = v*scale
    lower = int(scaled.a) - 1
    upper = int(scaled.b) + 1
    return [str(Q(lower, scale)), str(Q(upper, scale))]


def witness(n, m):
    counts = {0: 1, m: n-1}
    x = (0,) + (m,)*(n-1)
    total, gap, p2, p3 = moments(x)
    mean = Q(total, n)
    mu = interval(mean)
    end, _, _ = bounds(n, m, total, gap, p2, p3)
    d = poisson_gap(counts, n, mu, m)
    ratio = n*mu**2/d
    cutoff = int(ratio.a)+2
    assert ratio.a > max(m, cutoff-2) and ratio.b < cutoff-1 and cutoff > end
    signs = [iv_sign(iv_increment(counts, n, mu, z)) for z in range(m, end)]
    assert 0 not in signs
    assert all(s == exact_compare(counts, n, total, z+1, z)
               for z, s in zip(range(m, m+5), signs[:5]))
    local_maxima = [m] + [z for z in range(m+1, end)
                         if signs[z-m-1] == 1 and signs[z-m] == -1]
    assert len(local_maxima) == 2
    better = exact_compare(counts, n, total, local_maxima[1], m)
    height_difference = sum(iv_increment(counts, n, mu, z)
                            for z in range(m, local_maxima[1]))
    assert better == iv_sign(height_difference) and better != 0
    constant, basis = derivative_basis(n, m, total)
    derivative_variations = variations([p-(n-1)*q for p, q in zip(constant, basis[m])])
    assert derivative_variations == 2
    roots, unresolved, _ = continuous_cover(counts, n, mean, end)
    assert not unresolved and [r[2:] for r in roots] == [[-1, 1], [1, -1]]
    return dict(counts=sorted(counts.items()), mean=str(mean), variance=str(mean-Q(gap, n*n)),
                poisson_gap_at_m=interval_strings(d), cutoff=cutoff, negative_from=end,
                signs=runs(signs, m, end), local_maxima=local_maxima,
                unique_winner=local_maxima[1] if better > 0 else m,
                height_difference=interval_strings(height_difference),
                increments={z: interval_strings(iv_increment(counts, n, mu, z))
                            for z in range(m, m+5)},
                scores={z: interval_strings(score(counts, n, mu, iv.mpf(z)))
                        for z in (m, m+1, m+3)},
                continuous_roots=roots, derivative_variations=derivative_variations)


def limit_increments():
    d = interval(Q(53, 100))

    def h(z):
        return z*iv.ln(z)

    values = [h(y+1+d)-h(y+d)-1-iv.ln(y+1) for y in (0, 1)]
    assert [iv_sign(v) for v in values] == [-1, 1]
    return [interval_strings(v) for v in values]


def self_check():
    for k in [*range(1, 129), 1009, 32771, 1500001]:
        scaled = SCALE*iv.ln(k)
        center = log_floor(k)
        assert scaled.a >= center and scaled.b <= center+4

    for x in ((0, 1), (1, 4, 4, 4), (0, 1, 20, 20, 20, 20, 20, 20)):
        n, m, total = len(x), max(x), sum(x)
        constant, basis = derivative_basis(n, m, total)
        for z in (Q(m), m+Q(1, 3), Q(m+27)):
            p = sum((a-sum(basis[k][i] for k in x))*(z-m)**i
                    for i, a in enumerate(constant))
            denominator = z*(n*z-total)
            for j in range(m):
                denominator *= (z-j)**2
            rational_score_derivative = (n*total/(z*(n*z-total))
                                         - sum(1/(z-j)**2 for k in x for j in range(k)))
            assert p == rational_score_derivative*denominator

    for x in ((0, 1), (1, 4, 4, 4), (0, 10, 17, 17, 17, 18, 18, 20)):
        n, m, total = len(x), max(x), sum(x)
        end = m+30
        logs = log_table(n*(end+1))
        actual, = direct_group([(x, end, None, None)], n, m, total, logs)
        expected = [iv_sign(iv_increment(Counter(x), n, interval(Q(total, n)), z))
                    for z in range(m, end)]
        assert list(actual) == expected


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=("witness", "exhaustive", "targets"))
    parser.add_argument("--min-n", default=2, type=int)
    parser.add_argument("--max-n", default=8, type=int)
    parser.add_argument("--max-x", default=20, type=int)
    parser.add_argument("--output", required=True, type=Path)
    args = parser.parse_args()
    start = perf_counter()
    if args.mode == "witness":
        self_check()
        result = {"witnesses": [witness(n, 100) for n in (178, 179)],
                  "limit_d_53_over_100": limit_increments()}
    elif args.mode == "exhaustive":
        result = exhaustive(args.min_n, args.max_n, args.max_x)
    else:
        result = targets()
    result["elapsed_seconds"] = round(perf_counter()-start, 3)
    args.output.write_text(json.dumps(result, indent=2)+"\n")


if __name__ == "__main__":
    main()
