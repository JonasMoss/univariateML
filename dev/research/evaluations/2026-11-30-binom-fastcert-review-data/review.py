"""Independent checks for TASK-598. Run with generate, solve, bounds or identities.

The profile oracle expands the likelihood ratio between two consecutive
sizes before taking logarithms. An integer oracle also retains the ratio
as a Fraction for exact small comparisons. All histograms are compressed.
"""
from collections import Counter
from decimal import Decimal, getcontext
from fractions import Fraction
from functools import lru_cache
from itertools import combinations_with_replacement
from pathlib import Path
import csv
import json
import math
import random
import sys

import mpmath as mp

getcontext().prec = 100
mp.mp.dps = 105
HERE = Path(__file__).resolve().parent
AUTHOR = HERE.parent / "2026-11-29-binom-fastcert-data"
TWO_VALUED = HERE.parent / "2026-11-29-binom-peaks-search-data/two-valued-integer.csv"


def add(cases, name, atoms, hint=0, budget=12800, expected=0):
    pairs = sorted(Counter(atoms).items()) if isinstance(atoms, list) else sorted(atoms.items())
    cases[name] = (tuple(pairs), hint or pairs[-1][0], budget, expected)


def records(path, cases):
    with path.open("w") as out:
        for name, (hist, hint, budget, _) in cases.items():
            pairs = " ".join(f"{x} {c}" for x, c in hist)
            print(name, len(hist), pairs, hint, budget, file=out)


def load(path):
    result = {}
    for line in path.read_text().splitlines():
        name, _, *values = line.split()
        numbers = list(map(int, values))
        result[name] = (tuple(zip(numbers[:-2:2], numbers[1:-2:2])), *numbers[-2:])
    return result


@lru_cache(None)
def moments(hist):
    n = sum(c for _, c in hist)
    s = sum(x*c for x, c in hist)
    q = sum(x*x*c for x, c in hist)
    return n, s, n*s+s*s-n*q


@lru_cache(160000)
def ln(integer):
    return Decimal(integer).ln()


@lru_cache(60000)
def increment(hist, N):
    """Total log likelihood ratio, evaluated from logs of positive integers."""
    n, s, _ = moments(hist)
    A, B = n*N, n*(N+1)
    result = s*(ln(N) - ln(N+1))
    result += sum(c*(ln(N+1)-ln(N+1-x)) for x, c in hist if x)
    result += (B-s)*(ln(B-s)-ln(B))
    if A > s:
        result -= (A-s)*(ln(A-s)-ln(A))
    return result


def exact_increment(hist, N):
    n, s, _ = moments(hist)
    A, B = n*N, n*(N+1)
    ratio = Fraction(N, N+1)**s
    ratio *= Fraction(B-s, B)**(B-s)
    if A != s:
        ratio /= Fraction(A-s, A)**(A-s)
    for x, c in hist:
        ratio *= Fraction(N+1, N+1-x)**c
    return ratio


def difference(hist, A, B):
    return sum(increment(hist, z) for z in range(A, B))


def independent_real(hist, w):
    """Real extension by the PMF's adjacent falling-factorial ratio and entropy."""
    n, s, _ = moments(hist)
    a, b = n*(w-1), n*w
    ha, hb = mp.log((a-s)/a), mp.log((b-s)/b)
    atoms = sum(c*mp.log(w/(w-x)) for x, c in hist if x)
    f = atoms + s*mp.log((w-1)/w) + (b-s)*hb - (a-s)*ha
    derivative = n/w - sum(c/(w-x) for x, c in hist) + n*(hb-ha)
    return f/n, derivative/n


def profile_height(hist, N):
    n, s, _ = moments(hist)
    mu = mp.mpf(s)/n
    terms = sum(c*(mp.loggamma(N+1)-mp.loggamma(N-x+1)) for x, c in hist if x)
    return terms - s*mp.log(N) + (n*N-s)*mp.log1p(-mu/N) + s


def near_tie_probability(a, b, left, right, guess):
    def change(p):
        mu = b - (b-a)*p

        def objective(N):
            h = mp.loggamma(N+1) - p*mp.loggamma(N-a+1) - (1-p)*mp.loggamma(N-b+1)
            return h - mu*mp.log(N) + (N-mu)*mp.log1p(-mu/N)
        return objective(right) - objective(left)

    return mp.findroot(change, (guess-mp.mpf("0.00001"), guess+mp.mpf("0.00001"))), change


def generate(root):
    cases = {}
    for n in range(2, 7):
        for i, sample in enumerate(combinations_with_replacement(range(9), n)):
            if sample[0] < sample[-1]:
                add(cases, f"tiny_{n}_{i}", list(sample))
    for group, files, indices in [
        ("bench",("bench-cases.txt",),(3,6)),
        ("stress",("stress-cases.txt","hard-cases.txt"),(2,6)),
    ]:
        stored = {}
        for line in (AUTHOR/f"{group}-native.txt").read_text().splitlines():
            tokens = line.split()
            stored[tokens[0]] = tuple(int(float(tokens[i])) for i in indices)
        for path in files:
            for line in (AUTHOR/path).read_text().splitlines():
                name, k, *pairs = line.split()
                counts = dict(zip(map(int,pairs[:2*int(k):2]),map(int,pairs[1:2*int(k):2])))
                hint, winner = stored[name]
                add(cases, f"{group}_{name}", counts, hint, expected=winner)
    for line in (AUTHOR/"limits-cases.txt").read_text().splitlines():
        name, _, *pairs = line.split()
        add(cases, f"limit_{name}", dict(zip(map(int,pairs[::2]),map(int,pairs[1::2]))))
    with TWO_VALUED.open() as f:
        rows = list(csv.DictReader(f))
    for i, row in enumerate(rows):
        n, a, b, k, left, right = (int(row[key]) for key in ("n","a","b","k","endpoint_N","interior_N"))
        add(cases, f"map_{i}", {a:k, b:n-k}, expected=left if row["winner"] == "endpoint" else right)
    # Refit the mixing proportion around the height equality at fixed support.
    # Adjacent-pair equality probes use the same direct PMF formula.
    targets = [(0,54,54,56,94), (9,67,67,69,101), (0,100,100,103,178),
               (3,63,63,65,103), (1,55,55,57,94), (2,6,12,13,3),
               (2,6,13,14,3)]
    for i, (a,b,left,right,n) in enumerate(targets):
        p, change = near_tie_probability(a,b,left,right,mp.mpf(1)/n)
        if not (0 < p < 1):
            continue
        close = Fraction(str(p)).limit_denominator(2_147_483_647)
        for j, den in enumerate((10**5, 10**8, 10**9, 2_147_483_647)):
            lo = int(mp.floor(p * den))
            for k in (lo, lo+1):
                add(cases, f"tie_{i}_{j}_{k}", {a:k,b:den-k}, hint=right)
        add(cases, f"tie_{i}_closest", {a:close.numerator,b:close.denominator-close.numerator}, hint=right)
        print("height_root", i, a,b,left,right,mp.nstr(p,27),close,mp.nstr(change(mp.mpf(close.numerator)/close.denominator),8))

    # Move the top mass of the two-interior witness to a peak-height tie.
    # Test that the four strict signs survive at the continuous-weight root.
    def three_profile(q, p, N):
        mean = (1-q-p)*1999+p*2000
        return (mp.loggamma(N+1) - q*mp.loggamma(N+1)
                - (1-q-p)*mp.loggamma(N-1998) - p*mp.loggamma(N-1999)
                - mean*mp.log(N) + (N-mean)*mp.log1p(-mean/N))

    for scale in (3910,3917,3920,3925,3930):
        q = mp.mpf(1)/scale
        diff = lambda p: three_profile(q,p,2003)-three_profile(q,p,2001)
        p = mp.findroot(diff,(mp.mpf("0.03"),mp.mpf("0.04")),tol=mp.mpf("1e-90"))
        if mp.im(p) or not 0<p<1-q:
            continue
        signs = tuple(int(mp.sign(three_profile(q,p,N+1)-three_profile(q,p,N)))
                      for N in range(2000,2004))
        if signs != (1,-1,1,-1):
            continue
        closest = Fraction(str(p*scale)).limit_denominator((2**31-1)//scale)
        for den in (1000,10000,100000,(2**31-1)//scale):
            n = den*scale
            count = int(mp.floor(p*n))
            for high in (count,count+1):
                add(cases, f"inner_{scale}_{den}_{high}", {0:den,1999:n-den-high,2000:high})
        k, d = closest.numerator, closest.denominator
        add(cases, f"inner_{scale}_closest", {0:d,1999:d*scale-d-k,2000:k})
        print("interior_height_root",scale,mp.nstr(p,27),closest,
              mp.nstr(diff(mp.mpf(k)/(d*scale)),8),signs)

    for i, hist in enumerate(({0:1,54:93}, {0:1,100:177}, {0:1,100:178},
                              {0:1,1999:3766,2000:150}, {1:1,16:23})):
        add(cases, f"witness_{i}", hist)
    for m in (1, 2, 3, 4, 16, 20, 100, 1000, 5000, 10**6, 10**7, 3*10**7, 94906265):
        add(cases, f"rep_{m}", {0:1,m:m}, hint=max(m, m*m//3))
    for d in (10, 100, 1000, 5000, 10000, 20000, 46339):
        mu = d*d+1
        add(cases, f"equalmean_{d}", {mu-d:1,mu+d:1}, hint=min(2**53-1, mu**2))
    for d in (30000, 50000, 65535):
        s = d if d % 2 else d+1
        n = (s*s-1)//2
        add(cases, f"flatlow_{s}", {0:n-s+1,1:s-2,2:1}, hint=2*n)
    grid_m = 2**30-23
    add(cases, "grid_rounding", {grid_m-1:15,grid_m:2**23-15})
    for m in (1,17,30,2**20,2**31-1):
        rep = min(2**31-2, (2**53-1-(m-1))//m)
        add(cases, f"top_{m}", {m-1:1,m:rep})
    for m in (100, 10**6, 2**31-1):
        for deficit in (1,2,5,17,47):
            add(cases, f"boundary_{m}_{deficit}", {m-deficit:1,m:127})
    for radius in (5, 16, 128, 512, 2048):
        for mid in (2*radius**2+10, 10**8):
            add(cases, f"distinct_{radius}_{mid}", {x:1 for x in range(mid-radius,mid+radius+1)})
    random.seed(598)
    for i in range(430):
        m = random.choice((25,100,1000,10**6))
        if i % 3 == 0 and m > 25:
            weights = {m-random.randrange(0, min(m,100)):random.randrange(1,200) for _ in range(15)}
        else:
            weights = {m-random.randrange(0, min(m,20)):random.randrange(1,200) for _ in range(5)}
        weights[m] = random.randrange(1,300)
        if len(weights) > 1:
            add(cases, f"random_{i}", weights, hint=random.choice((m, 100*m)))
    records(root/"cases.txt", cases)
    with (root/"published-expectations.txt").open("w") as out:
        for name, (_, _, _, expected) in cases.items():
            if expected:
                print(name, expected, file=out)
    audit_cases = {
        name: case for name, case in cases.items()
        if name.startswith(("witness_", "top_", "flatlow_", "equalmean_"))
        or name in ("rep_20","rep_5000","rep_1000000","rep_94906265","boundary_1000000_17",
                    "distinct_128_100000000","distinct_2048_8388618","tiny_3_41","tiny_6_191")
    }
    records(root/"bounds-cases.txt", audit_cases)
    fits = {}
    for name, counts, maxit in [
        ("old_starved", {0:1,20:20}, 11), ("old_starved_default", {0:1,20:20}, 100),
        ("new_starved", {0:1,100:178}, 1), ("new_starved_default", {0:1,100:178}, 100),
        ("large", {0:1,5000:5000}, 100), ("two_peaks", {0:1,100:177}, 100),
        ("three_atom", {0:1,1999:3766,2000:150}, 100),
        ("all_zero", {0:4}, 100),
        ("constant_positive", {17:4}, 100),
        ("huge_finite", {2_147_483_600:1,2_147_483_647:1000}, 100),
    ]:
        add(fits, name, counts, budget=maxit)
    records(root/"fit-cases.txt", fits)


def gate(hist):
    n, s, _ = moments(hist)
    ceil = (s+n-1)//n
    j = n*ceil-s
    if j == 0:
        return True
    below = sum(c for x,c in hist if x < ceil)
    at_or_below = sum(c for x,c in hist if x <= ceil)
    above_excess = sum(c*(x-ceil) for x,c in hist if x > ceil)
    return (not below < j < at_or_below or 2*n*above_excess >= (n-j)**2
            or 2*n*above_excess+(j-below)**2 <= (n-j)**2)


def sign(hist, N, stats):
    val = increment(hist, N)
    # The sum of absolute integer weights in the log expression is <= 8*n*(N+1).
    # Logs of the positive inputs in this panel are below 100. The threshold
    # leaves at least eight decimal digits for the term and sum rounding.
    n, _, _ = moments(hist)
    if abs(val) > Decimal(n*(N+1)) * Decimal("1e-88"):
        return 1 if val > 0 else -1
    if n*(N+1) < 100000:
        stats["exact_near_zero"] += 1
        ratio = exact_increment(hist, N)
        return (ratio > 1) - (ratio < 1)
    raise ArithmeticError((hist, N, str(val)))


def falling_crossing(hist, lo, hi, stats):
    while hi-lo > 1:
        mid = (lo+hi)//2
        if sign(hist, mid, stats) > 0:
            lo = mid
        else:
            hi = mid
    return (hi, hi+1) if sign(hist, hi, stats) == 0 else (hi,)


def independent_best(hist, known_end, stats):
    n, s, numerator = moments(hist)
    if numerator <= 0:
        return (), "Poisson"
    m = hist[-1][0]
    first = sign(hist, m, stats)
    if gate(hist) or (n*m <= s+n and first > 0):
        if first < 0:
            return (m,), "one-root"
        if first == 0 and gate(hist):
            return (m,m+1), "one-root"
        right = max(m+1, known_end)
        while sign(hist, right, stats) > 0:
            right *= 2
        return falling_crossing(hist, m, right, stats), "one-root"
    # Bound the positive terms after order two by the third moment of nu1:
    # f(w) <= -g/(2w^2) + (EX^3+1/4)/(3w^2(w-m)).
    upper = m + 1 + int(Fraction((4*sum(x**3*c for x,c in hist)+n)*n, 6*numerator))
    # A sharper independent cutoff follows by retaining the cubic term
    # of the continuous profile score's reciprocal-kernel expansion.
    mu, g = Fraction(s,n), Fraction(numerator,n*n)
    P2 = sum(Fraction(c*x*(x-1)*(2*x-1),6*n) for x,c in hist)
    P3 = sum(Fraction(c*x*x*(x-1)*(x-1),4*n) for x,c in hist)

    def score_tail(z):
        return -g/2 + max(0, P2-mu**3/3)/z + P3/(z*(z-m+1))

    # In deficit coordinates, Jensen bounds A_d from above by (d-1/2)/u.
    # A second Jensen bound with deficit-size-biased weights yields
    # E log(1+Z/u) >= d/(u+H/2), H=E Z^2/d, by integrating 1/(u+t).
    d = m-mu
    dH = sum(Fraction(c*(m-x)**2,n) for x,c in hist)
    support = Fraction(2*m-1,2)
    if support > dH:
        cut = (support * (dH/d) * (d-Fraction(1,2))) / (support-dH)
        upper = min(upper,m-1+max(1,math.ceil(cut)))

    limit = m+10_000
    if upper>m and score_tail(min(limit,upper))<0:
        lo, hi = m-1,min(limit,upper)
        while hi-lo>1:
            mid = (lo+hi)//2
            if score_tail(mid)<0:
                hi = mid
            else:
                lo = mid
        upper = hi
    stop = min(upper,limit)
    signs, previous, changes = [first], first, 0
    cap = 2 if n*m <= s+n else 3
    for N in range(m+1,stop+1):
        current = sign(hist, N, stats)
        signs.append(current)
        if current != 0:
            changes += (previous!=0 and previous!=current)
            if current<0 and changes==cap:
                break
            previous = current
    else:
        if stop < upper:
            if n*m <= s+n and signs[0] < 0 and any(x > 0 for x in signs):
                last_positive = m+max(i for i,x in enumerate(signs) if x > 0)
                peaks = (m,*falling_crossing(hist,last_positive,upper,stats))
                if peaks[1]<=m+10_000:
                    return compare_peaks(hist,peaks,stats), "two-root"
            return None, "unresolved reference"
    highs = [m] if signs[0] <= 0 else []
    highs += [m+i for i in range(1,len(signs)) if signs[i-1] >= 0 >= signs[i]]
    return compare_peaks(hist, highs, stats), "finite increments"


def compare_peaks(hist, candidates, stats):
    start = min(candidates)
    best, winners = Decimal(0), (start,)
    for c in sorted(set(candidates)-{start}):
        diff = difference(hist,start,c)
        if abs(diff-best) <= Decimal("1e-31"):
            n, _, _ = moments(hist)
            if c*n > 100000:
                raise ArithmeticError((hist,c,str(diff-best)))
            a = winners[0]
            r = math.prod(exact_increment(hist,z) for z in range(a,c))
            stats["exact_peak_compare"] += 1
            if r > 1:
                best, winners = diff, (c,)
            elif r == 1:
                winners += (c,)
        elif diff > best:
            best, winners = diff, (c,)
    return winners


def solve(root):
    cases = load(root/"cases.txt")
    modes = {}
    for mode in ("native", "double"):
        modes[mode] = {name: tuple(map(int, vals)) for name, *vals in
                       (line.split() for line in (root/f"cert-{mode}.txt").read_text().splitlines())}
        assert modes[mode].keys() == cases.keys()
    stats = Counter()
    expected = {key:int(value) for key,value in (line.split() for line in
               (root/"published-expectations.txt").read_text().splitlines())}
    groups = {}
    mismatches, unresolved, special = [], [], {}
    for name, (hist, hint, _) in cases.items():
        group = name.split("_")[0]
        row = groups.setdefault(group, Counter())
        row["histograms"] += 1
        chosen = {mode: outs[name][1] for mode, outs in modes.items() if outs[name][0]}
        try:
            winners, how = independent_best(hist, max([hint, *chosen.values()]), stats)
        except ArithmeticError as err:
            winners, how = None, repr(err)
        row["reference_closed"] += winners is not None
        row["reference_ties"] += bool(winners and len(winners)>1)
        for mode, outs in modes.items():
            if not outs[name][0]:
                row[f"{mode}_decline"] += 1
                continue
            row[f"{mode}_complete"] += 1
            if winners is None:
                row[f"{mode}_unresolved_reference"] += 1
            elif winners != (chosen[mode],):
                mismatches.append((name, hist, mode, chosen[mode], winners))
            else:
                row[f"{mode}_verified"] += 1
        if winners is None:
            unresolved.append((name, how, chosen))
        else:
            stats[how] += 1
            if name in expected and winners != (expected[name],):
                mismatches.append((name,hist,"published",expected[name],winners))
        if group in ("witness","flatlow","tie","equalmean","rep","distinct","top","boundary","grid","inner","limit"):
            special[name] = [winners, how, {mode: outs[name] for mode, outs in modes.items()}]
    near_map = []
    with TWO_VALUED.open() as table:
        for i, row in enumerate(csv.DictReader(table)):
            case = f"map_{i}"
            hist = cases[case][0]
            left, right = map(int, (row["endpoint_N"], row["interior_N"]))
            d = difference(hist,left,right)
            near_map.append((abs(d)/moments(hist)[0], case, str(d), hist, left, right))
    print(json.dumps(dict(groups=groups, checks=stats, mismatches=mismatches,
                          unresolved=unresolved, special=special,
                          smallest_map_heights=sorted(near_map)[:5]), indent=2, default=str))
    if mismatches:
        raise SystemExit(1)


def raw_moment(hist, j):
    n, s, _ = moments(hist)
    mu = Fraction(s,n)
    if j == 0:
        return Fraction(0)
    return (sum(Fraction(c*x**j,n) for x, c in hist)
            + (1 - (mu+1)**(j+1)+mu**(j+1))/(j+1))


def as_mp(value):
    return mp.mpf(value.numerator)/value.denominator


def bounds(root):
    cases = load(root/"bounds-cases.txt")
    for mode in ("native", "double"):
        ratios, misses, checked = {}, [], Counter()
        file = root/f"audit-{mode}.txt"
        for line in file.read_text().splitlines():
            kind, name, *tokens = line.split()
            hist = cases[name][0]
            vals = tuple(map(mp.mpf,tokens))

            def check(label, actual, val, error, at):
                ratio = abs(actual-val)/error if error > 0 else mp.inf
                checked[label] += 1
                if ratio > ratios.get(label,(0,))[0]:
                    ratios[label] = (ratio, name, str(at))
                if ratio > 1 or not mp.isfinite(ratio):
                    misses.append((label,name,str(at),mp.nstr(actual,18),mp.nstr(val,18),mp.nstr(error,18)))

            if kind == "point":
                w, val, err = vals
                check(kind, independent_real(hist,w)[0], val, err, w)
                continue
            if kind == "height":
                size, val, err = vals
                check(kind, profile_height(hist,size), val, err, size)
                continue
            centre, r, lo, hi, midval, errval, midslope, errslope = vals
            div = (0,2) if len(hist)>1000 else (0,1,2,3,4)
            for j in div:
                u = (lo + j*(hi-lo)/(2 if len(hist)>1000 else 4))
                if kind == "near":
                    value, slope = independent_real(hist,centre+r*u)
                    slope *= r
                elif u == 0:
                    value = as_mp(raw_moment(hist,2))/(2*centre**2)
                    slope = as_mp(raw_moment(hist,3))/(3*centre**3)
                else:
                    w = centre/u
                    f, df = independent_real(hist,w)
                    value, slope = f/u**2, -(w*df+2*f)/u**3
                check(kind+" value", value, midval, errval, (mp.nstr(centre,10),mp.nstr(u,10)))
                check(kind+" derivative", slope, midslope, errslope, (mp.nstr(centre,10),mp.nstr(u,10)))
        print(mode, json.dumps(dict(checked=checked, worst=ratios, misses=misses), default=str))
        assert not misses


def identities():
    examples = [((0,1),(54,93)), ((0,1),(1,10**7)), ((2,1),(6,2)),
                ((0,1),(1999,3766),(2000,150)), ((3,1),(7,3),(9,2))]
    for hist in examples:
        n,s,gap = moments(hist)
        mu = mp.mpf(s)/n
        m = hist[-1][0]
        assert raw_moment(hist,1) == 0
        assert raw_moment(hist,2) == Fraction(-gap,n*n)
        mu_exact = Fraction(s,n)
        central = [sum(Fraction(c,n)*(x-mu_exact)**j for x,c in hist) for j in range(49)]
        for j in range(2,49):
            expanded = central[j] + sum(math.comb(j,i)*mu_exact**(j-i) *
                                        (central[i]-Fraction(1,i+1)) for i in range(1,j))
            assert raw_moment(hist,j) == expanded
        for w in (mp.mpf(m+1), mp.mpf(m+2), mp.mpf(3*(m+1)+1)):
            f = independent_real(hist,w)[0]
            assert abs(f - mp.mpf(str(increment(hist,int(w)-1)))/n) < mp.mpf("1e-52")
            D = lambda x: (x-mu)/(w-mu)
            J = sum(c*(-mp.log1p(-D(x))-D(x)) for x,c in hist)/n
            P = mp.quad(lambda r: mu*r/((w-1+r)*(w-mu-1+r)), [0,1])
            assert abs(f-(J-P)) < mp.mpf("1e-89")
        w0 = mp.mpf(2*m+4)
        r = mp.mpf(m)/3
        support = max(mp.mpf(m),mu+1)
        theta = r/(w0-support)
        P = []
        for j in range(1,13):
            moment = lambda y: (r/(w0-y))**j
            uniforms = []
            for a in (0,mu):
                alpha,beta = moment(a+1)**(mp.mpf(1)/j),moment(a)**(mp.mpf(1)/j)
                closed = (r*mp.log((w0-a)/(w0-a-1)) if j==1 else
                          sum(alpha**i*beta**(j-i) for i in range(1,j))/(j-1))
                integral = mp.quad(moment, [a,a+1])
                assert abs(closed-integral) < mp.mpf("1e-94")
                uniforms.append(integral)
            z = moment(0) + uniforms[1] - uniforms[0]
            z -= sum(c*moment(x) for x,c in hist)/n
            c = (-1)**(j-1)*z/j
            # Independent coefficient via derivatives of the actual ratio.
            assert abs(c - mp.diff(lambda t: independent_real(hist,w0+r*t)[0], 0, j)/mp.factorial(j)) < mp.mpf("1e-94")
            P.append(c)
        variation = lambda y: (r/(w0-y))**13
        R = (variation(0) + mp.quad(lambda v: variation(mu+v)+variation(v),[0,1])
             + sum(c*variation(x) for x,c in hist)/n)/(13*(1-theta))
        for t in (-1,mp.mpf("-0.22"),1):
            f,df = independent_real(hist,w0+r*t)
            trunc = independent_real(hist,w0)[0] + sum(c*t**j for j,c in enumerate(P,1))
            dtrunc = sum(j*c*t**(j-1) for j,c in enumerate(P,1))
            assert abs(f-trunc) <= R and abs(r*df-dtrunc) <= 13*R

        sigma = m+1
        x = mp.mpf(1)/3
        f,df = independent_real(hist,sigma/x)
        weights = [as_mp(raw_moment(hist,j))/(j*sigma**j) for j in range(2,49)]
        P = sum(c*x**j for j,c in enumerate(weights))
        dP = sum(j*c*x**(j-1) for j,c in enumerate(weights) if j)
        M = sum(c*(mp.mpf(a)/sigma)**49 for a,c in hist)/n + mp.quad(
            lambda a: (mp.mpf(a)/sigma)**49 + ((mu+a)/sigma)**49, [0,1])
        assert abs(f/x**2-P) < M*x**47/(49*(1-x))
        assert abs(-(sigma/x*df+2*f)/x**3-dP) < M*x**46/(1-x)
    print("Jensen, exact moment, near derivative and both remainder identities passed on", len(examples), "histograms")

    d0 = mp.findroot(lambda d: (1+d)*mp.log(1+d)-d*mp.log(d)-1, (.54,.55))
    print("d0 =", mp.nstr(d0,22))
    for d_text in ("0.51","0.54","0.60","0.90",str(d0)):
        d = mp.mpf(d_text)
        for beta in (mp.mpf(1), mp.mpf("2.5"), mp.inf):
            def phi(c):
                bterm = 0 if beta == mp.inf else 1/(2*(beta+c))
                return (d-mp.mpf("0.5"))/c - d*mp.log1p(1/c) + bterm
            left, right = mp.mpf("0.000001"), mp.mpf(10)
            for _ in range(180):
                mid = (left+right)/2
                if phi(mid)>0:
                    left = mid
                else:
                    right = mid
            cstar = (left+right)/2
            rows = []
            for h in (10_000,100_000,1_000_000):
                b = h*h if beta == mp.inf else int(beta*h)
                n = 1000*h*h
                low = int(mp.nint(d*n/h))
                hist = ((b-h,low), (b,n-low))
                lo,hi = max(1,int(cstar*h/2)), int(cstar*h*3)+2
                assert independent_real(hist,mp.mpf(b+lo+1))[0] > 0
                assert independent_real(hist,mp.mpf(b+hi+1))[0] < 0
                while hi-lo>1:
                    mid = (lo+hi)//2
                    if independent_real(hist,mp.mpf(b+mid+1))[0] > 0:
                        lo=mid
                    else:
                        hi=mid
                rows.append(hi)
            print("offset", mp.nstr(d,9), beta, mp.nstr(cstar,12), rows)



def cost_examples():
    m = 2**30-23
    n = 2**23
    s = m*n-15
    top = ((s+n)/n)*(1+4*2**-52)
    a, models, widths = m+1, 1, []
    while a < 3*m+4:
        b = min(3*m+4, max(a+1, math.floor(2*a-top-2**-20)))
        widths.append((a-m,b-a))
        models += (b-a>16)
        a = b
    assert models == 28 and ((2*m+3).bit_length()-4) == 27
    print("binary64 near grid:", widths, "total models", models)

    for hist,winner in [(((2,1),(6,2)),13), (((0,1),(20,20)),136),
                         (((0,1),(100,177)),103), (((0,1),(100,178)),100)]:
        n,s,_ = moments(hist)
        mu = mp.mpf(s)/n
        m = hist[-1][0]
        target = profile_height(hist,mp.mpf(winner))

        def gain(N):
            return s + (n*N-s)*mp.log1p(-mu/N)

        def loss(N):
            return sum(c*(x*mp.log(N)-mp.loggamma(N+1)+mp.loggamma(N-x+1))
                       for x,c in hist if x)

        cutoff = int(mp.ceil(n*mu**2/target))+2
        forced = [N for N in range(m+1,cutoff) if gain(N-1)-loss(N+1)>target]
        print("forced oracle points", hist, "winner", winner, "count and last", len(forced), forced[-1])


def fit_checks(root):
    for mode in ("native","double"):
        data = {}
        for line in (root/f"fit-{mode}.txt").read_text().splitlines():
            kind, name, outcome, size, prob, ll, certified, known, unique = line.split()
            data[kind,name] = int(outcome), float(size), float(prob), float(ll), tuple(map(int,(certified,known,unique)))
        for name,size,flags in [("old_starved",136,(1,1,1)),("new_starved",100,(0,0,0)),
                                ("new_starved_default",100,(1,1,1)),("large",8334166,(1,1,1)),
                                ("two_peaks",103,(1,1,1)),("three_atom",2003,(1,1,1))]:
            reference = data["base",name]
            for kind in ("base","window","zib"):
                status,N,p,ll,actual_flags = data[kind,name]
                assert status==0 and N==size and actual_flags==flags
                assert p==reference[2] and math.isclose(ll,reference[3],rel_tol=1e-12)
        for kind in ("base","window","zib"):
            assert data[kind,"all_zero"][-1] == (1,1,0)
            constant = (1,0,0) if kind=="window" else (1,1,1)
            assert data[kind,"constant_positive"][-1] == constant
        print(mode, "wiring probes passed, including all-zero nonuniqueness")



def main():
    action = sys.argv[1]
    if action in ("identities","cost_examples"):
        globals()[action]()
    else:
        globals()[action](Path(sys.argv[2]))


if __name__ == "__main__":
    main()
