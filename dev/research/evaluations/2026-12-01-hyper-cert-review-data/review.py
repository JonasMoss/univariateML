"""Independent exact likelihoods and numerical certificate challenges."""
from collections import Counter
from decimal import Decimal, localcontext
from fractions import Fraction as F
from functools import lru_cache
from itertools import combinations_with_replacement, product
from math import comb, factorial, isfinite, nextafter, prod
from pathlib import Path
import argparse
import json
import random
import struct

CAP = 2**53 - 1
ESTIMATE, LIMIT = 0, 1
POIS, BINOM, ATOM = 7, 8, 17


def sample(*observations):
    return tuple(sorted(Counter(observations).items()))


def encode(x):
    return f"{len(x)} " + " ".join(f"{v} {f}" for v, f in x)


def fit_command(x, k=None, N=None, m=None):
    return f"fit {k if k is not None else 'nan'} {N if N is not None else 'nan'} " \
        f"{m if m is not None else 'nan'} {encode(x)}"


class RecordCommands(Exception):
    pass


def commands(probe, lines):
    if isinstance(probe, list):
        probe.extend(lines)
        raise RecordCommands
    count = len(lines) + 4*lines.count("capacity")
    return [next(probe) for _ in range(count)]


@lru_cache(maxsize=100000)
def pmf(N, m, k, v):
    if k > m:
        m, k = k, m
    if not max(0, m+k-N) <= v <= k:
        return F(0)
    return F(comb(m, v)*comb(N-m, k-v), comb(N, k))


def height(x, N, m, k):
    return prod(pmf(N, m, k, v)**f for v, f in x)


def moments(x):
    n = sum(f for _, f in x)
    a = sum(v*f for v, f in x)
    b = sum(v*(v-1)*f for v, f in x)
    return n, a, F(a, n), F(b, n) - F(a, n)**2


def face(x, s):
    _, _, mu, _ = moments(x)
    p = mu/s
    return prod((comb(s, v)*p**v*(1-p)**(s-v))**f for v, f in x)


def pois_bracket(x):
    _, a, mu, _ = moments(x)
    prefactor = mu**a / prod(factorial(v)**f for v, f in x)
    J = max(60, 3*a)
    term, exp_lower = F(1), F(1)
    for j in range(1, J+1):
        term *= F(a, j)
        exp_lower += term
    exp_upper = exp_lower + term*F(a, J+1)/(1-F(a, J+2))
    return prefactor/exp_upper, prefactor/exp_lower


def first_and_square(x, s):
    n, _, mu, _ = moments(x)
    p = mu/s
    first = n*comb(s, 2) - sum(f*(comb(v, 2)/p + comb(s-v, 2)/(1-p))
                               for v, f in x)
    return first, F(n*s*(s-1)*(2*s-1), 12)


def closed_tail(N, s, first, square, boundary, target):
    if N <= s:
        return False
    correction = first + square/(N-s+1)
    if target == boundary:
        return correction < 0
    # log(target/boundary) >= 1-boundary/target.
    return target > boundary and max(F(0), correction)/N < 1-boundary/target


def composition(x, N, s, lo, hi):
    # Compare adjacent cell masses directly by integer cross-products.
    def rises(m):
        top = prod((m*(N-m+1-s+v))**f for v, f in x)
        bottom = prod(((m-v)*(N-m+1))**f for v, f in x)
        return (top > bottom) - (top < bottom)

    upper = hi
    while lo < hi:
        m = (lo+hi+1)//2
        if rises(m) > 0:
            lo = m
        else:
            hi = m-1
    return [lo, lo+1] if lo < upper and rises(lo+1) == 0 else [lo]


def corner_cutoff(x):
    """Exact rational constants for delta>0, using the envelope and expansion."""
    _, _, mu, delta = moments(x)
    if delta <= 0:
        return None
    U = max(1, 4*mu)
    T = max(8*x[-1][0], 4*U, 4*(F(3, 8)+mu)*(1+mu**2/delta))
    return int(T) + 1


def joint(x, held=None, max_profiles=45000):
    """Exact finite profiles with a proof covering all excluded sizes and N."""
    lower, upper = x[0][0], x[-1][0]
    _, a, _, _ = moments(x)
    qlo, qhi = pois_bracket(x)
    corner = corner_cutoff(x) if held is None else None
    best_face, best, winners = F(0), F(0), set()
    best_s = None
    count, end_s, end_N = 0, None, 0
    for s in ([held] if held is not None else range(upper, 801)):
        if s != upper and held is None and (
             (corner is not None and s >= corner)
             or qhi*F(s, s-upper)**(3*a) < max(best, best_face)):
            end_s = s
            break
        if s < upper:
            return {"kind": "infeasible"}
        boundary = face(x, s)
        if boundary > best_face:
            best_face, best_s = boundary, s
        first, square = first_and_square(x, s)
        start = s + (s if held is None else upper) - lower
        N = start
        while not closed_tail(N, s, first, square, boundary,
                              max(best, best_face, qlo if corner is not None else F(0))):
            if count >= max_profiles:
                return {"kind": "open", "size": s, "N": N, "profiles": count}
            for m in composition(x, N, s, s if held is None else upper, N-s+lower):
                value = height(x, N, m, s)
                if value > best:
                    best, winners = value, set()
                if value == best:
                    winners.add((m, N, s))
                    if held is None:
                        winners.add((s, N, m))
            N += 1
            count += 1
        # Keep a finite witness as well when the analytic tail starts at N_min.
        if N == start and not best:
            for m in composition(x, N, s, s if held is None else upper, N-s+lower):
                value = height(x, N, m, s)
                if value > best:
                    best, winners = value, set()
                if value == best:
                    winners.add((m, N, s))
                    if held is None:
                        winners.add((s, N, m))
            N += 1
            count += 1
        end_N = max(end_N, N)
    else:
        if held is None:
            return {"kind": "open", "size": 801, "profiles": count}
    stats = {"profiles": count, "excluded_size": end_s, "max_population_end": end_N}
    if held is None and corner is not None:
        assert best_face < qlo
        if best < qlo:
            return dict(kind="pois", **stats)
        if best <= qhi:
            return dict(kind="open", **stats)
    if best < best_face:
        return dict(kind="binom", size=best_s, **stats)
    return dict(kind="finite", winners=sorted(winners), height=best, **stats)


def fixed_population(x, N, hold_k=None, hold_m=None):
    lo, hi = x[0][0], x[-1][0]
    if hold_k is not None or hold_m is not None:
        size = hold_k if hold_m is None else hold_m
        if not hi <= size <= N or hi > N-size+lo:
            return {"kind": "infeasible"}
        if size == 0:
            return {"kind": "flat"}
        values = composition(x, N, size, hi, N-size+lo)
        rows = [(v, N, size) if hold_m is None else (size, N, v) for v in values]
    else:
        rows = [(m, N, k) for m in range(hi, N-hi+lo+1)
                for k in range(hi, N-m+lo+1)]
    if not rows:
        return {"kind": "infeasible"}
    heights = {row: height(x, row[1], row[0], row[2]) for row in rows}
    best = max(heights.values())
    return {"kind": "finite", "winners": sorted(row for row, val in heights.items() if val == best),
            "height": best}


def fixed_designs(x, m, k):
    """Tail bound from the numerator factorials of any positive observed cell."""
    l, M = x[0][0], x[-1][0]
    if M > min(m, k):
        return {"kind": "infeasible"}
    if M == 0:
        return {"kind": "pointmass" if m and k else "flat"}
    if min(m, k) == 1:
        _, _, mu, _ = moments(x)
        mode = max(F(max(m, k)), F(m*k)/mu)
        if mode > CAP:
            return {"kind": "out_of_range"}
        lo = int(mode)
        populations = range(lo, min(lo+1, CAP)+1)
    else:
        start = m+k-l
        best = F(0)
        winners = []
        N = start
        while best == 0 or F(m*k, N-M+1)**M/factorial(M) >= best:
            value = height(x, N, m, k)
            if value > best:
                best, winners = value, []
            if value == best:
                winners.append((m, N, k))
            N += 1
        return {"kind": "finite", "winners": winners, "height": best, "population_end": N}
    heights = {(m, N, k): height(x, N, m, k) for N in populations}
    best = max(heights.values())
    return {"kind": "finite", "winners": sorted(row for row, val in heights.items() if val == best),
            "height": best}


def logarithm(rational):
    return Decimal(rational.numerator).ln()-Decimal(rational.denominator).ln()


def parse_fit(line):
    words = line.split()
    keys = ("status", "kind", "certified", "known", "unique", "m", "N", "k", "loglik",
            "work", "tie", "model", "face_loglik", "lower", "upper", "budget", "candidates",
            "piece_count")
    ints = {"status", "kind", "certified", "known", "unique", "work", "model", "budget",
            "candidates", "piece_count"}
    ret = {key: (int(value) if key in ints else float(value)) for key, value in zip(keys, words)}
    rest = iter(words[len(keys):])
    ret["points"] = []
    ret["relations"] = []
    ret["boxes"] = []
    for piece in rest:
        if piece == "P":
            ret["points"] += [tuple(int(float(next(rest))) for _ in range(3))
                              for _ in range(int(next(rest)))]
        elif piece == "R":
            ret["relations"].append(tuple(int(float(next(rest))) for _ in range(11)))
        elif piece == "B":
            ret["boxes"].append(tuple(int(float(next(rest))) for _ in range(6)))
        else:
            raise ValueError(piece)
    if ret["kind"] == ESTIMATE:
        ret["point"] = tuple(int(ret[a]) if isfinite(ret[a]) else None for a in ("m", "N", "k"))
    return ret


def near_face(a, b):
    """Exact size-2 even-population profile for symmetric endpoints."""
    y = F(b-2*a, b+2*a)
    assert y > 0
    mode = (1+1/y)/2
    candidates = [2*int(mode), 2*int(mode)+2]
    x = ((0, a), (1, b), (2, a))
    values = {N: height(x, N, N//2, 2) for N in candidates}
    best = max(values.values())
    assert best > face(x, 2)
    return {"kind": "finite", "height": best,
            "winners": [(N//2, N, 2) for N, v in values.items() if v == best],
            "even_populations_compared": candidates,
            "log_gap_to_face": float(logarithm(best/face(x, 2))),
            "log_gap_to_even_runner": float(logarithm(best/min(values.values())))}


def linear_product(factors):
    """Coefficient list in ascending powers of the nonnegative variable."""
    coefficients = [1]
    for slope, intercept in factors:
        nxt = [0]*(len(coefficients)+1)
        for j, coefficient in enumerate(coefficients):
            nxt[j] += intercept*coefficient
            nxt[j+1] += slope*coefficient
        coefficients = nxt
    return coefficients


def uniform_sign(top, bottom, top_scale=1):
    diff = [top_scale*a-b for a, b in zip(linear_product(top), linear_product(bottom))]
    if diff[0] > 0 and min(diff) >= 0:
        return 1
    if diff[0] < 0 and max(diff) <= 0:
        return -1
    if not any(diff):
        return 0
    return None


def zero_first_order(x):
    """Exact affine-tail polynomial certificate for the three k=3 fixtures."""
    s = 3
    h, _, mu, _ = moments(x)
    assert mu == F(3, 2) and first_and_square(x, s)[0] == 0
    records = []
    for origin in (8, 16, 32, 64, 128):
        records.clear()
        for parity in (0, 1):
            N = 2*origin+parity
            tests = {}
            for b in range(-3, 5):
                m = origin+b
                top = [(1, z) for v, f in x for _ in range(f) for z in (m, N-m+1-s+v)]
                bottom = [(1, z) for v, f in x for _ in range(f) for z in (m-v, N-m+1)]
                tests[b] = uniform_sign(top, bottom)
            candidates = []
            for b in range(-3, 4):
                if tests[b] == 1 and tests[b+1] in (0, -1):
                    candidates = [b, b+1] if tests[b+1] == 0 else [b]
                    break
            signs = []
            for b in candidates:
                m = origin+b
                top = [(1, m-j) for v, f in x for _ in range(f) for j in range(v)]
                top += [(1, N-m-j) for v, f in x for _ in range(f) for j in range(s-v)]
                bottom = [(2, N-j) for _ in range(h) for j in range(s)]
                signs.append(uniform_sign(top, bottom, 2**(s*h)))
            if candidates and signs == [-1]*len(candidates):
                records.append({"parity": parity, "offsets": candidates})
        if len(records) == 2:
            break
    else:
        return joint(x, held=s)
    l, M = x[0][0], x[-1][0]
    best = F(0)
    winners = []
    for N in range(s+M-l, 2*origin):
        for m in composition(x, N, s, M, N-s+l):
            val = height(x, N, m, s)
            if val > best:
                best, winners = val, []
            if val == best:
                winners.append((m, N, s))
    stats = {"affine_tail": records, "max_population_end": 2*origin}
    if best < face(x, s):
        return dict(kind="binom", size=s, **stats)
    return dict(kind="finite", winners=winners, height=best, **stats)


def transpose(ref):
    ret = ref.copy()
    if "winners" in ret:
        ret["winners"] = sorted((k, N, m) for m, N, k in ret["winners"])
    return ret


def fit_cases():
    cases = []

    def add(name, x, ref, k=None, N=None, m=None):
        cases.append((name, x, k, N, m, ref))

    for h in range(2, 6):
        for x in map(lambda seq: sample(*seq), combinations_with_replacement(range(5), h)):
            if len(x) == 1:
                continue
            for N in range(2, 15):
                add("held N grid", x, fixed_population(x, N), N=N)

    rng = random.Random(608)
    for _ in range(360):
        N = rng.randint(3, 55)
        k = rng.randint(1, N)
        x = sample(*[rng.randrange(k+1) for _ in range(rng.randrange(1, 7))])
        add("held N+k", x, fixed_population(x, N, hold_k=k), k=k, N=N)
        add("held N+m", x, fixed_population(x, N, hold_m=k), m=k, N=N)

    for N in [0, 1, 6, CAP]:
        x = sample(0, 0)
        add("flat at zero", x, {"kind": "flat"}, k=0, N=N)
        add("flat at zero", x, {"kind": "flat"}, m=0, N=N)
    for size in [0, 8, CAP]:
        x = sample(0, 0)
        add("flat at zero", x, {"kind": "flat"}, k=0, m=size)
        add("flat at zero", x, {"kind": "flat"}, k=size, m=0)

    for m, k in product(range(1, 7), repeat=2):
        for observations in [(0,), (1,), (0, 1), (0, 1, 1), (1, 1, 2), (0, 2)]:
            x = sample(*observations)
            add("held both designs", x, fixed_designs(x, m, k), k=k, m=m)

    for x in (
        sample(0, 0, 0, 5, 5, 5), sample(0, 0, 0, 0, 0, 5),
        sample(0, 0, 2), sample(0, 0, 3), sample(0, 1, 1, 2),
        sample(0, 1, 1, 1, 2), sample(0, 0, 1, 2, 2),
        sample(0, 1, 2, 2, 2), sample(0, 1, 2, 3, 3), sample(0, 1, 1, 1, 3),
        sample(0, 1, 2, 4), sample(1, 1, 1, 2, 2), sample(1, 2, 2, 3),
        sample(2, 2, 2, 3, 3, 3), sample(8, 8, 9, 9), sample(2, 3),
        sample(0, 0, 0, 3, 3, 3), sample(0, 0, 4, 4, 4, 4), sample(0, 1, 4, 4, 4),
        sample(0, 0, 0, 0, 1, 2, 2), sample(0, 0, 0, 0, 0, 0, 0, 4),
    ):
        M = x[-1][0]
        if x == sample(0, 1, 1, 2):
            ref = {"kind": "binom", "size": 2, "proof": "saturation"}
        elif (len(x) == 2 and x[0][0] > 0 and x[1][0] == x[0][0]+1
              and M*sum(f for _, f in x) % x[0][1] == 0):
            N = F(M*sum(f for _, f in x), x[0][1])
            ref = {"kind": "finite", "height": height(x, int(N), M, int(N)-1),
                   "winners": [(M, int(N), int(N)-1), (int(N)-1, int(N), M)]}
        else:
            ref = joint(x)
        add("all-free proven region", x, ref)

        for k in range(M, min(M+3, 7)):
            if x == sample(0, 1, 1, 2) and k == 2:
                ref = {"kind": "binom", "size": k, "proof": "saturation"}
            else:
                ref = joint(x, held=k)
            add("held k proven region", x, ref, k=k)
            add("held m proven region", x, transpose(ref), m=k)

    for frequencies in [(8, 12, 6, 1), (1, 6, 12, 8), (1, 4, 6, 4, 1)]:
        x = tuple(enumerate(frequencies))
        s = x[-1][0]
        assert face(x, s) == prod(F(f, sum(frequencies))**f for f in frequencies)
        ref = {"kind": "binom", "size": s, "proof": "saturation"}
        add("exact binomial histograms", x, ref)
        add("exact binomial histograms", x, ref, k=s)
        add("exact binomial histograms", x, ref, m=s)
    x = sample(3, 3, 4)
    ref = {"kind": "finite", "height": F(4, 27), "winners": [(4, 6, 5), (5, 6, 4)]}
    add("asymmetric positive saturation", x, ref)
    add("asymmetric positive saturation", x, {**ref, "winners": [(4, 6, 5)]}, k=5)

    for x in [((0, 1), (1, 9), (2, 3), (3, 3)),
              ((0, 3), (1, 3), (2, 9), (3, 1)), sample(0, 0, 2, 2, 2, 2, 2, 2)]:
        first, _ = first_and_square(x, 3)
        assert first == 0
        ref = zero_first_order(x)
        add("zero first-order held k", x, ref, k=3)
        add("zero first-order held m", x, transpose(ref), m=3)

    for h in range(2, 9):
        for o in range(1, h):
            x = ((0, h-o), (1, o))
            p = F(o, h)
            a, d = p.numerator, p.denominator
            ref = {"kind": "binary", "height": (1-p)**(h-o)*p**o, "a": a, "d": d}
            add("all-free binary", x, ref)
            add("held Bernoulli", x, {**ref, "which": 0}, k=1)
            add("held Bernoulli", x, {**ref, "which": 2}, m=1)
    for a, b in [(10259, 20598), (75, 151), (396, 800), (200, 401), (4, 9), (12, 27)]:
        x = ((0, a), (1, b), (2, a))
        ref = near_face(a, b)
        add("held near-face k", x, ref, k=2)
        add("held near-face m", x, transpose(ref), m=2)

    for seq in [(0, 2), (0, 3, 3)]:
        x = sample(*seq)
        assert moments(x)[-1] == 0
        add("equidispersed all-free", x, {"kind": "pois", "proof": "Poisson-binomial"})
        add("equidispersed held k", x, joint(x, held=x[-1][0]), k=x[-1][0])

    for delta in range(512):
        N = CAP-delta
        x = sample(N-2, N-1)
        add("near-cap held N single feasible urn", x, fixed_population(x, N), N=N)
    for delta in range(6):
        N = CAP-delta
        for a in range(2, 9):
            for b in range(a+1, 2*a+1):
                for z, o in [(1, 1), (2, 1), (1, 2)]:
                    x = ((N-b, z), (N-a, o))
                    add("near-cap held N narrow grid", x, fixed_population(x, N), N=N)
                    if delta < 2:
                        for t in [a-1, a]:
                            k = N-t
                            add("near-cap held large N+k", x,
                                fixed_population(x, N, hold_k=k), N=N, k=k)
                            add("near-cap held large N+m", x,
                                fixed_population(x, N, hold_m=k), N=N, m=k)
        for k in range(1, 9):
            for seq in [(0, 1), (0, 1, 1), (0, 2, 2, 2), (0, k), (k,)]:
                x = sample(*seq)
                add("near-cap held N+k", x, fixed_population(x, N, hold_k=k), k=k, N=N)
                add("near-cap held N+m", x, fixed_population(x, N, hold_m=k), m=k, N=N)
        m = N//2
        for hold_k, hold_m in [(1, m), (m, 1)]:
            x = sample(0, 1)
            add("near-cap held k+m", x, fixed_designs(x, hold_m, hold_k), k=hold_k, m=hold_m)
    x = sample(0, 2, 2, 2)
    N = 2*10**12-1
    add("old adjacent margin", x, fixed_population(x, N, hold_k=3), N=N, k=3)
    add("old adjacent margin", x, fixed_population(x, N, hold_m=3), N=N, m=3)
    x = sample(0, 1)
    for m in [CAP//2+1, CAP//2+2]:
        add("boundary-adjacent held k+m", x, fixed_designs(x, m, 1), k=1, m=m)
    add("nonrepresentable lower bound", sample(1), {"kind": "out_of_range"},
        k=2**52, m=2**52+1)
    for k, m in [(CAP, None), (None, CAP)]:
        add("nonrepresentable lower bound", sample(0, 1), {"kind": "out_of_range"},
            k=k, m=m)
    add("nonrepresentable lower bound", sample(0, CAP), {"kind": "out_of_range"})
    add("sentinel-only second winner", sample(1),
        {"kind": "sentinel_tie", "winners": [(2**52, CAP, 2), (2**52, CAP+1, 2)]},
        k=2, m=2**52)
    for hi in [100001, CAP//2]:
        x = sample(hi-1, hi)
        population = 2*hi
        winners = [(hi, population, population-1), (population-1, population, hi)]
        add("near-cap or large saturation", x, {"kind": "finite", "height": F(1, 4),
                                                 "winners": winners})
        add("near-cap or large saturation", x, {"kind": "finite", "height": F(1, 4),
                                                 "winners": [winners[0]]}, k=population-1)
    return cases


def assess(x, k, N, m, ref, fit):
    kind = ref["kind"]
    actual = fit["kind"]
    certified = fit["certified"]
    problems = []
    log_error = None
    if kind == "open":
        return problems, log_error
    if kind in ("binom", "pois", "pointmass"):
        model = {"binom": BINOM, "pois": POIS, "pointmass": ATOM}[kind]
        if certified and (actual != LIMIT or fit["model"] != model
                          or kind == "binom" and fit["tie"] != ref["size"]):
            problems.append("incorrect certified escape or finite estimate")
        if actual == LIMIT and kind != "pointmass":
            if kind == "binom":
                exact_log = logarithm(face(x, ref["size"]))
            else:
                _, a, mu, _ = moments(x)
                exact_log = a*logarithm(mu)-a-logarithm(F(prod(factorial(v)**f for v, f in x)))
            if isfinite(fit["lower"]) and isfinite(fit["upper"]) and not (
                    Decimal.from_float(fit["lower"]) <= exact_log <= Decimal.from_float(fit["upper"])):
                problems.append("reported face interval misses exact height")
        return problems, log_error
    if kind in ("infeasible", "out_of_range"):
        if actual == ESTIMATE:
            problems.append("estimate outside feasible or representable domain")
        elif kind == "out_of_range" and fit["status"] != 10:
            problems.append("representability reported as another stop")
        return problems, log_error
    if kind == "sentinel_tie":
        if certified or fit.get("point") != ref["winners"][0] or fit["tie"] != CAP+1:
            problems.append("unrepresentable co-winner was mishandled")
        return problems, log_error
    if kind == "flat":
        if actual != ESTIMATE or not certified:
            problems.append("flat solution missed")
        return problems, log_error
    if kind == "binary":
        if actual != ESTIMATE or not certified or not fit["known"] or fit["unique"]:
            problems.append("binary maximizing set or multiplicity missing")
        here = {r[1] for r in fit["relations"] if r[0] == 2 and r[2] == 1
                and r[3]*ref["d"] == r[4]*ref["a"]
                and r[5+2*(2-r[1]):7+2*(2-r[1])] == (1, 1)}
        if here != ({ref["which"]} if "which" in ref else {0, 2}):
            problems.append("binary relation content")
        return problems, log_error
    if actual != ESTIMATE:
        if certified:
            problems.append("certified stop with an attained optimum")
        return problems, log_error
    winners = set(ref["winners"])
    if certified:
        if fit["point"] not in winners:
            problems.append("wrong certified urn")
        if not fit["known"] or fit["unique"] != (len(winners) == 1):
            problems.append("incorrect certified cardinality")
        if len(winners) != 1 and set(fit["points"]) != winners:
            # Constants can use a typed box, then the maximizing set is not
            # compared by its printed finite representative points.
            if not fit["boxes"]:
                problems.append("wrong certified maximizing set")
    if not certified and fit["point"] not in winners:
        problems.append("exploratory grid selects a nonmaximizer")
    if fit["loglik"] > 0:
        problems.append("positive reported log likelihood")
    if fit["point"] in winners and isfinite(fit["loglik"]):
        log_error = abs(Decimal.from_float(fit["loglik"])-logarithm(ref["height"]))
        if certified and fit["loglik"] == 0 and ref["height"] != 1:
            problems.append("spurious zero retains certification")
    return problems, log_error


def check_fits(executable, cases):
    lines = commands(executable, [fit_command(x, k, N, m) for _, x, k, N, m, _ in cases])
    assert len(lines) == len(cases), (len(lines), len(cases))
    by_group = {}
    findings = []
    fallback = []
    max_errors = {}
    for (name, x, k, N, m, ref), line in zip(cases, lines):
        fit = parse_fit(line)
        counter = by_group.setdefault(name, Counter())
        counter["cases"] += 1
        counter["exact_region"] += ref["kind"] != "open"
        counter["certified_estimate"] += fit["certified"] and fit["kind"] == ESTIMATE
        counter["certified_limit"] += fit["certified"] and fit["kind"] == LIMIT
        counter["uncertified_estimate"] += not fit["certified"] and fit["kind"] == ESTIMATE
        counter["other"] += fit["kind"] not in (ESTIMATE, LIMIT)
        counter["max_finite_winners"] = max(counter["max_finite_winners"], len(ref.get("winners", ())))
        problems, error = assess(x, k, N, m, ref, fit)
        entry = dict(group=name, x=x, k=k, N=N, m=m, reference={a: b for a, b in ref.items()
                                                               if a != "height"}, observed=fit)
        if problems:
            counter["findings"] += 1
            if sum(f["group"] == name for f in findings) < 8:
                findings.append(dict(problems=problems, **entry))
        if error is not None and error > max_errors.get(name, (Decimal(-1),))[0]:
            max_errors[name] = (error, entry)
        if (not fit["certified"] and name in ("equidispersed all-free", "all-free proven region")
                or name in ("boundary-adjacent held k+m", "nonrepresentable lower bound",
                            "sentinel-only second winner")
                or x == sample(0, 0, 0, 5, 5, 5) and name == "all-free proven region"
                or name.startswith("held near-face") and x[0][1] == 10259
                or name.startswith("zero first-order")):
            fallback.append(entry)
    return dict(groups=by_group, findings=findings, selected=fallback,
                max_log_errors={k: {"absolute": float(a), **b} for k, (a, b) in max_errors.items()})


def check_arithmetic(executable):
    rng = random.Random(606)
    floats = [nextafter(0.0, 1.0), float.fromhex("0x1.fffffffffffffp1023"),
              nextafter(1.0, 0.0), 1.0, nextafter(1.0, 2.0)]
    for exponent in [-1074, -1022, -100, -1, 0, 1, 50, 53, 1023]:
        z = 2.0**exponent
        floats.extend(q for q in [nextafter(z, 0.0), z, nextafter(z, float("inf"))] if q)
    for _ in range(4000):
        bits = rng.randrange(1, 0x7ff0000000000000)
        floats.append(struct.unpack(">d", bits.to_bytes(8, "big"))[0])

    ratios = []
    for v in [1, 2, 2**32-1, 2**32, 2**52, CAP-3, CAP, CAP+1]:
        for w in [1, 2, 2**32, 2**52, CAP, CAP+1]:
            ratios.append((v, w))
    for _ in range(3500):
        a = rng.randint(1, CAP+1)
        b = rng.choice((rng.randint(1, CAP+1), a-1, a+1, (a+1)//2, min(2*a, CAP+1)))
        if 1 <= b <= CAP+1:
            ratios.append((a, b))

    factors = [[2**64-1]*100, [2**53-1]*100, [2**32-1]*100,
               [1, 2, 2**32, 2**53, 2**64-1]]
    for _ in range(350):
        factors.append([rng.choice((rng.randint(1, 2**64-1), 2**32-1, 2**32,
                                    2**32+1, 2**53-1, 2**53, 1))
                        for _ in range(rng.randint(1, 40))])
    tables = [
        ([(2, 3, 1), (8, 1, -1)], 0),
        ([(CAP, CAP, 1), (CAP, CAP, -1)], 0),
        ([(CAP, CAP, 1), (CAP-1, CAP, -1)], 1),
        ([(CAP-1, CAP, 1), (CAP, CAP, -1)], -1),
        ([(0, 1, 1)], 2),
        ([(2, CAP+1, 1)], 2),
        ([(2, CAP, 1)]*1025, 2),
        ([(2, 10000000, 1), (3, 1, -1)], 2),
    ]
    for _ in range(200):
        table = [(rng.randint(1, 320), rng.randint(0, 15), rng.choice((-1, 1)))
                 for _ in range(rng.randint(1, 12))]
        a = prod(b**p for b, p, sign in table if sign > 0)
        b = prod(b**p for b, p, sign in table if sign < 0)
        tables.append((table, (a > b) - (a < b)))

    lines = [f"log {v.hex()}" for v in floats]
    lines += [f"ratio {a} {b}" for a, b in ratios]
    lines += ["product "+str(len(xs))+" "+" ".join(map(str, xs)) for xs in factors]
    lines += ["sign "+str(len(t))+" "+" ".join(f"{a} {b} {c}" for a, b, c in t) for t, _ in tables]
    out = iter(commands(executable, lines))
    worst = Decimal(0)
    for exact in [Decimal.from_float(v).ln() for v in floats] + [
            (Decimal(a)/Decimal(b)).ln() for a, b in ratios]:
        lo, hi = map(float, next(out).split())
        lo, hi = Decimal.from_float(lo), Decimal.from_float(hi)
        assert lo <= exact <= hi, (lo, exact, hi)
        if hi > lo:
            worst = max(worst, abs((lo+hi)/2-exact)/((hi-lo)/2))
    for xs in factors:
        ds = list(map(int, next(out).split()))
        got = sum(d << (32*j) for j, d in enumerate(ds))
        assert got == prod(xs) and ds[-1] > 0, (xs, ds)
    for table, sign in tables:
        got, work = map(int, next(out).split())
        assert got == sign, (table[:15], got, sign, work)
    assert next(out, None) is None
    return dict(log_points=len(floats), log_ratios=len(ratios), max_fraction_of_half_width=float(worst),
                limb_products=len(factors), sign_tables=len(tables))


def check_bounds(executable):
    rng = random.Random(605)
    cases = [
        (sample(0, 1), 1, 6, 3, 1),
        (sample(0, 1, 1, 2), 2, 12, 6, 2),
        (sample(2, 3), 3, 6, 5, 3),
        (sample(6, 7), 7, 10, 8, 7),
        (sample(0, 2), 2, 17, 8, 2),
    ]
    for _ in range(950):
        N = rng.randrange(3, 70)
        m, s = sorted([rng.randrange(2, N+1), rng.randrange(2, N+1)], reverse=True)
        x = sample(*[rng.randint(max(0, m+s-N), s) for _ in range(rng.randrange(2, 9))])
        if len(x) > 1:
            cases.append((x, s, N, m, s))
    for N in [37, 100, 10000, CAP]:
        for m in [N//2, (N+1)//2]:
            cases.append((sample(0, 2, 2, 2), 3, N, m, 3))
            cases.append((sample(0, 0, 1, 1, 1), 2, N, m, 2))
    commands_in = [f"bounds {s} {N} {m} {k} {encode(x)}" for x, s, N, m, k in cases]
    out = commands(executable, commands_in)
    assert len(out) == len(cases)
    max_tail_error = Decimal("-Infinity")
    complements = 0
    equality = 0
    strict_face_tails = 0
    for (x, s, N, m, k), line in zip(cases, out):
        blo, bhi, ulo, uhi, clo, chi, D, cutoff, sign = [float(w) for w in line.split()]
        diagonal_factorial = prod(factorial(v)**f for v, f in x)
        b = face(x, s)
        urn = height(x, N, m, k)
        B = logarithm(b*diagonal_factorial)
        L = logarithm(urn*diagonal_factorial)
        C, square = first_and_square(x, s)
        assert Decimal.from_float(blo) <= B <= Decimal.from_float(bhi), (x, s, B, line)
        assert Decimal.from_float(ulo) <= L <= Decimal.from_float(uhi), (x, N, m, k, L, line)
        assert F(clo) <= C <= F(chi) and F(D) >= square, (x, s, C, square, line)
        assert sign == (urn > b) - (urn < b), (x, s, N, m, k, line)
        c = corner_cutoff(x)
        if cutoff:
            assert c is not None and cutoff >= c
        if N>s:
            correction = C/N + square/F(N*(N-s+1))
            excess = L-B-Decimal(correction.numerator)/Decimal(correction.denominator)
            assert excess <= Decimal("1e-75"), (x, N, m, k, excess)
            max_tail_error = max(max_tail_error, excess)
            N0 = max(s+1, N//2)
            slope = C + square/(N0-s+1)
            tail = max(F(0), slope)/N0
            assert L <= B+Decimal(tail.numerator)/tail.denominator+Decimal("1e-75")
            if slope < 0:
                assert urn < b
                strict_face_tails += 1
        complements += k>N-k
        equality += urn == b
    return dict(heights_and_comparisons=len(cases), complemented=complements,
                equal_face_and_urn_comparisons=equality, strict_face_tails=strict_face_tails,
                largest_log_tail_excess=float(max_tail_error))


def verify_corners(executable):
    x_cases = [sample(0, 2), sample(0, 3, 3), sample(0, 0, 3), sample(0, 0, 0, 5, 5, 5),
               sample(0, 0, 0, 4, 4), sample(0, 0, 1, 4)]
    thresholds = list(map(int, commands(executable, [f"corner {encode(x)}" for x in x_cases])))
    qchecks = []
    for x, T in zip(x_cases, thresholds):
        n, a, mu, delta = moments(x)
        Qlo, _ = pois_bracket(x)
        Q = a*logarithm(mu)-a-logarithm(F(prod(factorial(v)**f for v, f in x)))
        Obs = [(F(v), f) for v, f in x]
        f2 = sum(f*v*(v-1) for v, f in Obs)/n
        f3 = sum(f*v*(v-1)*(v-2) for v, f in Obs)/n
        M = x[-1][0]
        worst_rate = worst_large = worst_expansion = Decimal("-Infinity")
        tests = 0
        for s in sorted({8*M, max(8*M, T), max(8*M, T, 53), max(8*M, T, 97)}):
            b = face(x, s)
            assert logarithm(b) <= Q + a*logarithm(F(s, s-M))
            assert b < Qlo
            for m in [s, 2*s, 5*s]:
                for rate in [mu/2, mu, mu*2, mu*4, mu*5]:
                    N = int(F(m*s)/rate)
                    if N < m+s-x[0][0]:
                        continue
                    urn = height(x, N, m, s)
                    L = logarithm(urn)
                    r = F(m*s, N)
                    r_mu = r/mu
                    u, v = F(1, s), F(1, m)
                    w = u+v
                    light = a*logarithm(r_mu)
                    envelope = (light + a*logarithm(F(8, 7))
                                + n*(Decimal(mu.numerator)/mu.denominator
                                     - Decimal((r*F(49, 64)).numerator)/(r*F(49, 64)).denominator))
                    assert L-Q <= envelope
                    if r >= 4*mu:
                        assert envelope < 0
                        worst_rate = max(worst_rate, (L-Q)/a)
                    envelope_large = Q + 3*a*logarithm(F(s, s-M))
                    assert L <= envelope_large
                    worst_large = max(worst_large, L-envelope_large)
                    if r*w <= F(1, 2):
                        J = (r*r*u*v/2-r**3*((u*u+v*v)/3+u*v/2)
                             -(u*u+v*v)*(f3/6+f2/4)-r*u*v*(f2/2+mu)+mu*r*r*w*w/2)
                        right = (-w*((r-mu)**2+delta)/2 + J + (F(1, 2)+mu)*r**3*w**3)*n
                        pois_r = Q+light-n*Decimal((r-mu).numerator)/(r-mu).denominator
                        out = L-pois_r-Decimal(right.numerator)/right.denominator
                        assert out <= 0
                        worst_expansion = max(worst_expansion, out)
                    if T and s >= T:
                        assert urn < Qlo and L < Q
                    tests += 1
        qchecks.append(dict(x=x, mu=str(mu), delta=str(delta), code_threshold=T,
                            exact_positive_delta_threshold=corner_cutoff(x), checked_urns=tests,
                            largest_rate_log_excess=float(worst_rate),
                            largest_design_excess=float(worst_large),
                            largest_expansion_excess=float(worst_expansion)))
    return qchecks


def check_refuted_fallback(probe):
    fixtures = [sample(0, 16), sample(0, 0, 0, 0, 1, 2, 2)]
    lines = commands(probe, [cmd for x in fixtures for cmd in (f"trace {encode(x)}", fit_command(x))])
    evidence = []
    for x, trace, row in zip(fixtures, lines[::2], lines[1::2]):
        chosen_size, corner, first_unfinished, comparison, work = map(int, trace.split())
        fit = parse_fit(row)
        m, N, k = fit["point"]
        qlo, _ = pois_bracket(x)
        exact_urn = height(x, N, m, k)
        assert exact_urn < qlo
        assert x[-1][0] <= chosen_size < first_unfinished < corner
        assert comparison == -1 and work == 10_000_000 and not fit["certified"]
        evidence.append(dict(x=x, chosen_size=chosen_size, corner=corner,
                             first_unfinished=first_unfinished, best_at_chosen_size_vs_poisson=comparison,
                             certificate_work=work, observed=fit,
                             lower_log_gap=float(logarithm(qlo/exact_urn))))
    return evidence


def check_sets(executable):
    j = CAP//4
    lines = [f"member {p} {N} {q} 2 0 1 1 3" for p, N, q in
             [(1, 4*j, 3*j), (3*j, 4*j, 1), (1, 4*j+1, 3*j), (1, 4*j, 3*j+1),
              (1, 4*(j+1), 3*(j+1)), (1, 4*j, 3*j-1)]]
    rows = commands(executable, ["capacity", *lines])
    measurements = [list(map(int, row.split())) for row in rows[:5]]
    assert measurements == [[6, 0, 1], [7, 0, 1], [12, 0, 1], [13, 1, 0], [0, 0]]
    members = list(map(int, rows[5:]))
    assert members == [1, 1, 0, 0, 0, 0]
    return dict(capacity=measurements, near_cap_membership=members)


def check_roots():
    possible = set()
    checked = 0
    for s in range(1, 8):
        for obs in combinations_with_replacement(range(s+1), 4):
            if obs[0] == obs[-1]:
                continue
            p = F(sum(obs), len(obs)*s)
            for b in [F(t, d) for t, d in product(range(-5, 6), range(1, 5))]:
                denom = Counter(range(s))
                denom = Counter({j: len(obs) for j in denom})
                numer = Counter((F(j)-b)/p for x in obs for j in range(x))
                numer.update((F(j)+b)/(1-p) for x in obs for j in range(s-x))
                if denom == numer:
                    possible.add((s, b))
                checked += 1
    assert possible == {(1, F(0))}
    return checked


def main():
    arg = argparse.ArgumentParser()
    arg.add_argument("recordings", type=Path, nargs="*")
    arg.add_argument("--commands", type=Path)
    arg.add_argument("--output", type=Path)
    arg.add_argument("--only", choices=["fits", "arithmetic", "all"], default="all")
    cfg = arg.parse_args()
    if bool(cfg.commands) == bool(cfg.recordings) or (cfg.recordings and not cfg.output):
        arg.error("supply --commands, or recordings with --output")
    with localcontext() as ctx:
        ctx.prec = 95
        cases = fit_cases() if cfg.only != "arithmetic" else []
        checks = [] if cfg.only == "fits" else [
            ("arithmetic", check_arithmetic), ("bounds", check_bounds),
            ("corners", verify_corners), ("sets", check_sets),
            ("refuted_fallback_trace", check_refuted_fallback)]
        if cases:
            checks.append(("fits", lambda probe: check_fits(probe, cases)))
        if cfg.commands:
            lines = []
            for _, check in checks:
                try:
                    check(lines)
                except RecordCommands:
                    pass
            cfg.commands.write_text("\n".join(lines)+"\n")
            print(f"wrote {len(lines)} probe commands", flush=True)
            return
        result = {"root_multisets": check_roots()}
        for recording in cfg.recordings:
            print(f"checking {recording}", flush=True)
            probe = iter(recording.read_text().splitlines())
            result[recording.stem] = {name: check(probe) for name, check in checks}
            assert next(probe, None) is None
    # JSON null is used for absent or nonfinite fields from the probe.
    def clean(value):
        if isinstance(value, float) and not isfinite(value):
            return None
        if isinstance(value, dict):
            return {key: clean(item) for key, item in value.items()}
        if isinstance(value, (list, tuple)):
            return [clean(item) for item in value]
        return value
    cfg.output.write_text(json.dumps(clean(result), indent=2, allow_nan=False) + "\n")
    print("all review checks completed", flush=True)


if __name__ == "__main__":
    main()
