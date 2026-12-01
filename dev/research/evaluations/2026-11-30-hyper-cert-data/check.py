"""Replay R/C++ certificates against Python integer-combination likelihoods."""
import csv
import io
import json
import math
import random
import subprocess
from collections import Counter
from decimal import Decimal, localcontext
from fractions import Fraction
from pathlib import Path
from time import perf_counter

HERE = Path(__file__).resolve().parent


def height(histogram, m, n, k):
    top, bottom = 1, math.comb(n, k) ** sum(histogram.values())
    for x, count in histogram.items():
        if not 0 <= x <= min(m, k) or k - x > n - m:
            return Fraction(0)
        top *= (math.comb(m, x) * math.comb(n - m, k - x)) ** count
    return Fraction(top, bottom)


def fixed_grid(sample, n):
    high, low = max(sample), min(sample)
    points = ((m, n, k) for m in range(high, n + low - high + 1)
              for k in range(high, n + low - m + 1))
    return compare_grid(sample, points)


def compare_grid(sample, points, best=Fraction(0), winners=None):
    winners = set() if winners is None else winners
    for point in points:
        value = height(sample, *point)
        if value > best:
            best, winners = value, set()
        if value == best:
            winners.add(point)
    return best, winners


def binomial(sample, size):
    n = sum(sample.values())
    p = Fraction(sum(x * count for x, count in sample.items()), n * size)
    return math.prod((math.comb(size, x) * p**x * (1 - p)**(size - x))**count
                     for x, count in sample.items())


def poisson_upper(sample):
    # e > sum_{j<=24} 1/j!. See HX1Hyper.poisson_bracket.
    n = sum(sample.values())
    total = sum(x * count for x, count in sample.items())
    e_lower = sum(Fraction(1, math.factorial(j)) for j in range(25))
    return ((Fraction(total, n) / e_lower)**total /
            math.prod(math.factorial(x)**count for x, count in sample.items()))


def all_free(sample):
    high, low = max(sample), min(sample)
    n = sum(sample.values())
    total = sum(x * count for x, count in sample.items())
    poisson = poisson_upper(sample)
    # Establish an urn witness before bounding the grid.
    best, winners = compare_grid(sample, ((m, N, k)
        for N in range(2 * high - low, 12)
        for k in range(high, (N + low) // 2 + 1)
        for m in range(k, N - k + low + 1)))
    start = perf_counter()
    sites = 0
    for k in range(high, 100):
        if k > high and poisson * Fraction(k, k - high)**(3 * total) < best:
            return best, winners | {(k, N, m) for m, N, k in winners}, k, sites, perf_counter() - start
        face = binomial(sample, k)
        assert face < best, (sample, k, best, face)
        for N in range(2 * k - low, 8000):
            # Independent upper bound from the without-replacement denominator.
            # The correction decreases in N, so it excludes this population
            # and the whole remaining tail. Both probabilities are rational.
            if face * Fraction(N**k, math.prod(range(N - k + 1, N + 1)))**n < best:
                break
            # The separate exact adjacent ratio determines the composition peak.
            lo, hi = k, N - k + low
            while lo < hi:
                t = (lo + hi + 1) // 2
                left = math.prod((t * (N - t + 1 - k + x))**c
                                 for x, c in sample.items())
                right = math.prod(((t - x) * (N - t + 1))**c for x, c in sample.items())
                if left > right:
                    lo = t
                else:
                    hi = t - 1
            # Comparing the following lattice point also captures equality.
            best, winners = compare_grid(sample,
                ((m, N, k) for m in range(lo, min(lo + 1, N - k + low) + 1)), best, winners)
            sites += 1
        else:
            raise AssertionError(("validation population safeguard", sample, k))
    raise AssertionError(("validation size safeguard", sample))


def cases():
    rng = random.Random(606)
    for i in range(24):
        n = rng.randrange(7, 17)
        m, k = rng.randrange(3, n - 1), rng.randrange(3, n - 1)
        urn = [1] * m + [0] * (n - m)
        sample = Counter(sum(rng.sample(urn, k)) for _ in range(7))
        if len(sample) == 1:
            sample.update([max(0, m + k - n), min(m, k)])
        yield f"held-{i:02}", sample, {"N": n}, "held"
    for i, (sample, m, k) in enumerate([
        (Counter([0, 1]), 2, 2),
        (Counter([5]), 10, 10),
        (Counter([0, 1, 2]), 5, 3),
    ]):
        yield f"population-{i}", sample, {"m": m, "k": k}, "population"
    for z, o in [(3, 1), (3, 2), (4, 1), (4, 3), (5, 2), (5, 3), (5, 4), (7, 2),
                 (7, 3), (7, 4), (7, 5), (7, 6)]:
        yield f"free-{z}-{o}", Counter({1: z, 2: o}), {}, "free"
    for sample, held, reference in [
        (Counter({0: 1, 1: 1}), {}, "binary"),
        (Counter({0: 1, 1: 3}), {}, "binary"),
        (Counter({0: 1, 1: 100000}), {}, "binary"),
        (Counter({100000: 1, 100001: 1}), {}, "large"),
        (Counter({0: 1, 1: 1}), {"k": 100001}, "held-large"),
        (Counter({0: 1, 1: 2, 2: 1}), {}, "binom"),
        (Counter({0: 3, 5: 3}), {}, "pois"),
        (Counter({0: 3, 5: 3}), {"k": 5}, "held-binom"),
        (Counter({0: 1, 100001: 1}), {}, "fallback"),
        (Counter({0: 1, 2: 3}), {"k": 3, "N": 1999999999999}, "near-tie"),
        (Counter({0: 10259, 1: 20598, 2: 10259}), {"k": 2}, "near-face"),
    ]:
        yield reference + "-" + str(sum(sample.values())), sample, held, reference


def run():
    batch = list(cases())
    request = io.StringIO()
    writer = csv.writer(request, delimiter="\t")
    writer.writerow(["id", "values", "counts", "k", "N", "m"])
    for name, sample, held, _ in batch:
        writer.writerow([name, ",".join(map(str, sample)), ",".join(map(str, sample.values())),
                         *(held.get(key, "-") for key in ("k", "N", "m"))])
    probe = subprocess.run(["Rscript", str(HERE / "probe.R")], input=request.getvalue(),
                           text=True, capture_output=True)
    if probe.returncode:
        raise RuntimeError(probe.stderr)
    result = []
    for row, (name, sample, held, reference) in zip(probe.stdout.splitlines(), batch, strict=True):
        identifier, kind, certified, m, N, k, loglik, model, work, points, seconds = row.split("\t")
        assert identifier == name, row
        estimate = kind == "estimate"
        point = tuple(int(float(v)) for v in (m, N, k)) if estimate else None
        observed = {tuple(int(float(v)) for v in p.split(",")) for p in points.split(";")} if points != "-" else {point}
        assert (certified == "TRUE") == (reference != "fallback"), (name, row)
        details = dict(id=name, histogram=sample, held=held, outcome=kind, certified=certified == "TRUE",
                       point=point, loglik=float(loglik), model=model, work=int(work) if work != "-" else None,
                       mean_probe_ms=round(float(seconds) * 1000, 3))
        if reference in ("held", "free", "population"):
            if reference == "held":
                expected, winners = fixed_grid(sample, held["N"])
            elif reference == "population":
                m, k = held["m"], held["k"]
                mu = Fraction(sum(x*c for x, c in sample.items()), sum(sample.values()))
                lo = m + k - min(sample)
                # Every adjacent step beyond k(m+k)/mu is strictly negative.
                end = math.floor(Fraction(k * (m + k), 1) / mu) + 2
                expected, winners = compare_grid(sample, ((m, n, k) for n in range(lo, end)))
            else:
                expected, winners, cutoff, count, elapsed = all_free(sample)
                details.update(excluded_designs_from=cutoff, exact_profiles=count,
                               oracle_seconds=round(elapsed, 3))
            assert observed == winners and point == min(winners), (name, observed, winners)
            details["winners"] = sorted(winners)
            assert math.isclose(float(loglik), math.log(expected), rel_tol=1e-10, abs_tol=1e-11)
        elif reference == "near-tie":
            t = 10**12
            assert point == (t - 1, 2*t - 1, 3)
            assert height(sample, *point) > height(sample, t, 2*t - 1, 3)
        elif reference == "near-face":
            # Odd N is dominated by N+1, which has the same p1 and
            # larger p0*p2. At even N the maximizer is the midpoint.
            n = sum(sample.values())
            r = Fraction(sample[1] - 2*sample[0], n)
            assert Fraction(1, 515) < r < Fraction(1, 513)
            assert point == (257, 514, 2)
            assert height(sample, *point) > height(sample, 258, 516, 2)
            with localcontext() as ctx:
                ctx.prec = 60
                y = Decimal(1) / 257
                gain = 2*sample[0]*(1 - y).ln() + sample[1]*(1 + y).ln()
                face = -(4*sample[0] + sample[1])*Decimal(2).ln()
                margin = Decimal("1e-9")*(1 - face)
                assert 0 < gain < margin
                details.update(explored_gain=float(gain), former_margin=float(margin))
        elif reference == "binary":
            assert point == (1, sum(sample.values()), sample[1])
        elif reference == "large":
            assert observed == {(100001, 200002, 200001), (200001, 200002, 100001)}
        elif reference == "held-large":
            assert point == (1, 200002, 100001)
        elif reference in ("binom", "held-binom"):
            assert kind == "limit" and model == "binom", row
            size = max(sample)
            assert math.isclose(float(loglik), math.log(binomial(sample, size)), rel_tol=1e-12)
        elif reference == "pois":
            assert kind == "limit" and model == "pois", row
            assert Fraction(1, 10**20) > abs(Fraction.from_float(math.exp(float(loglik))) - poisson_upper(sample))
        result.append(details)
    (HERE / "replay.json").write_text(json.dumps(result, indent=2) + "\n")
    print(f"Validated {len(result)} fits, including exact full held grids and independently bounded all-free profiles.")


if __name__ == "__main__":
    run()
