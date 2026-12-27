"""Compare complete native winner sets against falling-factorial likelihoods."""
import argparse
from collections import Counter
from fractions import Fraction
from itertools import combinations_with_replacement
from math import comb, perm
from pathlib import Path
import random
import subprocess


def likelihood(f, xs, m, n, k):
    ans = Fraction(1)
    if k == 0:
        return int(max(xs) == 0)
    for x in xs:
        if f == "H":
            if x > k:
                return 0
            ans *= Fraction(comb(k, x)*perm(m, x)*perm(n-m, k-x), perm(n, k))
        else:
            if x < k or x > n:
                return 0
            ans *= Fraction(comb(x-1, k-1)*perm(m, k)*perm(n-m, x-k), perm(n, x))
    return ans


def reference(f, m, n, k, xs):
    if not xs or min(xs) < 0 or any(a is not None and a < 0 for a in (m, n, k)):
        return "invalid", []
    if n is None and not max(xs):
        if f == "N" and k:
            return "invalid", []
        if f == "H" and k and m:
            return "unattained", []
        return "ray", [(m, max(m, k or 0), k or 0)]
    if n is None and m >= 2**27 and len(xs) == 1:
        # Single-observation ratio changes sign at this exact integer.
        numerator, denominator = (m*k, xs[0]) if f == "H" else (m*xs[0], k)
        t, remainder = divmod(numerator, denominator)
        assert remainder == 0
        if t >= 2**63:
            return "overflow", []
        return "multiple", [(m, t-1, k), (m, t, k)]
    best, winners = 0, []
    # Seeded free-population cases have m, k, x <= 5 and at most four
    # observations. Scan through 220, beyond the largest tail cutoff of 200.
    for N in ([n] if n is not None else range(221)):
        for M in range(N+1) if m is None else [m]:
            if M > N:
                continue
            top = N if f == "H" else M
            for K in range(top+1) if k is None else [k]:
                if K > top:
                    continue
                p = likelihood(f, xs, M, N, K)
                if p > best:
                    winners, best = [], p
                if p and p == best:
                    winners.append((M, N, K))
    return ("invalid" if not winners else "unique" if len(winners) == 1 else "multiple",
            sorted(winners))


def cases(campaign):
    if campaign:
        rng = random.Random(9004)
        for f in ("H", "N"):
            for n in range(6):
                for xs in combinations_with_replacement(range(n+1), 2):
                    yield f, None, n, None, xs
                    yield f, rng.randrange(n+1), n, None, xs
                    yield f, None, n, rng.randrange(n+1), xs
            for _ in range(90):
                xs = [rng.randrange(6) for _ in range(rng.randint(1, 4))]
                k = None if f == "N" and rng.randrange(2) else rng.randrange(6)
                yield f, rng.randrange(6), None, k, xs
        return
    for f in ("H", "N"):
        for xs in ([], [-1], [0], [1], [0, 1], [1, 2], [1, 1, 3], [2, 4], [4]):
            yield f, None, 4, None, xs
        yield f, 2, 4, None, [1, 2]
        yield f, None, 4, 1, [1]
        for xs in ([0], [1, 2], [0, 2], [1, 3]):
            yield f, 3, None, 2, xs
        yield f, 3, None, 0, [0]
        yield f, None, 0, None, [0]
    for big in (2**27, 2**32):
        yield "H", big, None, big, [1]
        yield "N", big, None, 1, [big]
    yield "N", 3, None, None, [3, 5]  # tie across different stopping counts
    yield "N", 4, None, None, [2, 4]
    yield "N", 4, None, None, [0]
    yield "H", 1, None, 1, [0, 1, 0, 1]


def request(row):
    f, m, n, k, xs = row
    return " ".join(str(x) if x is not None else "*" for x in [f, m, n, k, *xs])


def guards(row, winners):
    f, m, n, k, xs = row
    def opt(x):
        return "none" if x is None else f"(some {x})"
    pairs = [(a, b) for a, _, b in winners]
    pred = f"Accept {str(f=='N').lower()} {n} {opt(m)} {opt(k)} !{list(xs)} {pairs[0]}"
    yield f"#guard decide ({pred} {pairs})"
    yield f"#guard !decide ({pred} {pairs[:-1]})"
    yield f"#guard !decide ({pred} {pairs+[(n+1, 0)]})"


def population_guards(row, winners):
    f, m, _, k, xs = row
    assert all(a == m and (k is None or b == k) for a, _, b in winners)
    if k is None:
        # Propose a conditional population for every allowed stop. Lean
        # checks each proposal by adjacent ratios before comparing heights.
        bs = [0]*(m+1)
        for r in range(1, min(m, min(xs))+1):
            _, ws = reference("N", m, None, r, xs)
            bs[r] = ws[0][1]-m
        ps = [(n, r) for _, n, r in winners]
        def pred(witness):
            return f"Joint {m} !{list(xs)} !{witness} {ps[0]}"
        good = pred(bs)
        bs[1] += 1
        bad = pred(bs)
        extra = (m, 0)
    else:
        ps = [n for _, n, _ in winners]
        def pred(start):
            name = "Hyper" if f == "H" else "Negative"
            return f"{name} {m} {k} !{list(xs)} {start}"
        start = ps[0] if f == "H" else ps[0]-m
        good, bad = pred(start), pred(start+1)
        extra = ps[-1]+1
    yield f"#guard decide ({good} {ps})"
    yield f"#guard !decide ({good} {ps[:-1]})"
    yield f"#guard !decide ({good} {ps+[extra]})"
    yield f"#guard !decide ({bad} {ps})"
    if k is not None:
        yield f"#guard !decide ({bad} {[v+1 for v in ps]})"
    elif len(ps) > 1:
        yield f"#guard !decide ({good} {ps[1:]})"


def zero_guards(row, winners):
    f, m, _, k, xs = row
    if f == "H":
        pred = f"ZeroHyper {m} {k} !{list(xs)}"
        if winners:
            (a, n, b), = winners
            assert (a, b) == (m, k)
            yield f"#guard decide ({pred} (some {n}))"
            yield f"#guard !decide ({pred} (some {n+1}))"
            yield f"#guard !decide ({pred} none)"
        else:
            yield f"#guard decide ({pred} none)"
            yield f"#guard !decide ({pred} (some {m+k}))"
    else:
        (a, n, b), = winners
        assert a == m and k in (None, 0)
        pred = f"ZeroNegative {m} !{list(xs)}"
        yield f"#guard decide ({pred} ({n}, {b}))"
        yield f"#guard !decide ({pred} ({n+1}, {b}))"
        yield f"#guard !decide ({pred} ({n}, 1))"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    parser.add_argument("--lean", action="store_true")
    args = parser.parse_args()
    rows = list(cases(args.campaign))
    budget = ["H * 81 * 2", "N 256 * * 256", "H 200 * 200"+" 1"*129]
    data = "\n".join(list(map(request, rows))+budget)+"\n"
    lines = subprocess.check_output([args.exe.resolve()], text=True, input=data).splitlines()
    assert lines[-len(budget):] == ["deferred"]*len(budget)
    checks = ["import UnivariateML.Family.UrnPopulationCheck", "open UnivariateML.Urn.Check"]
    for row, line in zip(rows, lines[:-len(budget)], strict=True):
        status, *items = line.split()
        winners = sorted(tuple(map(int, t.split(","))) for t in items)
        assert (status, winners) == reference(*row), (row, line, reference(*row))
        if args.lean and row[2] is not None and winners:
            checks.extend(guards(row, winners))
        elif args.lean and status in ("unique", "multiple"):
            checks.extend(population_guards(row, winners))
        elif args.lean and status in ("ray", "unattained"):
            checks.extend(zero_guards(row, winners))
    print(len(lines), Counter(line.split()[0] for line in lines))
    if args.lean:
        src = "\n".join(checks)+"\n"
        subprocess.run(["lean", "--stdin"], input=src, text=True, check=True,
                       cwd=Path(__file__).resolve().parents[3]/"lean")
        print("Lean:", src.count("#guard decide"), "accepted,", src.count("#guard !"), "rejected")
