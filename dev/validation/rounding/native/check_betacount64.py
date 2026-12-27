"""Compare count pilots against direct masses, rational cuts and mpmath roots."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import math
from pathlib import Path
import random
import subprocess
import sys

from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import OVERFLOW, bits, cell, decode

TOP, TINY = sys.float_info.max, math.ulp(0.)


def cases(campaign):
    if campaign:
        rng = random.Random(904)
        for _ in range(40):
            n = rng.randrange(2, 14)
            a, b = (rng.choice([.5, 1., 2., 3.]) for _ in range(2))
            xs = [rng.randrange(n+1) for _ in range(rng.randrange(1, 9))]
            yield "joint", n, 0, xs
            yield "joint", n, 0, [0, n, 1, n-1, 0, n]+xs
            for mode in ("alpha", "beta"):
                yield mode, n, rng.uniform(.2, 4.), xs
            yield "size", a, b, xs
            for mode in ("nalpha", "nbeta", "nsize"):
                yield mode, rng.uniform(.1, 4.), rng.uniform(.1, 4.), xs
        return
    for n, xs in [(0,[0]), (1,[1]), (1,[0,1]), (3,[0,3]), (3,[1,1]), (4,[1,3]),
                  (4,[0,1,3,4]), (8,[0,1,2,6,8]), (2,[0,1,1,2]), (3,[4]),
                  (2,[]), (4,[-1]), (513,[0,1,513])]:
        yield "joint", n, 0, xs
    for mode in ("alpha", "beta"):
        for n, v, xs in [(1,TINY,[0,0,1]), (1,TINY,[0,0,1,1,1]),
                         (1,TOP,[0,1,1]), (1,math.nextafter(1.,2.),[0,0,1,1,1]),
                         (3,2.,[0,1,2,3]), (0,1.,[0]), (7,2.,[0]), (7,2.,[7]),
                         (2,0.,[1]), (2,math.nan,[1]), (2,1.,[3])]:
            yield mode, n, v, xs
    for a, b, xs in [(2.,4.,[0,2,3]), (1.5,6.,[5,0,3]), (.25,.25,[0,3]),
                     (1.,math.nextafter(2.,0.),[1]), (1.,math.nextafter(2.,3.),[1]),
                     (1.,2.,[1]), (1.,3.,[1]), (2.,.25,[0,2]), (1.,2.,[0]),
                     (0.,2.,[1]), (1.,1.,[-1]), (1.,1.,[2**63-1]), (1.,1e6,[1]), (1.,1e6,[0,1]), (1.,2.**63,[1]), (1.,2.**64,[1])]:
        yield "size", a, b, xs
    for mode in ("nalpha", "nbeta", "nsize"):
        for a, b, xs in [(1.,1.,[1]), (2.,3.,[0,1,4]), (.75,1.25,[0,8,18]),
                         (2.,1.,[2**63-1]), (1.,1.,[0]), (1.,1.,[]),
                         (1.,1.,[-1]), (math.inf,2.,[0,2]), (1.,0.,[1])]:
            yield mode, a, b, xs


def request(mode, a, b, xs):
    first = bits(a) if mode in ("size", "nalpha", "nbeta", "nsize") else str(a)
    return " ".join([mode, first, bits(b), *map(str, xs)])


def real(q):
    return mp.mpf(q.numerator)/q.denominator


def size_reference(a, b, xs):
    # Direct beta-binomial masses, including their combinatorial factors.
    if b == 1:
        return [max(xs)]
    if b == 1e6:
        return [999999, 1000000] if xs == [1] else []
    a, b = Q(a), Q(b)
    def rising(x, k):
        return math.prod(x+j for j in range(k))
    hi = max(xs)
    values = {}
    for n in range(hi, 2+math.ceil(hi*(a+b)/a)):
        den = rising(a+b, n)
        values[n] = math.prod(math.comb(n,x)*rising(a,x)*rising(b,n-x)/den for x in xs)
    return [n for n, v in values.items() if v == max(values.values())]


def joint(n, xs, words):
    if n == 0 or (n == 1 and min(xs) < max(xs)):
        return "multiple"
    m = len(xs)
    p = Q(sum(xs), m*n)
    var = sum((x-n*p)**2 for x in xs)/m
    if var <= n*p*(1-p) or not any(0 < x < n for x in xs):
        return "unattained"
    if n > 512:
        return "deferred"
    # Start at the moment estimate, without using the native candidate.
    rho = (var/(n*p*(1-p))-1)/(n-1)
    a, b = real(p*(1/rho-1)), real((1-p)*(1/rho-1))
    def equations(u, v):
        s, t = mp.exp(u), mp.exp(v)
        z = m*(mp.digamma(s+t+n)-mp.digamma(s+t))
        return (mp.fsum(mp.digamma(s+x) for x in xs)-m*mp.digamma(s)-z,
                mp.fsum(mp.digamma(t+n-x) for x in xs)-m*mp.digamma(t)-z)
    u, v = mp.findroot(equations, (mp.log(a), mp.log(b)), maxsteps=80, tol=mp.mpf(2)**-180)
    for w, target in zip(words, (mp.exp(u), mp.exp(v)), strict=True):
        c = cell(decode(w))
        assert real(c.lower) < target < real(c.upper), (w, target)
    return "certified"


def check(row, line):
    mode, a, b, xs = row
    status, *words = line.split()
    if mode != "size":
        domain = int(words.pop())
        assert domain == (bool(words) and all(decode(w)>0 for w in words))
    assert bool(words) == (status == "certified" or (mode == "size" and status == "multiple"))
    bounded = mode in ("alpha", "beta", "joint")
    if (not xs or min(xs)<0 or (bounded and max(xs)>a) or
            (not bounded and not (math.isfinite(a) and a>0)) or
            (mode != "joint" and not (math.isfinite(b) and b>0))):
        return "invalid"
    if mode == "size":
        if a == 1 and xs == [1] and b in (2.**63, 2.**64):
            return "overflow"
        ref = size_reference(a, b, xs)
        assert list(map(int, words)) == ref
        return "deferred" if not ref else "multiple" if len(ref)>1 else "certified"
    if mode == "joint":
        return joint(a, xs, words)
    if bounded:
        if not a:
            return "multiple"
        if min(xs)==max(xs) and xs[0] in (0,a):
            return "unattained"
        data = xs if mode=="alpha" else [a-x for x in xs]
        def sign(c):
            if c <= 0:
                return 1
            return (sum(1/(c+j) for x in data for j in range(x)) -
                    len(xs)*sum(1/(c+Q(b)+j) for j in range(a)))
        if sign(OVERFLOW) >= 0:
            return "overflow"
    else:
        if max(xs)==0:
            return "unattained"
        def sign(c):
            # Differentiate the original log masses instead of using increments.
            def loglik(t):
                r, u, v = {"nsize": (t,a,b), "nalpha": (a,t,b), "nbeta": (a,b,t)}[mode]
                r, u, v = map(mp.mpf, (r,u,v))
                return mp.fsum(mp.loggamma(r+x)-mp.loggamma(r)+mp.loggamma(u+r)
                               +mp.loggamma(v+x)-mp.loggamma(u+r+v+x)-mp.loggamma(u)
                               -mp.loggamma(v)+mp.loggamma(u+v) for x in xs)
            return mp.diff(loglik, real(c))
    w, = words
    c = cell(decode(w))
    assert c.compare(sign(c.lower), sign(c.upper)), (row, line)
    return "certified"


def size_guards(row, line):
    mode, a, b, xs = row
    status, *words = line.split()
    if mode != "size" or status not in ("certified", "multiple", "overflow"):
        return
    winners = list(map(int, words))
    a, b = Q(a), Q(b)
    if status == "overflow":
        # Supply the mathematical winners beyond the native return type.
        assert min(xs) == max(xs)
        cut = max(xs)*(a+b-1)/a
        winners = [int(cut)-1, int(cut)] if cut.denominator == 1 else [int(cut)]
    # The proposed interval is untrusted. Constant data need at most one step.
    lo = winners[0] if min(xs) == max(xs) else max(xs)
    hi = max(max(xs), math.floor(max(xs)*(a+b-1)/a))

    name = "Overflow" if status == "overflow" else "Accept"
    def predicate(ans, lower=lo, upper=hi):
        return (f"{name} !{xs} ({a} : ℚ) ({b} : ℚ) {lower} {upper} "
                f"{ans[0]} {ans[1:]}")

    yield f"#guard decide ({predicate(winners)})"
    if status != "overflow":
        yield f"#guard !decide ({predicate(winners).replace('Accept', 'Overflow')})"
    yield f"#guard !decide ({predicate(winners + [winners[-1]])})"
    if len(winners) > 1:
        for i in range(len(winners)):
            yield f"#guard !decide ({predicate(winners[:i]+winners[i+1:])})"
        # A shortened search must not be able to hide a tied endpoint.
        yield f"#guard !decide ({predicate(winners[:-1], upper=winners[-1]-1)})"
        yield f"#guard !decide ({predicate(winners[1:], lower=winners[0]+1)})"
    else:
        other = lo if winners[0] != lo else lo+1
        yield f"#guard !decide ({predicate([other])})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    parser.add_argument("--lean", action="store_true")
    args = parser.parse_args()
    rows = list(cases(args.campaign))
    data = "\n".join(request(*row) for row in rows)+"\n"
    results = subprocess.check_output([args.exe.resolve()], input=data, text=True).splitlines()
    with mp.workprec(320):
        for row, line in zip(rows, results, strict=True):
            assert check(row, line) == line.split()[0], (row, line)
    print(len(rows), Counter(line.split()[0] for line in results))
    if args.lean:
        checks = ["import UnivariateML.Family.BBinomTrials", "open UnivariateML.BBinomTrials"]
        for row, line in zip(rows, results, strict=True):
            checks.extend(size_guards(row, line))
        src = "\n".join(checks)+"\n"
        subprocess.run(["lean", "--stdin"], input=src, text=True, check=True,
                       cwd=Path(__file__).resolve().parents[3]/"lean")
        print("Lean:", src.count("#guard decide"), "accepted,", src.count("#guard !"), "rejected")
