"""Stress general held-shape profiles and distinguish proposal and replay failures."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from dataclasses import replace
from functools import lru_cache
from hashlib import sha256
import math
from pathlib import Path
import subprocess

from mpmath import mp

from campaign import replay
from check_six import request, word
from stress_shapes import cases
from wire import decode_certificate, encode_certificate, encode_request

EXPONENTS = (-1074, -1000, -32, -8, -5, -4, 8, 32, 64, 80, 500, 1024)


def samples():
    step = math.ulp(1.)
    for (e, equal), a, b, q in cases():
        if e not in EXPONENTS:
            continue
        for design, xs in [
            ("ordinary", [1., 2., 4.]),
            ("close", [1., 1.+step, 1., 1.+4*step, 1.+2*step]),
            ("wide", [2.**-500, 1., 1., 2.**500, 2.**400]),
        ]:
            f = q.family
            holds = [a, b] if f in ("gb2", "fpareto") else [b if f == "invburr" else a]
            mu = 0.
            if f in ("fpareto", "pareto4"):
                mu = -min(xs)/2
                holds.append(mu)
            data = tuple(x+mu for x in xs)
            yield (e, equal, design), request(f, data, *holds), (a, b, data, mu)


@lru_cache(None)
def reference(a, b, data, mu, digits=100, *, quadratic_start=False):
    # Work relative to the zero of the response. This keeps both score
    # equations scaled even for equal shapes near the largest finite word.
    with mp.workdps(digits):
        a, b = mp.mpf(a), mp.mpf(b)
        z = sorted(mp.log(mp.mpf(x)-mu) for x in data)
        n, span = len(z), z[-1]-z[0]
        pivot = z[0] if a < b else z[-1] if a > b else z[n//2]
        m = min(a, b)
        if m < 1:
            # In the saturated limit the balance crosses zero at this
            # quantile. Compare products to avoid rounding a/(a+b) to one.
            pivot = z[sum(i*b <= (n-i)*a for i in range(1, n))]
        y = [(x-pivot)/span for x in z]
        unit = min(m, mp.sqrt(m))
        center_unit = min(1, 1/unit)
        shift = mp.log(b/a)

        def response(w):
            # Reciprocal forms avoid exponentiating a huge positive argument.
            # At |w| > 2000 the relative correction is below 10^-540
            # even at the largest shape ratio in this sweep.
            if w > 2000:
                return a/unit
            if w < -2000:
                return -b/unit
            if w >= 0:
                return -mp.expm1(-w)/(1/a+mp.exp(-w)/b)/unit
            return mp.expm1(w)/(mp.exp(w)/a+1/b)/unit

        def scores(d, h):
            r = [response(d*center_unit+h*v/unit) for v in y]
            return sum(r), h*sum(v*w for v, w in zip(y, r))-n

        if m < 1 and not quadratic_start:
            h0 = n/sum(abs(v)*(b if v < 0 else a)/m for v in y)
            # In the saturated limit only observations at the pivot
            # contribute an interior response.
            r = (b*sum(v < 0 for v in y)-a*sum(v > 0 for v in y))/y.count(0)
            d0 = mp.log1p(r/b)-mp.log1p(-r/a) if -b < r < a else 0
        else:
            mean = sum(y)/n
            h0 = mp.sqrt(n*unit**2*(1/a+1/b)/sum((v-mean)**2 for v in y))
            d0 = -h0*mean
        d, h = mp.findroot(scores, (d0, h0), tol=mp.power(10, 20-digits), maxsteps=50)
        if h <= 0 or max(map(abs, scores(d, h))) > mp.power(10, 12-digits//2):
            raise ArithmeticError("unresolved reference")
        k = h/(unit*span)
        c = pivot-(shift+d*center_unit)/k
        scale = math.inf if c > 746 else 0. if c < -746 else float(mp.exp(c))
        peak = max(abs(shift+d*center_unit+h*v/unit) for v in y)
        return (word(float(k)), word(scale)), peak >= 64


def corruptions(rows, output):
    """Canonical encodings with incorrect mathematical claims."""
    examples = {}
    for (_, q, _), raw in zip(rows, output.splitlines(keepends=True), strict=True):
        c = decode_certificate(raw, q)
        if c.mode == "asymbalanced":
            examples.setdefault("balanced power", replace(c, first=c.first + 1))
        if c.mode == "tailboundary":
            opposite = "scalezero" if c.status == "scaleoverflow" else "scaleoverflow"
            examples.setdefault("scale limit", replace(c, status=opposite))
        if c.mode != "asymtail":
            continue
        for i, (e, w) in enumerate(c.shifted):
            if abs(e) == 4097:
                name, shift = f"saturation {e}", -e
            else:
                name, shift = "binary shift", e + 1
            if name not in examples:
                changed = c.shifted[:i] + ((shift, w),) + c.shifted[i+1:]
                examples[name] = replace(c, shifted=changed)
    if len(examples) != 5:
        raise AssertionError(("missing corruption examples", examples.keys()))
    for name, c in examples.items():
        raw = encode_certificate(c)
        assert decode_certificate(raw, c.request) == c
        yield name, encode_request(c.request) + raw


def check(rows, output, diagnostics):
    stages, outcomes, designs = Counter(), Counter(), Counter()
    pairs, expected = [], []
    for (label, q, args), raw, diag in zip(rows, output.splitlines(keepends=True),
                                         diagnostics.decode("ascii").splitlines(), strict=True):
        c = decode_certificate(raw, q)
        if encode_certificate(c) != raw:
            raise AssertionError(("noncanonical", q))
        result = reference(*args)
        if result != reference(*args, digits=180):
            raise ArithmeticError(("unstable control", label, q))
        (k, s), outside = result
        kind = ("poweroverflow" if k == word(math.inf) else "scaleoverflow" if s == word(math.inf)
                else "scalezero" if s == 0 else "ok")
        reason, *candidate = diag.split()
        proposed = c.status != "defer"
        if not proposed:
            raise AssertionError(("lost coverage", label, q))
        if reason != "proposal" or candidate or c.status != kind:
            raise AssertionError((label, q, kind, c.status, diag))
        if (kind != "poweroverflow" and c.first != k) or (kind == "ok" and c.second != s):
            raise AssertionError((label, q, (k, s), c.first, c.second))
        stages[reason, outside] += 1
        outcomes[proposed, kind] += 1
        designs[label[2], proposed] += 1
        pairs.append(encode_request(q)+raw)
        expected.append(proposed)
    print("stages and |argument| >= 64", stages)
    print("proposal and reference outcome", outcomes)
    print("design and proposal", designs, flush=True)
    return pairs, expected


def main(exe, jobs, producer_only):
    rows = list(samples())
    batch = b"".join(encode_request(q) for _, q, _ in rows)
    digest = sha256(batch).hexdigest()
    if digest != "35900e7a02d2f8522268d25bd9864fb4d8b6c47fb69098a06f2b649d30fb7818":
        raise AssertionError(("changed extreme-shape cohort", len(rows), digest))
    print(len(rows), digest, flush=True)
    p = subprocess.run([exe, "--audit-asymmetric"], input=batch, capture_output=True, check=True)
    pairs, expected = check(rows, p.stdout, p.stderr)
    bad = dict(corruptions(rows, p.stdout))
    if producer_only:
        return
    pairs.extend(bad.values())
    expected.extend([False]*len(bad))
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        answers = [None]*len(pairs)
        for i, (verdicts, _) in enumerate(pool.map(replay, (pairs[i::jobs] for i in range(jobs)))):
            answers[i::jobs] = verdicts
    failures = [i for i, (a, b) in enumerate(zip(answers, expected, strict=True)) if a != b]
    print("Lean accepted", sum(answers[:len(rows)]), "corruptions rejected",
          len(bad)-sum(answers[len(rows):]), "unexpected verdicts", failures)
    if failures:
        raise AssertionError(failures)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("producer", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=1)
    parser.add_argument("--producer-only", action="store_true")
    args = parser.parse_args()
    main(args.producer.resolve(), args.jobs, args.producer_only)
