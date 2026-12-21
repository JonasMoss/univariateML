"""Independent joint Kumaraswamy checks in the original shape coordinates."""
import json
import math
import random
from collections import Counter
from pathlib import Path

import mpmath as mp

from transformed import replay, verify
from verifier import OVERFLOW, bits

FIXTURES = Path(__file__).with_name("kumar.jsonl")
TINY = math.ulp(0.)
LAST = math.nextafter(1., 0.)
LOW = float.fromhex("0x1.feccfad838426p-2")
HIGH = math.nextafter(LOW, 1.)
EDGES = [
    [TINY, LAST], [math.nextafter(LAST, 0.), LAST],
    [LOW, .5], [HIGH, .5], [TINY, 2*TINY], [.5, math.nextafter(.5, 1.)],
]


def reference(sample):
    """Direct profile derivative without factoring out the largest power."""
    x = list(map(mp.mpf, sample))
    logs = list(map(mp.log, x))
    n = len(x)

    def evaluate(a):
        q = [v**a for v in x]
        b = -n/sum(mp.log1p(-u) for u in q)
        score = n/a + sum(logs) - (b-1)*sum(u*t/(1-u) for u,t in zip(q,logs))
        return score, b

    lo, hi = mp.mpf(0), mp.mpf(1)
    while evaluate(hi)[0] > 0:
        hi *= 2
    for _ in range(140):
        mid = (lo+hi)/2
        if evaluate(mid)[0] > 0:
            lo = mid
        else:
            hi = mid
    assert float(lo) == float(hi)
    b_lo, b_hi = evaluate(lo)[1], evaluate(hi)[1]
    if b_lo >= int(OVERFLOW):
        return dict(a=float(lo), b=math.inf)
    assert float(b_lo) == float(b_hi)
    return dict(a=float(lo), b=float(b_lo))


def records():
    for x in EDGES + [[.25,.5,.75], [.5,.5], [.5,1.]]:
        yield verify(x, "kumar")
    yield verify(EDGES[0], "kumar", precisions=(64,))
    yield verify([.25,.5,.75], "kumar", candidate={"a":1., "b":1.})


def check():
    for x in ([], [0.], [-.5,.5], [1.], [.5,1.1], [math.inf], [math.nan]):
        assert verify(x, "kumar")["outcome"] == "invalid_input"
    for x in ([TINY], [.5,.5], [LAST,LAST]):
        assert verify(x, "kumar")["outcome"] == "unbounded"
    assert verify(EDGES[0], "kumar", precisions=(64,))["decision"] == "inconclusive"
    assert verify([LOW,.5], "kumar")["decision"] == "certified"
    assert verify([HIGH,.5], "kumar")["decision"] == "out_of_range"

    rng = random.Random(951)
    ordinary = [[rng.uniform(.001,.999) for _ in range(n)]
                for n in (2,4,10,24) for _ in range(8)]
    counts = Counter()
    wrong = 0
    for label, samples in (("ordinary", ordinary), ("edge", EDGES)):
        for x in samples:
            with mp.workprec(240):
                expected = reference(x)
            r = verify(x, "kumar")
            assert r["outcome"] == "singleton"
            counts[label,r["decision"],r["precision"]] += 1
            assert r["coefficients"]["a"]["candidate"] == bits(expected["a"])
            if math.isinf(expected["b"]):
                assert r["decision"] == r["coefficients"]["b"]["decision"] == "out_of_range"
                continue
            assert r["decision"] == "certified" and r["candidate_in_domain"]
            assert r["coefficients"]["b"]["candidate"] == bits(expected["b"])
            assert verify(reversed(x), "kumar", candidate=expected)["decision"] == "certified"
            for name, v in expected.items():
                for side in (-math.inf, math.inf):
                    bad = dict(expected)
                    bad[name] = math.nextafter(v, side)
                    result = verify(x, "kumar", candidate=bad)
                    assert result["decision"] == result["coefficients"][name]["decision"] == "excluded"
                    wrong += 1

    saved = [json.loads(line) for line in FIXTURES.read_text().splitlines()]
    assert saved == list(records())
    for r in saved:
        replay(r)
    print(counts, wrong, "wrong neighbours excluded")


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("checks require assertions")
    check()
