"""Cross-check the native joint discretized gamma fit (#90)."""
import argparse
from collections import Counter
from pathlib import Path
import random
import subprocess
import sys

from mpmath import mp

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from check_dgamma_joint import examples, reference
from dgamma_joint import verify
from verifier import bits, decode

RECOVERED = [4583239879038509619, 4598342915216769006]


def quadrature(xs, words):
    # Independent high-precision comparison for cells with small relative width.
    with mp.workprec(256):
        nodes, weights = mp.gauss_quadrature(8, "legendre")
        cells = [[(x+(1+t)/2, w) for t, w in zip(nodes, weights)] for x in xs]

        def score(a, b):
            g, h = len(xs)*(mp.log(b)-mp.digamma(a)), len(xs)*a/b
            for cell in cells:
                values = [(y, w*mp.exp((a-1)*mp.log(y)-b*y)) for y, w in cell]
                total = mp.fsum(w for y, w in values)
                g += mp.fsum(w*mp.log(y) for y, w in values)/total
                h -= mp.fsum(w*y for y, w in values)/total
            return g, h

        start = tuple(mp.mpf(decode(words[k])) for k in ("shape", "rate"))
        a, b = mp.findroot(score, start)
        return dict(shape=bits(float(a)), rate=bits(float(b)))


def cases(campaign):
    if campaign:
        rng = random.Random(90)
        for n in (2, 5, 20):
            for top in (5, 100, 2**62):
                for _ in range(10):
                    yield [rng.randrange(top+1) for _ in range(n)]
    else:
        yield from (r["inputs"] for r in examples())
        yield from ([], [-1, 0], [1, -2], [0, 2**63-1], [2**63-2, 2**63-1],
                    RECOVERED, RECOVERED[::-1], [2**62, 2**62+2], list(range(257)))


def main(exe, campaign):
    items = list(cases(campaign))
    data = "".join(" ".join(map(str, xs))+"\n" for xs in items)
    lines = subprocess.check_output([exe], input=data, text=True).splitlines()
    summary = Counter()
    for xs, line in zip(items, lines, strict=True):
        status, *rest = line.split()
        summary[status] += 1
        if len(set(xs)) > 256:
            assert line == "inconclusive"
            continue
        ref = verify(xs)
        if sorted(xs) == RECOVERED:
            assert ref["decision"] == "inconclusive"
            assert status == "certified"
        else:
            assert status == ref.get("decision", ref["outcome"]), (xs, line, ref)
        if status != "certified":
            assert not rest
            continue
        shape, rate, domain = rest
        assert domain == "1"
        words = dict(shape=shape, rate=rate)
        if sorted(xs) != RECOVERED:
            assert words == ref["words"], (xs, words, ref)
        if min(xs) >= 2**32:
            assert words == quadrature(xs, words)
        elif not campaign and max(xs) < 100:
            assert words == reference(xs, words)
    print(len(items), summary)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    main(args.exe.resolve(), args.campaign)
