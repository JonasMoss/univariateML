"""Separate C++ proposal failures from Lean rejections for the six U1 pilots."""
from collections import Counter
from pathlib import Path
import math
import random
import sys

from campaign import replay
from check_bridge import pair, run
from check_six import request
from wire import ASYM, decode_certificate, encode_request


def cases():
    rng = random.Random(6973)
    ordinary = [[rng.randint(1, 128)/16 for _ in range(n)] for n in (3, 5, 8, 12)]
    for family in sorted(ASYM | {"cauchy"}):
        shifted = family in {"fpareto", "pareto4"}
        for i, ys in enumerate(ordinary + [[.5, 2.], [1., 2., 3., 5., 7.],
                                          [1., math.nextafter(1., 2.), 1.],
                                          [2.**-80, 1., 2.**80]]):
            holds = []
            xs = ys
            if family == "cauchy":
                if i == 4:
                    xs = [2., -2., 1., -1.]
            else:
                holds.append([2., 1.5, 3., 4., 1., .75, 2., 2.][i])
                if family in {"gb2", "fpareto"}:
                    holds.append([1., 2., 4., .5, 1., 1.25, 1., 1.][i])
                if shifted:
                    xs = [y - .25 for y in ys]
                    holds.append(-.25)
            yield family, i, request(family, xs, *holds)


def main(exe):
    samples = list(cases())
    out, _ = run([exe], b"".join(encode_request(q) for _, _, q in samples))
    records = [decode_certificate(row, q) for row, (_, _, q) in
               zip(out.splitlines(keepends=True), samples, strict=True)]
    print("producer", Counter(c.status for c in records), flush=True)
    expected = {("cauchy", 6): "unbounded", ("fpareto", 7): "invalid",
                ("pareto4", 7): "invalid"}
    for (family, i, _), c in zip(samples, records, strict=True):
        if c.status != expected.get((family, i), "ok"):
            raise AssertionError((family, i, c.status))
    results, _ = replay([pair(c) for c in records])
    for (family, i, _), c, accepted in zip(samples, records, results, strict=True):
        print(family, i, c.status, "accept" if accepted else "reject")
    if not all(results):
        raise AssertionError("unexpected replay verdict")
    print("accepted", Counter(c.request.family for c, ok in zip(records, results) if ok))


if __name__ == "__main__":
    main(Path(sys.argv[1]).resolve())
