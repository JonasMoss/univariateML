"""Replay the frozen sample witnesses without Arb. Pass --produce to test search."""

import json
import math
import random
import sys
from pathlib import Path

from gompertz_witness import certify, replay
from verifier import bits, decode


FIXTURES = Path(__file__).with_name("gompertz_witness.jsonl")
TINY, TOP = math.ulp(0.), sys.float_info.max


def cases():
    yield [], "invalid_input"
    yield [-1., 2.], "invalid_input"
    yield [0., math.inf], "invalid_input"
    yield [0., 0.], "unbounded"
    yield [1.], "unbounded"
    yield [0., 1.], "unattained"
    yield [0., 0., 1.], "unattained"
    # The dispersion polynomial vanishes at 4, with negative derivative.
    yield [0., 1., 1., math.nextafter(4., math.inf)], "unattained"
    yield [0., 1., 1., 4.], "unattained"
    yield [0., 1., 1., math.nextafter(4., 0.)], "singleton"
    for x in ([0., 1., 2.], [1., 1.01], [1., math.nextafter(1., 2.)],
              [TINY, 1.], [TINY, TOP], [TINY, 2*TINY]):
        yield x, "singleton"


def check(x, outcome, r):
    assert r and r["outcome"] == outcome and replay(x, r), (x, r)
    assert not replay(x + [0.], r)
    assert not replay(x, dict(r, outcome="wrong"))
    if outcome != "singleton":
        return
    c = r["coefficients"]
    for name, word in c.items():
        wrong = bits(0.) if word == "out_of_range" else bits(math.nextafter(decode(word), math.inf))
        assert not replay(x, dict(r, coefficients={**c, name: wrong}))
    assert not replay(x, dict(r, b_bracket=r["b_bracket"][::-1]))
    if x == [TINY, 1.]:
        assert c == dict(a=bits(2.), b=bits(12*TINY))
        # Both endpoints round correctly, but both lie below the root.
        assert not replay(x, dict(r, b_bracket=[[94, -1077], [95, -1077]]))
        assert not replay(x, dict(r, precision=160))
    if x == [TINY, TOP]:
        assert c["b"] == bits(0.)
    if x == [1., math.nextafter(1., 2.)]:
        assert c["a"] == bits(0.)
    if x == [TINY, 2*TINY]:
        assert c == dict(a="out_of_range", b="out_of_range")


def produce():
    from transformed import verify

    assert certify([0., 1., 2.], precisions=()) is None
    rng = random.Random(90)
    random_cases = [([rng.uniform(0.5, 2.) for _ in range(n)], "singleton")
                    for n in (2, 5, 12, 30) for _ in range(4)]
    for x, outcome in list(cases()) + random_cases:
        r = certify(x)
        check(x, outcome, r)
        pilot = verify(x, "gompertz")
        assert pilot["outcome"] == outcome
        if outcome == "singleton":
            for name, word in r["coefficients"].items():
                ref = pilot["coefficients"][name]
                assert ref["decision"] == ("out_of_range" if word == "out_of_range" else "certified")
                assert ref.get("candidate", "out_of_range") == word
    print("32 proposals checked against the Arb pilot")


if __name__ == "__main__":
    for (sample, outcome), line in zip(cases(), FIXTURES.read_text().splitlines(), strict=True):
        check(sample, outcome, json.loads(line))
    print("16 frozen joint Gompertz witnesses replayed, mutations rejected")
    if "--produce" in sys.argv:
        produce()
