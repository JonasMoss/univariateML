"""Compare native Kumaraswamy words with Arb, then replay selected pairs in Lean."""
import argparse
from collections import Counter
import json
import math
from pathlib import Path
import random
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
import replay_kumar
from check_kumar import EDGES, LAST, LOW, TINY
from transformed import verify
from verifier import bits


def cases():
    rng = random.Random(951)
    for n in (2, 4, 10, 24):
        for _ in range(8):
            xs = [rng.uniform(.001, .999) for _ in range(n)]
            for h in ({}, {"a": .875}, {"b": .75}):
                yield "ordinary", xs, h
    # Sweep both sides of the joint b overflow transition one word at a time.
    for direction in (0., 1.):
        x = LOW
        for _ in range(8):
            x = math.nextafter(x, direction)
            yield "transition", [x,.5], {}
    for _ in range(16):
        x = math.ldexp(rng.uniform(.5, 1.), -rng.randrange(0, 1020))
        yield "adjacent", [x, math.nextafter(x, 1.)], {}
        yield "wide", [x, rng.uniform(.125, .875), LAST], {}
    for xs in EDGES:
        for h in ({}, {"a": .875}, {"b": .75}):
            yield "edge", xs, h
    for xs in replay_kumar.SAMPLES:
        for h in ({}, {"a": 1.}, {"b": 1.5}):
            yield "small", xs, h
    for xs in ([.5], [TINY], [LAST], [TINY, LAST]):
        for v in (TINY, sys.float_info.max):
            for key in ("a", "b"):
                yield "extreme_hold", xs, {key: v}
    for xs in ([], [0.], [-0.], [1.], [math.nan], [math.inf], [-.25,.5]):
        yield "invalid", xs, {}
    for key in ("a", "b"):
        for bad in (0., -.5, math.nan, math.inf):
            yield "invalid", [.5], {key: bad}


def request(xs, held):
    key, value = next(iter(held.items()), ("j", 0.))
    return " ".join([key, bits(value), *map(bits, xs)])+"\n"


def check(exe):
    items = list(cases())
    lines = "".join(request(x, h) for _, x, h in items)
    out = subprocess.check_output([exe], input=lines, text=True)
    for (group, xs, held), raw in zip(items, out.splitlines(), strict=True):
        status, a, b, domain, precision, probes = raw.split()
        reference = verify(xs, "kumar", held=held)
        expected = reference.get("decision", reference["outcome"])
        words = ["-", "-"]
        if expected == "certified":
            words = [bits(held[k]) if k in held else reference["coefficients"][k]["candidate"]
                     for k in ("a","b")]
        inside = expected == "certified" and reference["candidate_in_domain"]
        if (status, [a,b], int(domain)) != (expected, words, int(inside)):
            raise AssertionError((group, xs, held, raw, reference))
        yield dict(group=group, inputs=list(map(bits,xs)), held={k:bits(v) for k,v in held.items()},
                   status=status, words=words if status == "certified" else None,
                   in_domain=inside, bits=int(precision), probes=int(probes))


def replay(exe):
    def propose(xs, held=None):
        held = held or {}
        raw = subprocess.check_output([exe], input=request(xs, held), text=True)
        status, a, b, domain, _, _ = raw.split()
        if status != "certified" or domain != "1":
            raise AssertionError(raw)
        # Reuse the Arb bracket as an untrusted witness. All public words
        # passed to Lean come from this native run or the supplied hold.
        coeff = replay_kumar.candidate(xs, held)
        for key, word in zip(("a","b"), (a,b)):
            if key in held:
                if word != bits(held[key]):
                    raise AssertionError(raw)
            else:
                coeff[key]["candidate"] = word
        return coeff

    source = "\n".join(replay_kumar.source(propose))+"\n"
    subprocess.run(["lean","--stdin"], input=source, text=True, check=True,
                   cwd=HERE.parents[2]/"lean")
    print("Lean:", source.count("#guard decide"), "accepted,",
          source.count("#guard !decide"), "rejected")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    rows = list(check(args.exe.resolve()))
    print(len(rows), Counter(r["status"] for r in rows))
    if args.lean:
        replay(args.exe.resolve())
    if args.output:
        args.output.write_text("".join(json.dumps(r,sort_keys=True)+"\n" for r in rows))
