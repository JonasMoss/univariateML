"""Check native Zeta cuts with Arb, replay a high-exponent case in Lean."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
from pathlib import Path
import random
import subprocess

from check_gamma64 import HERE, box, cell, ctx, decode, log_box, mp, number, vector
from score_zeta import comparator


def check(exe, campaign):
    rng = random.Random(9032)
    cases = [(0, []), (0, [0]), (1, [-1]), (3, []), (0, [2]), (1, [2]),
             (17, [3, 5]), (0, [2**63-1]), (0, [2, 3, 4]), (2**20-1, [2])]
    if campaign:
        cases = [(rng.randrange(128), [rng.randrange(2, 2**rng.randrange(2, 64))
                                      for _ in range(rng.randrange(1, 10))]) for _ in range(40)]
    data = "".join("1 " * n + " ".join(map(str, xs)) + "\n" for n, xs in cases)
    lines = subprocess.check_output([exe], input=data, text=True).splitlines()
    assert len(lines) == len(cases)
    for (n, xs), line in zip(cases, lines):
        status, *rest = line.split()
        if not (n or xs) or any(x < 1 for x in xs):
            assert line == "invalid_input"
        elif not xs:
            assert line == "unattained"
        else:
            assert status == "certified" and rest[1:] == ["1"], line
            c = cell(decode(rest[0]))
            sign = comparator([1]*n + xs)
            with ctx.workprec(192):
                assert (sign(c.lower), sign(c.upper)) == (1, -1)
        yield dict(ones=n, inputs=xs, status=status, word=rest[0] if rest else None)


def guards(rows):
    yield "import UnivariateML.Family.ZetaCheck"
    yield "open UnivariateML.Zeta.Check"
    yield "#guard decide (AllOnes 3)"
    yield "#guard !decide (AllOnes 0)"
    row = rows[-1]
    a = int(row["word"], 16)
    t = Q(decode(row["word"]))
    c = cell(float(t))
    l, r = [(1023*x+t)/1024 for x in (c.lower, c.upper)]
    n = 25
    with mp.workprec(320):
        logs = [log_box(k, k) for k in range(1, n+1)]

        def weights(s):
            u = 1 << 96
            def bounds(z):
                lo, hi = [mp.exp(-number(x*s))*u for x in reversed(z)]
                return box((Q(int(mp.floor(lo))-1, u), Q(int(mp.ceil(hi))+1, u)))
            return vector(map(bounds, logs))

        yield (f"private def w : Witness 1 {n} := ⟨fun _ => {box(logs[1])},"
               f"{vector(map(box, logs))},{l},{r},{weights(l)},{weights(r)}⟩")
    for word in (a, a+1):
        neg = "" if word == a else "!"
        yield f"#guard {neg}decide (Accept 80 44 {int(l)-2} {row['ones']} (fun _ => 2) w {word})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    if args.campaign and args.lean:
        parser.error("The campaign uses Arb cut signs. Use --lean on the replay corpus.")
    rows = list(check(args.exe.resolve(), args.campaign))
    print(len(rows), Counter(r["status"] for r in rows))
    if args.lean:
        source = "\n".join(guards(rows))+"\n"
        subprocess.run(["lean", "--stdin"], text=True, input=source, check=True,
                       cwd=HERE.parents[2]/"lean")
        print("Lean:", source.count("#guard decide"), "accepted,",
              source.count("#guard !decide"), "rejected")
    if args.output:
        args.output.write_text("".join(json.dumps(r, sort_keys=True)+"\n" for r in rows))
