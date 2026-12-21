"""Compare the executable Lean normal fit, check_exact64.cpp and exact rationals.

From the repository root, with the Lean project built and LEAN_PATH set,
run python3 dev/validation/rounding/check_normal_fit.py /tmp/exact64.
Use --extra 64 for additional seeded finite-word samples.
"""
import argparse
import json
import math
import random
import subprocess
import sys
from collections import Counter
from pathlib import Path

import exact
import verifier

HERE = Path(__file__).resolve().parent
LEAN = HERE.parents[1] / "lean"


def samples(extra):
    # Replay both witness formats before using their input words.
    for filename, replay in (("normal.jsonl", verifier.replay), ("exact.jsonl", exact.replay)):
        for i, line in enumerate((HERE / filename).read_text().splitlines(), 1):
            record = json.loads(line)
            if record["family"] == "norm" and not record["held"]:
                replay(record)
                yield f"{filename}:{i}", list(map(verifier.decode, record["inputs"]))

    yield "empty", []
    yield "nan", [1., math.nan]
    yield "infinite", [math.inf, 1.]
    yield "negative infinite", [1., 2., -math.inf]
    yield "signed zeros", [-0., 0.]
    yield "singleton", [-1.]
    up = math.nextafter(1., 2.)
    yield "sd midpoint lower even", [-1., up]
    yield "sd midpoint upper even", [-up, math.nextafter(up, 2.)]
    m = sys.float_info.max
    yield "negative mean underflow after cancellation", [m, -math.ulp(0.), -m]
    yield "adjacent near maximum", [math.nextafter(m, 0.), m]

    rng = random.Random(101)
    for n in (3, 8, 17):
        yield f"ordinary n={n}", [2 * rng.random() - 1 for _ in range(n)]
    for i in range(extra):
        x = []
        for _ in range(rng.randrange(2, 13)):
            while True:
                v = verifier.decode(f"{rng.getrandbits(64):016x}")
                if math.isfinite(v):
                    x.append(v)
                    break
        yield f"finite words {i}", x


def expected(x):
    """Derive both protocols from the rational oracle and recheck by residuals."""
    ref = exact.verify(x, "norm")
    if ref["outcome"] == "invalid_input":
        return "invalid", "2 0"
    if ref["outcome"] == "unbounded":
        return "unbounded", "3 0"
    if ref.get("decision") != "certified":
        raise AssertionError(ref)
    mean, sd = (ref["coefficients"][k]["candidate"] for k in ("mean", "sd"))
    check = verifier.normal(x, verifier.decode(mean), verifier.decode(sd))
    if any(check[k]["decision"] != "certified" for k in ("mean", "sd")):
        raise AssertionError(check)
    domain = int(ref["candidate_in_domain"])
    return f"{int(mean, 16)} {int(sd, 16)} {domain}", f"0 {domain} {mean} {sd}"


def run(cmd, lines, cwd=None):
    data = "".join(line + "\n" for line in lines)
    result = subprocess.run(cmd, input=data, text=True, cwd=cwd, check=True,
                            stdout=subprocess.PIPE)
    return result.stdout.splitlines()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cpp", type=Path, help="compiled native/check_exact64.cpp")
    parser.add_argument("--extra", type=int, default=0, help="additional finite-word cases")
    args = parser.parse_args()
    if args.extra < 0:
        parser.error("--extra must be nonnegative")
    cases = list(samples(args.extra))
    # Lean uses one line of decimal words per sample. The empty sample is
    # a blank line, distinct from EOF. C++ reads family 0, n, hold and %la.
    words = [" ".join(str(int(verifier.bits(v), 16)) for v in x) for _, x in cases]
    native = [" ".join(["0", str(len(x)), "0", *(v.hex() for v in x)]) for _, x in cases]
    cpp = run([args.cpp.resolve()], native)
    lean = run(["lean", "--run", "../validation/rounding/NormalReplay.lean"], words, cwd=LEAN)
    counts = Counter()
    for (name, x), inputs, lrow, crow in zip(cases, words, lean, cpp, strict=True):
        want_lean, want_cpp = expected(x)
        if lrow != want_lean or crow != want_cpp:
            raise AssertionError(f"{name} input words {inputs!r}\n"
                                 f"Lean {lrow!r}, expected {want_lean!r}\n"
                                 f"C++ {crow!r}, expected {want_cpp!r}")
        if lrow in ("invalid", "unbounded"):
            counts[lrow] += 1
        else:
            counts["certified"] += 1
            counts["outside domain"] += int(lrow.endswith(" 0"))
    print(f"{len(cases)} joint normal cases matched Lean, C++ and Python", dict(counts))


if __name__ == "__main__":
    main()
