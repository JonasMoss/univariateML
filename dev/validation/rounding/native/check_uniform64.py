"""Compare exact endpoints with Python and replay raw native pairs in Lean."""
import argparse
from collections import Counter
import math
from pathlib import Path
import random
import struct
import subprocess
import sys

HERE = Path(__file__).resolve().parent


def word(x):
    return int.from_bytes(struct.pack(">d", x), "big")


def value(w):
    return struct.unpack(">d", w.to_bytes(8, "big"))[0]


def cases():
    rng = random.Random(941)
    tiny, last = math.ulp(0.), sys.float_info.max
    for model in ("c", "d"):
        if model == "c":
            samples = [[0., -0.], [-0., 1.], [-tiny, -0.], [-tiny, tiny], [-last, last],
                       [last, math.nextafter(last, 0.)], [1., 2., 1.], [-2., -1.], [0.]]
            for _ in range(9):
                xs = []
                while len(xs) < 5:
                    x = value(rng.getrandbits(64))
                    if math.isfinite(x):
                        xs.append(x)
                samples.append(xs)
            low, high = -last, last
            encode = word
        else:
            low, high = -(2**63), 2**63-1
            samples = [[low], [high], [high, low], [2**53+1, 2**53+2], [0],
                       [-1, 0, 1], [-4, -3, -4], [low, low+1], [high, high-1]]
            samples += [[rng.randint(low, high) for _ in range(5)] for _ in range(9)]
            encode = int
        for xs in samples:
            for mask, v in (("n", 0), ("l", min(xs)), ("u", max(xs)), ("l", low),
                            ("u", high), ("l", high), ("u", low)):
                yield model, mask, encode(v), list(map(encode, xs))
        for mask in "nlu":
            yield model, mask, 0, []
    for bad in (math.nan, math.inf, -math.inf):
        for mask in "nlu":
            yield "c", mask, word(2.), [word(1.), word(bad)]
        for mask in "lu":
            yield "c", mask, word(bad), [word(1.)]


def reference(model, mask, held, words):
    if not words:
        return "invalid"
    if model == "c":
        xs = list(map(value, words))
        fixed = value(held)
        if not all(map(math.isfinite, xs + [fixed])):
            return "invalid"
    else:
        xs, fixed = words, held
    a = fixed if mask == "l" else min(xs)
    b = fixed if mask == "u" else max(xs)
    if any(x < a or b < x for x in xs):
        return "incompatible"
    if model == "c":
        if a == b:
            return "unbounded"
        a, b = word(a or 0.), word(b or 0.)
    return f"certified {a} {b}"


def guards(model, mask, held, xs, raw):
    if raw == "incompatible":
        lower = "true" if mask == "l" else "false"
        if model == "c":
            yield f"#guard decide (Excludes (coord ∘ !{xs}) {lower} (coord {held}))"
        else:
            yield f"#guard decide (Excludes !{xs} {lower} ({held}))"
        return
    if raw.startswith("certified"):
        a, b = map(int, raw.split()[1:])
    elif raw == "unbounded":
        a = b = word(value(xs[0]) or 0.)
    else:
        return
    left = f"(some ({held}))" if mask == "l" else "none"
    right = f"(some ({held}))" if mask == "u" else "none"
    args = f"!{xs} {left} {right}"
    if model == "c":
        relation = "=" if raw == "unbounded" else "<"
        check = f"Candidates {args} {a} {b}"
        yield f"#guard decide ({check} ∧ coord {a} {relation} coord {b})"
        yield f"#guard !decide (Candidates {args} {a ^ 1} {b})"
        yield f"#guard !decide (Candidates {args} {a} {b ^ 1})"
    else:
        yield f"#guard decide (Bounds {args} ({a}) ({b}))"
        yield f"#guard !decide (Bounds {args} ({a ^ 1}) ({b}))"
        yield f"#guard !decide (Bounds {args} ({a}) ({b ^ 1}))"


def main(exe, lean):
    rows = list(cases())
    lines = [" ".join(map(str, (m, h, v, *xs))) for m, h, v, xs in rows]
    results = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    source = ["import UnivariateML.Family.UniformCheck",
              "open UnivariateML.UniformCheck UnivariateML.Generic.Binary64"]
    outcomes = Counter()
    for case, raw in zip(rows, results.splitlines(), strict=True):
        expected = reference(*case)
        if raw != expected:
            raise AssertionError((case, raw, expected))
        outcomes[case[0], raw.split()[0]] += 1
        if lean:
            source.extend(guards(*case, raw))
    print(len(rows), outcomes)
    if lean:
        text = "\n".join(source)+"\n"
        subprocess.run(["lean", "--stdin"], cwd=HERE.parents[2]/"lean",
                       input=text, text=True, check=True)
        print("Lean:", text.count("#guard decide"), "accepted,",
              text.count("#guard !decide"), "rejected")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--lean", action="store_true")
    opts = parser.parse_args()
    main(opts.exe.resolve(), opts.lean)
