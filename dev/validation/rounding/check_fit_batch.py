"""Compare thirteen exact fits in Lean, C++ and Python, including outcome and domain.

With LEAN_PATH set, run python3 dev/validation/rounding/check_fit_batch.py
/tmp/exact64 from the repository root. Add --full for seeded stress cases.
"""
import argparse
import json
import math
import random
import sys
from collections import Counter
from decimal import Decimal, localcontext

import absolute_distance
import exact
import verifier
from check_normal_fit import HERE, LEAN, run

# native/check_exact64.cpp identifiers and the parameter held in each fit.
MODELS = {
    1: ("norm", "sd"), 2: ("norm", "mean"),
    3: ("hnorm", None), 4: ("hnorm", "sigma"), 5: ("hnorm", "mu"),
    6: ("exp", None), 7: ("rayleigh", None),
    9: ("pois", None), 10: ("geom", None), 11: ("binom", "size"),
    # Append new fits to preserve the original ten seeded stress corpora.
    8: ("laplace", "mu"), 12: ("nbinom", "size"), 13: ("dlaplace", "location"),
}
FAILURES = {
    "invalid_input": ("invalid", "2 0"),
    "unbounded": ("unbounded", "3 0"),
    "multiple": ("multiple", "4 0"),
    "unattained": ("unattained", "5 0"),
    "out_of_range": ("overflow", "6 0"),
}
HIGH = 2**63 - 1
LOW = -2**63


def samples(full):
    # Replay even deliberately excluded proposals, then fit the original
    # sample afresh. No candidate is sent to the programs under test.
    ids = {model: i for i, model in MODELS.items()}
    for line in (HERE / "exact.jsonl").read_text().splitlines():
        record = json.loads(line)
        key = next(iter(record["held"]), None)
        i = ids.get((record["family"], key))
        if i is None:
            continue
        exact.replay(record)
        decode = verifier.decode if i < 9 else lambda w: int(w, 16)
        hold = (verifier.decode if i == 12 else decode)(record["held"][key]) if key else 0
        yield i, hold, list(map(decode, record["inputs"]))

    for i in MODELS:
        yield i, 1, []
    h, m = math.ulp(0.), sys.float_info.max
    up = math.nextafter(1., 2.)
    yield 1, 1., [up, math.nextafter(up, 2.)]
    yield 1, h, [-h, -0.]
    yield 1, 0., [1.]
    yield 2, 0., [0., 0., 0., h]  # rms is exactly half a subnormal step
    yield 2, m, [m]
    gap = 2.**970
    for v in (math.nextafter(gap, 0.), gap, math.nextafter(gap, math.inf)):
        yield 2, -v, [m]  # exact distance straddles the finite/overflow midpoint
    yield 3, 0., [-0., 0.]
    yield 3, 0., [-0., 0., 0., h]
    yield 3, 0., [-m, m]
    yield 4, h, [-0., 1.]
    yield 4, math.inf, [1.]
    yield 5, 1., [0., 1.]
    yield 5, -m, [m]
    yield 6, 0., [0., -0.]
    yield 6, 0., [m]
    yield 6, 0., [math.nan]
    yield 7, 0., [-0., -1.]  # invalid takes precedence over multiple
    yield 7, 0., [h, m]
    yield 7, 0., [h]
    yield 7, 0., [-0.]
    yield 9, 0, [0, 0]
    yield 11, HIGH, [HIGH, HIGH - 1]
    yield 11, 2, [0, 0]
    yield 5, -0., [0., -0.]
    yield 9, 0, [2**53 + 1]
    yield 9, 0, [2**53 + 3]
    yield 9, 0, [-2**63, HIGH]
    yield 10, 0, [0]
    yield 10, 0, [HIGH] * 3
    yield 11, -1, [0]
    yield 11, 0, [1]
    yield 11, HIGH, [HIGH] * 3
    yield 11, HIGH, [0, 1, 2**53 + 1]

    # Absolute distances must be taken before rounding the differences.
    yield 8, -1., [-1., -1.]
    yield 8, -0., [0., h]
    yield 8, -2.**-53, [1.]
    yield 8, m, [-m, m]
    yield 8, math.nan, [0.]
    yield 8, 0., [math.inf]
    for v in (math.nextafter(gap, 0.), gap, math.nextafter(gap, math.inf)):
        yield 8, -v, [m]

    # At held size h, one count rounds to h but two round to zero.
    yield 12, 0., [0, 0]
    yield 12, -0., [0, 1]
    yield 12, -.25, [0]
    yield 12, math.inf, [0]
    yield 12, math.nan, [1]
    yield 12, h, [0]
    yield 12, h, [1]
    yield 12, h, [2]
    yield 12, .375, [LOW, HIGH]
    yield 12, .375, [2**53 + 1, HIGH]
    yield 12, m, [HIGH] * 3

    yield 13, -1, [-1, -1]
    yield 13, -3, [-5, -3, -1]  # exact scale 1/2
    yield 13, LOW, [HIGH, HIGH]
    yield 13, HIGH, [LOW]
    yield 13, HIGH, [HIGH - 1]
    cut = verifier.cell(1.).lower
    d = int(2 * cut / (1 - cut**2))
    for distance in (d, d + 1):  # consecutive distances straddle the cut below one
        yield 13, 0, [-distance]

    if full:
        rng = random.Random(9100)
        for i in MODELS:
            for _ in range(16):
                n = rng.choice([2, 5, 12, 17])
                if i == 13:
                    yield i, rng.randint(LOW, HIGH), [rng.randint(LOW, HIGH) for _ in range(n)]
                elif i == 12:
                    size = math.ldexp(rng.uniform(.5, 1.), rng.randint(-1073, 1024))
                    yield i, size, [rng.getrandbits(63) for _ in range(n)]
                elif i >= 9:
                    yield i, HIGH if i == 11 else 0, [rng.getrandbits(63) for _ in range(n)]
                else:
                    x = [math.ldexp(rng.uniform(.5, 1.), rng.randint(-1073, 1024))
                         for _ in range(n)]
                    if i <= 5 or i == 8:
                        x = [v * rng.choice([-1, 1]) for v in x]
                    hold = {1: h, 2: x[0], 4: m, 5: min(x), 8: x[0]}.get(i, 0.)
                    yield i, hold, x


def laplace_expected(i, hold, x):
    family, key = MODELS[i]
    if i == 8 and not all(map(math.isfinite, [hold, *x])):
        return FAILURES["invalid_input"]
    outcome, targets, _ = absolute_distance.targets(family, x, {key: hold})
    if outcome != "singleton":
        return FAILURES[outcome]
    if i == 8:
        z = exact.nearest(targets["sigma"])
        if not math.isfinite(z):
            return FAILURES["out_of_range"]
        if verifier.check_exact(z, targets["sigma"])["decision"] != "certified":
            raise AssertionError((family, hold, x, z))
    else:
        # Decimal proposes a word. Exact integer signs at both cuts decide it.
        distance = sum(abs(v - hold) for v in x)
        n = len(x)
        with localcontext() as ctx:
            ctx.prec = 96
            z = float(distance / (n + Decimal(n*n + distance*distance).sqrt()))
        cell = verifier.cell(z)
        sign = targets["scale"]
        if not cell.compare(sign(cell.lower), sign(cell.upper)):
            raise AssertionError((family, hold, x, z))
    word = verifier.bits(z)
    domain = int(z > 0 and (i == 8 or z < 1))
    return f"{int(word, 16)} {domain}", f"0 {domain} {word}"


def expected(i, hold, x):
    if i in (8, 13):
        return laplace_expected(i, hold, x)
    family, key = MODELS[i]
    ref = exact.verify(x, family, held={key: hold} if key else {})
    status = ref.get("decision", ref["outcome"])
    if status != "certified":
        return FAILURES[status]
    words = [c["candidate"] for c in ref["coefficients"].values()]
    domain = str(int(ref["candidate_in_domain"]))
    return (" ".join([*(str(int(w, 16)) for w in words), domain]),
            " ".join(["0", domain, *words]))


def payload(i, hold, x):
    if i == 12:
        # Negative binomial mixes a binary64 size with exact signed counts.
        size = int(verifier.bits(float(hold)), 16)
        return (" ".join(map(str, [i, size, *x])),
                " ".join(map(str, [i, len(x), float(hold).hex(), *x])))
    if i >= 9:
        # Preserve counts and held sizes above the consecutive binary64 range.
        return (" ".join(map(str, [i, hold, *x])),
                " ".join(map(str, [i, len(x), hold, *x])))
    values = list(map(float, [hold, *x]))
    return (" ".join([str(i), *(str(int(verifier.bits(v), 16)) for v in values)]),
            " ".join([str(i), str(len(x)), *(v.hex() for v in values)]))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cpp", help="compiled native/check_exact64.cpp")
    parser.add_argument("--full", action="store_true", help="add 16 stress cases per fit")
    args = parser.parse_args()
    cases = list(samples(args.full))
    words, native = zip(*(payload(*case) for case in cases), strict=True)
    cpp = run([args.cpp], native)
    lean = run(["lean", "--run", "../validation/rounding/BatchReplay.lean"], words, cwd=LEAN)
    counts = Counter()
    for case, inputs, lrow, crow in zip(cases, words, lean, cpp, strict=True):
        want_lean, want_cpp = expected(*case)
        if lrow != want_lean or crow != want_cpp:
            raise AssertionError(f"Input {inputs!r}\n"
                                 f"Lean {lrow!r}, expected {want_lean!r}\n"
                                 f"C++ {crow!r}, expected {want_cpp!r}")
        if crow.startswith("0 "):
            counts["certified"] += 1
            counts["outside domain"] += int(lrow.endswith(" 0"))
        else:
            counts[lrow] += 1
    print(f"{len(cases)} batch cases matched Lean, C++ and Python", dict(counts))


if __name__ == "__main__":
    main()
