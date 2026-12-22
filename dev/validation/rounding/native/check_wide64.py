"""Compare wide joint native coefficients against independent Arb solves."""
import struct
import subprocess
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "certificates"))
from campaign_arb import solve, value
from campaign_joint import cases
from wire import Request

FAMILIES = ("weibull", "frechet", "gumbel", "logistic", "loglogistic")


def word(v):
    return int.from_bytes(struct.pack(">d", v), "big")


def campaign():
    for seed in (2901, 7319):
        for stratum, req in cases(64, seed):
            if stratum == "stress" and max(map(value, req.words)) > 2.**200:
                yield req


def extra():
    for family in FAMILIES:
        samples = [
            [2.**-700, 1.],
            [5.e-324, 1., sys.float_info.max],
            [2.**840 * v for v in (1., 1.5, 2., 5., 7., 10., 11., 20.)],
            [2.**-890 * v for v in (1., 1.5, 2., 5., 7., 10., 11., 20.)],
        ]
        if family in ("logistic", "gumbel"):
            samples.append([-2.**900, -1., 3., 2.**899])
        for xs in samples:
            yield Request(family, tuple(map(word, xs)), 0 if family == "frechet" else None)


def check(exe, requests):
    lines = [f"{FAMILIES.index(req.family)} {len(req.words)} " +
             " ".join(value(w).hex() for w in req.words) + "\n" for req in requests]
    proc = subprocess.run([exe], input="".join(lines), text=True,
                          stdout=subprocess.PIPE, check=True)
    total = 0
    for req, line in zip(requests, proc.stdout.splitlines(), strict=True):
        if line == "unresolved":
            print(req.family, [value(w).hex() for w in req.words])
            continue
        result = solve(req)
        expected = [int(c["candidate"], 16) for c in result["coefficients"].values()]
        observed = [word(float.fromhex(v)) for v in line.split()]
        assert result["decision"] == "certified" and expected == observed, (req, line, result)
        total += 1
    print(total, "pairs matched Arb out of", len(requests))
    return total


if __name__ == "__main__":
    assert check(sys.argv[1], list(campaign())) == 80
    assert check(sys.argv[1], list(extra())) == 22
