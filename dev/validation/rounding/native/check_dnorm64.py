"""Compare native joint discretized normal words with separate Python fits."""
import argparse
from collections import Counter
import json
from pathlib import Path
import random
import subprocess
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from check_dnorm_joint import FIXTURES, LOW, HIGH, reference
from dnorm_joint import verify, replay
from verifier import bits


def campaign():
    rng = random.Random(90)
    for n in (2, 5, 20, 64):
        for low, high in ((-2, 2), (HIGH-100, HIGH), (LOW, HIGH)):
            for _ in range(10):
                yield [rng.randint(low, high) for _ in range(n)]


def check(exe, stress):
    independent = [[0, 2], [-3, -1], [-4, 0, 3], [0, 0, 1, 3], [-5, -4, -4, 7]]
    if stress:
        samples = list(campaign())
    else:
        samples = [[]] + [json.loads(row)["inputs"] for row in FIXTURES.read_text().splitlines()]
        samples.extend(independent)
        samples.extend([[3, 1, 0], [-3, -3, 2, 2], [HIGH, LOW, LOW, HIGH]])
        for k in (2**52, 2**52+1):
            samples.extend([[k, k+2], [-k-1, -k-3]])
        samples.append(list(range(4097)))
    data = "".join(" ".join(map(str, xs))+"\n" for xs in samples)
    lines = subprocess.check_output([exe], input=data, text=True).splitlines()
    totals = Counter()
    for xs, line in zip(samples, lines, strict=True):
        if len(xs) > 4096:
            expected = "inconclusive"
        else:
            result = verify(xs)
            expected = result.get("decision", result["outcome"])
            if xs and not replay(result):
                raise AssertionError(result)
            if expected == "certified":
                words = result["words"]
                if xs in independent and words != reference(xs, words):
                    raise AssertionError((xs, words))
                if xs == [LOW, HIGH] and words["mean"] != bits(0.):
                    raise AssertionError(words)
                expected += f" {words['mean']} {words['sd']}"
        if line != expected:
            raise AssertionError((xs, line, expected))
        totals[line.split()[0]] += 1
    return totals


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    print(check(args.exe.resolve(), args.campaign))
