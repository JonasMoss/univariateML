"""Compare native discrete Weibull decisions and both words with Arb replay."""
import argparse
from collections import Counter
import json
from pathlib import Path
import random
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from check_dweibull_joint import FIXTURES, reference
from dweibull_joint import replay, verify


def cases(campaign):
    if campaign:
        rng = random.Random(90)
        for n in (2, 5, 20, 64):
            for top in (5, 100, 2**62):
                for _ in range(10):
                    yield [rng.randrange(top+1) for _ in range(n)]
        return
    for line in FIXTURES.read_text().splitlines():
        yield json.loads(line)["inputs"]
    top = 2**63-1
    yield from ([], [-1], [top, -2**63], [top], [top, top-1], [top, top-2],
                [0, top], [0, 1, top], [5, 3, 1, 1], [0, 2, 0, 2])


def check(exe, campaign):
    samples = list(cases(campaign))
    data = "".join(" ".join(map(str, xs))+"\n" for xs in samples)
    lines = subprocess.check_output([exe], input=data, text=True).splitlines()
    for xs, line in zip(samples, lines, strict=True):
        record = verify(xs)
        status = record.get("decision", record["outcome"])
        if status in ("certified", "unattained") and not replay(record):
            raise AssertionError(record)
        expected = [status]
        if status == "certified":
            words = record["words"]
            expected += [words["shape1"], words["shape2"], str(int(record["candidate_in_domain"]))]
            if not campaign and max(xs) <= 5 and reference(xs, words) != words:
                raise AssertionError(("mpmath", record))
        if line.split() != expected:
            raise AssertionError((xs, line, expected))
        yield status


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    exe = args.exe.resolve()
    # Over budget, invalid and unattained checks precede any numerical work.
    data = "0 " * 4096
    result = subprocess.check_output([exe], input="".join(data+x+"\n" for x in ("2", "-1", "1")),
                                     text=True)
    if result.splitlines() != ["inconclusive", "invalid_input", "unattained"]:
        raise AssertionError(result)
    print(Counter(check(exe, args.campaign)))
