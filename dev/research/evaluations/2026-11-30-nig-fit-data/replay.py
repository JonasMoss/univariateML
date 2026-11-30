"""Replay TASK-601.3 with the C++ fitter and the TASK-601.2 NumPy samples.

From the worktree, run under /tmp/umvl-cpu/run nice -n 10 python3.
The compilation and all fits are serial.
"""
import argparse
from collections import Counter
import json
import math
from pathlib import Path
import subprocess

import numpy as np

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]
GOLDEN = ROOT / "univariateML-cpp/include/cppunivariate/distributions/nig/golden.json"
MATH = HERE.parent / "2026-11-30-nig-math-data/results.json"
STATUS = ("Ok", "Unbounded", "NormalLimit", "InvGaussLimit", "InvalidData",
          "InvalidFixed", "NumericalFailure")
PARAMS = ("alpha", "beta", "delta", "mu")


def finite(value):
    value = float(value)
    return value if math.isfinite(value) else None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--double", action="store_true")
    parser.add_argument("--output", type=Path, default=HERE / "results.json")
    parser.add_argument("--replicates", type=int, default=160)
    args = parser.parse_args()
    scratch = ROOT / "build/scratch"
    scratch.mkdir(parents=True, exist_ok=True)
    binary = scratch / "nig-replay"
    boost = subprocess.check_output(
        ["Rscript", "-e", 'cat(system.file("include", package="BH"))'], text=True)
    flags = ["-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS"] if args.double else []
    subprocess.run(["c++", "-std=c++17", "-O2", *flags, f"-I{boost}",
                    f"-I{ROOT}/univariateML-cpp/include", str(HERE / "probe.cpp"),
                    "-o", str(binary)], check=True)
    sample = json.loads(GOLDEN.read_text())["data"]
    examples = {
        "finite_witness": [-4, -1, -.5, -.2, 0, .2, .5, 1, 4],
        "symmetric_near_normal": [-2, -1, -.5, 0, .5, 1, 2],
        "ig": [-1, -.9, -.2, .1, .3, .7, 1.9],
        "constant": [1]*6,
        "third_above": [0, 0, 1, 2, 3],
        "third_equal": [0, 0, 1, 2, 3, 4],
        "third_below": [0, 0, 1, 2, 3, 4, 5],
        "half_above": [-1, 0, 0, 0, 1],
        "half_equal": [-2, -1, 0, 0, 0, 1],
        "half_below": [-2, -1, 0, 0, 0, 1, 2],
        "three_distinct": [-1, 0, 1],
    }
    examples["ig_reflected"] = [11 - 4*x for x in examples["ig"]]
    examples["small_scale"] = [math.ldexp(x, -500) for x in examples["finite_witness"]]
    examples["large_scale"] = [math.ldexp(x, 500) for x in examples["finite_witness"]]
    cases = [(f"holds:{mask}", mask, [2, .5, 1, 0], sample) for mask in range(16)]
    cases += [(name, 0, [0]*4, data) for name, data in examples.items()]
    cases += [("normal_held_mu", 8, [0]*4, [-2, -2, 2, 2]),
              ("normal_held_beta_mu", 10, [0, .75, 0, 0], [-2, -2, 2, 2])]
    rng = np.random.default_rng(6012)
    # Advance the stream by the same smaller samples as the math replay.
    for n in (12, 30, 100, 300):
        rng.normal(size=(160, n))
    cases += [(f"normal:{i}", 0, [0]*4, rng.normal(size=1000))
              for i in range(args.replicates)]
    input_path = scratch / "nig-replay-input.txt"
    with input_path.open("w") as stream:
        for _, mask, held, data in cases:
            print(len(data), mask, *held, *data, file=stream)
    rows = {}
    with input_path.open() as stream, subprocess.Popen(
            [str(binary)], stdin=stream, stdout=subprocess.PIPE, text=True) as process:
        for (label, mask, _, _), line in zip(cases, process.stdout):
            fields = line.split()
            status, kind, reason, certified = fields[:4]
            estimates = dict(zip(PARAMS, map(finite, fields[4:8])))
            rows[label] = dict(status=STATUS[int(status)], kind=kind, reason=reason,
                               certified=bool(int(certified)), estimates=estimates,
                               loglik=finite(fields[8]), limit_model=fields[9],
                               limit_loglik=finite(fields[10]), iterations=int(fields[11]),
                               seconds=float(fields[12]), attainment_proved=bool(int(fields[13])),
                               competing_boundary_loglik_upper=finite(fields[14]),
                               limit_coef=list(map(float, fields[15:])))
            if label.startswith("normal:") and int(label[7:]) % 20 == 19:
                print(label, flush=True)
        if process.wait() or len(rows) != len(cases):
            raise RuntimeError(f"probe returned {len(rows)} of {len(cases)} rows")
    old = json.loads(MATH.read_text())["simulation"]["1000"]["rows"]
    paired = Counter((old[i]["label"], rows[f"normal:{i}"]["status"])
                     for i in range(args.replicates))
    result = dict(seed=6012, double_only=args.double,
                  normal_cross_tab={f"{a}/{b}": c for (a, b), c in sorted(paired.items())},
                  cases=rows)
    args.output.write_text(json.dumps(result, indent=2, allow_nan=False)+"\n")
    print(result["normal_cross_tab"])


if __name__ == "__main__":
    main()
