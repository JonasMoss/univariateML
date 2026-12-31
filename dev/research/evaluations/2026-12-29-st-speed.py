"""Compare public skew-t fits (#161) and independently evaluate their likelihoods."""
import argparse
import csv
import json
import math
from pathlib import Path

import numpy as np
from scipy.special import stdtr
from scipy.stats import norm, t


def read(path):
    with path.open() as f:
        rows = list(csv.DictReader(f, delimiter="\t"))
    assert len(rows) == 37
    return {row["sample"]: row for row in rows}


def likelihood(name, row, sample):
    xi, omega, alpha, nu = (float(row[k]) for k in ("xi", "omega", "alpha", "nu"))
    z = (np.asarray(sample) - xi) / omega
    if math.isinf(nu):
        assert alpha == 0
        return math.fsum(norm.logpdf(z) - math.log(omega))
    base = t.logpdf(z, nu) + math.log(2) - math.log(omega)
    if math.isinf(alpha):
        assert np.all(z * math.copysign(1, alpha) >= 0)
        # At a held endpoint, the pointwise skew limit retains the half factor.
        if name == "endpoint":
            base[z == 0] -= math.log(2)
        return math.fsum(base)
    h = alpha * z * np.sqrt((nu + 1) / (nu + z*z))
    return math.fsum(base + np.log(stdtr(nu + 1, h)))


def check_witnesses(fits):
    center = 1e300
    scale = 8 * math.ulp(center)
    far = [center + scale*z for z in (-3, -1, -.25, .125, .75, 2, 4)]
    for name, sample in (("scale_stop", [0, 1, 2, 4]), ("budget", far), ("ambiguous", [1, 2])):
        witnesses = fits[name]["candidates"].split("|")[1:]
        assert len(witnesses) == (2 if name == "ambiguous" else 1)
        for witness in witnesses:
            model, lo, hi, *coef = map(float, witness.split(","))
            if model == 27:  # Half-t witness stores location, df and scale.
                coef = [coef[0], coef[2], math.inf, coef[1]]
            else:
                assert model == 0
            row = dict(zip(("xi", "omega", "alpha", "nu"), coef, strict=True))
            value = likelihood(name, row, sample)
            assert lo <= value <= hi, (name, lo, value, hi)


def compare(folder):
    before, after = [read(folder / f"{stem}.tsv") for stem in ("old", "new")]
    golden = json.loads(Path("univariateML-cpp/include/cppunivariate/distributions/st/golden.json").read_text())
    masks = [f"golden{j}" for j in range(16)]
    right = [0, .1, .2, .4, 3]
    skew = [-3, -.2, .1, .8, 2, 5, 12]
    samples = {name: golden["data"] for name in masks}
    samples.update(normal=[-2, -1, 0, 1, 2], cauchy=[-1000, -10, -1, 0, 1, 10, 1000],
                   ambiguous=[1, 2], endpoint=right, separated=[-1e6, -2, -1, 0, .3, 1, 1.4, 8],
                   heavy=[-80, -7, -.5, 0, .4, 2, 17, 180], right=right, right_free=right,
                   left=np.negative(right), left_free=np.negative(right), positive=skew,
                   negative=np.negative(skew))
    assert before.keys() == after.keys() and len(after) == 37
    for name, row in after.items():
        diff = [k for k in row if k not in ("cpu_s", "wall_s") and row[k] != before[name][k]]
        assert not diff, (name, diff)
    for mask, name in enumerate(masks):
        row = after[name]
        assert row["status"] == "0"
        if mask < 4:
            assert row["certified"] == "0"
        for j, key in enumerate(("xi", "omega", "alpha", "nu")):
            if mask & (1 << j):
                assert float(row[key]) == golden["estimates"][key]
    assert after["ambiguous"]["tie"] == "1" and after["budget"]["stop_budget"] == "1"
    check_witnesses(after)
    errors = {}
    for name, sample in samples.items():
        expected = likelihood(name, after[name], sample)
        error = abs(float(after[name]["logLik"]) - expected)
        assert error <= 1e-10 + 1e-13*abs(expected), (name, expected, error)
        errors[name] = error
    print(f"Matched {len(after)} fits. Checked {len(samples)} likelihoods and four witness intervals.")
    print(f"Absolute errors on ambiguous fit {errors.pop('ambiguous'):.4g}, maximum elsewhere {max(errors.values()):.4g}")
    binding = folder / "binding.tsv"
    if binding.exists():
        with binding.open() as f:
            rows = list(csv.DictReader(f, delimiter="\t"))
        assert len(rows) == len(masks)
        for j, row in enumerate(rows):
            assert int(row["mask"]) == j and row["outcome"] == "ok"
            assert row["certified"] == after[masks[j]]["certified"]
            assert row["logLik"] == after[masks[j]]["logLik"]
        print("Matched all 16 native binding results.")
    for group in [[m] for m in masks[:4]] + [masks[:4], masks]:
        times = [sum(float(data[m]["wall_s"]) for m in group) for data in (before, after)]
        print(f"{group[0]}..{group[-1]}  {times[0]:.3f} s -> {times[1]:.3f} s  {times[0]/times[1]:.2f}x")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    default = Path(__file__).with_name(Path(__file__).stem + "-data")
    parser.add_argument("folder", type=Path, nargs="?", default=default)
    compare(parser.parse_args().folder)
