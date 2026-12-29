"""Compare the 1,800 pilot predictions with certified C++ fits (#134)."""
from collections import Counter
from pathlib import Path
import os
import runpy
import shlex
import subprocess
import tempfile

import numpy as np


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
PROBE = r"""
#include "cppunivariate/distributions/lst/mle.hpp"
#include <iostream>
#include <vector>
int main() {
  namespace um = cppunivariate;
  int n;
  while (std::cin >> n) {
    std::vector<double> x(n);
    for (auto& v : x) if (!(std::cin >> v)) return 1;
    const auto fit = um::lst_mle({x.data(),x.size()});
    const auto result = um::outcome(fit);
    if (!result.certified) std::cout << "undecided\n";
    else if (fit.status == um::LstStatus::Ok) std::cout << "finite\n";
    else if (fit.status == um::LstStatus::NormalBoundary) std::cout << "normal\n";
    else return 2;
  }
}
"""


def pilot_samples(study, pilot):
    rng = np.random.default_rng(42520261127)
    samples = []
    for family in ("std", "lst"):
        for params in pilot["DESIGNS"][family]:
            for n in study["SIZES"]:
                for _ in range(200):
                    sample = pilot["draw"](rng, family, params, n)
                    if family == "lst":
                        samples.append(sample)
    return samples


def main():
    study = runpy.run_path(str(HERE / "2026-12-29-student-existence.py"))
    pilot = runpy.run_path(str(study["BASELINE"].with_name("pilot.py")))
    samples = pilot_samples(study, pilot)
    before = [pilot["symmetric_student"](row, 1) for row in samples]
    after = [study["classify"](row) for row in samples]
    assert all(old == ("attain" if new == "finite" else "gap")
               for old, new in zip(before, after))
    inputs = "".join(f"{len(row)} " + " ".join(map(str, row)) + "\n" for row in samples)
    with tempfile.TemporaryDirectory() as tmp:
        binary = Path(tmp) / "fit"
        flags = shlex.split(os.environ.get("CPPFLAGS", ""))
        compiler = shlex.split(os.environ.get("CXX", "c++"))
        subprocess.run([*compiler, *flags, "-std=c++17", "-O1", "-IunivariateML-cpp/include",
                        "-x", "c++", "-", "-o", binary], input=PROBE, text=True, cwd=ROOT, check=True)
        fits = subprocess.check_output([binary], input=inputs, text=True).splitlines()
    assert len(fits) == len(samples) == 1800
    print(Counter(zip(after, fits)))
    for i, (test, fit) in enumerate(zip(after, fits)):
        assert test == "gap" or fit == "undecided" or test == fit, (i, test, fit)


if __name__ == "__main__":
    main()
