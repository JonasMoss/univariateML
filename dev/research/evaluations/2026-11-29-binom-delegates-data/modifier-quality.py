"""Run the symbolic quality harness on the retired modifier goldens."""

from pathlib import Path
import shutil
import sys
from tempfile import TemporaryDirectory

import yaml

from quality.harness import check


def main():
    base = yaml.safe_load((check.DISTS / "binom/README.md").read_text().split("---", 2)[1])
    fixtures = check.ROOT / "univariateML-cpp/tests/modifiers/fixtures"
    size, prob = base["params"]
    lower = {"name": "a", "domain": "(-inf, inf)", "simulate": 0}
    upper = {"name": "b", "domain": "(-inf, inf)", "simulate": 10}
    inflation = {"name": "pi", "role": "probability", "domain": "[0, 1]", "simulate": 0.4}
    modifiers = {
        "tbinom": {
            "params": [prob, lower, upper, size],
            "support": {"lower": "Max(0, floor(a) + 1)", "upper": "Min(size, floor(b))"},
            "log_density": base["log_density"],
        },
        "zib": {
            "params": [size, prob, inflation],
            "support": base["support"],
            "log_density": (
                "Piecewise((log(pi + (1 - pi) * (1 - prob)**size), Eq(x, 0)), "
                f"(log(1 - pi) + ({base['log_density']}), True))"
            ),
        },
    }
    # Modifier fixture README files only declare support type. Supply the
    # parameters and log density in scratch so the ordinary harness can run.
    with TemporaryDirectory(prefix="binom-modifier-quality-") as scratch:
        check.DISTS = Path(scratch)
        for name, meta in modifiers.items():
            folder = check.DISTS / name
            folder.mkdir()
            (folder / "README.md").write_text("---\n" + yaml.safe_dump(meta) + "---\n")
            shutil.copyfile(fixtures / name / "golden.json", folder / "golden.json")
        shutil.copyfile(fixtures / "tbinom/spec.py", check.DISTS / "tbinom/spec.py")
        sys.argv = [sys.argv[0], "check", *modifiers]
        return check.main()


if __name__ == "__main__":
    raise SystemExit(main())
