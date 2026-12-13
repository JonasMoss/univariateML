#!/usr/bin/env python3
"""Assemble the isolated Lean 4.36 Stirling experiment from pinned upstream blobs.

Usage: prepare.py PROJECT_LEAN TAUCETI_436 TAUCETI_437 NEW_DIRECTORY
Pass dev/lean as PROJECT_LEAN and two local TauCeti Git checkouts. One Git
repository containing both commits can also be supplied twice. The output
directory must be new and outside the project. This script does no fetching.
"""

from __future__ import annotations

import argparse
from pathlib import Path
import shutil
import subprocess

HERE = Path(__file__).resolve().parent
BASE = "d91980bdc255e6e50506be147ad9bcb88eb9fcc0"
SECTOR = "97b56f484416b81c654b2d5de71e45d4369fedc7"


def blob(repo: Path, revision: str, path: str) -> bytes:
    return subprocess.check_output(
        ["git", "-C", str(repo), "cat-file", "blob", f"{revision}:{path}"]
    )


def adapt(path: str, source: str, newer: Path) -> str:
    """Line numbers refer to the immutable source blobs, counting from one."""

    def excerpt(name: str, start: int, stop: int) -> str:
        text = blob(newer, SECTOR, f"TauCeti/Analysis/{name}.lean").decode()
        return "".join(text.splitlines(keepends=True)[start - 1:stop])

    lines = source.splitlines(keepends=True)
    if path.endswith("/Complex/Sector/Bounds.lean"):
        lines[267] = lines[267].replace("arg_ofReal_mul hρ_pos _", "arg_real_mul _ hρ_pos")
        lines[392] = lines[392].replace(
            "arg_div_ofReal w hz0", "div_eq_mul_inv, ← ofReal_inv, arg_mul_real (inv_pos.mpr hz0) w"
        )
    elif path.endswith("/Bernoulli/Values.lean"):
        lines.insert(101,
            "theorem bernoulli_four : bernoulli 4 = -30⁻¹ := by decide +kernel\n"
            "theorem bernoulli_six : bernoulli 6 = 42⁻¹ := by decide +kernel\n\n")
    elif path.endswith("/Gamma/Digamma.lean"):
        lines.insert(30, excerpt("SpecialFunctions/Gamma/Basic", 658, 662) + "\n")
        lines.insert(11, "import Mathlib.Analysis.Complex.CauchyIntegral\n")
    elif path.endswith("/Gamma/GaussSeries.lean"):
        lines.insert(49, "\n" + excerpt("SpecialFunctions/Gamma/Basic", 312, 319))
    elif path.endswith("/Complex/IteratedDeriv.lean"):
        lines.insert(87, excerpt("Complex/IteratedDeriv", 169, 217) + "\n")
        lines.insert(33, "\nopen scoped ContDiff Topology\n\n")
    elif path.endswith("/Gamma/Stirling/Series.lean"):
        lines.insert(81, "\n" + excerpt("SpecialFunctions/Integrals/Basic", 707, 727) + "\n")
        lines.insert(25, "import TauCeti.Analysis.Calculus.Deriv.Complex\n"
                         "import TauCeti.NumberTheory.Bernoulli.Values\n")
    return "".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("project_lean", "base", "newer", "output"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    project = args.project_lean.resolve()
    out = args.output.resolve()
    if project.parent.parent in out.parents or out == project.parent.parent:
        parser.error("the experiment must be outside the univariateML checkout")
    if (project / "lean-toolchain").read_text().strip() != "leanprover/lean4:v4.36.0":
        parser.error("use univariateML's Lean 4.36.0 configuration")
    out.mkdir()
    for name in ("lakefile.toml", "lean-toolchain", "lake-manifest.json"):
        shutil.copyfile(project / name, out / name)
    (out / "LICENSE-TauCeti").write_bytes(blob(args.base, BASE, "LICENSE"))
    versions = {"base": (args.base, BASE), "sector": (args.newer, SECTOR)}
    for entry in (HERE / "sources.txt").read_text().splitlines():
        label, name = entry.split()
        if not name.startswith("TauCeti/") or ".." in Path(name).parts:
            raise ValueError(name)
        data = blob(*versions[label], name).decode()
        target = out / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(adapt(name, data, args.newer), encoding="utf-8")
    module = out / "UnivariateML/Generic/DigammaSector.lean"
    module.parent.mkdir(parents=True)
    for name in ("HalfPlaneDecay", "FlatExpansion", "EvenExpansion", "DigammaExpansion",
                 "SectorSeries", "DigammaSubstitution", "DigammaSubstitutionSector"):
        source = project / "UnivariateML/Generic" / f"{name}.lean"
        shutil.copyfile(source, module.parent / source.name)
    shutil.copyfile(HERE / "DigammaSector.lean", module)
    shutil.copyfile(HERE / "Audit.lean", out / "Audit.lean")


if __name__ == "__main__":
    main()
