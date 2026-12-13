#!/usr/bin/env python3
"""Check the final criterion against the project and isolated Stirling builds.

Run under the project's lake env after building both prerequisites.
The temporary import path combines modules without modifying either build.
"""

import argparse
import os
from pathlib import Path
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
PROJECT = HERE.parents[1]
LIB = Path(".lake/build/lib/lean")


def combine(view: Path, isolated: Path) -> None:
    for name in ("lean-toolchain", "lake-manifest.json", "lakefile.toml"):
        if (PROJECT / name).read_bytes() != (isolated / name).read_bytes():
            raise ValueError(f"incompatible builds: {name}")
    # Lean resolves each top-level namespace to a single directory. Give
    # identical shared modules the project's implementation in both proofs.
    for package in ("TauCeti", "UnivariateML"):
        for root in (PROJECT, isolated):
            base = root / LIB
            for src in (base / package).rglob("*.olean"):
                rel = src.relative_to(base)
                target = view / rel
                if target.exists():
                    source = rel.with_suffix(".lean")
                    if (PROJECT / source).read_bytes() != (isolated / source).read_bytes():
                        raise ValueError(f"conflicting modules: {source}")
                    continue
                target.parent.mkdir(parents=True, exist_ok=True)
                for suffix in (".olean", ".olean.private", ".olean.server", ".ir"):
                    part = src.with_suffix(suffix)
                    if part.is_file():
                        target.with_suffix(suffix).symlink_to(part)
    for module in ("Generic/DigammaSector", "Family/FellerParetoFinite"):
        if not (view / "UnivariateML" / (module + ".olean")).is_file():
            raise FileNotFoundError(f"build UnivariateML.{module.replace('/', '.')} first")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("isolated", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as folder:
        view = Path(folder)
        combine(view, args.isolated.resolve())
        env = dict(os.environ, LEAN_NUM_THREADS="1",
                   LEAN_PATH=os.pathsep.join((str(view), os.environ["LEAN_PATH"])))
        subprocess.run(["lean", "-DrelaxedAutoImplicit=false", "-DmaxSynthPendingDepth=3",
                        "-Dlinter.mathlibStandardSet=true", "-o", view / "FellerParetoComplete.olean",
                        "FellerParetoComplete.lean"], check=True, env=env, cwd=HERE)
        subprocess.run(["leanchecker", "-v", "FellerParetoComplete"], check=True, env=env, cwd=HERE)
        subprocess.run(["lean", "FamilyAudit.lean"], check=True, env=env, cwd=HERE)


if __name__ == "__main__":
    main()
