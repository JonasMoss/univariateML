#!/usr/bin/env python3
"""Build project targets with Lake and pinned dependencies on Linux x86-64."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import subprocess
import tempfile

PROJECT = Path(__file__).resolve().parents[1] / "lean"
LIBRARIES = ("UnivariateML", "Asymptotics", "TauCeti", "PaperLib")
VERSION = "4.36.0"
SHA256 = "2b7ab1ed8b92d2e6abfaf41344823b510064dbc9c0260cac73eb496ab2dea6eb"


def run(*args, cwd, capture=False):
    return subprocess.run(args, cwd=cwd, check=True, text=True,
                          stdout=subprocess.PIPE if capture else None).stdout


def checkout(dest, package):
    url, rev = package["url"], package["rev"]
    if not dest.exists():
        dest.parent.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(dir=dest.parent) as tmp:
            run("git", "init", "-q", cwd=tmp)
            run("git", "remote", "add", "origin", url, cwd=tmp)
            run("git", "-c", "pack.threads=1", "fetch", "--depth=1", "origin", rev, cwd=tmp)
            run("git", "checkout", "-q", "--detach", "FETCH_HEAD", cwd=tmp)
            Path(tmp).rename(dest)
    if (run("git", "rev-parse", "HEAD", cwd=dest, capture=True).strip() != rev
            or run("git", "remote", "get-url", "origin", cwd=dest, capture=True).strip() != url
            or run("git", "status", "--porcelain", "-uno", cwd=dest, capture=True)):
        raise SystemExit(f"Unexpected checkout in {dest}. Use a fresh --root.")


def install(root):
    root.mkdir(parents=True, exist_ok=True)
    release = f"lean-{VERSION}-linux"
    tools = root / release / "bin"
    os.environ.update(LEAN_NUM_THREADS="1", PATH=f"{tools}:{os.environ['PATH']}",
                      MATHLIB_CACHE_DIR=str(root / "cache"), MATHLIB_CACHE_PARALLEL_MAX="8")
    if not tools.parent.exists():
        archive = root / (release + ".tar.zst")
        url = f"https://github.com/leanprover/lean4/releases/download/v{VERSION}/{archive.name}"
        run("curl", "-fsSL", "--retry", "3", "-o", archive, url, cwd=root)
        with archive.open("rb") as stream:
            if hashlib.file_digest(stream, "sha256").hexdigest() != SHA256:
                raise SystemExit("Lean release checksum mismatch")
        with tempfile.TemporaryDirectory(dir=root) as tmp:
            run("tar", "--zstd", "-xf", archive, cwd=tmp)
            (Path(tmp) / release).rename(tools.parent)
    version = run(tools / "lean", "--version", cwd=root, capture=True)
    if f"version {VERSION}," not in version:
        raise SystemExit(f"Unexpected toolchain in {tools}")
    print(version.strip(), flush=True)
    manifest = json.loads((PROJECT / "lake-manifest.json").read_text())
    packages = manifest["packages"]
    mathlib = root / "mathlib"
    checkout(mathlib, next(p for p in packages if p["name"] == "mathlib"))
    pinned = json.loads((mathlib / "lake-manifest.json").read_text())["packages"]
    actual = {(p["name"], p["url"], p["rev"]) for p in packages if p["name"] != "mathlib"}
    if actual != {(p["name"], p["url"], p["rev"]) for p in pinned}:
        raise SystemExit("Project pins differ from Mathlib's dependencies. Review before running.")
    # Lake accepts path overrides for both direct and inherited dependencies.
    # Leave the tracked manifest and any workstation package tree alone.
    for dep in packages:
        path = mathlib
        if dep["name"] != "mathlib":
            path = mathlib / ".lake/packages" / dep["name"]
            checkout(path, dep)
        dep.update(type="path", dir=str(path))
    overrides = root / "packages.json"
    overrides.write_text(json.dumps(manifest))
    return mathlib, overrides


def mathlib_imports():
    # Scan the entire project, including vendored sources, on the first build.
    pattern = re.compile(r"^\s*(?:public\s+)?import\s+(?:all\s+)?(Mathlib(?:\.\w+)*)\b", re.M)
    files = list(PROJECT.glob("*.lean"))
    for library in LIBRARIES:
        files.extend((PROJECT / library).rglob("*.lean"))
    return sorted({name for file in files for name in pattern.findall(file.read_text())})


def target(arg):
    if arg.endswith(".lean"):
        path = Path(arg).resolve()
        if not path.is_relative_to(PROJECT) or not path.is_file():
            raise argparse.ArgumentTypeError(f"Expected a project source file: {arg}")
        arg = ".".join(path.relative_to(PROJECT).with_suffix("").parts)
    if arg.split(".")[0] not in LIBRARIES or not all(p.isidentifier() for p in arg.split(".")):
        raise argparse.ArgumentTypeError(f"Expected a project module or library: {arg}")
    return arg


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path("/workspace/lean-cloud"))
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--all", action="store_true", help="build all four libraries")
    mode.add_argument("--setup", action="store_true", help="provision and verify dependencies only")
    parser.add_argument("targets", type=target, nargs="*", help="module names or project .lean files")
    args = parser.parse_args()
    if args.targets and (args.all or args.setup):
        parser.error("Pass targets, --all or --setup separately.")
    root = args.root.resolve()
    if (root.is_relative_to(PROJECT.parents[1]) or platform.system() != "Linux"
            or platform.machine() != "x86_64"):
        parser.error("Use Linux x86-64 and a private root outside the repository.")
    if (PROJECT / "lean-toolchain").read_text().strip() != f"leanprover/lean4:v{VERSION}":
        parser.error("Review the release and checksum for the new toolchain.")
    os.sched_setaffinity(0, sorted(os.sched_getaffinity(0))[:4])
    os.nice(10)
    mathlib, overrides = install(root)
    imports = mathlib_imports()
    lib = mathlib / ".lake/build/lib/lean"
    if args.setup or any(not lib.joinpath(*name.split(".")).with_suffix(".olean").exists()
                         for name in imports):
        run("lake", "build", "cache", cwd=mathlib)
        run("lake", "env", ".lake/build/bin/cache", "get", *imports, cwd=mathlib)
    lake = ["lake", f"--packages={overrides}"]
    if args.setup:
        run(*lake, "--no-build", "build", *imports, cwd=PROJECT)
        return
    targets = LIBRARIES if args.all else args.targets or ["UnivariateML.Generic.D8ExpInteger"]
    run(*lake, "--fail-fast", "build", *targets, cwd=PROJECT)


if __name__ == "__main__":
    main()
