"""Replay CMP and CMB native words with integer dispersion or exact endpoint checks."""
import argparse
from pathlib import Path
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from verifier import bits


def cases(model):
    # Fixed size or CMP prefix length, integer dispersion, observations.
    if model == "cmp":
        for nu, n in enumerate((0, 40, 32, 28, 24)):
            yield n, nu, [1, 2]
        yield 0, 2, [0, 0]
        yield 0, 0, [0, 0]
        yield 0, 0, [2**63-1]
    else:
        yield 10, 0.5, [0, 0]
        yield 10, -0.5, [10]
        for nu in (-7, -2, 0, 1, 2, 3):
            yield 8, nu, [1, 2, 3, 8, 8]
        for nu in (1074, 1075, 1076):
            for xs in ([0, 1], [1, 2]):
                yield 2, nu, xs


def guards(exe, model):
    yield f"import UnivariateML.Family.{model.upper()}Check"
    yield f"open UnivariateML.{model.upper()}.Check"
    for n, nu, xs in cases(model):
        # Keep the native and Lean samples identical. Fin literals wrap.
        assert xs and all(0 <= x < 2**63 for x in xs)
        assert model != "cmb" or max(xs) <= n
        assert float(nu) == nu
        if model == "cmp" or (max(xs) > 0 and min(xs) < n):
            assert isinstance(nu, int)
        prefix = f"{n} " if model == "cmb" else ""
        request = prefix + bits(float(nu)) + " " + " ".join(map(str, xs)) + "\n"
        status, word, *domain = subprocess.check_output([exe], text=True, input=request).split()
        assert status == "certified", (request, status)
        a = int(word, 16)
        if model == "cmp":
            assert domain == [str(int(nu != 0 or a < int(bits(1.), 16)))]
        if model == "cmb":
            pred = (f"Endpoint {n} !{xs}" if max(xs) == 0 or min(xs) == n
                    else f"Accept {n} ({nu}) !{xs}")
        elif nu == 0:
            pred = f"Geometric !{xs}"
        elif max(xs) == 0:
            pred = f"Zero !{xs} {nu}"
        else:
            pred = f"Accept !{xs} {nu} {n}"
        yield f"#guard decide ({pred} {a})"
        yield f"#guard !decide ({pred} {a ^ 1})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("model", choices=("cmp", "cmb"))
    parser.add_argument("exe", type=Path)
    args = parser.parse_args()
    source = "\n".join(guards(args.exe.resolve(), args.model))+"\n"
    subprocess.run(["lean", "--stdin"], input=source, text=True, check=True,
                   cwd=HERE.parents[2]/"lean")
    print(args.model, source.count("#guard decide"), "accepted,",
          source.count("#guard !decide"), "rejected")
