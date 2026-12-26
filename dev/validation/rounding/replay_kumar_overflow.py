"""Replay all native Kumaraswamy overflows and both sides of the last-cell sweep."""
from fractions import Fraction
import json
import subprocess
import sys

from mpmath import mp

from check_kumar import LOW
from replay_kumar import HERE, box, vector
from transformed import verify
from verifier import bits, decode


def witness(a, logs, tight):
    u = mp.mpf(a.numerator) / a.denominator
    powers = []
    for z in logs:
        # No need to evaluate an astronomically small exponential.
        # Lean verifies the upper bound using the sign after shifting.
        if u*z < -714:
            powers.append("⟨0,1/2^1024⟩")
        else:
            powers.append(box(mp.exp(u*z), 1024 + (115 if tight else 72)))
    return f"⟨{a}, {vector(powers)}⟩"


def cases():
    for row in map(json.loads, (HERE / "native/kumar64.jsonl").read_text().splitlines()):
        transition = (row["group"] == "transition" or
                      row["group"] == "edge" and not row["held"] and
                      abs(int(row["inputs"][0], 16)-int(bits(LOW), 16)) <= 1)
        if row["status"] == "out_of_range" or transition:
            yield row, transition


def guards(case, row, transition):
    xs = [decode(w) for w in row["inputs"]]
    logs = [mp.log(mp.mpf(x)) for x in xs]
    n = len(xs)
    words = vector(int(w, 16) for w in row["inputs"])
    yield f"private def x{case} : Fin {n} → ℕ := {words}"
    yield f"private def z{case} : Fin {n} → Box := {vector(box(t, 150) for t in logs)}"
    args = f"44 x{case} z{case} l{case}"
    if transition:
        # Only use the untrusted a bracket, even when Arb detects b overflow.
        lo, hi = map(Fraction, verify(xs, "kumar")["coefficients"]["a"]["bounds"])
        pad = Fraction(1, 2**75)
        a = lo-pad
    else:
        # Put the largest log power near -711. No estimate of the root is needed.
        a = Fraction(int(mp.floor(711 * 2**80 / -max(logs))), 2**80)
    yield f"private def l{case} : Witness {n} := {witness(a, logs, transition)}"
    if row["held"]:
        held = int(row["held"]["a"], 16)
        yield f"#guard decide (HeldOverflow {args} {held})"
        yield f"#guard !decide (HeldOverflow {args} 1)"
    elif row["status"] == "out_of_range":
        yield f"#guard decide (Overflow {args})"
        if transition:
            yield f"#guard !decide (Overflow 44 x{case} z{case} " \
                  f"({{l{case} with q := fun _ => ⟨0,0⟩}}))"
    else:
        yield f"private def r{case} : Witness {n} := {witness(hi+pad, logs, True)}"
        first, second = (int(w, 16) for w in row["words"])
        pair = f"Pair {args} r{case}"
        yield f"#guard decide ({pair} {first} {second})"
        yield f"#guard !decide (Overflow {args})"
        for step in (-1, 1):
            yield f"#guard !decide ({pair} {first+step} {second})"
            yield f"#guard !decide ({pair} {first} {second+step})"


def source():
    yield "import UnivariateML.Family.KumaraswamyOverflow"
    yield "open UnivariateML.Kumaraswamy.Check.Tail UnivariateML.Generic.RationalExp"
    with mp.workprec(240):
        for i, (row, tight) in enumerate(cases()):
            yield from guards(i, row, tight)


if __name__ == "__main__":
    text = "\n".join(source())+"\n"
    expected = {"Overflow": 27, "HeldOverflow": 4, "Pair": 9}
    counts = {name: text.count(f"#guard decide ({name} ") for name in expected}
    if counts != expected or text.count("#guard !decide") != 58:
        raise AssertionError("incomplete native overflow fixtures")
    if sys.argv[1:] == ["--emit"]:
        print(text, end="")
    else:
        subprocess.run(["lean", "--stdin"], input=text, text=True, check=True,
                       cwd=HERE.parents[1]/"lean")
        for name, count in counts.items():
            print(name, count)
        print("Rejected", text.count("#guard !decide"))
