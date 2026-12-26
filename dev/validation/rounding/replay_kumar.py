"""Generate untrusted rational Kumaraswamy witnesses and replay in Lean."""
from fractions import Fraction
from pathlib import Path
import subprocess
import sys

from mpmath import mp

from transformed import verify
from verifier import bits, cell, decode

HERE = Path(__file__).resolve().parent
SAMPLES = ((.375, .625), (.25, .5, .75), (.3, .55, .85), (.25, .25, .75), (.5, .5))


def vector(items):
    return "![" + ", ".join(map(str, items)) + "]"


def box(value, precision):
    # The dyadic margins increase after each transformation. Lean independently
    # checks every enclosure, including the propagation of input uncertainty.
    unit = 1 << precision
    k = int(mp.floor(value * unit))
    return f"⟨{k-1}/{unit}, {k+2}/{unit}⟩"


def probe(a, logs):
    u = mp.mpf(a.numerator) / a.denominator
    q = [mp.exp(u*z) for z in logs]
    powers = vector(box(t, 100) for t in q)
    tails = vector(box(mp.log1p(-t), 90) for t in q)
    return f"⟨{a}, {powers}, {tails}⟩"


def candidate(xs, held=None):
    result = verify(xs, "kumar", held=held)
    if result["decision"] != "certified":
        raise ValueError(result)
    return result["coefficients"]


def guards(case, xs, propose=candidate):
    n = len(xs)
    logs = [mp.log(mp.mpf(t)) for t in xs]
    words = [int(bits(t), 16) for t in xs]
    yield f"private def x{case} : Fin {n} → ℕ := {vector(words)}"
    yield f"private def z{case} : Fin {n} → Box := {vector(box(z, 108) for z in logs)}"

    def define(name, value):
        return f"private def {name}{case} : Probe {n} := {probe(value, logs)}"

    def tests(check, a, b, vary):
        yield f"#guard decide ({check} {a} {b})"
        for i in vary:
            for step in (-1, 1):
                pair = [a, b]
                pair[i] += step
                yield f"#guard !decide ({check} {pair[0]} {pair[1]})"

    args = f"5 34 x{case} z{case}"
    if min(xs) != max(xs):
        joint = propose(xs)
        a, b = (int(joint[k]["candidate"], 16) for k in ("a", "b"))
        lo, hi = map(Fraction, joint["a"]["bounds"])
        pad = Fraction(1, 2**74)
        yield define("l", lo-pad)
        yield define("r", hi+pad)
        check = f"Accept {args} l{case} r{case}"
        yield from tests(check, a, b, (0, 1))
        if case == 0:
            # Corrupt each layer separately, preserving the proposed words.
            for key, val in (("x0", f"![0, {words[1]}]"),
                             ("z0", "(fun _ => ⟨0,0⟩)"),
                             ("l0", "({l0 with q := fun _ => ⟨0,0⟩})"),
                             ("r0", "({r0 with y := fun _ => ⟨0,0⟩})"),
                             ("l0", "r0")):
                yield f"#guard !decide ({check.replace(key, val)} {a} {b})"
        held_a = decode(joint["a"]["candidate"])
    else:
        held_a = 1.
    second = propose(xs, {"a": held_a})
    bv = int(second["b"]["candidate"], 16)
    yield define("p", Fraction(held_a))
    yield from tests(f"HeldA {args} p{case}", int(bits(held_a), 16), bv, (1,))
    if case == 0:
        yield f"#guard !decide (HeldA {args} p0 {a+1} {bv})"
    if case == 0 and bv != b+1:
        raise AssertionError("expected one-step double rounding regression")

    held_b = .75 if case % 2 == 0 else 1.5
    first = propose(xs, {"b": held_b})
    av = first["a"]["candidate"]
    cuts = cell(decode(av))
    # Stay inside open midpoint boundaries for odd words.
    inset = Fraction(1, 2**78)
    yield define("u", cuts.lower + inset)
    yield define("v", cuts.upper - inset)
    yield from tests(f"HeldB {args} u{case} v{case}", int(av, 16), int(bits(held_b), 16), (0,))


def source(propose=candidate):
    yield "import UnivariateML.Family.KumaraswamyCheck"
    yield "open UnivariateML.Kumaraswamy.Check UnivariateML.Generic.RationalExp"
    with mp.workprec(200):
        for case, xs in enumerate(SAMPLES):
            yield from guards(case, xs, propose)


if __name__ == "__main__":
    text = "\n".join(source())+"\n"
    if sys.argv[1:] == ["--emit"]:
        print(text, end="")
    else:
        subprocess.run(["lean", "--stdin"], input=text, text=True, check=True,
                       cwd=HERE.parents[1]/"lean")
        print(text.count("#guard decide"), "accepted,", text.count("#guard !decide"), "rejected")
