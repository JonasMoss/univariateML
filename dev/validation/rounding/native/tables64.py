"""Rebuild the small range-reduction tables and check both parts in Arb."""
from fractions import Fraction
from pathlib import Path
from flint import arb, ctx

ctx.prec = 256


def nearest(x):
    def rounded(y):
        m, e = map(int, y.man_exp())
        return float(Fraction(m) * Fraction(2)**e)
    a = rounded(x.lower())
    b = rounded(x.upper())
    if a.hex() != b.hex():
        raise ArithmeticError("ambiguous double")
    return a


def split(x):
    a = nearest(x)
    b = nearest(x-arb(a))
    if not abs(x-arb(a)-arb(b)) <= abs(x)*arb(2)**-105:
        raise ArithmeticError("constant error")
    return "{" + a.hex() + ", " + b.hex() + "}"


def table(name, entries):
    return ("inline constexpr DD " + name + "[] = {\n" +
            "".join("  " + split(x) + ",\n" for x in entries) + "};\n")


ln2 = arb(2).log()
text = """// Generated with tables64.py. Include after defining DD.
#pragma once
namespace profile64::detail {
"""
text += "inline constexpr DD ln2 = " + split(ln2) + ";\n"
text += table("log_grid", ((arb(i)/128).log() for i in range(128, 257)))
text += table("exp_grid", ((i*ln2/128).exp() for i in range(128)))
text += "}  // namespace profile64::detail\n"
Path(__file__).with_name("tables64.hpp").write_text(text)
