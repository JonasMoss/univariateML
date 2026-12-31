"""Check nearest binary64 words for skew-family constants, independently of fitting."""
from fractions import Fraction as Q
from math import nextafter, pi
from pathlib import Path
import sys

from mpmath import mp

from arb_replay import rat, replay
from gamma_ratio import ratio
from gengamma_profile import logarithms
from verifier import bits, cell, decode


def proposal(family, shape):
    """Direct high-precision formulas supply untrusted candidate words."""
    with mp.workprec(384):
        p = mp.mpf(shape)
        if family == "SGED":
            v = mp.gamma(2/p) / mp.sqrt(mp.gamma(1/p)*mp.gamma(3/p))
        elif family == "SSTD":
            v = mp.gamma((p-1)/2) / mp.gamma(p/2) * mp.sqrt((p-2)/mp.pi)
        else:
            v = mp.gamma((p+2)/2) / (mp.gamma((p+1)/2)*mp.sqrt(mp.pi))
        return float(v)


def check(exe):
    checks, cache = [], {}

    def witness(x, y):
        if (x,y) not in cache:
            name = f"ratio{len(cache)}"
            term, _, _ = ratio(exe, x, y)
            checks.append(f"def {name} : UnivariateML.GammaRatioCheck.Witness := {term}")
            cache[x,y] = name
        return cache[x,y]

    cases = {
        "SGED": [.5, .9, 1., 2., pi, 17.25],
        "SSTD": [nextafter(2.,3.), 2.25, 3., pi, 10., 128.],
        "ST": [.125, 1., 2., pi, 7.5, 128.],
    }
    half = witness(Q(1,2), Q(1))
    for family, shapes in cases.items():
        for j, shape in enumerate(shapes):
            p = Q(shape)
            candidate = proposal(family, shape)
            word = int(bits(candidate), 16)
            cuts = cell(candidate)
            args = [cuts.lower, cuts.upper]
            if family == "SGED":
                a, d = witness(1/p,2/p), witness(2/p,3/p)
            elif family == "SSTD":
                a, d = witness((p-1)/2,p/2), half
                args.append(p-2)
            else:
                a, d = witness((p+1)/2,(p+2)/2), half
            # Supply genuine cuts for each wrong word as well. Rejection
            # must follow from the value comparison, even with valid logs.
            base = len(args)
            for wrong in (word-1, word+1):
                other = cell(decode(f"{wrong:016x}"))
                args.extend([other.lower, other.upper])
            _, logs = logarithms(exe, args)
            name = f"logs{family}{j}"
            checks.append(f"def {name} : Fin {len(args)} → UnivariateML.Generic.ArbReplay.LogBall := {logs}")
            gap = f" ({name} 2)" if family == "SSTD" else ""
            params = f"{a} {d}{gap}"
            bounds = f"⟨{name} 0,{name} 1⟩"
            checks.append(f"#guard decide ({family} {rat(p)} {params} {word} {bounds})")
            for i, wrong in enumerate((word-1, word+1)):
                k = base + 2*i
                other_bounds = f"⟨{name} {k},{name} {k+1}⟩"
                checks.append(f"#guard !decide ({family} {rat(p)} {params} {wrong} {other_bounds})")
            checks.append(f"#guard !decide ({family} {rat(p+1)} {params} {word} {bounds})")
    replay("UnivariateML.Family.SkewGammaCheck", "UnivariateML.SkewGammaCheck", checks)


if __name__ == "__main__":
    check(Path(sys.argv[1]).resolve())
