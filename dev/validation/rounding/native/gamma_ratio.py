"""Propose and replay log(Gamma(y) / Gamma(x)) for ordered positive rationals."""
from fractions import Fraction as Q
from math import prod
from pathlib import Path
import sys

from mpmath import mp

from arb_replay import rat, replay

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from gengamma_profile import logarithms


def _main(x, log_x):
    return ((x-Q(1,2))*log_x - x + 1/(12*x) - 1/(360*x**3)
            + 1/(1260*x**5) - 1/(1680*x**7) + 1/(1188*x**9))


def _extra(x):
    return 691/(360360*x**11)


def ratio(exe, x, y, k=128):
    """Return a Lean witness and the exact lower and upper bounds it implies."""
    x,y = Q(x),Q(y)
    if not 0 < x <= y or not isinstance(k,int) or k <= 0:
        raise ValueError("expected 0 < x <= y and a positive integer shift")
    a,b = x+k,y+k
    correction = prod((x+i)/(y+i) for i in range(k))
    bounds,logs = logarithms(exe, [a,b,correction])
    (al,ah),(bl,bh),(cl,ch) = bounds
    lo = _main(b,bl) - _main(a,ah) + cl
    hi = (_main(b,bh)-_extra(b)) - (_main(a,al)-_extra(a)) + ch
    witness = (f"(let l : Fin 3 → UnivariateML.Generic.ArbReplay.LogBall := {logs}; "
               f"⟨{k},l 0,l 1,l 2⟩)")
    return witness,lo,hi


def _real(q):
    return mp.mpf(q.numerator)/q.denominator


def check(exe):
    cases = [(1/Q(p),3/Q(p),128) for p in (.7,.9,1.25,3.75,10.)]
    cases += [(Q(1,2),Q(1,2),1), (Q(1,3),Q(4,3),32),
              (Q(1),Q(1)+Q(1,2**52),128), (Q(2),Q(6),128)]
    checks = []
    for i,(x,y,k) in enumerate(cases):
        witness,lo,hi = ratio(exe,x,y,k)
        with mp.workprec(384):
            target = mp.loggamma(_real(y))-mp.loggamma(_real(x))
            assert _real(lo) <= target <= _real(hi), (x,y,k)
        args = f"{rat(x)} {rat(y)}"
        checks.extend([
            f"def w{i} : Witness := {witness}",
            f"#guard decide (Valid {args} w{i} ∧ "
            f"(value {args} w{i}).lo = {rat(lo)} ∧ (value {args} w{i}).hi = {rat(hi)})",
            f"#guard !decide (Valid {rat(x/2)} {rat(y)} w{i})",
            f"#guard !decide (Valid {args} {{ w{i} with k := {k+1} }})",
            f"#guard !decide (Valid {args} {{ w{i} with correction := "
            f"{{ w{i}.correction with value := ⟨1,0⟩ }} }})",
        ])
    replay("UnivariateML.Family.GammaRatioCheck","UnivariateML.GammaRatioCheck",checks)


if __name__=="__main__":
    check(Path(sys.argv[1]).resolve())
