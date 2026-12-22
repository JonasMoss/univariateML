"""Sensitivity of existing U1 witnesses to wider decimal enclosures.

Keep the request, reported words, probe locations, exact points and pairing
fixed. Round each other endpoint outward independently. Replay measures how
much widening these particular witnesses tolerate. A rejection may reflect
lost consistency between a widened input and its dependent exponential box.
It gives no lower bound on the precision needed by a fresh producer.
"""
from dataclasses import replace

if __package__:
    from .wire import Box, Certificate, FINE_GRID, GRID, RECT_GRID
else:
    from wire import Box, Certificate, FINE_GRID, GRID, RECT_GRID


def coarsen(c: Certificate, digits: int) -> Certificate:
    """Round non-point intervals to at most digits decimal places on U1 grids.

    Box-free records are unchanged. The wire encoder still checks field bounds
    in case outward rounding would exceed a numerator limit.
    """
    if type(digits) is not int or not 0 <= digits <= 60:
        raise ValueError("expected an integer from 0 to 60")
    scale = 10**digits
    grid = FINE_GRID if c.mode in ("fine", "finewide") else GRID
    step = max(1, grid // scale)
    rect_step = RECT_GRID // scale

    def widen(b, unit=step):
        if b is None or b.lo == b.hi:
            return b
        return Box((b.lo // unit) * unit, -((-b.hi) // unit) * unit)

    def boxes(seq):
        return tuple(map(widen, seq))

    def probe(p):
        if p is None:
            return None
        return replace(p, weights=boxes(p.weights), cut_log=widen(p.cut_log),
                       cut_power=widen(p.cut_power))

    return replace(c, z=boxes(c.z), a=probe(c.a), b=probe(c.b),
                   lower=widen(c.lower), upper=widen(c.upper),
                   c=widen(c.c, rect_step), k=widen(c.k, rect_step),
                   faces=boxes(c.faces), e_lower=boxes(c.e_lower), e_upper=boxes(c.e_upper))
