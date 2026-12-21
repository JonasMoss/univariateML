"""Sufficient statistics for beta fits with fixed observation transforms."""
from fractions import Fraction as Q

from flint import arb
from held import dyadic

# Keys are in beta order (coefficient of log t, coefficient of log(1-t)).
# Transform parameters must be held. The public GB2 order reverses the shapes.
SHAPES = {
    "beta": ("shape1", "shape2"),
    "betapr": ("shape1", "shape2"),
    "nsbeta": ("shape1", "shape2"),
    "genbeta": ("shape1", "shape2"),
    "gb2": ("shape3", "shape1"),
    "fpareto": ("shape3", "shape1"),
}
REQUIRED = {
    "beta": (), "betapr": ("scale",), "nsbeta": ("min", "max"),
    "genbeta": ("shape3", "scale"), "gb2": ("shape2", "scale"),
    "fpareto": ("shape2", "scale", "min"),
}


def supported(family, sample, held):
    """Check the open fitting interval on the original sorted words."""
    lower = held.get("min", 0.)
    if family=="beta":
        upper = 1.
    elif family=="genbeta":
        upper = held["scale"]
    else:
        upper = held.get("max", float("inf"))
    return lower < sample[0] and sample[-1] < upper


def _log_ratio(hi, lo):
    """log(hi/lo) for exact positive dyadics hi >= lo."""
    return (dyadic(hi-lo)/dyadic(lo)).log1p()


def _logs(family, x, h):
    if family=="beta":
        return arb(x).log(), (-arb(x)).log1p()
    y = Q(x)-Q(h.get("min",0.))
    if family=="nsbeta":
        z = Q(h["max"])-Q(x)
        return -(dyadic(z)/dyadic(y)).log1p(), -(dyadic(y)/dyadic(z)).log1p()
    scale = Q(h["scale"])
    if family=="genbeta":
        d = arb(h["shape3"])*_log_ratio(scale,y)
        complement = (-(-d).expm1()).log() if d < 1 else (-(-d).exp()).log1p()
        return -d, complement
    # Beta prime, GB2 and F-Pareto have a common log odds form.
    power = 1. if family=="betapr" else h["shape2"]
    d = arb(power)*_log_ratio(max(y,scale),min(y,scale))
    small = (-d).exp().log1p()
    return (-small, -d-small) if y>=scale else (-d-small, -small)


def statistics(family, sample, held):
    """Mean log t and log(1-t), without rounding a transformed observation."""
    u = v = arb(0)
    for x in sample:
        a,b = _logs(family,x,held)
        u += a
        v += b
    return u/len(sample), v/len(sample)
