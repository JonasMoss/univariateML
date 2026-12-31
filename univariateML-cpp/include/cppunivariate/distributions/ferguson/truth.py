"""Integrate the two triangular pieces and the uniform component in mpmath."""
import mpmath as mp
from quality.truth_reference import Reference


special_points = {'theta': [0, 1, .01, .4, .5, .55, .6]}


def build(t, dossier):
    a = t['theta']
    k = 1-a
    b = k**-4 - 1 if k else mp.mpf(0)
    w = k*mp.exp(-b)

    def density(x):
        if not k:
            return -mp.log(2)
        return mp.log(a/2 + k*max(w-abs(x-a), 0)/w**2)

    # Piecewise lambdification can evaluate an inactive singular arm
    # at theta=1. The uniform member is checked by its antiderivative.
    if k:
        for x in (a-w/2, a, a+w/2, -a):
            if abs(density(x)-dossier(x)) > mp.mpf('1e-40'):
                raise ArithmeticError('triangular density disagrees with the dossier')

    def tails(x):
        if k:
            z = min(2, max(0, (x-a)/w+1))
            triangle = z*z/2 if z <= 1 else 1-(2-z)**2/2
        else:
            triangle = 0
        return mp.log(a*(1+x)/2+k*triangle), mp.log(a*(1-x)/2+k*(1-triangle))

    ref = Reference(tails, -1, 1, log_density=density)
    # The two integrated linear pieces each contribute k/2.
    ref.normalization_identity = a + 2*(k/2)
    return ref
