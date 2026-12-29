"""Independent integration in the unit interval, with bracketed inversion."""
import mpmath as mp
from quality.truth_reference import Reference, pair


special_points = {'freq': [0, .5, 1.5, 2.5, .01, 24.25, 2**20 + .5]}
extreme_parameter_sets = [{'freq': 2**47 + 1.5}, {'freq': 1e16}]
quantile_inputs = [(True, -1000.), (True, -1e-25)]


def build(t, dossier):
    f = t['freq']
    # Check the density form away from the endpoints and stationary zeros.
    def density(x):
        if f == 0:
            return -x
        left = x < mp.log(2)
        size = -mp.expm1(-x) if left else mp.exp(-x)
        shift = (mp.mpf('.25') + (f if left else -f)/2) % 1
        if shift == 0 and f*size < mp.mpf('1e-35'):
            return mp.log(2) - x + 2*(mp.log(mp.pi*f) + (mp.log(size) if left else -x))
        phase = shift + (-f if left else f)*size
        return mp.log(2) - x + 2*mp.log(abs(mp.sinpi(phase)))

    for x in map(mp.mpf, ('.12', '.37', '1.13')):
        if abs(density(x)-dossier(x)) > mp.mpf('1e-40'):
            raise ArithmeticError('sine density disagrees with the dossier')

    def tails(x):
        left = x < mp.log(2)
        width = -mp.expm1(-x) if left else mp.exp(-x)
        lw = mp.log(width) if left else -x
        if not f:
            return pair(lw, left)
        w = f*width
        frequency = f if left else -f
        if (frequency + mp.mpf('.5')) % 2 == 0:
            # A trough at the endpoint integrates to width*(1-sinc(2*w)).
            if w < mp.mpf('1e-20'):
                return pair(3*lw+mp.log(2*(mp.pi*f)**2/3), left)
            average = 1-mp.sincpi(2*w)
        else:
            # Integrate the sine by a difference of cosines.
            if w < mp.mpf('1e-40'):
                average = 1+mp.sinpi(frequency)
            else:
                average = 1+(mp.cospi(frequency*(1-2*width))-mp.cospi(frequency))/(2*mp.pi*frequency*width)
        return pair(lw+mp.log(average), left)

    ref = Reference(tails, 0, mp.inf, log_density=density)
    # The sine integrates to zero by oddness about the midpoint.
    ref.normalization_identity = mp.mpf(1)
    return ref
