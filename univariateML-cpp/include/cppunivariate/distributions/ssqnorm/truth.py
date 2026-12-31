"""High-precision probabilities from the gamma law of the absolute distance."""
import mpmath as mp
from quality.truth_reference import Reference, normal, pair

special_points = {'mu': [-2, .5]}
extreme_parameter_sets = [{'mu': 0, 'sigma': 1e-200}, {'mu': 0, 'sigma': 1e200}]
quantile_inputs = [(False, .5000000000000001), (True, -1e-25)]


def build(t):
    mu, sigma = t['mu'], t['sigma']
    half = mp.mpf('.5')

    def tails(x):
        # Beyond the median the probability is half the survivor of
        # Gamma(shape=1/2, scale=2*sigma) at the absolute distance.
        r = abs(x-mu)/(2*sigma)
        small = mp.log(mp.gammainc(half, r, mp.inf, regularized=True)/2)
        return pair(small, x < mu)

    gaussian = Reference(normal)

    def quantile(lp, lower):
        z = gaussian.quantile(lp, lower)
        return mu + sigma*z*abs(z)

    ref = Reference(tails, breaks=[mu])
    ref.quantile = quantile
    # Each half integrates to Gamma(1/2)/(2 sqrt(pi)).
    ref.normalization_identity = mp.gamma(half)/mp.sqrt(mp.pi)
    return ref
