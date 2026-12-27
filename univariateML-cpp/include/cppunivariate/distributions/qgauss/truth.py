"""Independent q-Gaussian tails by integration in the squared radius."""

import mpmath as mp
from quality.truth_reference import Reference, beta, complement, normal, pair

# The proper family extends beyond both estimation restrictions.
boundary_parameters = {"eta": [-4., -1., -.25, 0., 1., 2.]}
extreme_parameter_sets = [{"eta": -1e-10}, {"eta": 1e-10}]


def endpoint_log_density(t, x):
    eta = t["eta"]
    if eta < 0 and -eta*(x-t["mu"])**2 == t["sigma"]**2:
        if eta == -1:
            return -mp.log(2*t["sigma"])
        return mp.inf if eta < -1 else -mp.inf
    return None


def build(t, logd=None):
    mu, sigma, eta = t["mu"], t["sigma"], t["eta"]
    half = mp.mpf(".5")
    if eta == 0:
        # Substitute the limiting density before symbolic common-subexpression
        # elimination can evaluate 1/eta in an inactive Piecewise branch.
        def gaussian(x):
            return -.5*((x-mu)/sigma)**2 - mp.log(mp.sqrt(2*mp.pi)*sigma)

        ref = Reference(lambda x: normal((x-mu)/sigma), log_density=gaussian)
        ref.normalization_identity = mp.sqrt(2*mp.pi)*sigma*mp.exp(logd(mu))
        return ref

    radius = sigma/mp.sqrt(-eta) if eta < 0 else mp.inf
    shape = half/abs(eta) + (half if eta < 0 else 0)

    def tails(x):
        # Standardized squared radius for bounded support, beta-prime
        # odds for Student. Each side has exactly half the mass.
        y = abs(eta)*((x-mu)/sigma)**2
        u, v = (y, 1-y) if eta < 0 else (y/(1+y), 1/(1+y))
        if shape > 100000 and shape*u < 32:
            # The central hypergeometric integral converges quickly here.
            tail = complement(mp.log(mp.betainc(half, shape, 0, u, regularized=True)))
        elif shape > 100000:
            # The beta reference uses a 100-decimal-place continued fraction.
            with mp.workdps(max(mp.mp.dps, 115)):
                tail = beta(half, shape, u, v)[1]
        else:
            tail = beta(half, shape, u, v)[1]
        return pair(tail-mp.log(2), x < mu)

    ref = Reference(tails, mu-radius, mu+radius, log_density=logd)
    ref.normalization_identity = mp.exp(logd(mu))*sigma*mp.beta(half, shape)/mp.sqrt(abs(eta))
    return ref
