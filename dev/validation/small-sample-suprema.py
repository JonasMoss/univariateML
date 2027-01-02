#!/usr/bin/env python3
"""Reference suprema for two and three observations at held shapes (#186).

They support the tests of vg, gh, sas and gk that compare a fit with its
limiting laws, or look for a maximum at a large skew. Nothing here uses the
C++ code. Needs numpy and scipy and takes a few seconds.
"""
import numpy as np
from scipy.optimize import minimize

HALF_LOG_TAU = np.log(2*np.pi)/2


def best(f, starts):
    options = dict(xatol=1e-13, fatol=1e-15, maxiter=20000, maxfev=20000)
    return max((-r.fun, tuple(r.x)) for r in
               (minimize(lambda p: -f(p), s, method='Nelder-Mead', options=options) for s in starts))


def gamma_limit(x):
    """Gamma law with shape 2 and a threshold exp(s) below the data (vg, gh)."""
    def f(p):
        y = x+np.exp(p[0]); rate = 2*len(x)/y.sum()
        return 2*len(x)*np.log(rate)+np.log(y).sum()-rate*y.sum()
    return best(f, [[s] for s in (-3, -1, 1)])


def log_distance_limit(x, delta):
    """The sas limit: log distances from a threshold, asinh-normal with scale 1/delta."""
    def f(p):
        logs = np.log(x+np.exp(p[0])); u = (logs-p[1])*delta
        return np.sum(np.log(np.cosh(u))-np.sinh(u)**2/2+np.log(delta)-logs)-len(x)*HALF_LOG_TAU
    return best(f, [[s, t] for s in (-4, -2, 0) for t in (-2, 0)])


def g_and_k(ties, k):
    """Observations 0 (repeated) and 1. Coordinates: u = g*z1, z2 and log g."""
    def transform(z, g):
        return z*(1+.8*np.tanh(g*z/2))*(1+z*z)**k

    def log_slope(z, g):
        u = g*z/2; t = np.tanh(u)
        return np.log((1+z*z)**k*((1+.8*t)*(1+2*k*z*z/(1+z*z))+.8*u*(1-t*t)))

    def f(p):
        g = np.exp(p[2]); z = p[0]/g; w = p[1]
        gap = transform(w, g)-transform(z, g)
        if not gap > 0: return -np.inf
        return ((ties+1)*(np.log(gap)-HALF_LOG_TAU)-ties*(log_slope(z, g)+z*z/2)-log_slope(w, g)-w*w/2)
    value, at = best(f, [[-2.4, w, np.log(g)] for w in (1.5, 1.9) for g in (50, 100, 200, 400)])
    return value, (float(np.exp(at[2])),)


if __name__ == '__main__':
    two, tie = np.array([0., 1]), np.array([0., 0, 1])
    print('gamma limit, shape 2      two %.10f  tie %.10f' % (gamma_limit(two)[0], gamma_limit(tie)[0]))
    print('closed form, two          %.10f' % (4*np.log(2)-4))
    print('sas limit, delta 0.8      two %.10f  tie %.10f' % (log_distance_limit(two, .8)[0], log_distance_limit(tie, .8)[0]))
    for name, ties in (('two', 1), ('tie', 2)):
        value, at = g_and_k(ties, .2)
        print('gk, k 0.2, %s            %.10f at g = %.4f' % (name, value, at[0]))
