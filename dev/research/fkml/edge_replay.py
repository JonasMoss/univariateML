"""Numerical cross-check of the contact fit in ordinary scale and shape."""
import numpy as np
from scipy.optimize import root

from shape_cover import S, edge_example


x = np.array(edge_example()) / S
distances = x[1:] - x[0]


def loglik(scale, b):
    # The left endpoint is x[0]. Invert the other observations in survival
    # probability. Use fixed Newton iterations to allow complex steps.
    w = 1 + 1/b - distances/scale
    v = (w/(1 + 1/b))**(1/b)
    for _ in range(10):
        v -= (v + v**b/b - w)/(1 + v**(b-1))
    assert np.max(abs(v + v**b/b - w)) < 2e-14
    return -len(x)*np.log(scale) - np.log(2) - np.sum(np.log(1 + v**(b-1)))


def score(z):
    scale, b = z
    h = 1e-20
    return np.array([loglik(scale + h*1j, b).imag,
                     loglik(scale, b + h*1j).imag]) / h / len(x)


fit = root(score, [1, .5], tol=1e-12)
scale, b = fit.x
assert fit.success and np.max(abs(score(fit.x))) < 1e-12
assert abs(scale - 1.0013713244830) < 1e-12
assert abs(scale + x[0] - .0014933957560) < 1e-12
assert abs(b - .5021935451242) < 1e-12
print(f'Complex-step edge replay passed, log likelihood {loglik(scale, b):.10f}')
