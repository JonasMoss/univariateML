"""Checks for 2026-12-29-sas-geometry.md. Requires mpmath, NumPy and SciPy."""

from math import atanh, cosh, exp, hypot, log, pi, sinh, sqrt, tanh

import mpmath as mp
import numpy as np
from scipy.integrate import quad
from scipy.special import ndtr


def finite_limits():
    """Compare the original finite likelihood to independent limiting fits."""
    with mp.workdps(50):
        def g(t):
            return mp.log(mp.cosh(t))-mp.sinh(t)**2/2

        def loglik(data, sigma, epsilon, delta):
            return mp.fsum(mp.log(delta)-mp.log(sigma**2+x**2)/2
                           + g(delta*mp.asinh(x/sigma)-epsilon)
                           - mp.log(2*mp.pi)/2 for x in data)

        def maximize(fn, initial):
            return mp.findroot(lambda t: mp.diff(fn, t), initial)

        def symmetric(t):
            return 2*(mp.log(t)+g(t))-mp.log(2*mp.pi)

        t = maximize(symmetric, 1)
        print("Two levels, affine scale and total log likelihood")
        print(mp.nstr(1/t, 22), mp.nstr(symmetric(t), 22))
        assert abs(1/t-mp.mpf("1.0121811951102258")) < 1e-15
        assert abs(symmetric(t)-mp.mpf("-2.3507911012643774")) < 1e-15

        data = list(map(mp.mpf, ("1", "1.1", "1.2")))

        def positive(m):
            return mp.fsum(g(mp.log(x)-m)-mp.log(x)-mp.log(2*mp.pi)/2 for x in data)

        m = maximize(positive, mp.mpf(".09"))
        print("One-sided log median and total log likelihood")
        print(mp.nstr(m, 22), mp.nstr(positive(m), 22))
        assert abs(m-mp.mpf(".09116220971091267")) < 1e-15
        assert abs(positive(m)-mp.mpf("-3.0344818668049953")) < 1e-15
        for power in (1, 3, 5, 7):
            s = mp.mpf(10)**power
            gap1 = symmetric(t)-loglik([-1, 1], s, 0, t/mp.asinh(1/s))
            gap2 = positive(m)-loglik(data, 1/s, mp.log(2*s)+m, 1)
            print(f"10^{power} log likelihood gaps", mp.nstr(gap1, 8), mp.nstr(gap2, 8))
            assert 0 < gap1 < 1/s**2 and 0 < gap2 < 2/s**2

        # At held scale and delta=1/4 a symmetric pair has a local
        # minimum at its midpoint. Locate two stationary points numerically.
        def pair(location):
            return loglik([-10-location, 10-location], 1, 0, mp.mpf(".25"))

        right = maximize(pair, 10)
        assert right > 0 and pair(right) == pair(-right) and pair(right) > pair(0)
        assert mp.diff(pair, right, 2) < 0 < mp.diff(pair, 0, 2)
        print("Mirrored stationary locations", mp.nstr(-right, 15), mp.nstr(right, 15))


def root(u):
    return sqrt(cosh(u)/sqrt(2*pi))*exp(-sinh(u)**2/4)


def integrate(fn):
    # The omitted U tails start beyond 27 standard normal deviations.
    return quad(lambda u: fn(u)+fn(-u), 0, 4, epsabs=1e-23, epsrel=2e-7, limit=200)[0]


def information(case):
    def scores(u):
        h = sinh(u)**2*tanh(u)
        extra = {"d": u**3*h/6-u*u/2,
                 "c": u*u*h/2-u,
                 "Q": -(2+h)*exp(-2*u)}
        return h, u*h-1, extra[case]

    return np.array([[integrate(lambda u: root(u)**2*scores(u)[i]*scores(u)[j])
                      for i in range(3)] for j in range(3)])


def distance2(case, step, compensation):
    """Integrate the squared root difference by exact inversion in base U units."""
    m = step*compensation[0]
    b = 1+step*compensation[1]

    if case == "Q":
        # Base exp(U), held threshold zero. Move P, k and Q.
        p = exp(m)

        def diff(u):
            x = exp(u)
            radius = hypot(x, 2*sqrt(p*step))
            v = log((x+radius)/(2*p))/b
            return (root(u)-root(v)*sqrt(x/(b*radius)))**2

        outside = ndtr(sinh(log(step/p)/(2*b)))
    else:
        # Base U. Hold mu=0 in the d chart, sigma=1 in the signed c chart.
        k = sqrt(step) if case == "d" else step
        c = k*k*m/b if case == "d" else k*sqrt(1-(k/b)**2)

        def diff(u):
            x = (u-m)/b
            radius = sqrt(1+2*c*x+(k*x)**2)
            v = 2*atanh(k*x/(1+radius))/k
            return (root(u)-root(v)/sqrt(b*radius))**2

        outside = 0.
    return (integrate(diff)+outside)/2


def moving_pairs():
    print("8 H^2 divided by predicted quadratic, at 1e-3, 1e-5 and 1e-7")
    for case in ("d", "c", "Q"):
        info = information(case)
        assert np.linalg.eigvalsh(info)[0] > 0
        projection = -np.linalg.solve(info[:2, :2], info[:2, 2])
        for label, direction in (("raw", np.zeros(2)), ("profiled", projection)):
            vector = np.r_[direction, 1.]
            prediction = vector @ info @ vector
            ratios = [8*distance2(case, s, direction)/(s*s*prediction)
                      for s in (1e-3, 1e-5, 1e-7)]
            print(case, label, f"I={prediction:.8g}", *(f"{r:.8f}" for r in ratios))
            assert abs(ratios[-1]-1) < 2e-4
        assert 0 < prediction < info[2, 2]



def affine_selection():
    """Fit the affine boundary at held mu=epsilon=0 and inspect its inward score."""
    info = information("d")
    efficient = info[2, 2]-info[1, 2]**2/info[1, 1]
    runs = 1600
    rng = np.random.default_rng(154)
    print("Nonpositive face score, Monte Carlo frequency and limit")
    for n in (256, 2048):
        for a in (0, 2):
            k = sqrt(a/sqrt(n))
            count = 0
            for _ in range(runs//40):
                sample = np.arcsinh(rng.standard_normal((40, n)))
                if k:
                    sample = np.sinh(k*sample)/k
                # Optimize the sole nuisance parameter log b on the face.
                log_b = np.zeros((len(sample), 1))
                for _ in range(20):
                    u = sample*np.exp(-log_b)
                    z2 = np.sinh(u)**2
                    h = z2*np.tanh(u)
                    hp = z2*(2+1/(1+z2))
                    score = (u*h).mean(axis=1, keepdims=True)-1
                    if np.max(np.abs(score)) < 1e-11:
                        break
                    log_b += score/(u*(h+u*hp)).mean(axis=1, keepdims=True)
                assert np.max(np.abs(score)) < 1e-11
                count += np.count_nonzero((u**3*h/6-u*u/2).sum(axis=1) <= 0)
            prediction = ndtr(-a*sqrt(efficient))
            print(n, a, f"{count/runs:.4f}", f"{prediction:.4f}")
            assert abs(count/runs-prediction) < .1


if __name__ == "__main__":
    finite_limits()
    moving_pairs()
    affine_selection()
