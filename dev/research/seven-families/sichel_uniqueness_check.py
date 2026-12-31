"""Ties between Sichel maximum likelihood fits, one for each proper free subset.

Rigorous part: python-flint ball arithmetic. Each `assert` below is an
inequality between real numbers proved by enclosures. The peaks in TABLE are
decimal approximations; only the likelihood at the listed points is used.

The upper bound on a polytope in (lambda, chi, psi) needs no enclosure over
the polytope. Every log normalizer is convex, so the posterior terms are
bounded by their largest vertex value and the prior term by a tangent.

Numerical part: ordinary quadrature and linear programs. It supports the
statements marked as numerics in sichel-uniqueness.md and proves nothing.

Run: OMP_NUM_THREADS=1 python3 sichel_uniqueness_check.py [name ...]
"""

import random
import sys
import time
from math import comb, factorial, log

from flint import arb, ctx, fmpq, fmpq_poly

ctx.prec = 80
STEP = arb(2)**-24
ZERO = arb(0)


# Log normalizers -----------------------------------------------------------

def log_k(v, z):
    """log K_v(z) for balls v and z.

    Bessel K is evaluated at the exact midpoints, with more precision if
    needed. Both partial derivatives of log K are at most (3|v|+2)/z+1 in
    absolute value, which accounts for the radii.
    """
    base = work = ctx.prec
    try:
        while True:
            r = z.mid().bessel_k(v.mid()).log()
            if r.rad() < 1e-14:
                break
            work *= 3
            if work > 20000:
                raise RuntimeError("Bessel precision")
            ctx.prec = work
    finally:
        ctx.prec = base
    slope = (3*abs(v) + 2)/z + 1
    return r + arb(0, ((arb(v.rad()) + arb(z.rad()))*slope).upper())


def log_i(v, c, a):
    """log of the integral of w^(v-1) exp(-(c/w + a w)/2), faces included."""
    if c == 0:
        return v.lgamma() + v*(2/a).log()
    if a == 0:
        return (-v).lgamma() + v*(c/2).log()
    return arb(2).log() + v/2*(c/a).log() + log_k(v, (c*a).sqrt())


def gradient(v, c, a, f):
    """Means of log W, -1/(2W) and -W/2, given f = log_i(v, c, a).

    Convexity in v encloses the first mean between two difference quotients.
    On a face the vanishing coefficient is zero throughout the cell, so its
    derivative is not needed.
    """
    t = ((f - log_i(v - STEP, c, a))/STEP).union((log_i(v + STEP, c, a) - f)/STEP)
    h = (log_i(v - 1, c, a) - f).exp() if c != 0 else ZERO
    m = (log_i(v + 1, c, a) - f).exp() if a != 0 else ZERO
    return t, -h/2, -m/2


def biggest(values):
    return max((x.upper() for x in values), key=float)


# Likelihood and polytope bounds --------------------------------------------

class Fit:
    """A sample, a chart of the free coordinates and one tuned held value h.

    A vertex is a key (m, u, h). For two free coordinates u is chi (psi held)
    or psi (chi or lambda held), and m is the mode of the log intensity, with
    2 lambda = psi m - chi/m. For one free coordinate m is unused.
    """

    def __init__(self, chart, data, other=()):
        self.chart, self.data, self.other = chart, data, [arb(x) for x in other]
        self.n = sum(q for _, q in data)
        self.mean = fmpq(sum(k*q for k, q in data), self.n)
        self.const = sum((q*arb(factorial(k)).log() for k, q in data), ZERO)
        self.vertex = {}

    def point(self, key):
        m, u, h = map(arb, key)
        o = self.other
        return {"hold psi": lambda: (h*m/2 - u/(2*m), u, h),
                "hold chi": lambda: (u*m/2 - h/(2*m), h, u),
                "hold lambda": lambda: (h, u*m*m - 2*h*m, u),
                "free psi": lambda: (o[0], h, u),      # lambda held, chi tuned
                "free chi": lambda: (o[0], u, h),      # lambda held, psi tuned
                "free lambda": lambda: (u, o[0], h),   # chi held, psi tuned
                }[self.chart]()

    def posterior(self, p):
        return sum((q*log_i(p[0] + k, p[1], p[2] + 2) for k, q in self.data), ZERO) - self.const

    def value(self, p):
        p = [arb(x) for x in p]
        return self.posterior(p) - self.n*log_i(*p)

    def upper(self, keys):
        """Upper bound for the log likelihood on the hull of the vertices."""
        pts = [self.point(k) for k in keys]
        mid = [(sum((p[i] for p in pts), ZERO)/len(pts)).mid() for i in range(3)]
        f = log_i(*mid)
        g = gradient(*mid, f)
        out = []
        for key, p in zip(keys, pts):
            if key not in self.vertex:
                self.vertex[key] = self.posterior(p).upper()
            tangent = f + sum((g[i]*(p[i] - mid[i]) for i in range(3)), ZERO)
            out.append(self.vertex[key] - self.n*tangent)
        return biggest(out)

    def lower(self, p, i, h1, h2):
        """Lower bound at p when its held coordinate i runs over [h1, h2].

        Posterior terms lie above tangents and the prior term below its
        chord. The difference is linear, so its minimum is at an end.
        """
        ends = [[arb(x) for x in p] for _ in range(2)]
        ends[0][i], ends[1][i] = arb(h1), arb(h2)
        mid = [arb(x) for x in p]
        mid[i] = ((arb(h1) + arb(h2))/2).mid()
        val, slope = -self.const, ZERO
        for k, q in self.data:
            f = log_i(mid[0] + k, mid[1], mid[2] + 2)
            val += q*f
            slope += q*gradient(mid[0] + k, mid[1], mid[2] + 2, f)[i]
        return min(((val + slope*(e[i] - mid[i]) - self.n*log_i(*e)).lower() for e in ends), key=float)

    def order_bound(self, p, side):
        """Bound for all laws stochastically above ("large") or below p."""
        f, out, cum, j = log_i(*p), ZERO, ZERO, 0
        for k, q in self.data:
            while j < k + (side == "large"):
                cum += (log_i(p[0] + j, p[1], p[2] + 2) - f).exp()/factorial(j)
                j += 1
            x = (cum if side == "large" else 1 - cum).upper()
            if side == "small" and k and x < 1e-6:   # P(N >= k) <= E W^k/k!
                x = min(x, ((log_i(p[0] + k, p[1], p[2]) - f).exp()/factorial(k)).upper(), key=float)
            assert x > 0
            out += q*(x.log() if x < 1 else ZERO)
        return out.upper()

    # One free coordinate ---------------------------------------------------

    def below_line(self, u1, u2, h1, h2, top):
        """Prove l < top for u in [u1, u2] and h in [h1, h2]."""
        todo, count = [(u1, u2, h1, h2)], 0
        while todo:
            a, b, c, d = todo.pop()
            count += 1
            assert count < 10**5
            if self.upper([(1, u, h) for u in {a, b} for h in {c, d}]) < top:
                continue
            if a < b:
                x = (a + b)/2
                todo += [(a, x, c, d), (x, b, c, d)]
            else:
                x = (c + d)/2
                todo += [(a, b, c, x), (a, b, x, d)]
        return count

    # Two free coordinates --------------------------------------------------

    def corners(self, a, b, h1, h2, m):
        """Laws below all laws with mode at least m, and above all with mode at most m."""
        a, b, h1, h2, m = map(arb, (a, b, h1, h2, m))
        if self.chart == "hold psi":
            return (h1*m/2 - b/(2*m), a, h2), (h2*m/2 - a/(2*m), b, h1)
        if self.chart == "hold chi":
            return (a*m/2 - h2/(2*m), h1, b), (b*m/2 - h1/(2*m), h2, a)
        return (h1, a*m*m - 2*h2*m, b), (h2, b*m*m - 2*h1*m, a)

    def near_log_uniform(self, c, h, m, top):
        """psi = h held: l < top for 0 < chi <= c and lambda <= h m/2.

        Here stochastic order alone does not help at index zero. For positive
        counts the posterior integrals increase as chi falls to zero and the
        prior integral is at least its value at chi = c.
        """
        assert self.data[0][0] > 0
        c, h = arb(c), arb(h)
        assert self.order_bound((arb(-0.5), c, h), "small") < top
        end, parts = float((h*arb(m)/2).upper())*(1 + 1e-9), 60
        grid = [arb(-0.5) + (arb(end) + 0.5)*i/parts for i in range(parts + 1)]
        for x, y in zip(grid, grid[1:]):
            z = ((x + y)/2).mid()
            f = log_i(z, c, h)
            t = gradient(z, c, h, f)[0]
            for v in (x, y):
                assert self.posterior((v, ZERO, h)) - self.n*(f + t*(v - z)) < top

    def below(self, u1, u2, h1, h2, top):
        """Prove l < top for u in [u1, u2], h in [h1, h2] and every mode m > 0."""
        if u1 < u2:
            grid = [u1] if u1 > 0 else [0., 1e-3]
            while grid[-1] < u2:
                grid.append(min(u2, 1.25*grid[-1]))
            strips = list(zip(grid, grid[1:]))
        else:
            strips = [(u1, u2)]
        todo, count, xbar = [], 0, float(arb(self.mean))
        for a, b in strips:
            m0, m1 = 0.8*xbar, 1.2*xbar
            for _ in range(200):
                if self.order_bound(self.corners(a, b, h1, h2, m1)[0], "large") < top:
                    break
                m1 *= 1.2
            else:
                raise AssertionError("large modes")
            if self.chart == "hold psi" and a == 0 < b:
                m0 = 0.02
                self.near_log_uniform(b, h1, m0, top)
            else:
                for _ in range(200):
                    if self.order_bound(self.corners(a, b, h1, h2, m0)[1], "small") < top:
                        break
                    m0 *= 0.8
                else:
                    raise AssertionError("small modes")
            while m0 < m1:
                x = min(m1, 1.5*m0)
                todo.append((m0, x, a, b, h1, h2))
                m0 = x
        while todo:
            p, q, a, b, c, d = todo.pop()
            count += 1
            assert count < 2*10**5
            if self.upper([(m, u, h) for m in (p, q) for u in sorted({a, b}) for h in sorted({c, d})]) < top:
                continue
            # split where the convexity gap is likely to be largest
            m, u = (p + q)/2, (a + b)/2
            v = [float(x) for x in self.point((m, u, (c + d)/2))]
            curv = v[2]*m/2 + v[1]/(2*m)
            gm, gu, gh = log(q/p)**2*curv, 0., 0.
            if a < b:
                gu = log(b/a)**2*min(curv, .5) if a else min(1., b/m if self.chart == "hold psi" else b*m)
            if c < d:
                gh = ((d - c)/max(abs(c), abs(d)))**2*curv
            if gh > max(gm, gu):
                x = (c + d)/2
                todo += [(p, q, a, b, c, x), (p, q, a, b, x, d)]
            elif gm >= gu:
                todo += [(p, m, a, b, c, d), (m, q, a, b, c, d)]
            else:
                todo += [(p, q, a, u, c, d), (p, q, u, b, c, d)]
        return count


# The concentrated end ------------------------------------------------------

def falling(k, j):
    r = 1
    for i in range(j):
        r *= k - i
    return r


def charlier(k, mu, r):
    """r-th derivative of the Poisson mass at mu divided by the mass."""
    return sum(((-1)**(r - j)*comb(r, j)*falling(k, j)/mu**j for j in range(r + 1)), ZERO)


def fourth(k):
    """Upper bound for the fourth derivative in w of w^k e^{-w}/k! on w >= 0."""
    poly = fmpq_poly([(-1)**(5 - j)*comb(5, j)*falling(k, j) for j in range(5, -1, -1)])
    vals = [ZERO] + ([arb((-1)**(4 - k)*comb(4, k))] if k <= 4 else [])
    for z, _ in poly.complex_roots():
        if z.imag.contains(0) and z.real > 1e-9:
            w = z.real
            vals.append((k*w.log() - w - arb(factorial(k)).log()).exp()*charlier(k, w, 4))
    return biggest(vals)


def concentrated(fit, start, h, top, cut=0):
    """Prove l < top for u >= start, whatever the other free coordinate.

    Uses only the mean mu of W, the Brascamp-Lieb bounds for its variance v and
    fourth central moment m4, and Gaussian concentration of log W. With `cut`
    positive W is first restricted to W <= mu exp(cut), at a cost eps in mass.
    See "The concentrated end" in the note.
    """
    psi = arb(h) if fit.chart == "hold psi" else arb(start)
    omega = None if fit.chart == "hold lambda" else (arb(start)*arb(h)).sqrt()
    sup4, n, xbar = [fourth(k) for k, _ in fit.data], fit.n, arb(fit.mean)

    def mass(k, lo, hi):
        """supremum of the Poisson mass over means in [lo, hi]"""
        w = arb(k) if lo < k and hi > k else (hi if hi <= k else lo)
        return ((k*w.log() if k else ZERO) - w - arb(factorial(k)).log()).exp().upper()

    def bound(x, y):
        mu, om, eps = arb(x).union(arb(y)), omega, ZERO
        if cut:
            eps = (-omega*arb(cut)**2/2).exp().upper()
            assert eps < 5e-5
            local = (arb(start)/(2*arb(y)*arb(cut).exp()*arb("1.01"))).lower()
            om = local if local > omega else omega
        vs = [2*mu/psi]
        if om is not None and om > 8:
            vs.append(mu*mu/(om - 1))
        v = min((z.upper() for z in vs), key=float)
        s = 8/psi
        r = (s*v.sqrt() + (s*s*v + 4*(v*v + s*mu*v)).sqrt())/2
        fours = [r*r]
        if om is not None and om > 8:
            s = 4/om
            half = s*mu*v.sqrt()
            r = (half + (half*half + (1 - s)*(v*v + s*mu*mu*v)).sqrt())/(1 - s)
            fours.append(r*r)
        m4 = min((z.upper() for z in fours), key=float)
        m3 = (v*m4).sqrt()
        # one count at a time
        total = ZERO
        for (k, q), s4 in zip(fit.data, sup4):
            top_mass = mass(k, arb(x), arb(y))
            c2 = biggest([charlier(k, mu, 2), ZERO])
            cand = [top_mass + v, top_mass*(1 + c2*v/2 + abs(charlier(k, mu, 3))*m3/6) + s4*m4/24]
            if om is not None:
                def tail(r, side):
                    r = r - 1/(2*om) if side < 0 else r
                    return (-om*r*r/2).exp().upper() if r > 0 else arb(1)
                step, layers = arb(1)/32, 48
                first = mass(k, (arb(x)/step.exp()).lower(), (arb(y)*step.exp()).upper())
                acc = first
                for side in (-1, 1):
                    height = first
                    for j in range(1, layers):
                        e1, e2 = (step*j).exp(), (step*(j + 1)).exp()
                        new = mass(k, (arb(x)/e2).lower(), (arb(y)/e1).upper()) if side < 0 else \
                            mass(k, (arb(x)*e1).lower(), (arb(y)*e2).upper())
                        if new > height:
                            acc += (new - height)*tail(step*j, side)
                            height = new
                    acc += (1 - height)*tail(step*layers, side)
                cand.append(acc)
            z = (min((c.upper() for c in cand), key=float) + eps).upper()
            total += q*(z.log() if z < 1 else ZERO)
        out = total.upper()
        if cut:
            return out
        # all counts together, relative to the Poisson law with mean mu
        avg = [sum((q*charlier(k, mu, r) for k, q in fit.data), ZERO)/n for r in (2, 3)]
        c2 = biggest([avg[0], ZERO])
        c4 = sum((q*mu.exp()/mu**k*factorial(k)*s for (k, q), s in zip(fit.data, sup4)), ZERO)/n
        best = xbar if arb(x) <= xbar <= arb(y) else (arb(y) if arb(y) <= xbar else arb(x))
        poisson = n*(xbar*best.log() - best) - fit.const
        joint = poisson + n*(1 + c2*v/2 + abs(avg[1])*m3/6 + c4*m4/24).log()
        return min(out, joint.upper(), key=float)

    low = high = float(xbar)
    while True:   # small means
        b = ZERO
        for k, q in fit.data:
            z = (mass(k, ZERO, arb(low)) + 2*arb(low)/psi).upper() if low <= k else arb(1)
            b += q*(z.log() if z < 1 else ZERO)
        if b.upper() < top:
            break
        low *= 0.8
        assert low > 1e-30
    while True:   # large means: W <= mu/2 is unlikely
        probs = [8/(arb(high)*psi)]
        if omega is not None:
            r = arb(2).log() - 1/(2*omega)
            assert r > 0
            probs.append((-omega*r*r/2).exp())
        p, b = min((z.upper() for z in probs), key=float), ZERO
        for k, q in fit.data:
            z = arb(1) if high/2 < k else (mass(k, arb(high)/2, arb(high)/2) + p).upper()
            b += q*(z.log() if z < 1 else ZERO)
        if b.upper() < top:
            break
        high *= 1.25
        assert high < 1e9
    todo, count = [(low/1.02, float(xbar)), (float(xbar), high)], 0
    while todo:
        x, y = todo.pop()
        count += 1
        if bound(x, y) < top:
            continue
        assert y - x > 1e-7*y and count < 10**5
        todo += [(x, (x + y)/2), ((x + y)/2, y)]
    return count


# The ties ------------------------------------------------------------------

# name: chart, sample, fixed held values, tuned coordinate, separator, end,
# three tuned values, free coordinates of the left and right peaks there.
# At the first tuned value the right peak is higher, at the last the left one.
TABLE = {
    "free psi": ("free psi", [(0, 400), (10, 1)], (-2.,), 1, 5.0, 2e4, (0.251, 0.249, 0.247),
                 [(0.6351958,), (0.4771377,), (0.3675027,)], [(27.105614,), (23.927643,), (20.282545,)]),
    "free chi": ("free chi", [(0, 1), (1, 18), (100, 36)], (1.67,), 2, 5.0, 2e4, (0.391, 0.39025, 0.3895),
                 [(1.0262948,), (0.8028499,), (0.6613309,)], [(23.876494,), (21.175855,), (17.905802,)]),
    "free lambda": ("free lambda", [(0, 1577), (15, 1)], (0.72,), 2, -16.8, None, (0.16, 0.175, 0.19),
                    [(-27.490606,), (-27.491094,), (-27.491498,)], [(-12.540317,), (-12.554287,), (-12.568258,)]),
    "hold lambda": ("hold lambda", [(0, 38), (1, 545), (5, 3), (10, 7)], (), 0, 3.0, 2e3, (-4.995, -5.0125, -5.03),
                    [(9.550831, 0.7610106), (9.309986, 0.5542680), (9.156711, 0.4153377)],
                    [(24.555349, 13.508694), (24.179351, 13.147593), (23.771713, 12.759007)]),
    "hold chi": ("hold chi", [(0, 1424), (1, 183), (6, 1)], (), 1, 4.0, 3e3, (0.3695, 0.37085, 0.3722),
                 [(-2.5282535, 0.7576211), (-2.5461844, 0.6581425), (-2.5623753, 0.5743218)],
                 [(0.8942691, 48.330969), (0.8276897, 47.384871), (0.7589937, 46.407212)]),
    "hold psi": ("hold psi", [(1, 5), (16, 1), (50, 68)], (), 2, 16.0, 6e4, (0.0270, 0.0275, 0.0280),
                 [(0.8673074, 1.7663523), (0.8974454, 1.2783581), (0.9211785, 0.9813673)],
                 [(-0.6831482, 95.594868), (-0.5282019, 85.144658), (-0.3317986, 71.942471)]),
}


def certify(name):
    chart, data, other, idx, sep, end, hs, left, right = TABLE[name]
    fit, start = Fit(chart, data, other), time.time()
    free = {"free psi": [2], "free chi": [1], "free lambda": [0]}.get(chart) or [i for i in range(3) if i != idx]
    others = dict(zip([i for i in range(3) if i != idx and i not in free], other))

    def peak(table, h):   # quadratic interpolation in the tuned value
        p = [others.get(i) for i in range(3)]
        w = []
        for i in range(3):
            r = 1.
            for j in range(3):
                if j != i:
                    r *= (h - hs[j])/(hs[i] - hs[j])
            w.append(r)
        p[idx] = h
        for c, i in enumerate(free):
            p[i] = sum(w[j]*table[j][c] for j in range(3))
        return p

    two, first, last = len(free) == 2, hs[0], hs[2]
    # 1. At the first tuned value everything left of the separator loses.
    top = fit.value(peak(right, first)).lower()
    if two:
        c1 = fit.below(0., sep, first, first, top)
    elif chart == "free lambda":
        assert fit.order_bound((arb(-3000), arb(other[0]), arb(first)), "small") < top
        c1 = fit.below_line(-3000., sep, first, first, top)
    else:
        c1 = fit.below_line(0., sep, first, first, top)
    # 2. At the last tuned value everything right of the separator loses.
    fit.vertex = {}
    top = fit.value(peak(left, last)).lower()
    if two:
        c2 = fit.below(sep, end, last, last, top)
        c2 += concentrated(fit, end, last, top, 1.5 if chart == "hold psi" else 0)
    else:
        far = 60. if chart == "free lambda" else end
        side = "small" if chart == "free psi" else "large"
        assert fit.order_bound(fit.point((1, far, last)), side) < top
        c2 = fit.below_line(sep, far, last, last, top)
    # 3. In between, separator, faces and Poisson laws lose to one of the peaks.
    fit.vertex = {}
    parts, c3 = (8, 0) if two else (100, 0)
    a, b = min(first, last), max(first, last)
    for i in range(parts):
        u, v = a + (b - a)*i/parts, a + (b - a)*(i + 1)/parts
        top = max((fit.lower(peak(t, (u + v)/2), idx, u, v) for t in (left, right)), key=float)
        walls = [sep] if chart == "free lambda" else [sep, 0.]
        for w in walls:
            c3 += fit.below(w, w, u, v, top) if two else fit.below_line(w, w, u, v, top)
        if two:
            x = arb(fit.mean)
            poisson = fit.n*(x*x.log() - x) - fit.const
            assert poisson < top
    text = " ".join("%d^%d" % kq for kq in data)
    print(f"{name:12s} tie for tuned value in ({a}, {b}); sample {text}; cells {c1}+{c2}+{c3}; {time.time()-start:.1f}s", flush=True)


def self_test():
    """Compare the bounds with direct evaluation at random points."""
    import mpmath as mp
    rng = random.Random(1)
    for v, c, a in ((0.7, 2., 3.), (-2.55, 0.3, 0.6), (11.3, 0.02, 2.1), (-5., 9., 0.4)):
        num = mp.quad(lambda t: mp.exp(v*t - (c*mp.exp(-t) + a*mp.exp(t))/2), [-14, -6, -3, 0, 3, 6, 9])
        assert abs(float(log_i(arb(v), arb(c), arb(a))) - float(mp.log(num))) < 1e-8
    for name, row in TABLE.items():
        fit = Fit(*row[:3])
        for _ in range(40):
            h = sorted(rng.uniform(min(row[6]), max(row[6])) for _ in range(2))
            m = sorted(rng.uniform(.2, 3)*float(arb(fit.mean)) for _ in range(2))
            u = sorted(row[4]*rng.uniform(.2, 3) for _ in range(2))
            keys = [(x, y, z) for x in m for y in u for z in h]
            top = fit.upper(keys)
            key = tuple(rng.uniform(*z) for z in (m, u, h))
            assert not fit.value(fit.point(key)) > top
    # Second-order contact with the Poisson law: mean 2 = variance, n = 4. Predicted
    # limit of n v^2 {c_3 (g - 3/mean)/6 - 1/(4 mean^2)} / v^2 with g = 3, 4, 2 over the mean.
    data = [(0, 1), (2, 2), (4, 1)]
    fit = Fit("hold lambda", data)
    third = sum(q*falling(k, 3) for k, q in data)/fit.n/8 - 1
    for held, g in (("lambda", 1.5), ("psi", 2.), ("chi", 1.)):
        want = fit.n*(third*(g - 1.5)/6 - 1/16)
        err = []
        for om in (2000, 8000):
            if held == "lambda":
                v, z = arb("0.7"), arb(om)
                scale = 2*(log_k(v, z) - log_k(v + 1, z)).exp()
                p = (v, z*scale, z/scale)
            else:   # mean 2 up to O(1/om), corrected by Newton steps in lambda
                c, a = (arb(2*om), arb("0.5")) if held == "psi" else (arb("0.5"), arb(om))
                v = a - c/4
                for _ in range(6):
                    mean = (log_i(v + 1, c, a) - log_i(v, c, a)).exp()
                    v = (v + (2 - mean)*(a + c/4)/2).mid()
                p = (v, c, a)
            f = log_i(*p)
            mean = (log_i(p[0] + 1, p[1], p[2]) - f).exp()
            assert abs(float(mean) - 2) < 1e-9
            var = (log_i(p[0] + 2, p[1], p[2]) - f).exp() - mean**2
            poisson = fit.n*(2*arb(2).log() - 2) - fit.const
            err.append(abs(float((fit.value(p) - poisson)/var**2) - want))
        assert err[1] < 0.02 and err[1] < 0.4*err[0], (held, want, err)
    print("self test passed")


# Numerics ------------------------------------------------------------------

def numerics():
    import numpy as np
    from scipy.optimize import linprog
    from scipy.special import gammaln
    grid = np.linspace(-1, 1, 401)

    def moments(v, c, a):
        """log normalizer, means and covariances of (log W, -1/(2W), -W/2)"""
        v, c, a = np.broadcast_arrays(*[np.asarray(z, float) for z in (v, c, a)])
        r = np.sqrt(v*v + a*c)
        m = np.where(v > 0, np.log((np.abs(v) + r)/a), np.log(c/(r + np.abs(v))))
        p, q = a*np.exp(m)/2, c*np.exp(-m)/2

        def reach(p, q):
            s = np.full(p.shape, 60.)
            for _ in range(80):
                e = np.exp(s)
                s = np.maximum(s - (p*(e - 1 - s) + q*(1/e - 1 + s) - 45)/(p*(e - 1) + q*(1 - 1/e)), 1e-9)
            return s
        hi, lo = reach(p, q), reach(q, p)
        s = ((hi - lo)/2)[..., None] + ((hi + lo)/2)[..., None]*grid
        w = np.exp(-(p[..., None]*(np.expm1(s) - s) + q[..., None]*(np.expm1(-s) + s)))
        z = w.sum(-1)
        w = w/z[..., None]
        t = s + m[..., None]
        x = np.stack([t, -np.exp(-t)/2, -np.exp(t)/2], -2)
        mu = (x*w[..., None, :]).sum(-1)
        d = x - mu[..., None]
        logz = np.log(z*(grid[1] - grid[0])*(hi + lo)/2) + v*m - p - q
        return logz, mu, np.einsum("...in,...jn,...n->...ij", d, d, w)

    def scores(theta, ks):
        l, c, d = theta
        a, b = moments(l + ks, c, d + 2), moments(l, c, d)
        jac = np.array([1, c, d])
        return a[0] - b[0] - gammaln(ks + 1), (a[1] - b[1])*jac, (a[2] - b[2])*jac[:, None]*jac

    # Largest second derivative in lambda over all weights with a stationary fit.
    ks = np.array(list(range(12)) + [13, 15, 18, 22, 30, 45, 70, 100, 200, 500, 2000])
    rng = np.random.default_rng(5)
    for held, free in (("psi", [0, 1]), ("chi", [0, 2])):
        worst, done = -np.inf, 0
        for _ in range(400):
            theta = rng.uniform(-10, 10), np.exp(rng.uniform(-7, 5)), np.exp(rng.uniform(-6, 5))
            _, s, h = scores(theta, ks)
            s, h = s[:, free], h[:, 0, 0]
            s, h = s/np.abs(s[:5]).max(0), h/np.abs(h[:5]).max()
            size = 1 + np.abs(s).max(1) + np.abs(h)
            r = linprog(-h/size, A_eq=np.vstack([s.T/size, 1/size]), b_eq=[0, 0, 1], method="highs")
            if r.status == 0:
                worst, done = max(worst, -r.fun), done + 1
        print(f"numerics: {held} held, {done} feasible points, largest scaled second derivative in lambda {worst:.2e}")

    # Two local maxima with every coefficient free.
    for data, points in (
            ([(0, 1), (1, 8), (12, 32), (100, 2)], [(0.8934, -0.4259, -1.9553), (-1.5317, 3.135, -4.0709)]),
            ([(0, 1), (1, 18), (12, 64), (100, 5)], [(0.0778, 1.6305, -2.5774), (-1.018, 2.7608, -3.6096)])):
        ks, w = np.array([k for k, _ in data]), np.array([q for _, q in data], float)
        out = []
        for z in points:
            z = np.array(z)
            for _ in range(20):
                f, s, h = scores((z[0], np.exp(z[1]), np.exp(z[2])), ks)
                g = w@s
                hess = np.einsum("k,kij->ij", w, h) + np.diag(g*[0, 1, 1])
                step = np.linalg.solve(hess, g)
                z = z - step*min(1, 0.3/np.abs(step).max())
            assert np.abs(g).max() < 1e-6 and np.linalg.eigvalsh(hess).max() < 0
            out.append((round(float(w@f), 4), z.round(3).tolist()))
        print("numerics: all free,", data, "local maxima (value, [lambda, log chi, log psi])", out)


if __name__ == "__main__":
    names = sys.argv[1:] or ["test", *TABLE, "numerics"]
    begin = time.time()
    for item in names:
        self_test() if item == "test" else numerics() if item == "numerics" else certify(item)
    print(f"done in {time.time()-begin:.1f}s")
