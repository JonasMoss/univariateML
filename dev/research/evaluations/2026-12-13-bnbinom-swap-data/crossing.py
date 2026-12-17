"""Held-alpha BNB, 13 zeros, 70 ones and 17 counts of 1000. python-flint 0.9.0."""
from flint import arb, ctx

ctx.threads = 1
ctx.prec = 128
lo, hi = arb(1421) / 1000, arb(1423) / 1000
alpha = lo.union(hi)


def psi(x):
    return x.digamma()


def tri(x):
    return arb(2).zeta(x)


def pos_diff(f, x, h):
    # f(x)-f(x+h) for f = trigamma, decreasing in x and increasing in h
    l, u = x.lower(), x.upper()
    return (f(u) - f(u + h.lower())).union(f(l) - f(l + h.upper()))


def J(x):
    return (70 / x**2 + 17 * pos_diff(tri, x, arb(1000))) / 100


def D(x, f=psi):
    return (13 * f(x) + 70 * f(x + 1) + 17 * f(x + 1000)) / 100


def score(a, r, b):
    return ((70 / r + 17 * (psi(r + 1000) - psi(r))) / 100
            + psi(a + r) - D(a + r + b))


def bisect(f, l, u, steps):
    l, u = arb(l), arb(u)
    assert f(l) > 0 and f(u) < 0
    for _ in range(steps):
        x = (l + u) / 2
        y = f(x)
        if y > 0:
            l = x
        else:
            assert y < 0
            u = x
    return l.union(u)


def best(a, b, steps=25):
    return bisect(lambda r: score(a, r, b), '0.01', 4, steps)


def profile(a, b, steps=25):
    r = best(a, b, steps)
    return score(a, b, r)


def drange(l, u):
    # Conditional best r increases with a and decreases with b.
    return best(lo, u).union(best(hi, l))


def profile_derivative(l, u):
    b, r = l.union(u), drange(l, u)
    t = alpha + b
    C = t + r
    d = D(C.lower(), tri).union(D(C.upper(), tri))
    A = tri((alpha + r).lower()).union(tri((alpha + r).upper()))
    den = J(r) + d - A
    if not den > 0:
        return None
    h = (13 * pos_diff(tri, t, r) + 70 * pos_diff(tri, t, r + 1)
         + 17 * pos_diff(tri, t, r + 1000)) / 100
    return h - J(b) + d**2 / den


def cover(l, u, direction, derivative=False, depth=0):
    # Either derivative has prescribed sign, or profile score does.
    assert depth < 30, (l, u)
    h = profile_derivative(l, u)
    mid = (l + u) / 2
    if h is not None:
        if derivative:
            if direction * h > 0:
                return 1
        else:
            r = drange(mid, mid)
            # Score in b increases in alpha and decreases in r.
            y = score(lo, mid, r.upper()).union(score(hi, mid, r.lower()))
            if direction * (y + h * (l.union(u) - mid)) > 0:
                return 1
    return (cover(l, mid, direction, derivative, depth + 1)
            + cover(mid, u, direction, derivative, depth + 1))


def height(a, r, b):
    def g(x):
        return x.lgamma()
    return (g(a+r) + g(a+b) - g(a) - g(a+r+b)
            + (70 * (r*b/(a+r+b)).log()
               + 17 * (g(r+1000)-g(r)+g(b+1000)-g(b)
                       -g(a+r+b+1000)+g(a+r+b)))/100)


def difference(a):
    d = bisect(lambda z: score(a, z, z), '1.64', '1.66', 55)
    b = bisect(lambda z: profile(a, z, 65), 640, 690, 48)
    r = best(a, b, 40)
    return height(a, r, b) - height(a, d, d)


def alpha_score(r, b):
    def inc(x):
        return psi(x.lower()).union(psi(x.upper()))
    C = alpha + r + b
    return (inc(alpha+r) + inc(alpha+b) - inc(alpha)
            - D(C.lower()).union(D(C.upper())))


if __name__ == '__main__':
    if not __debug__:
        raise RuntimeError("Run with assertions enabled")
    assert score(lo, arb('1.64'), arb('1.64')) > 0
    assert score(hi, arb('1.66'), arb('1.66')) < 0
    for l, u, sign, slope in [('1.64', 2, -1, True), (2, 24, -1, False),
                              (24, 31, 1, True), (31, 640, 1, False),
                              (640, 690, -1, True), (690, 4096, -1, False)]:
        print(l, u, cover(arb(l), arb(u), sign, slope), flush=True)
    d = arb('1.64').union(arb('1.66'))
    margin = alpha_score(drange(arb(640), arb(690)), arb(640).union(arb(690))) - alpha_score(d, d)
    print("slope difference lower bound", margin.lower())
    assert margin > arb("0.48")
    left, right = difference(lo), difference(hi)
    print("height differences", left, right)
    assert -598 < left * 10**6 < -597
    assert 552 < right * 10**6 < 553
