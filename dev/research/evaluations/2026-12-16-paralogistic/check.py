"""Illustrate joint paralogistic ties in scaled log coordinates.

Requires mpmath. This checks the equations and local curvature numerically.
The written construction proves globality for sufficiently small parameters.
"""
from mpmath import mp


def softplus(z):
    return max(z, 0) + mp.log1p(mp.exp(-abs(z)))


def example(k):
    eps = mp.mpf('1e-10')
    ts = [1 + mp.mpf(i)/100 for i in range(k-1)] + [mp.sqrt(mp.e)]
    ds = [(1-2*mp.log(t))/t**2 for t in ts]
    ds[-1] = mp.zero
    bs = [4*mp.log(t)/t for t in ts]
    W = [mp.zero] + [(b-a)/(u-v) for a, b, u, v in zip(bs, bs[1:], ds, ds[1:])]
    counts = [int(mp.nint((b-a)/eps)) for a, b in zip(W, W[1:])]
    counts.append(10**20-sum(counts))
    assert min(counts) > 0
    ps = [mp.mpf(n)/sum(counts) for n in counts]
    vs = [mp.log((W[i+1]-ts[i])/(ts[i]-W[i])) for i in range(k-1)]
    vs.append(-mp.log(eps*(ts[-1]-W[-1])))

    def local(d, t, v, i):
        # z_i = v. Derivatives in (v,t) at fixed d.
        a = eps*t
        h, dv, dt = 2*mp.log(t), mp.zero, 2/t
        vv, vt, tt = mp.zero, mp.zero, -2/t**2
        for j, p in enumerate(ps):
            slope = (d[i]-d[j])/eps
            z = v + slope*t
            e = mp.exp(-abs(z))
            u = (e if z < 0 else 1)/(1+e)
            score = (1-a*e if z < 0 else e-a)/(1+e)
            curv = -(1+a)*e/(1+e)**2
            h += p*(z-(1+a)*softplus(z))
            dv += p*score
            dt += p*(slope*score-eps*softplus(z))
            vv += p*curv
            vt += p*(slope*curv-eps*u)
            tt += p*(slope**2*curv-2*eps*slope*u)
        return h, dv/eps, dt, tt-vt**2/vv

    def evaluate(params):
        d = list(params[:k-1])+[mp.zero]
        return [local(d, params[k-1+i], params[2*k-1+i], i) for i in range(k)]

    def equations(*params):
        rows = evaluate(params)
        return [x for row in rows for x in row[1:3]] + [r[0]-rows[-1][0] for r in rows[:-1]]

    roots = list(mp.findroot(equations, ds[:-1]+ts+vs, tol=mp.mpf('1e-52')))
    err = max(map(abs, equations(*roots)))
    d = roots[:k-1]+[mp.zero]
    t = roots[k-1:2*k-1]
    rows = evaluate(roots)
    assert err < mp.mpf('1e-45')
    assert all(a > b for a, b in zip(d, d[1:]))
    assert all(0 < a < b for a, b in zip(t, t[1:]))
    assert all(r[-1] < 0 for r in rows)
    print('levels', k, 'counts', counts)
    print('  d', mp.nstr(d, 12), 't', mp.nstr(t, 12))
    print('  shifted height', mp.nstr(rows[0][0], 14), 'max residual', mp.nstr(err, 4))


def eight_observations():
    """Independent check using the explicit intercept for weights 1/8 and 7/8."""
    w = mp.one / 8
    v = 1 - w

    def profile(a, delta):
        mu = 1 / (1 + a)
        e = mp.exp(a * delta)
        # Solve the intercept equation as a quadratic in exp(b).
        linear = (w - mu) + (v - mu) * e
        b = mp.log(2 * mu / (linear + mp.sqrt(linear**2 + 4 * mu * e * (1 - mu))))
        return (2 * mp.log(a) + b + v * a * delta
                - (1 + a) * (w * softplus(b) + v * softplus(b + a * delta)))

    def equations(left, right, delta):
        f = lambda a: profile(a, delta)
        return mp.diff(f, left), mp.diff(f, right), f(left) - f(right)

    roots = mp.findroot(equations, (0.138, 0.158, 71.5))
    left, right, delta = roots
    assert 0 < left < right and delta > 0
    assert max(map(abs, equations(*roots))) < mp.mpf('1e-45')
    for a in (left, right):
        assert mp.diff(lambda x: profile(x, delta), a, 2) < 0
    print('eight observations, shapes and log spacing', mp.nstr(list(roots), 18))


if __name__ == '__main__':
    mp.dps = 80
    for size in (2, 3, 4, 5):
        example(size)
    eight_observations()
