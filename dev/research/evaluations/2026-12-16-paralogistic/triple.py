"""Certify three global paralogistic fits with frequencies 8, 1, 105.

Floating point supplies trial centers only. Every acceptance test uses interval
arithmetic. Run with Python 3 and mpmath, with assertions enabled.
"""
from functools import lru_cache
from math import exp
from mpmath import iv, mp


def system(x, ctx):
    """The intercept and shape scores, two height differences and their Jacobian."""
    y = [x[0], x[1], ctx.mpf(0)]
    result, jac = ctx.matrix(8, 1), ctx.matrix(8)
    values = ctx.matrix(3, 1)
    gradients = ctx.matrix(3, 8)
    for j in range(3):
        i = 2*j
        a, b = x[i+2], x[i+3]
        values[j] = 2*ctx.log(a)
        result[i] = 2/a
        jac[i, i+2] = -2/a**2
        for k, count in enumerate([8, 1, 105]):
            w = ctx.mpf(count)/114
            z = a*y[k]+b
            e = ctx.exp(z)
            h, p, q = ctx.log(1+e), e/(1+e), e/(1+e)**2
            r = 1-(1+a)*p
            values[j] += w*(z-(1+a)*h)
            result[i] += w*(y[k]*r-h)
            result[i+1] += w*r
            if k < 2:
                gradients[j, k] = w*a*r
                jac[i, k] = w*(r-a*p-(1+a)*a*y[k]*q)
                jac[i+1, k] = -w*(1+a)*a*q
            jac[i, i+2] -= w*y[k]*(2*p+(1+a)*y[k]*q)
            jac[i, i+3] -= w*(p+(1+a)*y[k]*q)
            jac[i+1, i+2] = jac[i, i+3]
            jac[i+1, i+3] -= w*(1+a)*q
        gradients[j, i+2] = result[i]
        gradients[j, i+3] = result[i+1]
    for j in range(2):
        result[6+j] = values[j]-values[2]
        for k in range(8):
            jac[6+j, k] = gradients[j, k]-gradients[2, k]
    return result, jac


def certify_root():
    x = mp.matrix([-231.79, -104.093, .071555, 13.614, .083158, 7.771, .090089, 5.468])
    for _ in range(8):
        f, j = system(x, mp)
        x -= mp.lu_solve(j, f)
    # Choose a decimal approximate inverse and verify a contraction on a cube.
    approx = system(x, mp)[1]**-1
    A = iv.matrix([[iv.mpf(str(v)) for v in row] for row in approx.tolist()])
    center = iv.matrix([iv.mpf(str(v)) for v in x])
    error = iv.matrix([iv.mpf(['-1e-28', '1e-28']) for _ in x])
    box = center+error
    f = system(center, iv)[0]
    residual = iv.eye(8)-A*system(box, iv)[1]
    assert all(sum(abs(residual[i, j]) for j in range(8)) < iv.mpf('.5') for i in range(8))
    assert all(abs(v) < iv.mpf('1e-28') for v in residual*error-A*f)
    assert box[0] < box[1] < 0
    assert 0 < box[2] < box[4] < box[6]
    return box


def count_peaks(box):
    y = (box[0], box[1], iv.mpf(0))
    assert y[0] > -232
    w = [iv.mpf(n)/114 for n in (8, 1, 105)]
    guesses = [float(z.mid) for z in y]

    def mean(v):
        return sum(a*b for a, b in zip(w, v))

    @lru_cache(None)
    def point(n):
        # n in millionths of shape. Prove intercept signs on either side
        # of a trial value before using the corresponding score interval.
        a = iv.mpf(n)/1000000
        lo, hi = 0., 32.
        for _ in range(60):
            mid = (lo+hi)/2
            if sum(k/(1+exp(-mid-n*z/1e6)) for k,z in zip((8, 1, 105), guesses)) < 114/(1+n/1e6):
                lo = mid
            else:
                hi = mid
        b = iv.mpf(str(mid))+iv.mpf(['-1e-10', '1e-10'])

        def intercept(t):
            return 1-(1+a)*mean([1/(1+iv.exp(-a*z-t)) for z in y])

        assert intercept(b.a) > 0 and intercept(b.b) < 0
        e = [iv.exp(a*z+b) for z in y]
        K = mean([z*((1+a)*v/(1+v)-1) for z,v in zip(y,e)])
        score = 2/a-K-mean([iv.log(1+v) for v in e])
        return b, score, 2/a-iv.log(1+1/a)-K

    assert point(100000)[2] > 0 and point(110000)[2] < 0
    visited = 0

    def count(l, r):
        nonlocal visited
        visited += 1
        left, sl, _ = point(l)
        right, sr, _ = point(r)
        a, width = iv.mpf([l, r])/1000000, iv.mpf(r-l)/1000000
        b = iv.mpf([(right-232*width).a, (left+232*width).b])
        e = [iv.exp(a*z+b) for z in y]
        p = [1/(1+1/v) for v in e]
        q = [1/(2+v+1/v) for v in e]
        aa = -2/a**2-mean([z*(2*h+(1+a)*z*t) for z,h,t in zip(y,p,q)])
        ab = -mean([h+(1+a)*z*t for z,h,t in zip(y,p,q)])
        bb = -(1+a)*mean(q)
        second = aa-ab**2/bb
        if second > 0:
            return 0
        if second < 0 and (sl > 0 or sl < 0) and (sr > 0 or sr < 0):
            return int(sl > 0 and sr < 0)
        possible = sl+iv.mpf([0, width.b])*second
        if possible > 0 or possible < 0:
            return 0
        assert r-l > 1, (l, r)
        mid = (l+r)//2
        return count(l, mid)+count(mid, r)

    peaks = count(50000, 110000)
    print('shape intervals', visited, 'strict local maxima', peaks)
    assert peaks == 3


if __name__ == '__main__':
    if not __debug__:
        raise RuntimeError("enable assertions")
    mp.dps = iv.dps = 70
    root = certify_root()
    for i in (0, 1, 2, 4, 6):
        print(i, root[i])
    J = system(root, iv)[1]
    for i in (0, 2, 4):
        assert J[i,i+2] < 0
        assert J[i,i+2]*J[i+1,i+3]-J[i,i+3]**2 > 0
    count_peaks(root)
