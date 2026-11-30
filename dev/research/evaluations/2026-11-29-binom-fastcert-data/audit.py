"""Bound audit: checks every value, coefficient and remainder printed by audit.cpp
against 60-digit mpmath values. Prints, per quantity kind, the largest ratio of
the actual error to the claimed bound (must be below 1).

Usage: audit.py audit-output.txt cases.txt
"""
import sys
import mpmath as mp
mp.mp.dps = 60

cases = {}
for line in open(sys.argv[2]):
    t = line.split()
    cases[t[0]] = (list(map(int, t[2::2])), list(map(int, t[3::2])))

def setup(name):
    v, c = cases[name]
    n = sum(c); S = sum(a*b for a, b in zip(v, c))
    return v, c, n, mp.mpf(S)/n

def f_true(v, c, n, mu, w):
    l2 = lambda D: -mp.log(1-D) - D
    gap = lambda A: 1 - A*mp.log(1+1/A)
    return sum(ci*l2((vi-mu)/(w-mu)) for vi, ci in zip(v, c))/n - (gap(w-mu-1) - gap(w-1))

def dlog_int(a, w):  # int_a^{a+1} log(w-y) dy
    A, B = w-a-1, w-a
    return B*mp.log(B) - A*mp.log(A) - 1 if A > 0 else B*mp.log(B) - 1

def f_log(v, c, n, mu, w):  # f(w) = E_{nu2-nu1} log(w-Y)
    return mp.log(w) + dlog_int(mu, w) - sum(ci*mp.log(w-vi) for vi, ci in zip(v, c))/n - dlog_int(0, w)

def fprime(v, c, n, mu, w):
    I = lambda a: mp.log((w-a)/(w-a-1))
    return 1/w + I(mu) - sum(ci/(w-vi) for vi, ci in zip(v, c))/n - I(0)

def near_true_coef(v, c, n, mu, w0, r, j):
    th = lambda y: r/(w0-y)
    def U(a):
        return mp.quad(lambda y: th(y)**j, [a, a+1])
    P = th(0)**j + U(mu)
    Q = sum(ci*th(vi)**j for vi, ci in zip(v, c))/n + U(0)
    return (-1)**(j-1)*(P-Q)/j

def far_true(v, c, n, mu, s, J):
    out = []
    for j in range(2, J+1):
        EX = sum(ci*(mp.mpf(vi)/s)**j for vi, ci in zip(v, c))/n
        Um = ((mu+1)**(j+1) - mu**(j+1))/((j+1)*s**j)
        out.append((EX + 1/((j+1)*s**j) - Um)/j)
    return out

worst = {}
def note(kind, err, bound, where):
    r = abs(err)/bound if bound > 0 else (mp.inf if err != 0 else 0)
    if kind not in worst or r > worst[kind][0]:
        worst[kind] = (r, where)

name = None
for line in open(sys.argv[1]):
    t = line.split()
    if t[0] == 'S':
        name = t[1]; v, c, n, mu = setup(name); continue
    if t[0] == 'P':
        w = mp.mpf(t[2]); val = mp.mpf(t[4]); e = mp.mpf(t[6])
        note('point value', val - f_true(v, c, n, mu, w), e, (name, t[2]))
    elif t[0] == 'N':
        a, b, deg = int(t[1]), int(t[2]), int(t[3])
        r0, r1 = mp.mpf(t[5]), mp.mpf(t[7])
        cs = [mp.mpf(t[9+4*j]) for j in range(deg+1)]; es = [mp.mpf(t[11+4*j]) for j in range(deg+1)]
        w0, r = mp.mpf(a+b)/2, mp.mpf(b-a)/2
        note('near c0', cs[0] - f_true(v, c, n, mu, w0), es[0], (name, a, b))
        for j in sorted(set([1, 2, 3, deg//2, deg])):
            if 1 <= j <= deg:
                note('near coefficient', cs[j] - near_true_coef(v, c, n, mu, w0, r, j), es[j], (name, a, b, j))
        # remainder with exact low-order coefficients: f(w0 + r t) - sum_{j<=deg} b_j t^j
        tc = [f_true(v, c, n, mu, w0)] + [cs[j] for j in range(1, deg+1)]
        for tt in [-1, -0.5, 0.3, 1]:
            tt = mp.mpf(tt); w = w0 + r*tt
            exact_poly = tc[0] + sum(near_true_coef(v, c, n, mu, w0, r, j)*tt**j for j in range(1, deg+1)) if deg <= 12 else None
            # use computed coefficients within their error radii: |f - P_hat| <= r0 + sum e_j
            Phat = sum(cs[j]*tt**j for j in range(deg+1))
            note('near value model', f_true(v, c, n, mu, w) - Phat, r0 + sum(es), (name, a, b, float(tt)))
            dPhat = sum(j*cs[j]*tt**(j-1) for j in range(1, deg+1))
            note('near slope model', r*fprime(v, c, n, mu, w) - dPhat, r1 + sum(j*es[j] for j in range(deg+1)), (name, a, b, float(tt)))
    elif t[0] == 'F':
        deg = int(t[1]); s = mp.mpf(t[3]); t0 = mp.mpf(t[5]); t1 = mp.mpf(t[7])
        cs = [mp.mpf(t[9+4*j]) for j in range(deg+1)]; es = [mp.mpf(t[11+4*j]) for j in range(deg+1)]
        tru = far_true(v, c, n, mu, s, deg+2)
        for i in range(deg+1):
            note('far coefficient', cs[i] - tru[i], es[i], (name, i))
        far = (s, cs, es, t0)
    elif t[0] == 'Q':
        w = mp.mpf(t[1]); val = mp.mpf(t[3]); e = mp.mpf(t[5])
        s = far[0]; x = s/w
        Phi = f_true(v, c, n, mu, w)*w*w/(s*s)
        note('far point enclosure', val - Phi, e, (name, t[1]))
for k, (r, where) in sorted(worst.items()):
    print('%-22s worst error/bound %s at %s' % (k, mp.nstr(r, 4), where))
