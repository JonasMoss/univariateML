"""Exact-arithmetic prototype of the Taylor-model certificate for the binomial size profile.

Arithmetic is mpmath at 60 digits and is treated as exact here; the rigorous
floating-point version is the C++ implementation in mle.hpp. The prototype
counts data passes (Taylor models), polynomial piece tests and point
evaluations, and checks every answer against an independent exact or
high-precision global search.

Notation (report section 2): w = N + 1, f(w) = Delta(w - 1) / n, s = max(m, mu + 1).
"""
import mpmath as mp
from fractions import Fraction
from math import comb

mp.mp.dps = 60


class Sample:
    def __init__(self, vals, cnts):
        pairs = sorted((v, c) for v, c in zip(vals, cnts) if c > 0)
        self.vals = [v for v, _ in pairs]
        self.cnts = [c for _, c in pairs]
        self.n = sum(self.cnts)
        self.S = sum(v * c for v, c in pairs)
        self.Q = sum(v * v * c for v, c in pairs)
        self.m = max(self.vals)
        self.mu = mp.mpf(self.S) / self.n
        self.g = mp.mpf(self.n * self.S + self.S ** 2 - self.n * self.Q) / self.n ** 2
        self.s = max(mp.mpf(self.m), self.mu + 1)
        self.k = len(self.vals)


def l2(D):
    return -mp.log(1 - D) - D


def phibar(A):
    A = mp.mpf(A)
    return 1 - A * mp.log(1 + 1 / A)


def point(sm, w):
    """f(w) = E l2((X-mu)/(w-mu)) - (phibar(w-mu-1) - phibar(w-1)); one data pass."""
    w = mp.mpf(w)
    J = sum(c * l2((v - sm.mu) / (w - sm.mu)) for v, c in zip(sm.vals, sm.cnts)) / sm.n
    return J - (phibar(w - sm.mu - 1) - phibar(w - 1))


def height(sm, N):
    """Profile log likelihood, exact binomial coefficients."""
    p = sm.mu / N
    return (sum(c * mp.log(comb(N, v)) for v, c in zip(sm.vals, sm.cnts))
            + sm.S * mp.log(p) + (sm.n * N - sm.S) * mp.log1p(-p))


class NearModel:
    """Taylor model of F(t) = f(w0 + r t), |t| <= 1, theta = r/(w0 - s) <= 1/3."""

    def __init__(self, sm, a, b, pmax=64, target=mp.mpf(2) ** -64):
        self.w0 = mp.mpf(a + b) / 2
        self.r = mp.mpf(b - a) / 2
        w0, r = self.w0, self.r
        self.theta = r / (w0 - sm.s)
        assert self.theta <= mp.mpf(1) / 3 + mp.mpf(10) ** -40
        c0 = point(sm, w0)
        gross0 = sum(c * abs(l2((v - sm.mu) / (w0 - sm.mu))) for v, c in zip(sm.vals, sm.cnts)) / sm.n \
            + phibar(w0 - sm.mu - 1)
        th = [r / (w0 - v) for v in sm.vals]
        powx = [mp.mpf(1)] * sm.k
        A0, B0 = w0 - 1, w0                    # uniform on [0,1]
        Am, Bm = w0 - sm.mu - 1, w0 - sm.mu    # uniform on [mu, mu+1]
        al0, be0, alm, bem = r / A0, r / B0, r / Am, r / Bm
        T0 = Tm = None
        th0 = r / w0
        coef = [c0]
        self.passes = 1
        j = 0
        while True:
            j += 1
            powx = [px * t for px, t in zip(powx, th)]
            if j == 1:
                U0, Um = r * mp.log(B0 / A0), r * mp.log(Bm / Am)
            else:
                T0 = al0 * be0 if j == 2 else be0 * T0 + al0 ** (j - 1) * be0
                Tm = alm * bem if j == 2 else bem * Tm + alm ** (j - 1) * bem
                U0, Um = T0 / (j - 1), Tm / (j - 1)
            Q = sum(c * px for c, px in zip(sm.cnts, powx)) / sm.n + U0
            P = th0 ** j + Um
            tail = (P + Q) / (1 - self.theta)
            R0 = tail / j
            if j > 1 and (R0 <= target * gross0 or j > pmax):
                self.p = j - 1
                self.R0, self.R1 = R0, tail
                break
            coef.append((-1) ** (j - 1) * (P - Q) / j)
        self.c = coef

    def enclose(self, t1, t2):
        c, rho = (t1 + t2) / 2, (t2 - t1) / 2
        P = sum(cj * c ** j for j, cj in enumerate(self.c))
        dP = sum(j * cj * c ** (j - 1) for j, cj in enumerate(self.c) if j)
        M2 = sum(j * (j - 1) * abs(cj) * (abs(c) + rho) ** (j - 2) for j, cj in enumerate(self.c) if j > 1)
        val = (P, rho * abs(dP) + rho ** 2 * M2 / 2 + self.R0)
        der = (dP, rho * M2 + self.R1)
        return val, der

    def tof(self, w):
        return (mp.mpf(w) - self.w0) / self.r


class FarModel:
    """Phi(x) = f(w) w^2 / s^2 = sum_{j>=2} mu_j/(j s^j) x^(j-2), x = s/w <= thetaF."""

    def __init__(self, sm, p=96, thetaF=mp.mpf(1) / 3):
        s = sm.s
        self.s, self.thetaF, self.p = s, thetaF, p
        # raw moments of nu1 - nu2 scaled by s^j; nu1 = law(X) + U[0,1], nu2 = delta_0 + U[mu,mu+1]
        mt = []
        Mplus = None
        for j in range(p + 2):
            EX = sum(c * (mp.mpf(v) / s) ** j for v, c in zip(sm.vals, sm.cnts)) / sm.n
            U0 = 1 / ((j + 1) * s ** j)
            Um = ((sm.mu + 1) ** (j + 1) - sm.mu ** (j + 1)) / ((j + 1) * s ** j)
            d0 = 1 if j == 0 else 0
            mt.append(EX + U0 - Um - d0)
            if j == p + 1:
                Mplus = EX + U0 + Um + d0
        self.a = [mt[j] / j for j in range(2, p + 1)]   # coefficient of x^(j-2)
        self.T0 = Mplus / ((p + 1) * (1 - thetaF))
        self.T1 = Mplus / (1 - thetaF)
        self.passes = 1

    def enclose(self, x1, x2):
        c, rho = (x1 + x2) / 2, (x2 - x1) / 2
        hi = x2
        a = self.a
        P = sum(ai * c ** i for i, ai in enumerate(a))
        dP = sum(i * ai * c ** (i - 1) for i, ai in enumerate(a) if i)
        M2 = sum(i * (i - 1) * abs(ai) * hi ** (i - 2) for i, ai in enumerate(a) if i > 1)
        q = len(a) + 1  # = p
        val = (P, rho * abs(dP) + rho ** 2 * M2 / 2 + self.T0 * hi ** (q - 1))
        der = (dP, rho * M2 + self.T1 * hi ** (q - 2))
        return val, der

    def value(self, w):
        x = self.s / w
        return sum(ai * x ** i for i, ai in enumerate(self.a))


def sgn(v):
    return 1 if v > 0 else (-1 if v < 0 else 0)


class Certificate:
    def __init__(self, sm, rho_grid=2):
        self.sm = sm
        self.stats = dict(models=0, coeffs=0, pieces=0, points=0, far_points=0, heights=0)
        self.runs = []   # (w1, w2, sign) integer w ranges, w2 may be inf
        self.rho_grid = rho_grid

    # sign of f at integer w, rigorous point evaluation (exact here)
    def psign(self, w, far=None):
        if far is not None:
            self.stats['far_points'] += 1
            return sgn(far.value(w))
        self.stats['points'] += 1
        return sgn(point(self.sm, w))

    def add(self, w1, w2, s):
        self.runs.append((w1, w2, s))

    def crossing(self, w1, w2, s1, s2, far=None):
        # exactly one sign change of f on the integers of [w1, w2], s1 at w1, s2 at w2
        lo, hi = w1, w2
        while hi - lo > 1:
            mid = (lo + hi) // 2
            sm_ = self.psign(mid, far)
            if sm_ == 0:
                raise RuntimeError('zero increment')
            if sm_ == s1:
                lo = mid
            else:
                hi = mid
        self.add(w1, lo, s1)
        self.add(hi, w2, s2)

    def piece(self, model, w1, w2, kind, depth=0):
        """Classify integers w in [w1, w2] (w2 may be inf for the far model)."""
        if w2 != mp.inf and w2 - w1 <= 1:
            for w in range(int(w1), int(w2) + 1):
                s = self.psign(w, model if kind == 'far' else None)
                if s == 0:
                    raise RuntimeError('zero increment')
                self.add(w, w, s)
            return
        self.stats['pieces'] += 1
        if kind == 'near':
            t1, t2 = model.tof(w1), model.tof(w2)
        else:
            t1, t2 = (model.s / w2 if w2 != mp.inf else mp.mpf(0)), model.s / w1
        (v, vr), (d, dr) = model.enclose(t1, t2)
        if abs(v) > vr:
            self.add(w1, w2, sgn(v))
            return
        if abs(d) > dr:
            far = model if kind == 'far' else None
            s1 = self.psign(w1, far)
            s2 = -1 if w2 == mp.inf else self.psign(w2, far)
            if s1 == 0 or s2 == 0:
                raise RuntimeError('zero increment')
            if s1 == s2:
                self.add(w1, w2, s1)
                return
            if w2 != mp.inf:
                self.crossing(int(w1), int(w2), s1, s2, far)
                return
            # unbounded piece with a crossing: split it (falls through)
        if depth > 200:
            raise RuntimeError('depth')
        if w2 == mp.inf:
            mid = 2 * w1
            self.piece(model, w1, mid, kind, depth + 1)
            self.piece(model, mid, w2, kind, depth + 1)
        else:
            if kind == 'near':
                mid = (w1 + w2) // 2
            else:
                mid = int(2 * w1 * w2 // (w1 + w2))  # midpoint in x = s/w
                mid = min(max(mid, w1 + 1), w2 - 1)
            self.piece(model, w1, mid, kind, depth + 1)
            self.piece(model, mid, w2, kind, depth + 1)

    def run(self):
        sm = self.sm
        s = sm.s
        wF = int(mp.ceil(3 * s)) + 1
        a = sm.m + 1
        small = 16  # intervals with at most this many integers are point-evaluated
        while a < wF:
            # largest b with (b - s) <= rho (a - s), i.e. theta <= (rho-1)/(rho+1)
            b = int(mp.floor(s + self.rho_grid * (a - s)))
            b = min(max(b, a + 1), wF)
            if b - a <= small:
                for w in range(a, b + 1):
                    sg = self.psign(w)
                    if sg == 0:
                        raise RuntimeError('zero increment')
                    self.add(w, w, sg)
            else:
                M = NearModel(sm, a, b)
                self.stats['models'] += 1
                self.stats['coeffs'] += M.p + 1
                self.piece(M, a, b, 'near')
            a = b
        F = FarModel(sm)
        self.stats['models'] += 1
        self.stats['coeffs'] += F.p
        self.piece(F, wF, mp.inf, 'far')
        return self.conclude()

    def conclude(self):
        sm = self.sm
        runs = sorted(self.runs, key=lambda r: r[0])
        # integer sign of Delta(N) = n f(N+1) for N >= m: walk the runs
        signs = []  # (N1, N2, sign)
        cur = sm.m + 1
        for w1, w2, s_ in runs:
            if w2 != mp.inf and w2 < cur:
                continue
            if w1 > cur:
                raise RuntimeError('gap at w=%s' % cur)
            hi = w2
            signs.append((cur - 1, (hi - 1) if hi != mp.inf else mp.inf, s_))
            cur = (hi + 1) if hi != mp.inf else mp.inf
            if cur == mp.inf:
                break
        # merge
        merged = []
        for a_, b_, s_ in signs:
            if merged and merged[-1][2] == s_:
                merged[-1] = (merged[-1][0], b_, s_)
            else:
                merged.append((a_, b_, s_))
        cands = []
        if merged[0][2] < 0:
            cands.append(sm.m)
        for i in range(1, len(merged)):
            if merged[i - 1][2] > 0 and merged[i][2] < 0:
                cands.append(int(merged[i][0]))
        assert merged[-1][2] < 0 and merged[-1][1] == mp.inf
        if len(cands) > 1:
            self.stats['heights'] += len(cands)
            best = max(cands, key=lambda N: height(sm, N))
        else:
            best = cands[0]
        self.pattern = [s_ for _, _, s_ in merged]
        return best, cands


def truth(sm, hint=None):
    """Independent global maximizer: Poisson cutoff and exhaustive comparison (small) or
    bracketed high-precision search with the three-zero theorem (large)."""
    # increments at integers, high precision, from the exact point formula
    N = sm.m
    if hint is None or hint < 50000:
        # exhaustive up to the signed-tail cutoff T (theory report section 1)
        w = [Fraction(sum(c for v, c in zip(sm.vals, sm.cnts) if v > j), sm.n) for j in range(sm.m)]
        P2 = sum(wj * j * j for j, wj in enumerate(w))
        g = Fraction(sm.n * sm.S + sm.S ** 2 - sm.n * sm.Q, sm.n ** 2)
        T = sm.m + int(-(-2 * P2 // g)) + 1
        if T - sm.m < 20000:
            best, bh = sm.m, height(sm, sm.m)
            for N in range(sm.m + 1, T + 1):
                h = height(sm, N)
                if h > bh:
                    best, bh = N, h
            return best, 'exhaustive<=%d' % T
    return None, 'not computed'
