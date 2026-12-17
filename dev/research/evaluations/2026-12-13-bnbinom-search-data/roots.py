"""All-free BNB, global stationary-point covers for two histograms.

Run together with ../2026-12-13-bnbinom-swap-data/modes.py for the
existence, definiteness and heights of the two maxima. Uses python-flint 0.9.0.
"""

from flint import arb as F, arb_mat as Mat, ctx, fmpq as Q

ctx.prec = 120
ctx.threads = 1
BERNOULLI = (
    Q(1, 6),
    -Q(1, 30),
    Q(1, 42),
    -Q(1, 30),
    Q(5, 66),
    -Q(691, 2730),
    Q(7, 6),
    -Q(3617, 510),
)


def P(t):
    assert t > 0
    # Trigamma recurrence, then the first-omitted-term bounds of
    # the finiteness proof. Only positive, point-like arguments.
    shift = max(0, 20 - int(float(t)))
    q = t + shift
    x = 1 / q
    b = x * x
    series = F(0)
    for coefficient in reversed(BERNOULLI):
        series = coefficient + b * series
    lower = x + b / 2 + x * b * series
    # The choice of shift affects speed only.
    return lower.union(lower + x**19 * F(43867) / 798) + sum(
        1 / (t + i) ** 2 for i in range(shift)
    )


def psi(t):
    return t.digamma()


def enclosed(f, x):
    return f(x.lower()).union(f(x.upper()))


def mid(x):
    return x.mid()


def ends(f, x, y):
    return f(x.lower(), y.upper()).union(f(x.upper(), y.lower()))


def sym(x):
    return F(0, x.abs_upper())


def delta_derivative(x, y):
    return P(x + y) - P(x)


def kx(x, y):
    return psi(x + y) - psi(x) + (x + y) * delta_derivative(x, y)


def kr(x, y):
    return psi(x + y) - psi(x) + (x + y) * P(x + y) - 1


def calc(k):
    n = k + 91001

    def R(z):
        return (k / z + 4000 * (psi(z + 8) - psi(z)) + psi(z + 1000) - psi(z)) / n

    def J(z):
        return (k / z**2 + 4000 * (P(z) - P(z + 8)) + P(z) - P(z + 1000)) / n

    def mp(z):
        return R(z) - z * J(z)

    # E and G in the report. The remaining score is tested in accept.
    def eq(a, r, b):
        u, v, C = a + r, a + b, a + r + b
        A = psi(u) - psi(a)
        B = psi(C) - psi(v)
        return Mat([[A - R(b)], [C * (B + R(C)) - u * A - b * R(b)]])

    def jac(a, r, b):
        # Bounds on all derivatives using endpoint evaluations.
        u, v, C = a + r, a + b, a + r + b
        m = enclosed(mp, C)
        l = ends(kx, v, r)
        return Mat(
            [
                [ends(delta_derivative, a, r), enclosed(P, u), enclosed(J, b)],
                [
                    l - ends(kx, a, r) + m,
                    ends(kr, v, r) - ends(kr, a, r) + m,
                    l + m - enclosed(mp, b),
                ],
                [-ends(delta_derivative, a, b), -enclosed(J, r), -enclosed(P, v)],
            ]
        )

    def two(M):
        return Mat([[M[i, j] for j in (0, 1)] for i in (0, 1)])

    # Proposals only. Newton steps here use the unscaled second equation.
    def approx(b, a, r):
        for _ in range(9):
            if not (a > 0 and r > 0):
                return None
            C = a + r + b
            A = P(a + r)
            T = P(a)
            H = P(C) - J(C)
            M = Mat([[A - T, A], [H - P(a + b), H]])
            step = M.inv() * Mat(
                [[psi(a + r) - psi(a) - R(b)], [psi(C) - psi(a + b) + R(C) - R(b)]]
            )
            a, r = mid(a - step[0, 0]), mid(r - step[1, 0])
            if abs(step[0, 0]) + abs(step[1, 0]) < F("1e-16"):
                return a, r
        return None

    def accept(lo, hi, start):
        B = F(lo).union(F(hi))
        b = mid(B)
        h = sym(B - b)
        pair = approx(b, *start)
        if pair is None:
            return None
        a, r = pair
        D = jac(a, r, b)
        M = two(D).inv()
        d = M * Mat([[-D[0, 2]], [-D[1, 2]]])
        da, dr = d[0, 0].mid(), d[1, 0].mid()
        # Radii about the affine predictor. Work in the weighted max norm
        # with weights a and r at the center.
        eps = h.abs_upper() / b
        A = a + da * h + sym(eps * a)
        U = r + dr * h + sym(eps * r)
        if not (A > 0 and U > 0):
            return None
        L = jac(A, U, B)
        I = Mat([[1, 0], [0, 1]])
        E = I - M * two(L)
        e0 = M * eq(a, r, b)
        e1 = M * Mat([[L[i, 0] * da + L[i, 1] * dr + L[i, 2]] for i in (0, 1)])
        # z bounds the contraction factor. err bounds the root displacement.
        rows = [
            (E[i, 0].abs_upper() * a + E[i, 1].abs_upper() * r) / v
            for i, v in enumerate((a, r))
        ]
        z = max(x.upper() for x in rows)
        if not z < 1:
            return None
        err = max(
            ((e0[i, 0] + e1[i, 0] * h).abs_upper() / v).upper()
            for i, v in enumerate((a, r))
        ) / (1 - z)
        if not err < eps:
            return None
        A = a + da * h + sym(err * a)
        U = r + dr * h + sym(err * r)
        L = jac(A, U, B)
        if not U < B:
            # If the enclosed root is above b, exclude any additional root below b.
            al = A.lower() - 4 * (U.upper() - B.lower())
            if not (al > 0 and psi(al + B.lower()) - psi(al) > R(B.lower())):
                return None
            extra = jac(al.union(A), B.union(U), B)
            if not two(extra).det() < 0:
                return None
        # Bound the residual by expansion along the predictor plus the
        # root displacement. If inconclusive, check crossing orientation.
        val = R(r) - psi(a + b) + psi(a)
        line = L[2, 0] * da + L[2, 1] * dr + L[2, 2]
        res = val + line * h + L[2, 0] * sym(err * a) + L[2, 1] * sym(err * r)
        if not res.contains(0):
            return pair
        if not two(L).det() < 0:
            return None
        d = two(L).inv() * Mat([[-L[0, 2]], [-L[1, 2]]])
        der = L[2, 2] + L[2, 0] * d[0, 0] + L[2, 1] * d[1, 0]
        if hi <= 1 and der > 0 and d[1, 0] < 1:
            return pair
        if U < B and ((lo >= 1 and hi <= 20 and der < 0) or (lo >= 20 and der > 0)):
            return pair
        return None

    def diag(b):
        # a where E1(a,b,b)=0, strictly increasing in b
        y = R(b)
        a = F("0.12")
        c = F("1.3")

        def f(t):
            return psi(t + b) - psi(t) - y

        assert f(a) > 0 and f(c) < 0
        for _ in range(40):
            m = (a + c) / 2
            if f(m) > 0:
                a = m
            else:
                assert f(m) < 0
                c = m
        return a.union(c)

    def seam(lo, hi, l, u, depth=0):
        assert depth < 30
        B = F(lo).union(F(hi))
        b = mid(B)
        A = l.union(u)
        # F=psi(a+2b)-psi(a+b)+R(a+2b)-R(b)
        h = enclosed(lambda x: P(x) - J(x), A + 2 * B)
        v = enclosed(P, A + B)
        t = enclosed(P, A)
        j = enclosed(J, B)
        if v < t:
            slope = (v + j) / (t - v)
            derivative = (h - v) * slope + 2 * h - v + j
            if (
                derivative > 0
                and psi(u + 2 * F(hi)) - psi(u + F(hi)) + R(u + 2 * F(hi)) - R(F(hi))
                < 0
            ):
                return 1
            mid_a = diag(b)
            val = psi(mid_a + 2 * b) - psi(mid_a + b) + R(mid_a + 2 * b) - R(b)
            if val + derivative * sym(B - b) < 0:
                return 1
        m = (lo + hi) / 2
        c = diag(F(m))
        return seam(lo, m, l, c, depth + 1) + seam(m, hi, c, u, depth + 1)

    lo = Q(354285 if k == 8000 else 386340, 1000000)
    print(k, "seam", seam(Q(1, 16), lo, diag(F(1) / 16), diag(F(lo))), flush=True)

    count = 0

    def cover(lo, hi, start, depth=0):
        nonlocal count
        assert depth < 50, (lo, hi, start)
        pair = accept(lo, hi, start)
        if pair:
            count += 1
            return pair
        m = (lo + hi) / 2
        return cover(m, hi, cover(lo, m, start, depth + 1), depth + 1)

    start = F("1.1"), F("0.37")
    for hi in [1, 2, 4, 8, 16, 20, 40, 80, 160, 320, 640, 1280, 2048]:
        start = cover(lo, Q(hi), start)
        lo = Q(hi)
    print(k, "main interval", count, flush=True)


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Run with assertions enabled")
    calc(8000)
    calc(9000)
