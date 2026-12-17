"""BNB changing the weight of count one continuously. python-flint 0.9.0."""

from flint import arb as F, arb_mat as Mat, ctx, fmpq as Q

ctx.prec = 128
ctx.threads = 1


def psi(t):
    return t.lower().digamma().union(t.upper().digamma())


def trig(t):
    return F(2).zeta(t.lower()).union(F(2).zeta(t.upper()))


def scores(d, a, k):
    C = a + 2 * d

    def raw(x):
        return Mat(
            [
                [psi(d + x) - psi(d) + psi(a + d) - psi(C + x)],
                [2 * psi(a + d) - psi(a) - psi(C + x)],
            ]
        )

    one = raw(1)
    score = (87000 * raw(0) + k * one + 4000 * raw(8) + raw(1000)) / (91001 + k)
    return score, (one - score) / (91001 + k)


def jac(d, a, k):
    def H(z):
        return (
            87000 * trig(z) + k * trig(z + 1) + 4000 * trig(z + 8) + trig(z + 1000)
        ) / (91001 + k)

    # On the diagonal, split into symmetric and antisymmetric directions.
    A = trig(a + d)
    D = H(a + 2 * d)
    anti = A - (
        (k + 4001) * trig(d) - k * trig(d + 1) - 4000 * trig(d + 8) - trig(d + 1000)
    ) / (91001 + k)
    J = Mat([[anti - 2 * D, A - D], [2 * (A - D), 2 * A - trig(a) - D]])
    return J, anti


def center(t):
    h = t * (1 - t)
    return (
        F("0.35428664") + F("0.03205537") * t + F(".000044") * h,
        F("1.07183950") + F(".08277443") * t - F(".00038") * h,
    )


def cover(i, n):
    t = F(Q(2 * i + 1, 2 * n))
    T = t + F(0, F(1) / (2 * n))
    k = 8000 + 1000 * t
    K = 8000 + 1000 * T
    z = center(t)
    d, a = center(T)
    rad = F(1) / 50000
    d += F(0, rad)
    a += F(0, rad)
    J, anti = jac(d, a, K)
    if not (anti < 0 and J[0, 0] < 0 and J.det() > 0):
        return False
    M = jac(*z, k)[0].inv()
    step = M * scores(*z, k)[0]
    velocity = Mat(
        [
            [F(".03205537") + F(".000044") * (1 - 2 * T)],
            [F(".08277443") - F(".00038") * (1 - 2 * T)],
        ]
    )
    slope = M * (J * velocity + 1000 * scores(d, a, K)[1])
    E = Mat([[1, 0], [0, 1]]) - M * J
    return all(
        abs(step[j, 0])
        + abs(slope[j, 0]) / (2 * n)
        + rad * (abs(E[j, 0]) + abs(E[j, 1]))
        < rad
        for j in (0, 1)
    )


def witness(k):
    d, a = center(F(0))

    def mean(f):
        return (87000 * f(0) + k * f(1) + 4000 * f(8) + f(1000)) / (91001 + k)

    m = mean(lambda x: F(x))
    assert mean(lambda x: (x - m) ** 2) > m

    def nb(r):
        return mean(lambda x: psi(r + x)) - psi(r) - (1 + m / r).log()

    l, u = F(".06"), F(".08")
    assert nb(l) > 0 and nb(u) < 0
    for _ in range(55):
        z = (l + u) / 2
        if nb(z) > 0:
            l = z
        else:
            assert nb(z) < 0
            u = z
    r = l.union(u)
    face = (
        mean(lambda x: (r + x).lgamma())
        - r.lgamma()
        - r * (1 + m / r).log()
        - m * (1 + r / m).log()
    )
    h = (
        2 * (a + d).lgamma()
        - a.lgamma()
        - 2 * d.lgamma()
        + mean(lambda x: 2 * (d + x).lgamma() - (a + 2 * d + x).lgamma())
    )
    print(k, h - face)
    assert h - face > F(".0004")


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Enable assertions")
    witness(8000)
    witness(9000)
    n = 256
    for i in range(n):
        assert cover(i, n), i
    print(n, "weight intervals")
