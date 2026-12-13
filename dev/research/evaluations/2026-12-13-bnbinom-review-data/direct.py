"""Direct likelihood checks for both all-free BNB histograms. python-flint 0.9.0.

Use interval power series and interval Newton, independently of the
profile equations and the global stationary point cover.
"""

from flint import arb, arb_mat, arb_series, ctx

ctx.threads = 1
ctx.prec = 192
ctx.cap = 3


def objective(k, a, r, b):
    # Log of the PMF via p0 and rising factorials. Drop the common -mean(log(x!)).
    n = 91001 + k
    c = a + b + r
    base = (a + b).lgamma() - a.lgamma() + (a + r).lgamma() - c.lgamma()

    def ratio(x):
        return (r.rising(x) * b.rising(x) / c.rising(x)).log()

    return base + (k * ratio(1) + 4000 * ratio(8) + ratio(1000)) / n


def nb(k, size):
    n = 91001 + k
    mean = arb(k + 33000) / n
    p = size / (size + mean)
    rising = k * size.log() + 4000 * size.rising(8).log() + size.rising(1000).log()
    return size * p.log() + mean * (1 - p).log() + rising / n


def nb_height(k):
    z = arb("0.067")
    for _ in range(7):
        f = nb(k, arb_series([z, 1]))
        z = (z - f[1] / (2 * f[2])).mid()
    radius = arb(2) ** -92
    assert nb(k, arb_series([z - radius, 1]))[1] > 0
    assert nb(k, arb_series([z + radius, 1]))[1] < 0
    return nb(k, z + arb(0, radius))


def derivatives(k, box):
    # Coefficient two is half the second directional derivative.
    def along(*directions):
        line = [arb_series([z, int(i in directions)]) for i, z in enumerate(box)]
        return objective(k, *line)

    indices = range(3)
    axes = [along(i) for i in indices]
    g = arb_mat([[line[1]] for line in axes])
    h = arb_mat(3, 3)
    for i in indices:
        h[i, i] = 2 * axes[i][2]
        for j in range(i):
            cross = along(i, j)[2] - axes[i][2] - axes[j][2]
            h[i, j] = h[j, i] = cross
    return g, h


def verify(k, kind, start, face):
    z = list(map(arb, start))
    for _ in range(7):
        grad, h = derivatives(k, z)
        step = h.solve(grad)
        z = [(x - step[i, 0]).mid() for i, x in enumerate(z)]
        if kind == "seam":
            z[2] = z[1]
    rad = arb(2) ** -80
    box = [x + arb(0, rad) for x in z]
    assert all(x > 0 and abs(x - arb(y)) < arb("1e-7") for x, y in zip(box, start))
    assert kind == "seam" or box[1] < box[2]
    grad, _ = derivatives(k, z)
    _, h = derivatives(k, box)
    # Interval Newton using the full interval Hessian.
    assert h[0, 0] < 0 and h[0, 0] * h[1, 1] - h[0, 1] ** 2 > 0
    if kind == "saddle":
        assert h.det() > 0
    else:
        assert h.det() < 0
    delta = h.solve(grad)
    assert all(abs(delta[i, 0]) < rad for i in range(3))
    margin = objective(k, *box) - face
    print(k, kind, [x.str(12) for x in box], margin)
    return margin


def run(k, seam, saddle, other):
    face = nb_height(k)
    s = verify(k, "seam", seam, face)
    d = verify(k, "saddle", saddle, face)
    o = verify(k, "other", other, face)
    assert d < s and d < o
    # Check the table in the review to the nearest 1e-9.
    rounded = (445422, -476598, 784533) if k == 8000 else (2936207, 730471, 996379)
    for margin, value in zip((s, d, o), rounded):
        assert abs(margin * 10**9 - value) < arb(1) / 2
    if k == 8000:
        assert d < 0 < s < o
    else:
        assert 0 < d < o < s


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Run with assertions enabled")
    # Order alpha, size, beta
    run(
        8000,
        ("1.07183950", "0.35428664", "0.35428664"),
        ("1.72044806", "0.09369907", "3.81367128"),
        ("19.1012007", "0.06519288", "113.53214370"),
    )
    run(
        9000,
        ("1.15461393", "0.38634201", "0.38634201"),
        ("2.88227732", "0.08778652", "9.26027285"),
        ("13.48941237", "0.07426676", "69.64957061"),
    )
