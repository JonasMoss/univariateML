"""High-precision illustration of a three-peak Bhattacharjee construction.

No sample expansion or interval certification. All calculations use half-width.
Run with python3 dev/research/evaluations/2026-12-16-bhatt-width/check.py.
"""

from mpmath import mp

mp.dps = 65
M = 10_000
H = -mp.mpf(1) / 4
bulk = mp.mpf(".085")
widths = list(map(mp.mpf, [".1", ".285", "1"]))
knots = [mp.mpf("1.5")]
weights = [mp.mpf(2)]


def template(v):
    active = [(d - v, b) for d, b in zip(knots, weights) if d > v]
    return (
        -mp.log(v) - sum(r * r * b for r, b in active) / 2,
        -1 / v + sum(r * b for r, b in active),
        1 / v**2 - sum(b for r, b in active),
    )


for w in reversed(widths[:-1]):
    height, g, _ = template(w)
    e = height - H
    assert e > 0 and g < 0
    knots.insert(0, w - 2 * e / g)
    weights.insert(0, g**2 / (2 * e))
for left, w, d in zip([bulk] + knots, widths, knots):
    assert left < w < d
    h, g, curvature = template(w)
    assert abs(h - H) + abs(g) < mp.mpf("1e-55") and curvature < 0
assert template(bulk)[1] > 0

counts = [int(mp.floor(b * M**2)) for b in weights]
counts.insert(0, M**4 - sum(counts))
assert min(counts) > 0


def profile(v, radii):
    height, score, curvature = -mp.log(v), -1 / v, 1 / v**2
    for n, d in zip(counts, [bulk, *radii]):
        q = mp.mpf(n) / M**4
        lo, hi = M * (d - v), M * (d + v)
        mass = mp.ncdf(-lo) - mp.ncdf(-hi)
        lratio, rratio = mp.npdf(lo) / mass, mp.npdf(hi) / mass
        height += q * mp.log(mass)
        score += q * M * (lratio + rratio)
        curvature += q * M**2 * (lo * lratio - hi * rratio - (lratio + rratio) ** 2)
    return height, score, curvature


def residual(*x):
    result = []
    for v in x[:3]:
        h, g, _ = profile(v, x[3:])
        result.extend([h - H, g])
    return result


roots = list(mp.findroot(residual, widths + knots, tol=mp.mpf("1e-45")))
error = max(map(abs, residual(*roots)))
assert error < mp.mpf("1e-35")
print("M", M, "counts at each sign", counts)
print("radii / M", mp.nstr([bulk] + roots[3:], 15))
print("width / M, normalized mean log likelihood, curvature")
for left, v, d in zip([bulk] + roots[3:], roots[:3], roots[3:]):
    h, _, curvature = profile(v, roots[3:])
    assert left < v < d and curvature < 0
    print(mp.nstr([v, h, curvature], 15))
print("max absolute residual", mp.nstr(error, 4))
