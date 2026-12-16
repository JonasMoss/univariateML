"""Two switches on the same rational sample, numerical illustration only.

Use python3 with mpmath. Never expands the integer frequencies.
"""
from mpmath import mp

mp.dps = 85
levels = [1 + mp.mpf(j) / 50 for j in range(1, 5)]
tests = [3, 4, 6]
points = levels + [1 / t for t in levels]
matrix = [[t - 1 / t for t in levels]]
matrix += [[mp.log((r + t) / (1 + r * t)) for t in levels] for r in tests]
coeff = mp.lu_solve(matrix, mp.matrix([0, 1, -1, 1]))
denom = 10**45
shift = [int(mp.nint(c * denom / (50 * max(map(abs, coeff))))) for c in coeff]
weights = [mp.mpf(denom // 8 + sign * h) / denom for sign in (1, -1) for h in shift]
rho = mp.mpf('1e-30')


def peaks(r, free):
    u = sum((r - t) / (r + t) for t in points) / (sum(points) * (r - 1 / mp.mpf(r)))

    def evaluate(b, D):
        delta = rho * D
        data = [(delta, rho**2)]
        data.extend((t + delta, (1 - rho**2) * w) for t, w in zip(points, weights))
        scale = gap = height = 0
        for t, weight in data:
            scale += weight * ((b - t) / (b + t) + u * (t / b - b / t))
            gap += weight * (2 / (t + b) - 3 / t + u * (b / t**2 - 1 / b))
            height += weight * (mp.log((t + b)**2 / (b * t**3)) - u * (t / b + b / t - 2))
        return scale, gap, height

    def peak(start):
        if free:
            b, D = mp.findroot(lambda b, D: evaluate(b, D)[:2], (start, mp.sqrt(u * start / 2)))
        else:
            D = 1
            b = mp.findroot(lambda b: evaluate(b, D)[0], start)
        assert abs(b / start - 1) < mp.mpf('.01') and D > 0
        slope = mp.diff(lambda x: evaluate(x, D)[0], b)
        if free:
            gap_slope = mp.diff(lambda d: evaluate(b, d)[1], D)
            assert gap_slope < 0
            slope -= (mp.diff(lambda d: evaluate(b, d)[0], D)
                      * mp.diff(lambda x: evaluate(x, D)[1], b) / gap_slope)
        assert slope < 0
        return evaluate(b, D)[2]

    return peak(mp.mpf(r)) - peak(1 / mp.mpf(r))


if __name__ == '__main__':
    for free in (False, True):
        gaps = [peaks(r, free) for r in tests]
        assert gaps[0] > 0 > gaps[1] and gaps[2] > 0
        print('free' if free else 'held', 'threshold', mp.nstr(gaps, 8))
