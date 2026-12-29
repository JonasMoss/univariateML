"""Independent Cauchy endpoint checks for the wide Student regressions (#121).

Run with python3 dev/validation/silent-failures/student.py. The paired-gap
theorem in dev/research/evaluations/2026-12-29-wide-student.md excludes all
larger df for the first three samples. The last has a better interior point.
"""

from mpmath import mp

REMOTE = [9392571.27868359, -557518653.7759775, -0.008409514540374379,
          -4.840389417537837e-06, 0.003019329670436972, 1.2488850058007859]


def reference(data, location, scale):
    x = sorted(map(mp.mpf, data))
    n = len(x)

    def loglik(m, t, df=1):
        a = mp.mpf(df) / 2
        mode = mp.loggamma(a + mp.mpf("0.5")) - mp.loggamma(a) - mp.log(df * mp.pi) / 2
        return n * (mode - t) - (a + mp.mpf("0.5")) * sum(
            mp.log1p((v - m)**2 * mp.exp(-2*t) / df) for v in x)

    # Differentiate the written log density directly in (m, log s).
    m, t = mp.findroot(lambda *p: [mp.diff(loglik, p, order) for order in ((1, 0), (0, 1))],
                       (location, mp.log(scale)))
    ll = loglik(m, t)
    gaps = [x[-1-j] - x[j] for j in range(n // 2)]
    margin = sum(max(0, mp.log(g) + ll/n + mp.log(4)) for g in gaps) - n*mp.log(2)
    return m, mp.exp(t), ll, margin, loglik(mp.mpf("99.5"), mp.log(50), 2)


def main():
    for name, sample, mu, scale in [
        ("five", [0, 1, 2, 3, 1e9], 1.5, 1.2),
        ("extreme", [0, 1, 2, 3, 1e300], 1.5, 1.2),
        ("remote", REMOTE, 0, 0.1),
        ("interior", [*range(200), 1e12], 99.5, 45),
    ]:
        with mp.workdps(50):
            low = reference(sample, mu, scale)
        with mp.workdps(75):
            high = reference(sample, mu, scale)
            if any(abs(a-b) > mp.mpf("1e-25") * max(1, abs(b)) for a, b in zip(low, high)):
                raise ArithmeticError(name)
            if name == "interior":
                if not (high[3] < 0 and high[4] > high[2]):
                    raise ArithmeticError("missing counterexample")
            elif high[3] <= 0:
                raise ArithmeticError("inconclusive shape certificate")
            print(name, "mu, scale, log likelihood, margin", mp.nstr(high[:4], 22))


if __name__ == "__main__":
    main()
