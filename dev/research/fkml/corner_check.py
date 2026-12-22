"""Check the uniform-corner Gaussian prediction using scores, without fitting."""
import math

import numpy as np
from scipy.integrate import quad


def main():
    rho = 1 - math.pi**2 / 6
    predicted = .25 + math.asin(rho) / (2*math.pi)
    cross = quad(lambda u: (1+math.log(u))*(1+math.log1p(-u)), 0, 1)[0]
    assert abs(cross-rho) < 1e-10
    print(f"Score correlation {rho:.7f}, Gaussian quadrant {predicted:.7f}")
    rng = np.random.default_rng(114)
    n_sim = 20000
    for n in (64, 512, 2048):
        count = 0
        for _ in range(n_sim // 100):
            u = rng.random((100, n))
            left = np.log(u).sum(axis=1) + n
            right = np.log1p(-u).sum(axis=1) + n
            count += np.count_nonzero((left <= 0) & (right <= 0))
        p = count/n_sim
        print(f"n={n:4d} nonpositive scores {p:.5f}, MC SE {math.sqrt(p*(1-p)/n_sim):.5f}")


if __name__ == '__main__':
    main()
