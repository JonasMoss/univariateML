"""Simulated size of a Wilks cutoff when the local parameter set is a polyhedron."""
import itertools

import numpy as np

rng = np.random.default_rng(1)


def dist2(G, A, b):
    best = np.full(len(G), np.inf)
    for r in range(len(A) + 1):
        for S in map(list, itertools.combinations(range(len(A)), r)):
            P = G - (G @ A[S].T + b[S]) @ np.linalg.pinv(A[S] @ A[S].T) @ A[S] if S else G
            ok = (P @ A.T >= -b - 1e-9).all(1)
            best = np.minimum(best, np.where(ok, ((G - P)**2).sum(1), np.inf))
    return best


def size(nu, b, c, n):
    """nu: unit face normals, truth at the origin, slacks b >= 0; interest is the first coordinate."""
    G = rng.standard_normal((n, nu.shape[1]))
    g, u = G.copy(), nu.copy()
    g[:, 0] = u[:, 0] = 0
    return np.mean(G[:, 0]**2 + dist2(g, u, b) - dist2(G, nu, b) > c)
