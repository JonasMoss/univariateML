"""Refine positive-shape cells with rank bounds in endpoint coordinates."""
from math import isqrt
from fractions import Fraction as F
from shape_cover import M, cover, example, edge_example, rank_check

Q = 1 << 56


def probability(rank, delta):
    # For q above r, binary KL >= (q-r)^2/(2*q).
    c = 2*delta**2
    upper = min(rank+delta, rank+c+F(isqrt((c*c+2*c*rank)*Q*Q//1)+1, Q))
    lower = max(rank-delta, rank-F(isqrt(2*c*rank*Q*Q//1)+1, Q), 0)
    if not rank:
        upper = c  # omitted probability, KL >= -log(1-q)
    assert upper < 1
    return lower, upper


def powers(p, m, upper):
    # Directed integer fixed point, m a power of two.
    assert m > 0 and m & (m-1) == 0 and 0 <= p <= 1
    w = p*Q**m//1
    for _ in range(m.bit_length()-1):
        w = isqrt(w)
    w += int(upper)
    row = [Q]
    for i in range(m):
        row.append((row[-1]*w+(Q-1 if upper else 0))//Q)
    return row


def refine(x, cells, delta, m, indices):
    # Bound A*(p^a-t) + B*(1-t-(1-p)^b) by interval arithmetic.
    # For fixed parameters the expression increases in p.
    assert indices[0] == 0
    span = x[-1]-x[0]
    constraints = []
    for i in indices:
        r = F(i, len(x)-1)
        l, h = probability(r, delta)
        left_lo, left_hi = powers(l, m, False), powers(h, m, True)
        right_lo, right_hi = powers(1-h, m, False), powers(1-l, m, True)

        def bound(lo, hi):
            return [(0, 0)] + [(min(lo[j+1]*m//j, lo[j+1]*m//(j+1)),
                                max(-(-hi[j]*m//j), -(-hi[j]*m//(j+1))))
                               for j in range(1, m)]

        # Apply the same probability bands to each orientation, using
        # the actual observed distances even when the sample is skewed.
        for flip, t in enumerate((x[i]-x[0], x[-1]-x[-1-i])):
            left = bound([span*v-t*Q for v in left_lo], [span*v-t*Q for v in left_hi])
            right = bound([span*v-(span-t)*Q for v in right_lo],
                          [span*v-(span-t)*Q for v in right_hi])
            constraints.append((span-t, t, left, right, flip))

    def admit(i, j):
        # Slacks are measured in ticks of 1/Q. All constraints are
        # necessary, so a finite number of sweeps suffices for exclusion.
        al, ah = 0, constraints[0][2][i][1]-constraints[0][3][j][0]
        bl, bh = 0, constraints[1][2][j][1]-constraints[1][3][i][0]
        ah, bh = ah//span+1, bh//span+1
        for _ in range(3):
            for s, t, left, right, flip in constraints[2:]:
                if flip:
                    i, j, al, ah, bl, bh = j, i, bl, bh, al, ah
                lo, hi = left[i][0]-right[j][1], left[i][1]-right[j][0]
                al, ah = max(al, (lo+t*bl)//s), min(ah, -(-(hi+t*bh)//s))
                bl, bh = max(bl, (s*al-hi)//t), min(bh, -(-(s*ah-lo)//t))
                if al > ah or bl > bh:
                    return None
                if flip:
                    i, j, al, ah, bl, bh = j, i, bl, bh, al, ah
        return al, ah, bl, bh

    out = {}
    for i, j in cells:
        for a in (2*i, 2*i+1):
            for b in (2*j, 2*j+1):
                limits = admit(a, b)
                if limits is not None:
                    out[a, b] = limits
    return out


def run():
    x = example()
    if not __debug__:
        raise RuntimeError("Run with assertions enabled")
    assert x == [-v for v in reversed(x)]
    delta = F(27, 2048)
    cells = cover(x, delta, [i*512-1 for i in (1, 2, 4, 8, 12, 16, 20, 24, 28, 30, 31)])
    assert cells and min(min(key) for key in cells) > 0
    m = M
    for tighter in [None]*4 + [F(10, 1024), F(19, 2048)]:
        if tighter:
            # W sqrt(f_min f_max) is bounded using the total empty-tail mass.
            assert low > 0 and high < m
            factor = F(1, 32)
            while (factor*low/(2*m))**m < delta**(2*(m-high)):
                factor += F(1, 1024)
            assert rank_check(x, tighter, False, factor)
            delta = tighter
        m *= 2
        cells = refine(x, cells, delta, m, [0, 8191, 2047, 4095, 511, 127, 31, 1023])
        low = min(min(key) for key in cells)
        high = max(max(key) for key in cells)+1
        slack = max(max(v) for v in cells.values())
        print(f'{len(cells)} cells, shapes [{low}/{m}, {high}/{m}], slack <= {(1000*slack+Q-1)//Q}/1000')
    assert (m, len(cells), low, high) == (2048, 7599, 965, 1084)
    assert slack*1000 < 36*Q
    l, h, r, s = cells[1030, 1030]
    assert max(l,r)*1000 < 10*Q and min(h,s)*1000 > 11*Q
    return cells


def run_edge():
    if not __debug__:
        raise RuntimeError("Run with assertions enabled")
    x = edge_example()
    delta = F(22, 2048)
    cells = cover(x, delta, [i*512-1 for i in (1, 2, 4, 8, 12, 16, 20, 24, 28, 30, 31)], edge=True)
    assert cells and min(min(key) for key in cells) > 0
    m = M
    for _ in range(5):
        m *= 2
        cells = refine(x, cells, delta, m, [0, 8191, 2047, 4095, 511, 127, 31, 1023])
    assert m == 1024 and len(cells) == 3221
    for (i, j), (l, h, r, s) in cells.items():
        assert 942 <= i < m and 473 <= j < 537
        assert 0 <= l <= h and h*100000 < 73*Q
        assert 0 <= r <= s and s*1000 < 46*Q
    assert (1023, 514) in cells
    print(f'Asymmetric cover verified on {len(cells)} cells of width 1/{m}')
    return cells


if __name__ == "__main__":
    run()
    run_edge()
