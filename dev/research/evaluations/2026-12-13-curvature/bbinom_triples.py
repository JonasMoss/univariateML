"""Exact signs for the reduced beta-binomial curvature triples."""
from flint import fmpz_mpoly_ctx, fmpz_poly
import sys

ctx = fmpz_mpoly_ctx.get(('r', 's'))
r, s = ctx.gens()
one = ctx.constant(1)


def prefixes(m, base):
    """Common product and cleared H and J prefixes in scaled coordinates."""
    p = one
    h, j = [0*one], [0*one]
    for i in range(m):
        x = base + i*(r+1)*s
        h = [v*x for v in h] + [h[-1]*x+p]
        j = [v*x*x for v in j] + [j[-1]*x*x+p*p]
        p = p*x
    return p, h, j


def build(m):
    a, A, A2 = prefixes(m, r)
    b, B, B2 = prefixes(m, one)
    B.reverse()
    B2.reverse()
    t, H, J = prefixes(m, r+1)

    def vertex(i, j, k):
        # Cramer numerators and curvature polynomial from TASK-275.
        da, db = A[i]-A[j], B[i]-B[j]
        ea, eb = A[k]-A[j], B[k]-B[j]
        det = da*eb-ea*db
        c, d = H[m]*a-A[j]*t, H[m]*b-B[j]*t
        wi, wk = c*eb-d*ea, d*da-c*db
        wj = det*t-wi-wk
        U = wi*A2[i]+wj*A2[j]+wk*A2[k]
        W = wi*B2[i]+wj*B2[j]+wk*B2[k]
        N = t*U*W-J[m]*det*(b*b*U+a*a*W)
        return -wi, -wj, -wk, N
    return vertex


def grid(poly):
    """Remove a positive monomial only on the original open quadrant."""
    if poly.is_zero():
        return [[0]]
    d = poly.to_dict()
    low, high = zip(*((min(ks),max(ks)) for ks in zip(*d)))
    g = [[0]*(high[1]-low[1]+1) for _ in range(high[0]-low[0]+1)]
    for (i,j),v in d.items():
        g[i-low[0]][j-low[1]] = v
    return g


def proves(grid, closed):
    """Demand a positive term even on the included lower edges."""
    if any(v < 0 for row in grid for v in row):
        return False
    rows = grid[:1] if closed[0] else grid
    return any(any(row[:1] if closed[1] else row) for row in rows)


def split(g, axis):
    """Reversed shift for x/(2+x) and ordinary shift for 1+2x."""
    rows = g if axis else list(zip(*g))
    width = len(rows[0])
    shifted = fmpz_poly([1,1])
    def tr(row):
        cs = fmpz_poly(list(row))(shifted).coeffs()
        return cs+[0]*(width-len(cs))
    right = [[v * (1 << j) for j,v in enumerate(tr(row))] for row in rows]
    left = [[v * (1 << j) for j,v in enumerate(tr(row[::-1]))][::-1] for row in rows]
    if axis:
        return left, right
    return list(zip(*left)),list(zip(*right))


def cover(gs, closed=(False,False), path=''):
    for i,g in enumerate(gs):
        if proves(g,closed):
            return (int(i<3),int(i==3),len(path))
    if len(path) >= 48:
        raise ValueError('unresolved',path)
    axis = len(path)%2
    l,h = zip(*(split(g,axis) for g in gs))
    c = list(closed)
    c[axis] = True
    u,v,d = cover(l, closed, path+'L')
    x,y,e = cover(h, c, path+'R')
    return u+x,v+y,max(d,e)


def verify(m):
    vertex = build(m)
    totals = [0,0,0]
    triples = [(0,i,m) for i in range(1,m//2+1)]+[(0,i,i+1) for i in range(1,m-1)]
    for cells in triples:
        w, n, d = cover([grid(p) for p in vertex(*cells)])
        totals[0]+=w
        totals[1]+=n
        totals[2]=max(totals[2],d)
    print(m,len(triples),*totals,flush=True)

if __name__ == '__main__':
    for m in map(int, sys.argv[1:]):
        if m < 2:
            raise ValueError('expected size at least two')
        verify(m)
