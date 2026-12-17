"""All-free BNB local maxima above the best face. python-flint 0.9.0."""
from flint import arb, arb_mat, ctx

ctx.threads = 1
ctx.prec = 192
indices = range(3)


def psi(x):
    return x.digamma()


def tri(x):
    return arb(2).zeta(x)


def g(x):
    return x.lgamma()


def check(ones, seam, other):
    hist = [(0, 87000), (1, ones), (8, 4000), (1000, 1)]
    n = sum(w for x, w in hist)

    def mean(f):
        return sum(w*f(x) for x, w in hist)/n

    m = mean(lambda x: arb(x))
    assert mean(lambda x: (x-m)**2) > m

    def score(t):
        r, b, a = t
        D = mean(lambda x: psi(a+r+b+x))
        return arb_mat([[mean(lambda x: psi(r+x))-psi(r)+psi(a+r)-D],
                        [mean(lambda x: psi(b+x))-psi(b)+psi(a+b)-D],
                        [psi(a+r)+psi(a+b)-psi(a)-D]])

    def hessian(t):
        r, b, a = t
        A, B = tri(a+r), tri(a+b)
        d = mean(lambda x: tri(a+r+b+x))

        def J(z):
            return tri(z)-mean(lambda x: tri(z+x))

        return arb_mat([[A-J(r)-d, -d, A-d], [-d, B-J(b)-d, B-d],
                        [A-d, B-d, A+B-tri(a)-d]])

    def local(start, diagonal):
        z = list(map(arb, start))
        for _ in range(5):
            step = hessian(z).inv()*score(z)
            z = [(z[i]-step[i, 0]).mid() for i in indices]
            if diagonal:
                z[1] = z[0]
        rad = arb(2)**-70
        box = [v+arb(0, rad) for v in z]
        assert all(abs(box[i]-arb(start[i])) < arb('0.00001') for i in indices)
        assert diagonal or box[0] < box[1]
        H = hessian(box)
        assert H[0, 0] < 0 and H[0, 0]*H[1, 1]-H[0, 1]**2 > 0 and H.det() < 0
        M = hessian(z).inv()
        step, P = M*score(z), M*H
        for i in indices:
            assert abs(step[i, 0]) < rad/2
            assert sum(abs(P[i, j]-int(i == j)) for j in indices) < arb(1)/2
        r, b, a = box
        return (g(a+r)+g(a+b)-g(a)-g(r)-g(b)
                + mean(lambda x: g(r+x)+g(b+x)-g(a+r+b+x)))

    def nb_score(r):
        return mean(lambda x: psi(r+x))-psi(r)-(1+m/r).log()

    l, u = arb('0.06'), arb('0.08')
    assert nb_score(l) > 0 and nb_score(u) < 0
    for _ in range(70):
        mid = (l+u)/2
        y = nb_score(mid)
        if y > 0:
            l = mid
        else:
            assert y < 0
            u = mid
    r = l.union(u)
    face = mean(lambda x: g(r+x))-g(r)-r*(1+m/r).log()-m*(1+r/m).log()
    s = local(seam, True)-face
    o = local(other, False)-face
    print(ones, s, o)
    if ones == 8000:
        assert 445 < s * 10**6 < 446 and 784 < o * 10**6 < 785
    else:
        assert 2936 < s * 10**6 < 2937 and 996 < o * 10**6 < 997


if __name__ == '__main__':
    if not __debug__:
        raise RuntimeError("Run with assertions enabled")
    check(8000, ['0.35428664', '0.35428664', '1.07183950'],
          ['0.06519288', '113.532144', '19.1012007'])
    check(9000, ['0.38634201', '0.38634201', '1.15461393'],
          ['0.07426676', '69.64957061', '13.48941237'])
