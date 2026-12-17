"""Exact checks for both beta-binomial size profiles. Python 3 and SymPy."""
from math import comb, prod
from sympy import Matrix, Rational as Q, bernoulli, diff, expand, factorial, log, resultant, symbols

k, c, h, w = symbols("k c h w")


def check(condition):
    if not condition:
        raise ArithmeticError("failed exact comparison")


def bern(j):
    return Q(1, 2) if j == 1 else bernoulli(j)


def histogram(counts):
    weights = [Q(sum(counts[j+1:]), sum(counts)) for j in range(len(counts)-1)]
    return weights, sum(weights)


def held(counts, a):
    """b=cN. Use the first two powers to check the seam, then the next."""
    weights, mu = histogram(counts)
    at = {c: a/mu}
    face = a*log(c) - (a+mu)*log(1+c)
    coef = [face]
    for l in range(1, 4):
        # Integrate the trigamma expansion over the zero-mass rectangle.
        d = a*sum(comb(l, j)*bern(j)*(-a)**(l-j)/(l-j+1) for j in range(l+1))
        part = -d*(c**(-l)-(1+c)**(-l))
        part += sum(f*(((j+1)/(1+c))**l-j**l) for j, f in enumerate(weights))
        coef.append(part/l)
    shift = (-diff(coef[1], c)/diff(face, c, 2)).subs(at)
    # The unknown second-order shift cancels by the first-order score.
    return [sum(diff(coef[l-j], c, j).subs(at)*shift**j/factorial(j)
                for j in range(l+1)) for l in range(1, 4)]


def log_coef(p, n):
    """Coefficient of k^n in log(1+p), with p(0)=0."""
    return sum((-1)**(i+1)*expand(p**i).coeff(k, n)/i for i in range(1, n+1))


def free(counts):
    """m=mu+k*h, 1/alpha=k*w. Expand the degenerate Poisson profile through order six."""
    weights, mu = histogram(counts)
    m = mu+k*h
    degree = 6
    parts = []
    for n in range(1, degree+1):
        total = mu*log_coef(k*h/mu, n)
        for j, f in enumerate(weights):
            total += f*(-Q(j**n, n) + (-1)**(n+1)*(j*w)**n/n
                        - log_coef(m*k*(w-1)-m*(j+1)*w*k**2, n))
        for i in range(n//2+1):
            for l in range(n-2*i+1):
                # Moment of (w*s+t-1)^l on the unit square.
                moment = sum(Q(comb(l, v)*(-1)**(l-v), (1+v)*(1+l-v))*w**v
                             for v in range(l+1))
                power = expand(m**(1+i+l)).coeff(k, n-2*i-l)
                total -= bern(i)*(-1)**l*comb(i+l, l)*w**i*moment*power
        parts.append(expand(total))
    check(parts[0] == 0)
    check(expand(parts[1]+h**2/(2*mu)+mu**2*(w-1)**2/4) == 0)
    # Match the two scores through k^2 after division of the gap by k^2.
    # Subsequent displacements change the scaled optimum only at order k^6.
    q = sum(p*k**i for i, p in enumerate(parts[1:]))
    point = {h: 0, w: 1}
    inv = Matrix.diag(-mu, -2/mu**2)
    for order in (1, 2):
        residual = Matrix([expand(diff(q, z).subs(point)).coeff(k, order)
                           for z in (h, w)])
        for z, step in zip((h, w), -inv*residual):
            point[z] += k**order*step
    value = expand(q.subs(point))
    return [value.coeff(k, i) for i in range(degree-1)]


def adjacent():
    """The accumulation example at a=1, via exact product and score tests."""
    q = symbols("q")
    p = 8*k**2*q**3 - 15*k*q**2 + 3*k*q + 6*q - 2
    r = -2*k**2*q**2 + 4*k*q**2 - 3*q + 1
    likelihood = (1-q)**4*q**2*(1-k)/((1-k*q)*(1-2*k*q))
    for z, poly in [(q, p), (k, r)]:
        numerator = (diff(likelihood, z)/likelihood).cancel().as_numer_denom()[0]
        check(expand(numerator**2-poly**2) == 0)
    check(expand(resultant(p, r, q)-4*k**3*(k-1)*(k**2-5*k+2)) == 0)
    l, u = Q("0.4312"), Q("0.4313")
    check(4*l**2-11*l+4 > 0 > 4*u**2-11*u+4)
    check(u**2*(1-l)**3/(2-u) < Q(16, 729))
    check(held([3, 0, 1], Q(1))[:2] == [0, -Q(1, 72)])
    print("adjacent ties: endpoint, resultant and optimized quadratic verified")


def main():
    adjacent()
    fixed = held([27, 0, 2, 0, 3], Q(1, 4))
    joint = free([614, 845, 80, 250, 10, 1])
    check(fixed == [0, 0, Q(5, 192)])
    check(joint == [0, 0, 0, 0, Q(-3349, 26250)])
    print("held, orders 1..3", fixed)
    print("free, orders 2..6", joint)
    sample = [7, 8, 13]

    def binomial(n):
        p = Q(sum(sample), len(sample)*n)
        return prod(comb(n, x)*p**x*(1-p)**(n-x) for x in sample)

    check(binomial(38) > binomial(13))


if __name__ == "__main__":
    main()
