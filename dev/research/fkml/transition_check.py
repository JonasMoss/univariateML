"""Check the moving-window constants from the exact FKML endpoint score."""
from math import exp, expm1, log, log1p

from scipy.integrate import quad
from scipy.optimize import brentq


def gap(p, a, b):
    return p**a/a - expm1(b*log1p(-p))/b


def score(p, a, b):
    # Left endpoint derivative in inverse affine coordinates. Evaluate
    # the distance to the opposite end directly to avoid cancellation.
    v = 1-p
    width = 1/a+1/b
    d = p**(a-1) + v**(b-1)
    dp_over_d2 = (a-1)*(p**(a-1)/d)**2/p**a - (b-1)*(v**(b-1)/d)**2/v**b
    return -(1 + (v**b/b - expm1(a*log(p))/a) * dp_over_d2) / width


def moment(logn, a, b, critical):
    # Integrate in -log p on the singular side. The omitted bottom
    # strip is x < 1/sqrt(n log n) or x < 1/n respectively.
    cutoff = exp(-.5*(logn+log(logn)) if critical else -logn)
    upper = brentq(lambda v: log(gap(exp(-v), a, b))-log(cutoff),
                   log(2), logn+30)
    power = 2 if critical else 1
    left = quad(lambda v: score(exp(-v), a, b)**power * exp(-v),
                log(2), upper, epsabs=1e-10)[0]
    right = quad(lambda p: score(p, a, b)**power, .5, 1, epsabs=1e-10)[0]
    if critical:
        return (left+right)/(a*a*logn)
    p = exp(-upper)
    flux = -(1-cutoff/(1/a+1/b))/(p**(a-1)+(1-p)**(b-1))
    assert abs(left+right-flux) < 1e-8
    return left+right


if __name__ == '__main__':
    for critical, shifts in [(True, (-1, 0, 1)), (False, (0, .5, 1, 2))]:
        for offset in shifts:
            target = ((expm1(2*offset)/(2*offset) if offset else 1) if critical
                      else -1/(1+exp(offset)))
            for b in (.5, 1):
                values = []
                for logn in (16, 64, 256, 512):
                    a = .5+offset/logn if critical else 1-offset/logn
                    values.append(moment(logn, a, b, critical))
                print('critical' if critical else 'contact', offset, b,
                      *(round(x, 6) for x in values), 'limit', round(target, 6))
                assert abs(values[-1]-target) < .01*abs(target)
