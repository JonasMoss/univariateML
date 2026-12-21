"""Conditional scalar scores complementary to the exponential rate fits."""
from fractions import Fraction as Q

from flint import arb

from held import dyadic
from transformed_gamma import _sign


def _lomax(x, kappa):
    data = list(map(Q,x))
    n = len(x)
    k = Q(kappa)

    def compare(cut):
        # Solve (k+1) mean(1/(1+lambda*x)) = k. Use exact
        # arithmetic on overlap, including rational midpoint ties.
        z = dyadic(cut)
        score = (1+arb(kappa))*sum(1/(1+z*v) for v in x) - n*arb(kappa)
        if score > 0:
            return 1
        if score < 0:
            return -1
        exact = (1+k)*sum(1/(1+cut*v) for v in data)-n*k
        return (exact>0)-(exact<0)

    return compare


def _kumar(x, b):
    distances = [-arb(v).log() for v in x]

    def compare(cut):
        a = dyadic(cut)
        score = arb(0)
        for distance in distances:
            t = a*distance
            if t < 1:
                # t/expm1(t) - 1 without cancellation at tiny t.
                delta = -t*t*t.hypgeom_1f1(1,3)/(2*t.expm1())
                score += arb(b)-t + (arb(b)-1)*delta
            else:
                score += 1-t + (arb(b)-1)*t*(-t).exp()/(-(-t).expm1())
        return _sign(score)

    return compare


def _gompertz(x, a):
    data = [Q(v) for v in x if v>0]
    if not data:
        return "multiple", {}, "every positive b maximizes at fixed a"
    initial = sum(data)-Q(a)*sum(v*v for v in data)/2
    if initial<=0:
        return "unattained", {}, "exponential face as b decreases to zero"
    guard = 4096+len(data).bit_length()

    def compare(cut):
        b = dyadic(cut)
        if cut*data[-1] > guard:
            return -1
        correction = arb(0)
        for v in data:
            t = b*dyadic(v)
            if t < 1:
                # Integral of u*(exp(t*u)-1) over [0,1].
                delta = (t/3)*t.hypgeom([1,3],[2,4])
            else:
                delta = ((t-1)*t.exp()+1)/(t*t)-arb(.5)
            correction += dyadic(v*v)*delta
        return _sign(dyadic(initial)-arb(a)*correction)

    return "singleton", {"b":compare}, "decreasing Gompertz growth score"


def targets(family, sample, held):
    if family=="gompertz":
        if sample[0]<0:
            return "invalid_input", {}, "negative observation"
        return _gompertz(sample,held["a"])
    if sample[0]<=0 or (family=="kumar" and sample[-1]>=1):
        return "invalid_input", {}, "outside the open observation support"
    if family=="lomax":
        return "singleton", {"lambda":_lomax(sample,held["kappa"])}, "Lomax inverse scale score"
    if family=="kumar":
        return "singleton", {"a":_kumar(sample,held["b"])}, "Kumaraswamy first shape score"
    raise ValueError("unsupported conditional fit")
