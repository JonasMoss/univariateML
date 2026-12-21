"""Joint Gompertz, Kumaraswamy and fixed-shape generalized Weibull rounding enclosures."""
from fractions import Fraction as Q

from flint import arb, ctx

from profiles import transform
from transformed_gamma import _ball, _sign


def bracket(score):
    """Positive root, positive score below. Search powers of two, then bisect."""
    left, right = -8192, 8192
    if score(arb((1, left))) != 1 or score(arb((1, right))) != -1:
        return None
    while right-left > 1:
        mid = (left+right)//2
        sign = score(arb((1, mid)))
        if sign == 1:
            left = mid
        elif sign == -1:
            right = mid
        else:
            # A root can be exponentially close to a power of two.
            left, right = mid-1, mid+1
            if score(arb((1, left))) != 1 or score(arb((1, right))) != -1:
                return None
            break
    lo, hi = arb((1, left)), arb((1, right))
    for _ in range(ctx.prec-4):
        trial = (lo+hi)/2
        sign = score(trial)
        if sign == 1:
            lo = trial
        elif sign == -1:
            hi = trial
        else:
            # An almost exact midpoint can occur early in the bisection.
            # Tighten around it without relying on the unresolved sign.
            a, b = (lo+trial)/2, (trial+hi)/2
            if score(a) != 1 or score(b) != -1:
                break
            lo, hi = a, b
    return lo, hi


def gompertz(x):
    n = len(x)
    top = Q(x[-1])
    y = [Q(v)/top for v in x]
    mean = sum(y)/n
    initial = n*mean**2 - sum(v*v for v in y)/2
    if initial <= 0:
        return "unattained", {}, "exponential face as b decreases to zero"
    data = [(_ball(v), _ball(v-1), _ball(mean-v)) for v in y if v]
    m = _ball(mean)

    def score(z):
        if z < 1:
            # m H - H', with the exact constant removed from both integrals.
            result = _ball(initial)
            for v, _, _ in data:
                t = z*v
                result += v*t*(m*t.hypgeom_1f1(1,3)/2 -
                               v*t.hypgeom([1,3],[2,4])/3)
            return _sign(result)
        # Multiply by z^2 exp(-z), centering before conversion to Arb.
        return _sign(sum((1+z*d)*(z*u).exp() for _,u,d in data)
                     - len(data)*(1+z*m)*(-z).exp())

    bounds = bracket(score)
    if bounds is None:
        return "singleton", None, "unresolved Gompertz bracket"
    lo, hi = bounds
    if lo > 4096+n.bit_length():
        # n*z/(M*expm1(z)) bounds the rate from above.
        rate = arb((1,-1077), (1,-1077))
    else:
        def hazard(z):
            return n*z/(_ball(top)*sum((z*v).expm1() for v,_,_ in data))
        rate = hazard(hi).union(hazard(lo))
    return "singleton", {"a":rate, "b":lo.union(hi)/_ball(top)}, "Gompertz profile"


def generalized_weibull(x, inverse, k):
    anchor, width, d = transform(x, "invweibull" if inverse else "weibull", 0.)
    mean = sum(d)/len(d)

    def score(z):
        # Sum of centered distances is zero. Retain tiny weight changes.
        increments = [(-z*v).expm1() for v in d]
        total = len(d)+sum(increments)
        return _sign(total - k*z*sum((mean-v)*w for v,w in zip(d,increments)))

    bounds = bracket(score)
    if bounds is None:
        return "singleton", None, "unresolved generalized Weibull bracket"
    z = bounds[0].union(bounds[1])
    if z < 1:
        log_mean = (sum((-z*v).expm1() for v in d)/len(d)).log1p()
    else:
        log_mean = (sum((-z*v).exp() for v in d)/len(d)).log()
    exponent = (width if inverse else -width)*(k.log()-log_mean)/z

    def scale(cut):
        # Compare in log space even when the scale itself would overflow.
        return _sign(exponent - (_ball(cut)/anchor).log())

    return "singleton", {"shape2":z/width, "scale":scale}, "generalized Weibull profile"


def kumar(x):
    """Use z = -a log(max x) and factor exp(-z) out of both sums."""
    n = len(x)
    top = arb(x[-1])
    minimum = -top.log()
    gaps = [((top-v)/arb(v)).log1p()/minimum for v in x]
    total = n + sum(gaps)

    def scaled(z):
        g = derivative = arb(0)
        for gap in gaps:
            t = z*(1+gap)
            weight = (-z*gap).exp()
            denom = -(-t).expm1()
            # L(q) = -log(1-q)/q lies between 1 and 1/(1-q).
            # Avoid division by a vanishing q when t is enormous.
            if t > ctx.prec:
                ratio = arb(1).union(1/denom)
            elif t < 1:
                ratio = -denom.log()*t.exp()
            else:
                q = (-t).exp()
                ratio = -(-q).log1p()/q
            g += weight*ratio
            derivative += weight*t/denom
        return g, derivative

    def score(z):
        g, derivative = scaled(z)
        return _sign(n-z*total + (n/g-(-z).exp())*derivative)

    bounds = bracket(score)
    if bounds is None:
        return "singleton", None, "unresolved Kumaraswamy bracket"
    lo, hi = bounds

    def log_b(z):
        return z + (n/scaled(z)[0]).log()

    # b increases with a. Compare the endpoint enclosure in log space.
    level = log_b(lo).union(log_b(hi))

    def compare(cut):
        return _sign(level-_ball(cut).log())

    return "singleton", {"a":lo.union(hi)/minimum, "b":compare}, "Kumaraswamy profile"


def targets(family, sample, held):
    if sample[0] < 0 or (family != "gompertz" and sample[0] == 0):
        return "invalid_input", {}, "outside observation support"
    if family == "kumar" and sample[-1] >= 1:
        return "invalid_input", {}, "outside open unit interval"
    if sample[0] == sample[-1]:
        return "unbounded", {}, "constant sample"
    if family == "gompertz":
        return gompertz(sample)
    if family == "kumar":
        return kumar(sample)
    return generalized_weibull(sample, family == "invtrgamma", arb(held["shape1"]))
