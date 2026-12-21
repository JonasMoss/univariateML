"""One-free-rate reductions with fixed observation transforms."""
from flint import arb, fmpq

from beta_transfers import statistics


def _ratio(numerator, denominator):
    # Only the sign is needed. Avoid a reciprocal if the denominator
    # might be too small to separate from zero at working precision.
    def compare(cut):
        if cut <= 0:
            return 1
        c = arb(fmpq(cut.numerator, cut.denominator))
        score = numerator - c*denominator
        if score > 0:
            return 1
        if score < 0:
            return -1
        return 0 if score.is_zero() else None

    return compare


def targets(family, sample, held):
    """Sorted nonempty finite data and positive fixed parameters, at caller precision."""
    if family == "gompertz":
        if sample[0] < 0:
            return "invalid_input", {}, "Gompertz observations must be nonnegative"
        if sample[-1] == 0:
            return "unbounded", {}, "rate diverges on all-zero observations"
        b = arb(held["b"])
        top = arb(sample[-1])
        # Multiply both sides of n*b = a*sum(expm1(b*x)) by exp(-b*top).
        # Every exponential has nonpositive argument, even for b*x > 2^1024.
        numerator = len(sample)*b*(-b*top).exp()
        denominator = arb(0)
        for x in sample:
            v = arb(x)
            denominator += (b*(v-top)).exp() * (-(-b*v).expm1())
        return "singleton", {"a": _ratio(numerator, denominator)}, "scaled Gompertz score"

    if sample[0] <= 0:
        return "invalid_input", {}, "expected positive observations"
    if family in ("burr", "invburr"):
        # u and v are the means of log t and log(1-t), with
        # logit(t) = shape2 * log(x / scale).
        u, v = statistics("gb2", sample, held)
        key, mean = "shape1", -v if family == "burr" else -u
    elif family == "kumar":
        if sample[-1] >= 1:
            return "invalid_input", {}, "Kumaraswamy observations must be below one"
        _, v = statistics("genbeta", sample, {"shape3": held["a"], "scale": 1.})
        key, mean = "b", -v
    elif family == "lomax":
        rate = arb(held["lambda"])
        key = "kappa"
        mean = sum((rate*arb(x)).log1p() for x in sample)/len(sample)
    else:
        raise ValueError("unsupported rate family")
    return "singleton", {key: _ratio(arb(1), mean)}, "reciprocal mean transformed observation"
