"""Statistical reductions for beta shapes and two one-parameter count families."""
from flint import arb

from beta_joint import enclose_logs
from beta_transfers import SHAPES, statistics, supported
from held import dyadic
import score_lgser
import score_zeta
from verifier import OVERFLOW


COUNTS = {"lgser": ("theta", score_lgser), "zeta": ("s", score_zeta)}


def _held_beta(free, fixed, offset):
    """Conditional beta score with the log statistic for the free shape."""
    b = arb(fixed)
    steps = int(fixed) if fixed.is_integer() and fixed<=16 else 0

    def compare(cut):
        a = dyadic(cut)
        # Integer recurrence avoids subtracting two nearly equal digammas.
        difference = (sum(1/(a+j) for j in range(steps)) if steps
                      else (a+b).digamma()-a.digamma())
        score = offset + difference
        if score > 0:
            return 1
        if score < 0:
            return -1
        return 0 if score.is_zero() else None

    return {free:compare}


def targets(family, sample, held):
    """Inputs are sorted and validated for finiteness by transformed.verify."""
    if family in COUNTS:
        key,engine = COUNTS[family]
        if sample[0]<1:
            return "invalid_input", {}, "expected positive counts"
        if sample[-1]==1:
            limit = "theta decreases to zero" if family=="lgser" else "s increases to infinity"
            return "unattained", {}, "point mass at one as "+limit
        return "singleton", {key:engine.comparator(sample)}, "strictly monotone moment equation"
    first,second = SHAPES[family]
    if not supported(family, sample, held):
        return "invalid_input", {}, "outside the open fitting interval"
    if first not in held and second not in held and sample[0]==sample[-1]:
        return "unbounded", {}, "concentration diverges at the common observation"
    u,v = statistics(family, sample, held)
    if first in held or second in held:
        free, fixed, offset = ((second,held[first],v) if first in held
                               else (first,held[second],u))
        return "singleton", _held_beta(free,fixed,offset), "decreasing conditional beta score"
    box = enclose_logs(u,v)
    if box is None:
        # When one log statistic nearly vanishes, the larger shape can
        # exceed binary64 even before a joint box becomes resolvable.
        # For U=-u < 1/2, a > 1/(4UV), and likewise for b with V=-v.
        def lower_bound(log_mean):
            def compare(cut):
                if -log_mean < .5 and 4*u*v*dyadic(cut) < 1:
                    return 1
                return None
            return compare

        bounds = {first:lower_bound(u), second:lower_bound(v)}
        if any(compare(OVERFLOW) for compare in bounds.values()):
            return "singleton", bounds, "one-sided beta shape overflow bound"
        return "singleton", None, "joint inclusion unresolved"
    return "singleton", {first:box[0],second:box[1]}, "joint beta inclusion"
