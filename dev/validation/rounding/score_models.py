"""Statistical reductions for beta shapes and two one-parameter count families."""
from flint import arb

from beta_joint import enclose
from held import dyadic
import score_lgser
import score_zeta


COUNTS = {"lgser": ("theta", score_lgser), "zeta": ("s", score_zeta)}


def _held_beta(x, held):
    # For free shape a the score is psi(a+b)-psi(a)+mean(log x).
    # Swap the two shapes by replacing x with 1-x on the log scale.
    first = "shape2" in held
    free = "shape1" if first else "shape2"
    b = arb(next(iter(held.values())))
    logs = (arb(v).log() if first else (-arb(v)).log1p() for v in x)
    offset = sum(logs)/len(x)

    def compare(cut):
        a = dyadic(cut)
        # Integer recurrence avoids subtracting two nearly equal digammas.
        score = offset + (1/a if b == 1 else (a+b).digamma()-a.digamma())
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
    if family!="beta":
        raise ValueError("unsupported score model")
    if sample[0]<=0 or sample[-1]>=1:
        return "invalid_input", {}, "beta observations must lie strictly between zero and one"
    if held:
        return "singleton", _held_beta(sample,held), "decreasing conditional beta score"
    if sample[0]==sample[-1]:
        return "unbounded", {}, "concentration diverges at the common observation"
    box = enclose(sample)
    if box is None:
        return "singleton", None, "joint inclusion unresolved"
    return "singleton", dict(zip(("shape1","shape2"),box,strict=True)), "joint beta inclusion"
