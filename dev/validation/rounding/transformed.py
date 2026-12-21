"""Binary64 verification for transformed and score-based families, using python-flint."""
import math
import sys
from fractions import Fraction

from flint import ctx

import absolute_distance
from beta_transfers import REQUIRED as BETA_HOLDS, SHAPES
import conditional_shapes
import exponential_rates
import joint_profiles
import lomax_joint
import power_gamma
import score_models
import transformed_endpoint
import transformed_gamma
import transformed_normal
from exact import _decode, _encode, nearest
from held import score_witness
from profiles import PRECISIONS, witness
from verifier import bits, check_exact, decode

PARAMS = {
    "lnorm": ("meanlog", "sdlog"), "logitnorm": ("mu", "sigma"),
    "pareto": ("a", "b"), "power": ("alpha", "beta"),
    "gamma": ("shape", "scale"), "invgamma": ("alpha", "beta"),
    "lgamma": ("shapelog", "ratelog"), "naka": ("shape", "scale"),
}
REQUIRED = {
    **BETA_HOLDS, "laplace": ("mu",), "dlaplace": ("location",),
    "trgamma": ("shape2",), "invtrgamma": ("shape2",),
    "burr": ("shape2","scale"), "invburr": ("shape2","scale"),
}
# For these models a single hold selects the conditional equation.
RATE_HOLD = {"gompertz":"b", "lomax":"lambda", "kumar":"a"}
ALL_PARAMS = {**PARAMS,
              "laplace": ("mu","sigma"), "dlaplace": ("location","scale"),
              "gompertz": ("a","b"), "lomax": ("lambda","kappa"), "kumar": ("a","b"),
              **dict.fromkeys(("trgamma","invtrgamma","burr","invburr"), ("shape1","shape2","scale")),
              "lgser": ("theta",), "zeta": ("s",),
              **{f:names+REQUIRED[f] for f,names in SHAPES.items()}}
ENGINES = {
    **dict.fromkeys(("laplace","dlaplace"), absolute_distance),
    **dict.fromkeys(("trgamma","invtrgamma"), power_gamma),
    **dict.fromkeys(("burr","invburr",*RATE_HOLD), exponential_rates),
    **dict.fromkeys((*SHAPES, *score_models.COUNTS), score_models),
    **dict.fromkeys(("lnorm", "logitnorm"), transformed_normal),
    **dict.fromkeys(("pareto", "power"), transformed_endpoint),
    **dict.fromkeys(("gamma", "invgamma", "lgamma", "naka"), transformed_gamma),
}
SIGNED = ("meanlog", "mu")


def certify(target, proposal):
    if isinstance(target, Fraction):
        z = nearest(target) if proposal is None else proposal
        if not math.isfinite(z):
            z = math.copysign(sys.float_info.max, z)
        return check_exact(z, target, hex_ratio=True)
    if callable(target):
        # All score targets are strictly positive.
        def sign(cut):
            return 1 if cut <= 0 else target(cut)
        return score_witness(sign, proposal)
    return witness(target, proposal)


def verify(sample, family, *, held=None, candidate=None, precisions=None):
    """Fit or check a dictionary containing precisely the free coefficients."""
    if family not in ALL_PARAMS:
        raise ValueError("unsupported transformed family")
    names = ALL_PARAMS[family]
    if precisions is None:
        precisions = PRECISIONS + ((6144,) if BETA_HOLDS.get(family) or family in ("trgamma","invtrgamma") else ())
    h = dict(held or {})
    if family!="dlaplace":
        h = {k:float(v) for k,v in h.items()}
    joint = (family in ("gompertz", "kumar") and not h) or (
        family in ("trgamma", "invtrgamma") and set(h) == {"shape1"})
    missing = set(REQUIRED.get(family, ())) - h.keys()
    if missing and not joint:
        raise ValueError(f"{family} requires held transform parameters {sorted(missing)}")
    if not h.keys() < set(names):
        raise ValueError("leave at least one free coefficient in "+str(names))
    engine = ENGINES[family]
    if family == "lomax" and not h:
        engine = lomax_joint
    elif joint:
        engine = joint_profiles
    elif family in RATE_HOLD:
        if RATE_HOLD[family] not in h:
            engine = conditional_shapes
    free = [k for k in names if k not in h]
    counts = family in score_models.COUNTS or family=="dlaplace"
    x = list(sample) if counts else list(map(float, sample))
    p = None if candidate is None else {k:float(v) for k,v in candidate.items()}
    if p is not None and (set(p)!=set(free) or not all(map(math.isfinite,p.values()))):
        raise ValueError("propose finite values for exactly the free coefficients")
    record = dict(family=family, inputs=list(map(_encode,x)), held={k:_encode(v) for k,v in h.items()},
                  proposed=None if p is None else {k:bits(v) for k,v in p.items()},
                  precisions=list(precisions))
    if not record["precisions"] or any(type(t)!=int or t<64 for t in record["precisions"]):
        raise ValueError("use a nonempty precision schedule of at least 64 bits")
    if counts:
        if not all(isinstance(v,int) or (isinstance(v,float) and v.is_integer()) for v in x+list(h.values())):
            return dict(record,outcome="invalid_input")
        x = list(map(int,x))
        h = {k:int(v) for k,v in h.items()}
    elif (not all(map(math.isfinite,x)) or
          any(not math.isfinite(v) or (k not in (*SIGNED, "min", "max") and v<=0) for k,v in h.items())):
        return dict(record,outcome="invalid_input")
    if not x:
        return dict(record,outcome="invalid_input")
    x.sort()
    overflow = None
    for precision in record["precisions"]:
        with ctx.workprec(precision):
            outcome, targets, detail = engine.targets(family,x,h)
            record.update(outcome=outcome, detail=detail, precision=precision)
            if outcome == "unresolved":
                record.pop("coefficients", None)
                continue
            if outcome!="singleton":
                return record
            if targets is None:
                record.pop("coefficients",None)
                continue
            if targets.keys()!=set(free):
                raise RuntimeError("incomplete coefficient set")
            checks = {k:certify(targets[k], None if p is None else p[k]) for k in free}
            record["coefficients"] = checks
            decisions = {c["decision"] for c in checks.values()}
            if "out_of_range" in decisions:
                overflow = dict(record,decision="out_of_range")
            if "inconclusive" in decisions:
                continue
            if overflow is not None:
                return overflow
            if "excluded" in decisions:
                return dict(record,decision="excluded")
            valid = all(k in SIGNED or decode(c["candidate"])>0 for k,c in checks.items())
            if family in ("lgser","dlaplace"):
                valid = 0 < decode(checks[free[0]]["candidate"]) < 1
            elif family=="zeta":
                valid = decode(checks["s"]["candidate"]) > 1
            if counts:
                checks[free[0]]["candidate_in_domain"] = valid
            return dict(record,decision="certified",candidate_in_domain=valid)
    return overflow or dict(record,decision="inconclusive",reason="precision budget exhausted")


def replay(record):
    proposal = record["proposed"]
    actual = verify(map(_decode,record["inputs"]),record["family"],
                    held={k:_decode(v) for k,v in record["held"].items()},
                    candidate=None if proposal is None else
                    {k:decode(v) for k,v in proposal.items()},
                    precisions=record["precisions"])
    if actual!=record:
        raise ValueError("transformed witness mismatch")
