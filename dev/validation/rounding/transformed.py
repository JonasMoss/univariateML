"""Binary64 verification for transformed and score-based families, using python-flint."""
import math
import sys
from fractions import Fraction

from flint import ctx

from beta_transfers import REQUIRED, SHAPES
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
ALL_PARAMS = {**PARAMS, "lgser": ("theta",), "zeta": ("s",),
              **{f:names+REQUIRED[f] for f,names in SHAPES.items()}}
ENGINES = {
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
        precisions = PRECISIONS + ((6144,) if REQUIRED.get(family) else ())
    h = {k:float(v) for k,v in (held or {}).items()}
    missing = set(REQUIRED.get(family, ())) - h.keys()
    if missing:
        raise ValueError(f"{family} requires held transform parameters {sorted(missing)}")
    if not h.keys() < set(names):
        raise ValueError("leave at least one free coefficient in "+str(names))
    free = [k for k in names if k not in h]
    counts = family in score_models.COUNTS
    x = list(sample) if counts else list(map(float, sample))
    p = None if candidate is None else {k:float(v) for k,v in candidate.items()}
    if p is not None and (set(p)!=set(free) or not all(map(math.isfinite,p.values()))):
        raise ValueError("propose finite values for exactly the free coefficients")
    record = dict(family=family, inputs=list(map(_encode,x)), held={k:bits(v) for k,v in h.items()},
                  proposed=None if p is None else {k:bits(v) for k,v in p.items()},
                  precisions=list(precisions))
    if not record["precisions"] or any(type(t)!=int or t<64 for t in record["precisions"]):
        raise ValueError("use a nonempty precision schedule of at least 64 bits")
    if counts:
        if not all(isinstance(v,int) or (isinstance(v,float) and v.is_integer()) for v in x):
            return dict(record,outcome="invalid_input")
        x = list(map(int,x))
    if (not x or (not counts and not all(map(math.isfinite,x))) or
            any(not math.isfinite(v) or (k not in (*SIGNED, "min", "max") and v<=0) for k,v in h.items())):
        return dict(record,outcome="invalid_input")
    x.sort()
    overflow = None
    for precision in record["precisions"]:
        with ctx.workprec(precision):
            outcome, targets, detail = ENGINES[family].targets(family,x,h)
            record.update(outcome=outcome, detail=detail, precision=precision)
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
            if family=="lgser":
                valid = 0 < decode(checks["theta"]["candidate"]) < 1
            elif family=="zeta":
                valid = decode(checks["s"]["candidate"]) > 1
            if counts:
                checks[free[0]]["candidate_in_domain"] = valid
            return dict(record,decision="certified",candidate_in_domain=valid)
    return overflow or dict(record,decision="inconclusive",reason="precision budget exhausted")


def replay(record):
    proposal = record["proposed"]
    actual = verify(map(_decode,record["inputs"]),record["family"],
                    held={k:decode(v) for k,v in record["held"].items()},
                    candidate=None if proposal is None else
                    {k:decode(v) for k,v in proposal.items()},
                    precisions=record["precisions"])
    if actual!=record:
        raise ValueError("transformed witness mismatch")
