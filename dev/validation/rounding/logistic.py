"""Two binary64 logistic MLE certificates. Requires python-flint 0.9.0."""
import math

from flint import arb, ctx
from profiles import PRECISIONS, witness
from verifier import bits, check_exact, decode, logistic_center


def propose(y):
    """Untrusted Newton solve in (normalized location / scale, inverse scale)."""
    n = len(y)
    a, b = 0., n / math.fsum(map(abs, y))
    for _ in range(24):
        g = h = p = q = r = 0.
        for v in y:
            t = math.tanh((a-b*v)/2)
            w = (1-t*t)/2
            g += t
            h -= v*t
            p += w
            q -= v*w
            r += v*v*w
        r += n/(b*b)
        h -= n/b
        det = p*r-q*q
        if not det > 0:
            break
        da, db = (q*h-r*g)/det, (q*g-p*h)/det
        step = 1/max(1., abs(da)/2, 2*abs(db)/b)
        a, b = a+step*da, b+step*db
        if max(abs(da), abs(db)/b) < 2e-14:
            break
    return arb(a), arb(b)


def krawczyk(y, a, b):
    """Return an enclosure of (a*, b*) on strict inclusion, plus a fresh probe."""
    n = len(y)
    g = h = p = q = r = arb(0)
    for v in y:
        t = ((a-b*v)/2).tanh()
        w = (1-t*t)/2
        g += t
        h -= v*t
        p += w
        q -= v*w
        r += v*v*w
    h -= n/b
    det = p*(r+n/(b*b))-q*q
    if not det > 0:
        return None, None
    # Use an exact dyadic matrix C, checking invertibility after taking midpoints.
    u, v, z = ((r+n/(b*b))/det).mid(), (-q/det).mid(), (p/det).mid()
    if not u*z-v*v > 0:
        return None, None
    da, db = -(u*g+v*h), -(v*g+z*h)
    probe = (a+da).mid(), (b+db).mid()
    radius = (2*max(da.abs_upper(), db.abs_upper()) + arb(2)**(-ctx.prec)).upper()
    if not b > radius:
        return None, probe
    # |y| <= 1 and |w'| <= 1/4. Bound all three data terms on the whole box.
    error = arb(0, n*radius/2)
    p, q, r = p+error, q+error, r+error+n/((b+arb(0, radius))**2)
    unit = arb(0, radius)
    ka = da+(1-u*p-v*q)*unit-(u*q+v*r)*unit
    kb = db-(v*p+z*q)*unit+(1-v*q-z*r)*unit
    if ka.abs_upper() < radius and kb.abs_upper() < radius:
        return (a+ka, b+kb), probe
    return None, probe


def joint(y, record):
    a, b = propose(list(map(float, y)))
    for _ in range(12):
        record["passes"] += 1
        box, next_point = krawczyk(y, a, b)
        if box is not None:
            aa, bb = box
            if bb > 0:
                yield (aa/bb, 1/bb)
        if next_point is None or next_point == (a, b) or not next_point[1] > 0:
            break
        a, b = next_point


def profile(y, record, *, max_radius=None):
    """Independent scalar solve in normalized location and scale."""
    n = len(y)
    m = arb(0)
    s = (sum(map(abs, y))/n).mid()
    for _ in range(24):
        # Solve the monotone conditional location equation at this exact s.
        for _ in range(16):
            record["passes"] += 1
            g = h = p = q = r = arb(0)
            for v in y:
                # Same score from the logistic CDF, independent of tanh.
                odds = ((v-m)/s).exp()
                prob = 1/(1+odds)
                t, w = 2*prob-1, 2*prob*(1-prob)
                g += t
                h += v*t
                p += w
                q += w*v
                r += w*v*v
            if not p > 0:
                return
            offset = -g/p
            new_m = (m+s*offset).mid()
            if new_m == m or offset.contains(0) or offset.abs_upper() < n*arb(2)**(8-ctx.prec):
                break
            m = new_m
        else:
            return

        # Bracket the conditional correction in units of s by a derivative bound.
        d = (2*offset.abs_upper()+arb(2)**(-ctx.prec)).upper()
        if not (p-n*d/4)*d > g.abs_upper():
            return
        # F(s) = s + mean(y*T) after profiling location, with F' >= 1.
        f = s+h/n
        radius = (f.abs_upper()+d/2).upper()
        if s > radius:
            ss = s+arb(0, radius)
            if ss > 0 and (max_radius is None or radius < max_radius):
                # |dm/ds| <= 1/s on normalized data.
                yield m+arb(0, s*d+radius/(s-radius)), ss
        slope = 1+(r-q*q/p)/(n*s*s)
        if not slope > 0:
            return
        next_s = (s-f/slope).mid()
        if next_s == s:
            return
        s = max(s/2, min(2*s, next_s))


def verify(sample, *, candidate=None, method="joint", precisions=PRECISIONS):
    """Check or find (location, scale) for an all-free logistic sample."""
    solve = {"joint": joint, "profile": profile}[method]
    x = list(map(float, sample))
    proposed = (None, None) if candidate is None else tuple(map(float, candidate))
    if candidate is not None and (len(proposed) != 2 or not all(map(math.isfinite, proposed))):
        raise ValueError("expected finite location and scale")
    record = dict(family="logis", held=[], inputs=list(map(bits, x)), method=method,
                  proposed=None if candidate is None else list(map(bits, proposed)),
                  precisions=list(precisions), passes=0)
    if not x or not all(map(math.isfinite, x)):
        return dict(record, outcome="invalid_input")
    x.sort()
    if x[0] == x[-1]:
        return dict(record, outcome="unbounded")
    center = logistic_center(x)
    record.update(outcome="singleton", decision="inconclusive", symmetric=center is not None)
    for precision in record["precisions"]:
        if not isinstance(precision, int) or precision < 64:
            raise ValueError("use at least 64 bits")
        with ctx.workprec(precision):
            origin = arb(x[len(x)//2])
            width = arb(x[-1])-arb(x[0])
            y = [(arb(v)-origin)/width for v in x]
            for m, s in solve(y, record):
                if center is not None:
                    loc = check_exact(float(center) if proposed[0] is None else proposed[0], center)
                else:
                    loc = witness(origin+width*m, proposed[0])
                scale = witness(width*s, proposed[1])
                record.update(precision=precision, coefficients=dict(location=loc, scale=scale))
                decisions = (loc["decision"], scale["decision"])
                if "inconclusive" not in decisions:
                    if "out_of_range" in decisions:
                        return dict(record, decision="out_of_range")
                    if "excluded" in decisions:
                        return dict(record, decision="excluded")
                    return dict(record, decision="certified",
                                candidate_in_domain=decode(scale["candidate"]) > 0)
    return dict(record, reason="precision or refinement budget exhausted")


def replay(record):
    proposal = record["proposed"]
    actual = verify(map(decode, record["inputs"]), method=record["method"],
                    candidate=None if proposal is None else list(map(decode, proposal)),
                    precisions=record["precisions"])
    if actual != record:
        raise ValueError("logistic witness mismatch")
