"""Joint beta shape enclosures at the caller's Arb precision."""
from flint import arb, arb_series, ctx


def _trigamma(x):
    return 2*arb_series([x, 1], prec=3).lgamma()[2]


def _range(x):
    # Trigamma is decreasing on the positive axis.
    return _trigamma(x.upper()).union(_trigamma(x.lower()))


def _step(a, b, u, v):
    """Compute a damped proposal and check a relative Krawczyk box."""
    s = a+b
    dig = s.digamma()
    g, h = a*(a.digamma()-dig-u), b*(b.digamma()-dig-v)
    # The local coordinate map is (a*(1+t), b*(1+w)). Its Jacobian
    # diag(a,b) stays fixed over the entire relative box.
    common = _trigamma(s)
    p = a*a*(_trigamma(a)-common)
    q = -a*b*common
    r = b*b*(_trigamma(b)-common)
    det = p*r-q*q
    if not det > 0:
        return None, None
    c, d, e = (r/det).mid(), (-q/det).mid(), (p/det).mid()
    if not c*e-d*d > 0:
        return None, None
    da, db = -(c*g+d*h), -(d*g+e*h)
    norm = max(da.abs_upper(), db.abs_upper())
    damp = max(arb(1), 2*norm)
    probe = (a*(1+da.mid()/damp)).mid(), (b*(1+db.mid()/damp)).mid()
    if da.contains(0) and db.contains(0):
        probe = None  # No step direction is resolved at this precision.
    if not norm < arb((1, -32)):
        return None, probe
    radius = (2*norm + arb((1, -ctx.prec))).upper()
    unit = arb(0, radius)
    aa, bb = a*(1+unit), b*(1+unit)
    common = _range(aa+bb)
    p = a*a*(_range(aa)-common)
    q = -a*b*common
    r = b*b*(_range(bb)-common)
    ka = da+(1-c*p-d*q)*unit-(c*q+d*r)*unit
    kb = db-(d*p+e*q)*unit+(1-d*q-e*r)*unit
    if ka.abs_upper() < radius and kb.abs_upper() < radius:
        return (a*(1+ka), b*(1+kb)), probe
    return None, probe


def enclose(x):
    """Enclose both shapes for sorted nonconstant observations in (0,1)."""
    if not x or not 0 < x[0] < x[-1] < 1:
        return None
    u = sum(arb(t).log() for t in x)/len(x)
    v = sum((-arb(t)).log1p() for t in x)/len(x)
    return enclose_logs(u,v)


def enclose_logs(u,v):
    """Joint test given enclosing mean log statistics of nonconstant beta data."""
    if not (u < 0 and v < 0):
        return None
    if u < -1 and v < -1:
        # The pole terms of digamma give a useful start when both
        # fitted shapes are small (e.g. widely separated log odds).
        cross = (u*v).sqrt()
        a, b = (1/(cross-u)).mid(), (1/(cross-v)).mid()
    else:
        # Inverting the leading Stirling approximation only proposes a start.
        gx, gy = u.exp(), v.exp()
        gap = 1-gx-gy
        if not gap > 0:
            return None
        a, b = ((1+gx/gap)/2).mid(), ((1+gy/gap)/2).mid()
    best = None
    best_bits = -1
    for _ in range(96):
        box, probe = _step(a, b, u, v)
        if box is not None:
            bits = min(z.rel_accuracy_bits() for z in box)
            if bits > best_bits:
                best, best_bits = box, bits
            if bits > max(72, ctx.prec//2):
                break
        if probe is None or probe == (a, b) or not min(probe) > 0:
            break
        a, b = probe
    return best
