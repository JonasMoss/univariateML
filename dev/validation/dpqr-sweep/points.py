"""Random parameters and probabilities, from the dossier domains alone.

Nothing here names a family. A case is a function of (seed, family, regime,
index), so a time budget changes how many cases run, never what they contain.

ordinary  every parameter has moderate size: magnitudes 10^U(-1.3, 2.5),
          locations up to 10 in absolute value, counts up to about 1000.
mixed     one coordinate is extreme and the others are ordinary.
extreme   every coordinate is extreme. In a third of the cases all magnitudes
          share one power of ten, which reaches joint limits.

"Extreme" is 10^U(-w, w) with w drawn from 5, 10, 16 and, rarely, 100.
"""
import math
import random
import re

INF = math.inf
REGIMES = ('ordinary', 'mixed', 'extreme')
ORDINARY = (-1.3, 2.5)
WIDTHS = (5, 5, 10, 10, 16, 16, 16, 100)


def up(v): return math.nextafter(v, INF)
def down(v): return math.nextafter(v, -INF)


def edges(params):
    """[(name, lower, upper, closed, closed, integer)], bounds number or text."""
    out = []
    for p in params:
        d = p['domain']
        lo, hi = (v.strip() for v in d[1:-1].split(','))
        out.append((p['name'], lo, hi, d[0] == '[', d[-1] == ']', bool(p.get('integer'))))
    return out


def value(text, known):
    """A bound, or None while it depends on a coordinate not drawn yet."""
    names = {'inf': INF, **known}
    if set(re.findall(r'[A-Za-z_]\w*', text)) - set(names):
        return None
    code = text
    for name in sorted(names, key=len, reverse=True):
        code = re.sub(r'\b%s\b' % re.escape(name), f'({names[name]!r})', code)
    return float(eval(code, {'__builtins__': {}, 'inf': INF}))


def bounds(spec, known):
    """Interval of one coordinate given the drawn ones, in both directions."""
    name, lo, hi, lc, hc, _ = spec[0]
    a, b = value(lo, known), value(hi, known)
    a, b = -INF if a is None else a, INF if b is None else b
    for other, olo, ohi, olc, ohc, _ in spec[1:]:
        if other in known:
            if ohi == name and known[other] >= a: a, lc = known[other], ohc and (lc or known[other] > a)
            if olo == name and known[other] <= b: b, hc = known[other], olc and (hc or known[other] < b)
    return a, b, lc, hc


def magnitude(r, extreme, width, shared, integer):
    if integer:  # counts: every decade alike
        return 10**r.uniform(0, width if extreme and shared is None else abs(shared) if extreme else 3)
    if not extreme:
        v = 10**r.uniform(*ORDINARY)
        return float('%.*g' % (r.choice((1, 2)), v)) if r.random() < .3 else v
    e = r.uniform(-width, width) if shared is None else shared+r.choice((0, 0, r.uniform(-1, 1)))
    return 10**e


def coordinate(r, spec, known, extreme, width, shared):
    a, b, lc, hc = bounds(spec, known)
    integer = spec[0][5]
    if r.random() < .04:
        ends = [v for v, closed in ((a, lc), (b, hc)) if closed and math.isfinite(v)]
        if ends: return r.choice(ends)
    if a > b: return a  # a transitive bound was missed; parameters() redraws
    if a == b: return a
    if math.isinf(a) and math.isinf(b):
        if not extreme and r.random() < .2: return 0.
        v = magnitude(r, extreme, width, shared, integer)
        v = math.copysign(v if extreme else min(v, 10*r.random()), r.random()-.5)
    elif math.isinf(b) or math.isinf(a):
        m = magnitude(r, extreme, width, shared, integer)
        v = a+m if math.isinf(b) else b-m
    elif integer and b-a > 1000 and (r.random() < .7 or not known):  # a constant bound is no scale
        v = a+min(b-a, magnitude(r, extreme, width, shared, integer))
    elif not extreme:
        v = a+(b-a)*r.random()
    else:
        d = (b-a)*10**-abs(r.uniform(0, width))
        v = a+d if r.random() < .5 else b-d
    if integer:
        v = float(math.floor(min(max(v, 1-2.**53), 2.**53-1)))
    # An open end is approached, never reached.
    v = max(v, a if lc else (a+1 if integer else up(a)))
    return min(v, b if hc else (b-1 if integer else down(b)))


def inside(spec, theta):
    known = {s[0]: v for s, v in zip(spec, theta)}
    for (name, lo, hi, lc, hc, _) in spec:
        a, b, v = value(lo, known), value(hi, known), known[name]
        if not a <= v <= b or v == a and not lc or v == b and not hc: return False
    return True


def parameters(r, params, regime):
    spec = edges(params)
    order = list(range(len(spec)))
    r.shuffle(order)
    width = r.choice(WIDTHS)
    shared = r.uniform(-width, width) if regime == 'extreme' and r.random() < 1/3 else None
    odd = r.randrange(len(spec))
    known = {}
    for i in order:
        others = [spec[i], *(s for j, s in enumerate(spec) if j != i)]
        extreme = regime == 'extreme' or regime == 'mixed' and i == odd
        known[spec[i][0]] = coordinate(r, others, known, extreme, width, shared)
    theta = tuple(known[s[0]] for s in spec)
    if not all(map(math.isfinite, theta)) or not inside(spec, theta):
        return parameters(r, params, regime)
    return theta


def probabilities(r):
    """[(p, lower, log)]: the body, both tails and both deep log tails."""
    u = [r.random(), r.random(), 10**r.uniform(-15, 0), 10**r.uniform(-300, -10)]
    out = [(v, 1, 0) for v in u[:3]]
    out += [(r.random(), 0, 0), (10**r.uniform(-15, 0), 0, 0), (u[3], r.randint(0, 1), 0)]
    out += [(-10**r.uniform(-3, 1), 1, 1), (-10**r.uniform(-3, 1), 0, 1),
            (-10**r.uniform(1, 4), r.randint(0, 1), 1)]
    return out


def case(seed, family, regime, index, params):
    r = random.Random(f'{seed}/{family}/{regime}/{index}')
    return r, parameters(r, params, regime), probabilities(r)


def abscissae(r, quantiles, ends, integer):
    """Points between and beyond the quantiles and next to finite ends."""
    q = sorted(set(quantiles))
    xs = list(q)
    if q:
        middle = q[len(q)//2]
        for _ in range(3):
            i = r.randrange(len(q))
            a, b = q[i], q[min(i+1, len(q)-1)]
            xs.append(a+(b-a)*r.random())
        for end in (q[0], q[-1]):
            far = middle+(end-middle)*10**r.uniform(0, 3)
            xs.append(far)
        for e in ends:
            if math.isfinite(e):
                d = abs(middle-e) or 1.
                xs += [e, up(e), down(e), e+math.copysign(d*10**r.uniform(-16, 0), middle-e)]
    else:  # no usable quantile: a scale-free guess
        xs = [math.copysign(10**r.uniform(-5, 5), r.random()-.2) for _ in range(6)]
    xs = [x for x in xs if math.isfinite(x)]
    if integer:
        whole = [float(math.floor(x)) for x in xs]
        xs = whole+[x-1 for x in r.sample(whole, min(4, len(whole)))]
    return sorted(set(xs))
