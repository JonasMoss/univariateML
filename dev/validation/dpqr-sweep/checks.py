"""Internal checks of one case. Each flag names the calls it rests on.

Tolerances are those of the accuracy contract: 1e-10*max(1,|v|) on the log
scale and relative 1e-10 on the natural scale, doubled where two values are
compared. `score` is the discrepancy divided by the tolerance.
"""
import math
from collections import namedtuple

import points

INF = math.inf
TINY = 2.2250738585072014e-308
MAX = 1.7976931348623157e308
Flag = namedtuple('Flag', 'check score calls')
# 10-point Gauss-Legendre on (-1, 1).
GAUSS = [(s*x, w) for x, w in (
    (.14887433898163122, .29552422471475287), (.4333953941292472, .26926671930999635),
    (.6794095682990244, .21908636251598204), (.8650633666889845, .1494513491505806),
    (.9739065285171717, .06667134430868814)) for s in (-1, 1)]


def log_tol(v):
    return 1e-10*max(1., abs(v))


def log1mexp(v):
    """log(1 - exp(v)) for v <= 0."""
    if v >= 0: return -INF
    return math.log(-math.expm1(v)) if v > -.6931471805599453 else math.log1p(-math.exp(v))


def exp(v):
    try: return math.exp(v)
    except OverflowError: return INF


def ratio(a, b, tol):
    """Discrepancy in units of tol; equal infinities agree."""
    if a == b: return 0.
    d = abs(a-b)
    return INF if not d < INF else d/tol


def scales(natural, log):
    """Does the natural value agree with exp(log value)?"""
    e = exp(log)
    if e < TINY and natural < 2*TINY:
        return ratio(natural, e, 4*4.94e-324+2*log_tol(log)*e)
    return ratio(natural, e, max(2*log_tol(log)*e, 5e-324)) if e < INF else (0. if natural > MAX/2 else INF)


def bad(v):
    return v is None or isinstance(v, str) or math.isnan(v)


def run(driver, double, id, meta, regime, r, theta, probs, check_double=True):
    """Evaluate one case. Returns (flags, counts, evaluated {call: value})."""
    integer = meta['support']['type'] == 'integer'
    flags, seen = [], {}

    def flag(check, score, *calls):
        if score > 1:
            flags.append(Flag(check, score, tuple(calls)))

    def ask(calls):
        calls = [c for c in dict.fromkeys(calls) if c not in seen]
        seen.update(zip(calls, driver(calls)))

    def P(x, lower, log): return ('p'+id, x, theta, lower, log)
    def D(x, log): return ('d'+id, x, theta, 0, log)
    def Q(p, lower, log): return ('q'+id, p, theta, lower, log)

    ends = [Q(0., 1, 0), Q(1., 1, 0)]
    near = [(p*.9, lo, 0) if not lg else (p-.1, lo, 1) for p, lo, lg in probs]
    ask(ends+[Q(*p) for p in probs+near])
    quant = [(p, seen[Q(*p)]) for p in probs+near if not bad(seen[Q(*p)])]
    xs = points.abscissae(r, [v for _, v in quant if math.isfinite(v)],
                          [seen[e] for e in ends if not bad(seen[e])], integer)
    ask([P(x, lo, lg) for x in xs for lo in (1, 0) for lg in (0, 1)]+[D(x, lg) for x in xs for lg in (0, 1)])

    for x in xs:
        d, ld = seen[D(x, 0)], seen[D(x, 1)]
        if not bad(d) and not bad(ld):
            flag('d: natural and log scale', INF if d < 0 else scales(d, ld), D(x, 0), D(x, 1))
        tails = {}
        for lo in (1, 0):
            p, lp = seen[P(x, lo, 0)], seen[P(x, lo, 1)]
            if not bad(p) and not bad(lp):
                flag('p: natural and log scale', INF if not 0 <= p <= 1 or lp > 0 else scales(p, lp), P(x, lo, 0), P(x, lo, 1))
            if not bad(lp): tails[lo] = lp
        if len(tails) == 2 and max(tails.values()) <= 0:
            s, b = min(tails.values()), max(tails.values())
            flag('p: tails sum to one', ratio(exp(b), -math.expm1(s), 2e-10), P(x, 1, 1), P(x, 0, 1))

    # Monotone CDF, on the log scale of either tail.
    for lo in (1, 0):
        last = None
        for x in xs if lo else reversed(xs):
            v = seen[P(x, lo, 1)]
            if bad(v): continue
            if last and v < last[1]:
                flag('p: monotone', ratio(v, last[1], 2*log_tol(v)), P(last[0], lo, 1), P(x, lo, 1))
            if not last or v > last[1]: last = (x, v)

    def tail(a, b):
        """The smaller tail between a and b: (which, log value at a, at b)."""
        for lo in (1, 0):
            u, v = seen.get(P(a, lo, 1)), seen.get(P(b, lo, 1))
            if not bad(u) and not bad(v) and (max(u, v) < -.6 or not lo): return lo, u, v

    def difference(check, a, b, terms, error, calls):
        """log-scale terms of the mass in (a, b] against the CDF difference."""
        t = tail(a, b)
        if not t: return
        lo, u, v = t
        top = max(u, v)
        if top == -INF:
            m = max(terms)
            # The CDF says there is no mass at all here.
            if m > -INF: flag(check, INF, P(a, lo, 1), P(b, lo, 1), *calls)
            return
        got = exp(v-top)-exp(u-top) if lo else exp(u-top)-exp(v-top)
        want = sum(exp(t-top) for t in terms)
        tol = 4*log_tol(top)+want*log_tol(max(map(abs, (t for t in terms if t > -INF)), default=0))*2+error*want
        flag(check, ratio(got, want, tol), P(a, lo, 1), P(b, lo, 1), *calls)

    if integer:
        for x in xs:
            if x-1 in xs and x-1 < x and abs(x) < 2.**53 and not bad(seen[D(x, 1)]):
                difference('d: mass is the CDF jump', x-1, x, [seen[D(x, 1)]], 0., [D(x, 1)])
    else:
        # The density integrated between two nearby quantiles. A cusp shows
        # as disagreement between the two rules, a narrow cell as rounding.
        for p, n in zip(probs, near):
            a, b = seen[Q(*p)], seen[Q(*n)]
            if bad(a) or bad(b) or not (math.isfinite(a) and math.isfinite(b)): continue
            a, b = min(a, b), max(a, b)
            grain = math.ulp(max(abs(a), abs(b)))
            if not b-a > 1e6*grain or b-a < 1e-290: continue
            m = a+(b-a)/2
            rules = []
            for cells in ([(a, b)], [(a, m), (m, b)]):
                rules.append([(u+(v-u)*(1+x)/2, math.log(w)+math.log((v-u)/2)) for u, v in cells for x, w in GAUSS])
            ask([D(x, 1) for rule in rules for x, _ in rule]+[P(a, lo, 1) for lo in (0, 1)]+[P(b, lo, 1) for lo in (0, 1)])
            sums = [[seen[D(x, 1)] for x, _ in rule] for rule in rules]
            if any(bad(v) or v == INF for s in sums for v in s): continue
            terms = [[v+w for v, (_, w) in zip(s, rule)] for s, rule in zip(sums, rules)]
            top = max(terms[1])
            if top == -INF: continue
            coarse, fine = (sum(exp(t-top) for t in s) for s in terms)
            error = 10*abs(coarse/fine-1)+100*grain/(b-a)
            if error < 1e-3:
                worst = [D(x, 1) for x, _ in rules[1][::7]]
                difference('d: density integrates to the CDF', a, b, terms[1], error, worst)

    # Quantiles: the CDF just below and at (or just above) q brackets p.
    brackets = {}
    first = [(p, q) for p, q in quant if p in probs]
    for p, q in first:
        if integer:
            whole = math.isinf(q) or q == math.floor(q)
            a = q-1 if abs(q) < 2.**53 else points.down(q)
            b = q if abs(q) < 2.**53 else points.up(q)
            if not whole: flag('q: integer', INF, Q(*p))
        else:
            a, b = min(points.down(q), q-1e-9*abs(q)), max(points.up(q), q+1e-9*abs(q))
        a, b = max(a, -MAX) if q > -INF else -INF, min(b, MAX) if q < INF else INF
        if q == INF: a = MAX
        if q == -INF: b = -MAX
        brackets[p] = (a, b)
    ask([P(v, p[1], p[2]) for p, ab in brackets.items() for v in ab])
    for p, q in first:
        a, b = brackets[p]
        fa, fb = seen[P(a, p[1], p[2])], seen[P(b, p[1], p[2])]
        if bad(fa) or bad(fb): continue
        size = 2*log_tol(p[0]) if p[2] else 2e-10*max(1., -math.log(p[0]))*p[0]
        below, above = (fa-p[0], p[0]-fb) if p[1] else (p[0]-fa, fb-p[0])
        flag('q: round trip', max(below, above)/size, Q(*p), P(a, p[1], p[2]), P(b, p[1], p[2]))
    for lo in (1, 0):
        for lg in (1, 0):
            rows = sorted((p[0], q, p) for p, q in quant if p[1:] == (lo, lg))
            for (_, q0, p0), (_, q1, p1) in zip(rows, rows[1:]):
                drop = q0-q1 if lo else q1-q0
                if drop > 0: flag('q: monotone', ratio(q0, q1, 2e-9*max(abs(q0), abs(q1))), Q(*p0), Q(*p1))

    for call, v in seen.items():
        if isinstance(v, str): flags.append(Flag(call[0][0]+': '+v.lower(), INF, (call,)))
        elif v is not None and math.isnan(v): flags.append(Flag(call[0][0]+': refused (NaN)', INF, (call,)))

    if check_double:
        calls = [c for c, v in seen.items() if v is not None and v != 'HANG']
        for call, w in zip(calls, double(calls)):
            v = seen[call]
            if w is None: continue
            kind, log = call[0][0], call[4]
            if isinstance(w, str): flags.append(Flag(kind+': '+w.lower()+' (double build)', INF, (call,)))
            elif bad(v): pass
            elif math.isnan(w): flags.append(Flag(kind+': refused (NaN, double build)', INF, (call,)))
            elif kind == 'q': flag('q: the two builds differ', ratio(v, w, max(2e-9*abs(v), 5e-324)), call)
            elif log: flag(kind+': the two builds differ', ratio(v, w, 2*log_tol(v)), call)
            else:
                lv = max(1., abs(math.log(v))) if 0 < v < INF else 1.
                flag(kind+': the two builds differ', ratio(v, w, max(2e-10*lv*abs(v), 2e-323)), call)
    return flags, seen
