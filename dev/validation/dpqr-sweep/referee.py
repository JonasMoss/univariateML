"""High-precision verdict on single calls.

First choice: the family's own truth.py route, at the exact binary64 inputs and
80 digits. Its formulas were verified only at the truth-table parameters, so a
wrong library value is checked again by `Direct`, which knows nothing but the
dossier density: it sums the mass or integrates the density outward from the
point, and refuses if both tails are known and do not sum to one.
"""
import contextlib
import inspect
import io
import math
import signal
import sys
from functools import lru_cache
from pathlib import Path

import mpmath as mp

import driver
import points

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from quality import truth  # noqa: E402

EPS = 1e-10
TINY = mp.mpf(2)**-1022


class Timeout(BaseException):
    pass


class Unavailable(Exception):
    pass


@contextlib.contextmanager
def cpu_limit(seconds):
    def ring(*_): raise Timeout()
    old = signal.signal(signal.SIGVTALRM, ring)
    # Repeated, since an exception raised inside a finalizer is swallowed.
    signal.setitimer(signal.ITIMER_VIRTUAL, seconds, .5)
    try:
        yield
    finally:
        signal.setitimer(signal.ITIMER_VIRTUAL, 0)
        signal.signal(signal.SIGVTALRM, old)


@lru_cache(None)
def family(id):
    folder = truth.DISTS/id
    return folder, truth.read(folder)[0], truth.module_at(folder/'truth.py')


def density(id, theta):
    """Log density at a point, built on first use as in truth.make."""
    folder, meta, route = family(id)
    names = [p['name'] for p in meta['params']]
    cache = []

    def logd(v):
        if not cache:
            cache.append(truth.declarative(folder, meta, dict(zip(names, theta)), route))
            cache[0].upper = getattr(logd, 'upper', mp.inf)
        return cache[0](v)
    return logd


def spread(theta, x=0.):
    """Decades between the inputs: digits that sums of them can lose."""
    logs = [abs(math.log10(abs(v))) for v in (*theta, x) if v and math.isfinite(v)]
    return int(max(logs, default=0))


@lru_cache(8)
def reference(id, theta, factor=1):
    """The family's route; `factor` multiplies the working digits."""
    folder, meta, route = family(id)
    if hasattr(route, 'gap'): raise Unavailable(route.gap)
    names = [p['name'] for p in meta['params']]
    logd = density(id, theta)
    small = min([v for p, v in zip(meta['params'], theta) if p['role'] == 'shape' and v > 1e-6] or [1.])

    def build(digits):
        mp.mp.dps = digits*factor
        t = {k: truth.number(v) for k, v in zip(names, theta)}
        return route.build(t, logd) if len(inspect.signature(route.build).parameters) == 2 else route.build(t)
    ref = build(truth.DIGITS)
    if not hasattr(ref, 'normalization_integrand') and (mp.isfinite(ref.lower) and ref.lower != 0 or mp.isfinite(ref.upper)):
        ref = build(min(600, max(truth.DIGITS, int(40/small)+20)))
    ref.logd = ref.log_density or logd
    logd.upper = ref.upper
    ref.digits = mp.mp.dps
    return ref


class Direct:
    """Tails straight from the dossier density. `hints` only place the cuts."""

    def __init__(self, id, theta, lower, upper, discrete, hints, factor=1):
        self.digits = mp.mp.dps = factor*(40+2*spread(theta))
        self.logd, self.lower, self.upper = density(id, theta), lower, upper
        self.logd.upper = upper
        self.discrete, self.hints = discrete, hints

    def side(self, start, step, end):
        """Sum outward until a geometric bound on the rest is negligible."""
        top = total = None
        last = None
        k = start
        for n in range(200000):
            if (k > end) if step > 0 else (k < end): break
            v = self.logd(k)
            if top is None or v > top+50:
                shrink = mp.exp(top-v) if top is not None else mp.mpf(0)
                total, last = (total or 0)*shrink, last*shrink if last else None
                top = v if v > -mp.inf else None
            if top is not None:
                w = mp.exp(v-top)
                total += w
                r = w/last if last else mp.inf
                if r < 1 and w*r/(1-r) < total*mp.mpf('1e-22'): break
                last = w
            k += step
        else:
            raise Unavailable('the direct sum converges too slowly')
        return -mp.inf if top is None else top+mp.log(total)

    def tails(self, x):
        if self.discrete:
            x = mp.floor(x)
            if x < self.lower: return -mp.inf, mp.mpf(0)
            if x >= self.upper: return mp.mpf(0), -mp.inf
            lo = hi = why = None
            try: lo = self.side(x, -1, self.lower)
            except Unavailable as e: why = e
            try: hi = self.side(x+1, 1, self.upper)
            except Unavailable as e: why = e if lo is None else None
            if why: raise why
            # A tail that converged stands on its own; use of the other fails.
            if lo is None or hi is None: return lo, hi
        else:
            if x <= self.lower: return -mp.inf, mp.mpf(0)
            if x >= self.upper: return mp.mpf(0), -mp.inf
            top = max(self.logd(mp.mpf(h)) for h in [x, *self.hints] if self.lower < h < self.upper)

            def area(a, b, log):
                if log:  # x = edge +- exp(t) resolves an algebraic edge
                    edge, s = log
                    f = lambda t: mp.exp(self.logd(edge+s*mp.exp(t))-top+t)
                    a, b = sorted((mp.log(abs(a-edge)) if a != edge else -mp.inf, mp.log(abs(b-edge)) if b != edge else -mp.inf))
                else:
                    f = lambda v: mp.exp(self.logd(v)-top)
                v, e = mp.quad(f, [a, b], error=True)
                return v, e
            cuts = sorted({mp.mpf(h) for h in [x, *self.hints] if self.lower < h < self.upper})
            grid = [self.lower, *cuts, self.upper]
            parts = {True: [], False: []}
            for i, (a, b) in enumerate(zip(grid, grid[1:])):
                log = (self.lower, 1) if i == 0 and mp.isfinite(a) else (self.upper, -1) if i == len(grid)-2 and mp.isfinite(b) else None
                parts[b <= x].append(area(a, b, log))
            sums = {k: mp.fsum(v for v, _ in p) for k, p in parts.items()}
            for k, p in parts.items():
                if mp.fsum(e for _, e in p) > mp.mpf('1e-14')*sums[k]: raise Unavailable('quadrature error')
            lo, hi = (top+mp.log(sums[k]) if sums[k] else -mp.inf for k in (True, False))
        if abs(mp.exp(lo)+mp.exp(hi)-1) > mp.mpf('1e-13'):
            raise Unavailable('direct tails sum to '+mp.nstr(mp.exp(lo)+mp.exp(hi), 15))
        return lo, hi


def natural(v):
    return mp.mpf(0) if v < -10000 else mp.exp(v)


def exact(ref, call, x=None):
    """Exact log value of a d or p call."""
    name, x0, _, lower, _ = call
    x = truth.number(x0) if x is None else x
    if name[0] == 'd':
        if x < ref.lower or x > ref.upper or mp.isinf(x) or ref.discrete and x != mp.floor(x): return -mp.inf
        return ref.logd(x)
    return ref.tails(x)[0 if lower else 1]


def tolerance(want, log):
    """Contract tolerance around an exact log value, in units of the output."""
    if log: return mp.mpf(EPS)*max(1, abs(want)) if mp.isfinite(want) else mp.mpf(0)
    n = natural(want)
    return max(EPS*n, mp.mpf(2)**-1074) if n < TINY else EPS*n


def miss(ref, call, got):
    """(error, tolerance, exact) with error 0 where the answer is accepted."""
    name, x, _, lower, log = call
    if name[0] != 'q':
        want = exact(ref, call)
        w = want if log else natural(want)
        if w == mp.inf or w == -mp.inf or math.isinf(got):
            same = truth.as_double(w) == got
            return (mp.mpf(0) if same else mp.inf), mp.mpf(1), w
        return abs(truth.number(got)-w), tolerance(want, log), w
    # A quantile passes if the exact CDF crosses p within 1e-9 of it, or if
    # its probability is within 1e-12 of p. The error is that of the
    # probability, on the scale of p.
    p, q = truth.number(x), truth.number(got)
    def F(v):
        t = ref.tails(v)[0 if lower else 1]
        return t if log else natural(t)
    if ref.discrete:
        a = q-1 if abs(got) < 2.**53 else truth.number(points.down(got))
        b = q if abs(got) < 2.**53 else truth.number(points.up(got))
        slack = abs(p)*mp.mpf('1e-12')
    else:
        d = mp.mpf('1e-9')*abs(q)
        a, b = min(q-d, truth.number(points.down(got))), max(q+d, truth.number(points.up(got)))
        slack = mp.mpf(0)
    if got == math.inf: a, b = mp.mpf(1.7976931348623157e308), mp.inf
    if got == -math.inf: a, b = -mp.inf, mp.mpf(-1.7976931348623157e308)
    fa, fb = F(a), F(b)
    below, above = (fa-p, p-fb) if lower else (p-fa, fb-p)
    fq = F(q)
    if max(below, above) <= slack or not ref.discrete and abs(fq-p) <= abs(p)*mp.mpf('1e-12'):
        return mp.mpf(0), mp.mpf(1), p
    return max(below, above), max(abs(p)*mp.mpf('1e-12'), mp.mpf(2)**-1074), fq


def conditioning(id, call, reference_of, enough):
    """Largest change of the exact answer when one input moves by one ulp."""
    name, x, theta, lower, log = call
    meta = family(id)[1]
    ref = reference_of(theta)
    def at(ref, v):
        if name[0] == 'q':  # x is p here and the value is F at the answer
            t = ref.tails(v)[0 if lower else 1]
        else:
            t = exact(ref, call, v)
        return t if log else natural(t)
    point = truth.number(x if name[0] != 'q' else enough[1])
    base, worst = at(ref, point), mp.mpf(0)
    if not mp.isfinite(base): return worst, None
    moves = []
    if not ref.discrete: moves.append(('x', theta, truth.number(points.up(float(point)))))
    for i, p in enumerate(meta['params']):
        if p.get('integer') or theta[i] == 0: continue
        for step in (points.up, points.down):
            t = tuple(step(v) if j == i else v for j, v in enumerate(theta))
            if points.inside(points.edges(meta['params']), t):
                moves.append((p['name'], t, point))
                break
    which = None
    for label, t, v in moves:
        try: change = abs(at(reference_of(t), v)-base)
        except Exception: continue
        if mp.isfinite(change) and change > worst: worst, which = change, label
        if worst >= enough[0]: break
    return worst, which


def judge(call, results, hints=(), seconds=5, confirm=True):
    """Verdict on {build: value} of one call."""
    id = call[0][1:]
    out = dict(call=driver.text(call), values={k: v if isinstance(v, str) else repr(v) for k, v in results.items() if v is not None})
    numbers = {k: v for k, v in results.items() if driver.number(v)}
    try:
        with cpu_limit(seconds), contextlib.redirect_stdout(io.StringIO()):
            source, factor = 'truth route', 1
            make = lambda: reference(id, call[2], factor)
            try:
                ref = make()
                mp.mp.dps = ref.digits
                [exact(ref, call) if call[0][0] != 'q' else ref.tails(truth.number(v)) for v in list(numbers.values())[:1]]
            except Exception as e:
                source = 'direct'
                make = lambda: direct(id, call, hints, factor)
                ref = make()
            out['source'] = source
            out['exact'], out['verdict'] = None, {}
            for build, got in numbers.items():
                mp.mp.dps = ref.digits
                error, tol, want = miss(ref, call, got)
                while error > tol and factor < 16:
                    # Extreme inputs can cancel more digits than the route
                    # carries: believe an error only if more digits keep it.
                    factor *= 2 if factor > 1 or spread(call[2], call[1]) < 80 else 8
                    ref, before = make(), want
                    mp.mp.dps = ref.digits
                    error, tol, want = miss(ref, call, got)
                    if (want != 0 or call[0][0] == 'q') and mp.isfinite(want) and mp.isfinite(before) and abs(want-before) <= mp.mpf('1e-20')*abs(want): break
                else:
                    # An infinite value that all precisions give is accepted.
                    if error > tol and mp.isfinite(want): raise Unavailable('the exact value does not settle')
                if error > tol and call[0][0] != 'q' and ref.lower < truth.number(call[1]) < ref.upper and exact(ref, call) == -mp.inf:
                    raise Unavailable('the exact tail vanishes at every precision tried')
                out['exact'] = mp.nstr(want, 17)
                size = error/tol if tol else (mp.inf if error else mp.mpf(0))
                if size <= 1:
                    out['verdict'][build] = 'ok'
                    continue
                out.setdefault('error', {})[build] = mp.nstr(size, 3)
                change, which = conditioning(id, call, lambda t: ref if t == call[2] else reference(id, t, factor), (error/2, got)) \
                    if source == 'truth route' else (mp.mpf(0), None)
                out['verdict'][build] = f'conditioning ({which})' if change >= error/2 else 'error'
    except Timeout:
        out['verdict'] = {'referee': 'misses the exact value, conditioning not settled in time' if out.get('error') else 'no answer in time'}
        reference.cache_clear()
    except Exception as e:
        out['verdict'] = {'referee': f'unavailable: {type(e).__name__}: {str(e)[:80]}'}
    if confirm and 'error' in out['verdict'].values() and out['source'] == 'truth route':
        out['second opinion'] = second(id, call, numbers, out, hints, seconds)
        if 'ACCEPTS' in out['second opinion']: out['verdict'] = {'referee': 'the two references disagree'}
    mp.mp.dps = truth.DIGITS
    return out


def direct(id, call, hints, factor=1):
    meta = family(id)[1]
    discrete = meta['support']['type'] == 'integer'
    known = {p['name']: v for p, v in zip(meta['params'], call[2])}
    try:
        lo, hi = (truth.bound(meta['support'][k], {k: truth.sp.Float(v, 60) for k, v in known.items()}) for k in ('lower', 'upper'))
    except Exception:  # conditional supports are written in R syntax
        ref = reference(id, call[2])
        lo, hi = ref.lower, ref.upper
    ref = Direct(id, call[2], lo, hi, discrete, [h for h in hints if math.isfinite(h)], factor)
    if call[0][0] == 'd': ref.tails = None
    return ref


def second(id, call, numbers, out, hints, seconds):
    """Does the dossier density alone also reject the value?"""
    try:
        with cpu_limit(seconds), contextlib.redirect_stdout(io.StringIO()):
            ref = direct(id, call, hints)
            verdicts = {}
            for build, got in numbers.items():
                if out['verdict'].get(build) != 'error': continue
                error, tol, _ = miss(ref, call, got)
                verdicts[build] = 'rejects' if error > tol else 'ACCEPTS'
            return ', '.join(f'{k}: {v}' for k, v in verdicts.items())
    except Timeout:
        return 'no answer in time'
    except Exception as e:
        return f'unavailable: {type(e).__name__}: {str(e)[:80]}'
