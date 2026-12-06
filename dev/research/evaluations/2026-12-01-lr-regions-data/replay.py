"""Finite-sample LR geometry. Run with Python, NumPy, SciPy and mpmath."""
import argparse
import heapq
import itertools
import json
import math
from pathlib import Path

import mpmath as mp
import numpy as np
from scipy.optimize import brentq, minimize_scalar
from scipy.special import gammaln, kve
from scipy.stats import chi2

PAD = 2e-9
Q95 = float(chi2.ppf(.95, 1))


class NumericalFailure(RuntimeError):
    pass


def require(condition, explanation):
    if not condition:
        raise NumericalFailure(explanation)


def endpoint_cover(bounds, lo, hi, cutoff, ends, width=.012):
    """Enclose every possible transition with a finite upper/lower cover."""
    stack = [(lo, hi)]
    leaves = []
    for _ in range(100000):
        if not stack:
            break
        a, b = stack.pop()
        low, high = bounds(a, b, cutoff)
        if low > cutoff[1] + PAD:
            leaves.append((a, b, '+'))
        elif high < cutoff[0] - PAD:
            leaves.append((a, b, '-'))
        elif b - a <= width:
            leaves.append((a, b, '?'))
        else:
            mid = (a + b) / 2
            stack.extend([(mid, b), (a, mid)])
    require(not stack, 'profile cover exhausted')
    runs = []
    for sign, cells in itertools.groupby(sorted(leaves), key=lambda cell: cell[2]):
        group = list(cells)
        runs.append((group[0][0], group[-1][1], sign))
    require([r[2] for r in runs] == list(ends), f'unclosed transition cover: {runs}')
    require(all(b - a < .2 for a, b, sign in runs if sign == '?'),
            'transition enclosure too wide')
    return [[math.exp(a), math.exp(b)] for a, b, sign in runs if sign == '?']


def bracket(fun, lo, hi):
    require(fun(lo) * fun(hi) < 0, 'root has no separated sign bracket')
    root = brentq(fun, lo, hi, xtol=1e-12)
    a, b = root - 1e-7, root + 1e-7
    require(fun(a) * fun(b) < 0, 'root enclosure failed')
    return [a, b]


def nb_case(name, counts):
    x = [int(k) for k in counts]
    n, total = len(x), sum(x)
    if not total:
        return {'name': name, 'sample': x, 'supremum': 0,
                'size_lr_at_zero': [0, 'inf'], 'face': 'point mass at zero'}
    mean = mp.mpf(total) / n
    over = n * sum(k*k for k in x) - total**2 > n * total
    face = sum(k * mp.log(mean) - mean - mp.loggamma(k+1) for k in x)
    multiplicities = [sum(k > j for k in x) for j in range(max(x))]

    def loss(z):
        r = mp.exp(z)
        return (sum(c * mp.log1p(j/r) for j, c in enumerate(multiplicities))
                - (n*r + total) * mp.log1p(mean/r) + total)

    def score(z):
        r = mp.exp(z)
        return (sum(c/(r+j) for j, c in enumerate(multiplicities))
                - n*mp.log1p(mean/r))

    peak_bracket = bracket(lambda z: float(score(z)), -25, 20) if over else None
    peak_z = sum(peak_bracket)/2 if over else math.inf
    peak = loss(peak_z) if over else mp.mpf(0)
    # Concavity in b=log(1+mean/r) of the negative profile gives a
    # tangent upper bound to the maximum from either root bracket endpoint.
    if over:
        a, b = map(mp.mpf, peak_bracket)
        root = mp.findroot(score, (a, b))
        require(a < root < b and abs(score(root)) < mp.mpf('1e-47'), 'NB root refinement')
        peak = loss(root)
        ba, bb = (mp.log1p(mean/mp.exp(z)) for z in (a, b))
        tangent = loss(a) + abs(score(a) * mp.exp(a)*(mp.exp(a)+mean)/mean) * (ba-bb)
        require(peak <= tangent and tangent-peak < mp.mpf('1e-10'),
                'NB peak value enclosure failed')
        peak_z = float(root)
    mean_grid = np.unique(np.r_[float(mean), float(mean)*np.geomspace(.02, 50, 201)])
    for z in (-8, 0, 8):
        r = math.exp(z)
        rising = sum(c*math.log1p(j/r) for j,c in enumerate(multiplicities))
        brute = np.max(rising + total*np.log(mean_grid) -
                       (n*r+total)*np.log1p(mean_grid/r))
        base = total*math.log(float(mean))-total
        require(abs(float(loss(z))-(brute-base)) < PAD, 'NB mean mesh disagrees')
    gap = 2 * peak
    levels = [('95%', mp.mpf(Q95)), ('face equality', gap)]
    if over:
        levels.extend([('below', gap/2), ('above', gap*mp.mpf('1.5'))])
    rows = []
    for label, q in levels:
        cutoff = peak - q/2
        # Profile is strictly monotone on each side of the proved unique
        # peak, or increasing throughout on the underdispersed branch.
        witnesses = [float(loss(z) - cutoff) for z in (-23, -8, 0, 8, 20)]
        if not q:
            require(all(w < 0 for w in witnesses), 'unexpected finite equality')
            rows.append(dict(level=label, q=0, endpoints=[], face=False, grid=witnesses))
            continue
        end = peak_z if over else 20
        lo = bracket(lambda z: float(loss(z)-cutoff), -25, end)
        reaches = cutoff <= 0
        upper = 'inf' if reaches else list(map(math.exp, bracket(
            lambda z: float(loss(z)-cutoff), peak_z, 24)))
        require((witnesses[-1] > 0) == reaches, 'NB far grid disagrees')
        rows.append(dict(level=label, q=float(q), endpoints=[list(map(math.exp, lo)), upper],
                         face=reaches, grid=witnesses))
    return dict(name=name, sample=x, mean_mesh_checked=True, peak_size=math.exp(peak_z) if over else None,
                supremum=float(face+peak), poisson=float(face), q_face=float(gap), levels=rows)


class SymmetricT:
    def __init__(self, radii):
        self.d2 = np.square(radii)
        self.n = len(radii)*2
        self.smin, self.smax = min(radii), max(radii)
        self.normal = -.5*self.n*(math.log(2*math.pi*np.mean(self.d2))+1)

    @staticmethod
    def norm(nu):
        return float(gammaln((nu+1)/2)-gammaln(nu/2)-.5*math.log(math.pi*nu))

    def profile(self, nu_lo, nu_hi, upper=False, scale=None):
        """Optimize the actual profile or its interval upper function."""
        inv_hi = 0 if math.isinf(nu_hi) else 1/nu_hi
        constant = -.5*math.log(2*math.pi) if math.isinf(nu_hi) else self.norm(nu_hi)
        if not upper:
            constant = self.norm(nu_lo)
        def score(log_s):
            y = self.d2 * math.exp(-2*log_s)
            return float(np.sum(y/(1+y/nu_lo) + inv_hi*y/(1+inv_hi*y))-self.n/2)

        left, right = math.log(self.smin), math.log(self.smax)
        if scale is None:
            scale = math.exp(brentq(score, left, right)) if score(left)*score(right) < 0 else (
                self.smin if score(left) <= 0 else self.smax)
        y = self.d2 / scale**2
        log_s = math.log(scale)
        value = self.n*(constant-log_s) - float(
            np.sum(nu_lo*np.log1p(y/nu_lo)+np.log1p(inv_hi*y)))
        if upper:
            gradient = 2*score(log_s)
            value += max(gradient*(left-log_s), gradient*(right-log_s))
        return value, scale

    def bounds(self, a, b, _cutoff=None):
        lo, hi = math.exp(a), math.exp(b)
        _, scale = self.profile(math.exp((a+b)/2), math.exp((a+b)/2))
        y = self.d2 / scale**2
        low = self.n*(self.norm(lo)-math.log(scale)) - float(
            np.sum(hi*np.log1p(y/hi)+np.log1p(y/lo)))
        return low, self.profile(lo, hi, upper=True)[0]

    def max_cover(self, right):
        best = max(self.profile(math.exp(z), math.exp(z))[0] for z in np.linspace(0, right, 91))-PAD
        heap = [(-self.bounds(0, right)[1]-PAD, 0, right)]
        tail_upper = self.profile(math.exp(right), math.inf, upper=True)[0]+PAD
        require(tail_upper < best, 't tail does not exclude a global maximum')
        for _ in range(80000):
            high, a, b = heapq.heappop(heap)
            if -high - best < .0005:
                return best, -high
            mid = (a+b)/2
            nu = math.exp(mid)
            best = max(best, self.profile(nu, nu)[0]-PAD)
            for left, right in ((a, mid), (mid, b)):
                heapq.heappush(heap, (-self.bounds(left, right)[1]-PAD, left, right))
        raise NumericalFailure('t global-value cover exhausted')


def t_case(name, radii):
    t = SymmetricT(radii)
    balanced = t.smin == t.smax
    peak = (t.normal, t.normal) if balanced else t.max_cover(9)
    face_gap = [2*(v-t.normal) for v in peak]
    levels = [('95%', Q95)]
    if not balanced:
        levels.extend([('below', face_gap[0]/2), ('above', 1.5*face_gap[1])])
        require(np.mean(t.d2**2)/np.mean(t.d2)**2 > 3, 'unsigned t equality')
    rows = []
    for label, q in levels:
        cutoff = [v-q/2 for v in peak]
        reaches = t.normal > cutoff[1]
        require(reaches or t.normal < cutoff[0], 't face not separated')
        right = 9
        nu = math.exp(right)
        if reaches:
            s = math.sqrt(float(np.mean(t.d2)))
            # For every nu >= exp(right), bound the two penalty terms by
            # their normal limit and their values at exp(right), respectively.
            lower = t.n*(t.norm(nu)-math.log(s))-float(
                np.sum(t.d2/s**2 + np.log1p(t.d2/(nu*s**2))))
            require(lower > cutoff[1]+PAD, 't tail inclusion unresolved')
        else:
            require(t.profile(nu, math.inf, upper=True)[0] < cutoff[0]-PAD,
                    't tail exclusion unresolved')
        grid = [t.profile(math.exp(z), math.exp(z))[0]-sum(cutoff)/2
                for z in np.linspace(0, right, 181)]
        require((grid[-1] > 0) == reaches, 't far grid disagrees')
        if not balanced and grid[0] > 0:
            pattern = '+' if reaches else '+?-'
        elif grid[0] < 0:
            pattern = '-?+' if reaches else '-?+?-'
        else:
            pattern = '+'
        rows.append(dict(level=label, q=q, face=reaches, grid_inside=sum(v > 0 for v in grid),
                         cauchy_member=grid[0] > 0,
                         crossings=endpoint_cover(t.bounds, 0, right, cutoff, pattern)))
    if balanced:
        require(t.profile(500, 500)[0] < t.normal, 'balanced t equality')
    else:
        require(t.profile(1000, 1000)[0] > t.normal, 't equality tail witness')
    # Independent rectangular nuisance mesh at selected shapes.
    sample = np.r_[np.sqrt(t.d2), -np.sqrt(t.d2)]
    locations = np.linspace(-t.smax, t.smax, 61)
    scales = np.unique(np.r_[np.geomspace(t.smin/2, 2*t.smax, 181), t.smin])
    y = np.square((sample[None,None,:]-locations[:,None,None])/scales[None,:,None])
    grid_losses = []
    for nu in (1., 2., 16., 256.):
        brute = np.max(t.n*(t.norm(nu)-np.log(scales))[None,:] -
                       ((nu+1)/2)*np.log1p(y/nu).sum(axis=-1))
        gap = t.profile(nu, nu)[0]-brute
        require(-PAD < gap < .01, 't nuisance mesh disagrees')
        grid_losses.append(float(gap))
    return dict(name=name, radii=list(map(float, radii)), supremum=peak, normal=t.normal,
                q_face=face_gap, face_at_exact_equality=not balanced,
                nuisance_mesh_losses=grid_losses, levels=rows)


def nig_case(name, sample, radius):
    n = len(sample)
    require(all(abs(x) == radius for x in sample), 'NIG equal-distance envelope unavailable')
    # Standardize so the Cauchy scale and normal variance are both one.
    normal = -.5*(math.log(2*math.pi)+1)
    cauchy = -math.log(2*math.pi)
    gap = 2*n*(normal-cauchy)

    def ll(alpha, delta):
        h = math.hypot(1, delta)
        return (math.log(alpha*delta/(math.pi*h)) + math.log(kve(1, alpha*h))
                - alpha/(h+delta))

    def bounds(a, b, cutoff):
        left, right = math.exp(a), math.exp(b)
        middle = math.sqrt(left*right)
        fit = minimize_scalar(lambda z: -ll(middle, math.exp(z)), bounds=(-9, 9),
                              method='bounded')
        require(fit.success, 'NIG scale witness search failed')
        d = math.exp(fit.x)
        # kve(1,z) decreases in z by its cosh integral representation.
        lower = ll(right, d) + math.log(left/right)
        target = cutoff[0]
        # These uniform exterior bounds follow from the elementary K1
        # upper envelope, keeping powers of delta separate.
        dlo, dhi = math.exp(-9), math.exp(9)
        outer_low = math.log(dlo/math.pi*(1+math.sqrt(math.pi*right*math.hypot(1,dlo)/2)))
        outer_high = math.log((1/dhi + math.sqrt(math.pi*right/(2*dhi)))/math.pi)
        upper = max(outer_low, outer_high)
        if lower > cutoff[1]+PAD:
            return lower, math.inf
        stack = [(-9., 9.)]
        for _ in range(12000):
            if not stack:
                return lower, upper
            u, v = stack.pop()
            dl, dr = math.exp(u), math.exp(v)
            hl, hr = math.hypot(1, dl), math.hypot(1, dr)
            bound = (math.log(right*dr/(math.pi*hr)) + math.log(kve(1,left*hl))
                     - left/(hr+dr))
            if bound < target-PAD:
                upper = max(upper, bound)
            elif v-u <= .006:
                return lower, math.inf
            else:
                mid = (u+v)/2
                stack.extend([(u, mid), (mid, v)])
        raise NumericalFailure('NIG nuisance cover exhausted')

    rows = []
    a, b = -10., 3.
    for label, q in [('95%', Q95), ('below Cauchy', gap/2), ('above Cauchy', gap*1.35)]:
        threshold = normal-q/(2*n)
        alpha = math.exp(a)
        # Bound the low-alpha collar uniformly on all scales. For
        # delta <= D use delta/(1+delta^2) <= 1/2; above D use inverse powers.
        D = 8.
        collar_upper = max(cauchy + math.log1p(math.sqrt(math.pi*alpha*math.hypot(1,D)/2)),
                           math.log((1/D+math.sqrt(math.pi*alpha/(2*D)))/math.pi))
        collar_lower = cauchy-alpha/(math.sqrt(2)+1)  # delta=1
        # At fixed delta the alternative lower bound for the entire collar
        # comes from z*e^z*K1(z) >= 1 in the integral representation.
        lower_normal = normal + 1.5*math.log(math.exp(b)/math.hypot(1,math.exp(b)))
        reaches_cauchy = cauchy > threshold
        require(lower_normal > threshold+PAD, 'NIG normal tail unresolved')
        require((collar_lower > threshold+PAD) if reaches_cauchy else
                (collar_upper < threshold-PAD), 'NIG Cauchy collar unresolved')
        grid = []
        for z in np.linspace(a,b,131):
            alpha = math.exp(z)
            scales = np.exp(np.linspace(-9,9,601))
            grid.append(max(ll(alpha,d) for d in scales)-threshold)
        require(grid[-1] > 0 and (grid[0] > 0) == reaches_cauchy, 'NIG grid disagrees')
        crossings = endpoint_cover(bounds, a, b, (threshold,threshold),
                                    '+' if reaches_cauchy else '-?+')
        rows.append(dict(level=label,q=q,normal=True,cauchy=reaches_cauchy,
                         crossings=[[v/radius for v in enclosure] for enclosure in crossings],
                         grid_inside=sum(bool(v > 0) for v in grid)))
    require(ll(.001,1) > cauchy and ll(50,50) < normal, 'NIG equality witness failed')
    return dict(name=name, sample=sample, held={'mu': 0, 'beta': 0},
                supremum=n*(normal-math.log(radius)), q_cauchy=gap,
                normal_at_zero=False, cauchy_at_equality=True, levels=rows)


def main():
    args = argparse.ArgumentParser()
    args.add_argument('--check', action='store_true')
    check = args.parse_args().check
    mp.mp.dps = 60
    rng = np.random.default_rng(627)
    data = {
        'nbinom': [
            nb_case('seeded NB', rng.negative_binomial(2, .45, size=32)),
            nb_case('illustrative incident counts', [0, 1, 1, 1, 1, 2, 2, 2, 3, 6]),
            nb_case('underdispersion', [1,2,2,3]),
            nb_case('equidispersion', [0,2]),
            nb_case('all zero', [0,0,0]),
        ],
        'lst': [
            t_case('seeded mirrored heavy-tail stress', [*rng.uniform(.8,1.2,18), 13, 15]),
            t_case('illustrative rounded offsets', [2.5]*4),
        ],
        'nig': [
            nig_case('seeded rounded symmetric readings', list(map(float, rng.choice([-1,1], 12))), 1.),
            nig_case('illustrative signed price ticks', [-.25]*3+[.25]*5, .25),
        ],
    }
    rendered = json.dumps(data, indent=2, allow_nan=False) + '\n'
    path = Path(__file__).with_name('results.json')
    if check:
        require(json.loads(path.read_text()) == json.loads(rendered), 'saved replay differs')
        print('PASS: 9 samples, global reference bounds, tail comparisons, endpoint covers and replay')
    else:
        path.write_text(rendered)
        print('Saved checked profile replay')


if __name__ == '__main__':
    main()
