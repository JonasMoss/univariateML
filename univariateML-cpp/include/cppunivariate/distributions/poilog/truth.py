"""Certified absolute trapezoid bound in spec.py, plus a large-count
log-Gamma integral that uses neither the conditional rate peak nor a
count recurrence. At k=100000 the two omitted log-Gamma tails beyond
24 standard deviations have a tangent bound below 1e-110.
"""
from pathlib import Path
from functools import lru_cache
import mpmath as mp
from quality.truth import encode, input_sha256, module_at, quantile_acceptance, read
from quality.truth_reference import Reference, pair

use_spec = True
spec = module_at(Path(__file__).with_name("spec.py"))
EXTRA = [(0.,0.),(.5,0.),(0.,1e-8),(-3.,1.4),(1.5,1.8),(-.2,.3)]


def extras(i):
    return [100000] if i==0 else []


def build(t):
    m,s = t["meanlog"],t["sdlog"]
    pk = spec.masses(m,s,63,94)

    @lru_cache(maxsize=16)
    def far(k):
        n = k+1
        root = mp.sqrt(n)
        center = n*mp.log(n)-n-mp.loggamma(n)-mp.log(root)
        def gamma(u):
            return mp.exp(center - n*(mp.expm1(u/root)-u/root))
        def log_rate(u):
            return (mp.log(n)+u/root-m)/s
        interval = [-24,-9,0,9,24]
        d = mp.quadgl(lambda u: gamma(u)*mp.npdf(log_rate(u))*mp.exp(-u/root)/(s*n),
                      interval,error=True)
        p = mp.quadgl(lambda u: gamma(u)*mp.ncdf(-log_rate(u)),interval,error=True)
        if d[1] > d[0]*mp.mpf('1e-35') or p[1] > p[0]*mp.mpf('1e-35'):
            raise ArithmeticError("large-count quadrature")
        return mp.log(d[0]),mp.log(p[0])

    def density(k):
        if not mp.isfinite(k) or k<0 or k!=int(k):
            return -mp.inf
        if k==100000:
            return far(k)[0]
        return mp.log(pk[int(k)])

    def tails(k):
        if k==100000:
            return pair(far(k)[1],False)
        if k>=len(pk):
            raise ArithmeticError("count outside fixed reference grid")
        lower = mp.fsum(pk[:int(k)+1])
        if 1-lower < mp.mpf("1e-56"):
            raise ArithmeticError("insufficient precision for upper tail")
        return pair(mp.log(lower))

    ref = Reference(tails,0,mp.inf,True,log_density=density)
    # Tonelli and conditional Poisson normalization reduce this to
    # integration of the standard normal density.
    ref.normalization = mp.quadgl(mp.npdf,[-24,-8,0,8,24])
    return ref


def make_curated(folder):
    with mp.workdps(80):
        meta, golden = read(folder)
        names = [p["name"] for p in meta["params"]]
        grid = [tuple(golden[k][name] for name in names) for k in ("sampler_args","estimates")]
        grid.extend(EXTRA)
        out = dict(schema=3, id=folder.name, digits=mp.mp.dps, parameter_names=names,
                   parameters=grid, normalization=[], values=[], quantiles=[],
                   quantile_limits="First qualifying integer, with adjacent jumps within 1e-12",
                   sampler_points=[[0],[1]], historical_sampler_points=[[0]],
                   input_sha256=input_sha256(folder))
        for i, theta in enumerate(grid):
            ref = build(dict(zip(names,map(mp.mpf,theta))))
            out["normalization"].append(dict(point=i,mass=mp.nstr(ref.normalization,40)))
            for x in (-mp.inf,-1,0,.25,1,2,4,12,35,*extras(i),mp.inf):
                x = mp.mpf(x)
                out["values"].append([i,*map(encode,(x,ref.log_density(x),*ref.tails(x)))])
            for lower in (True,False):
                inputs = [(False, .25), (False,.5), (True,-2.)]
                if i==0:
                    inputs += [(False,0.),(False,1.),(False,.99),(True,-mp.inf),
                               (True,0.),(True,-4.)]
                for logp, p in inputs:
                    lp = mp.mpf(p) if logp else mp.log(p)
                    q = ref.quantile(lp,lower)
                    lo,hi,amb,floor = quantile_acceptance(ref,ref.log_density,q,p,lower,logp)
                    out["quantiles"].append([i,int(lower),int(logp),encode(p),encode(q),
                                             encode(lo),encode(hi),amb,encode(floor)])
        return out
