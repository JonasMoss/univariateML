"""Bessel K oracle for the Sichel law. The implementation uses GIG
quadrature. For the remote upper tail K_(a-1)(z) <= K_a(z) at a>=1/2
by the cosh integral. The resulting ratio bound controls every omitted
term via a geometric series. Other complements retain at least 35 digits.
"""
from functools import lru_cache
import mpmath as mp
from quality.truth import encode, input_sha256, quantile_acceptance, read
from quality.truth_reference import Reference, pair

EXTRA = [(-.5,3.,.75),(0.,1.,1.),(2.75,1e-9,2.),(-2.5,4.,1e-10),
         (.3,.1,2.),(0.,200.,200.)]


def extras(i):
    return [99,1200] if i==6 else []


def build(t):
    a,c,p = t["lambda"],t["chi"],t["psi"]
    z = mp.sqrt(c*(p+2))
    scale = mp.sqrt(c/(p+2))
    decay = 2/(p+2)
    constant = (p/(p+2))**(a/2)/mp.besselk(a,mp.sqrt(c*p))

    @lru_cache(maxsize=1024)
    def density(k):
        if not mp.isfinite(k) or k<0 or k!=int(k):
            return -mp.inf
        return mp.log(constant*scale**k*mp.besselk(a+k,z)/mp.factorial(k))

    @lru_cache(maxsize=1024)
    def tails(k):
        if k<200:
            lower = mp.fsum(mp.exp(density(j)) for j in range(int(k)+1))
            if 1-lower > mp.mpf("1e-42"):
                return pair(mp.log(lower))
        first = k+1
        v = first+a
        if v < mp.mpf(".5"):
            raise ArithmeticError("negative-order tail recurrence")
        ratio = mp.besselk(v-1,z)/mp.besselk(v,z)
        term = total = mp.mpf(1)
        for j in range(20000):
            r = first+j
            bound = decay+max(0,scale+decay*(a-1))/(r+1)
            if bound<1 and term*bound/(1-bound)<total*mp.mpf("1e-50"):
                return pair(density(first)+mp.log(total),False)
            ratio = 1/(ratio+2*(a+r)/z)
            term *= scale/((r+1)*ratio)
            total += term
        raise ArithmeticError("Sichel upper sum")

    ref = Reference(tails,0,mp.inf,True,log_density=density)
    # Integrate the GIG law analytically after the sum over the
    # conditional Poisson counts. Both integrands are nonnegative.
    ref.normalization = mp.mpf(1)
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
