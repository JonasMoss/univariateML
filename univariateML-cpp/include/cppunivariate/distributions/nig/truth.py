"""NIG oracle from positive inverse-Gaussian mixing integrals.

Run `just dpqr-truth nig` to regenerate the curated table.
The asymptotic cutoffs are used inside the integration charts to retain
accuracy below the ordinary probability range.
"""
import functools
import json
import math
from pathlib import Path

import mpmath as mp
from quality.truth import encode, input_sha256, quantile_acceptance
from quality.truth_reference import Reference, pair


def mills(z):
    if z < 100:
        return mp.sqrt(mp.pi/2)*mp.erfc(z/mp.sqrt(2))*mp.exp(z*z/2)
    term = total = mp.mpf(1)
    for i in range(1, 40):
        term *= -(2*i-1)/(z*z)
        total += term
    return total/z


def mixlog(a, b, y):
    """Upper probability with x in delta units and IG time in delta² units."""
    g = mp.sqrt((a-b)*(a+b))
    q = mp.sqrt(1+y*y)
    z = a*q
    dot = g+b*y
    base = (g*y-b)**2/(z+dot) if dot > 0 else z-dot
    saddle = mp.log(q/a)
    mode = -mp.log(g)
    half_log_2pi = mp.log(2*mp.pi)/2
    jobs = []
    transition = None
    if y*b > 0:
        transition = mp.log(y/b)
        jobs.extend([(b>0, -mp.inf, transition), (b<0, transition, mp.inf)])
    else:
        jobs.append((y>=0 and b<=0, -mp.inf, mp.inf))

    segments = []
    for positive, left, right in jobs:
        curvature, center = (z,saddle) if positive else (g,mode)
        tilted = center-mp.asinh(1/(2*curvature))
        anchor = min(max(tilted,left),right)
        offset = anchor-center
        height = (base if positive else 0)+2*curvature*mp.sinh(offset/2)**2
        up = curvature*mp.exp(offset)/2
        down = curvature*mp.exp(-offset)/2
        slope = 0 if anchor==tilted else up-down+mp.mpf('.5')
        width = 1/max(1,mp.sqrt(up+down),abs(slope))
        prefactor = -half_log_2pi-height-anchor/2+mp.log(width)
        for direction, limit in [(-1,anchor-left),(1,right-anchor)]:
            if limit > 0:
                segments.append((prefactor,positive,anchor,width,up,down,slope,direction,limit))

    peak = max(seg[0] for seg in segments)
    ans = 0
    for prefactor, positive, anchor, width, up, down, slope, direction, limit in segments:
        if peak-prefactor > 320:
            continue

        def penalty(h):
            v = direction*h
            if abs(v)>mp.mpf('.01'):
                return up*mp.expm1(v)+down*mp.expm1(-v)+v/2
            # expm1(v)-v = v² * 1F1(1;3;v)/2, also at v far below mp.eps.
            return v*v*(up*mp.hyp1f1(1,3,v)+down*mp.hyp1f1(1,3,-v))/2+slope*v

        cap = mp.log1p(limit/width)
        end = mp.mpf(1)
        while end < cap:
            h = width*mp.expm1(end)
            if h>360 or penalty(h)>180:
                break
            end += 1
        end = min(end,cap)

        def integrand(t):
            h = width*mp.expm1(t)
            r = mp.exp((anchor+direction*h)/2)
            v = y/r-b*r
            normal = mills(max(0,v))*mp.exp(-half_log_2pi) if positive else mp.erfc(min(0,v)/mp.sqrt(2))/2
            return mp.exp(t-penalty(h))*normal

        cuts = [mp.mpf(0)]+list(range(1,int(mp.ceil(end))))+[end]
        if transition is not None:
            # In the shifted-IG limit the normal transition can be much
            # sharper than the IG mode, even when the two are far apart.
            edge = direction*(transition-anchor)
            normal_width = 1/mp.sqrt(abs(b*y))
            for k in (-32,-8,-1,-.125,0,.125,1,8,32):
                h = edge+k*normal_width
                if h>0:
                    cut = mp.log1p(h/width)
                    if cut<end:
                        cuts.append(cut)
        ans += mp.exp(prefactor-peak)*mp.quadgl(integrand,sorted(set(cuts)))
    return peak+mp.log(ans)


def build(t, declarative):
    del declarative
    alpha,beta,delta,mu = (t[name] for name in ('alpha','beta','delta','mu'))
    a,b = alpha*delta,beta*delta
    g = mp.sqrt((a-b)*(a+b))
    mean = b/g
    scale = mp.sqrt(a*a/g**3)
    width = scale if g>1 else mp.mpf(1)
    half = -mp.log(2)

    @functools.lru_cache(maxsize=256)
    def tails(x):
        y = (x-mu)/delta
        if y==0 and b==0:
            return half,half
        lower = y<mean
        lp = mixlog(a,-b,-y) if lower else mixlog(a,b,y)
        if lp>mp.mpf('-.25'):
            lower = not lower
            lp = mixlog(a,-b,-y) if lower else mixlog(a,b,y)
        return pair(lp,lower)

    def density(x):
        y = (x-mu)/delta
        q = mp.sqrt(1+y*y)
        z = a*q
        dot = g+b*y
        e = (g*y-b)**2/(z+dot) if dot>0 else z-dot
        if z>mp.mpf('1e12'):
            term = total = mp.mpf(1)
            for i in range(1,10):
                term *= (4-(2*i-1)**2)/(8*i*z)
                total += term
            log_factor = mp.log(mp.pi*z/2)/2+mp.log(total)
        else:
            with mp.extradps(15):
                log_factor = mp.log(z*mp.besselk(1,z))+z
        return log_factor-mp.log(mp.pi*delta)-2*mp.log(q)-e

    ref = Reference(tails,log_density=density)
    # The integral of each conditional normal is one, followed by the IG
    # normalization integral. The common harness still checks derivatives.
    ref.normalization_identity = mp.mpf(1)
    ref.numerical_tails = True

    @functools.lru_cache(maxsize=128)
    def quantile(lp,lower):
        if lp==-mp.inf:
            return -mp.inf if lower else mp.inf
        if lp==0:
            return mp.inf if lower else -mp.inf
        if lp>half:
            return quantile(mp.log(-mp.expm1(lp)),not lower)
        if lp==half and b==0:
            return mu
        sign = 1 if lower else -1

        def error(y):
            return sign*(tails(mu+delta*y)[not lower]-lp)

        center = mean if g>1 else mp.mpf(0)
        distance = width*max(1,mp.sqrt(-lp))
        if -lp>16:
            distance = max(distance,min(-lp/(a+sign*b),mp.exp(-lp)/mp.pi))
        left,right = center-distance,center+distance
        while error(left)>0:
            left = center+2*(left-center)
        while error(right)<0:
            right = center+2*(right-center)
        y = center
        for _ in range(240):
            err = error(y)
            log_slope = density(mu+delta*y)+mp.log(delta)-lp-sign*err
            dx = err*mp.exp(-log_slope) if -1000 < log_slope < 1000 else mp.inf
            if abs(err)<mp.mpf('1e-41') and abs(dx)<mp.mpf('1e-37')*max(abs(y),width):
                return mu+delta*y
            if err<0:
                left = y
            else:
                right = y
            candidate = y-dx
            y = candidate if left<candidate<right else (left+right)/2
        raise ArithmeticError(f'NIG reference inverse failed at {lp=}, {lower=}, {y=}, {err=}, {dx=}')

    ref.quantile = quantile
    return ref


# x expressed in units of delta at the exact binary64 input location. Standard
# coordinates for concentrated rows are encoded as x = mu + delta*(mean+z*sd).
PREVIOUS_ONE = math.nextafter(1.,0.)
GRID = [
    ('interior', (2.,.5,1.,0.), [-500.,-130.,-30.,-3.,-.4,0.,.4,3.,30.,130.,500.]),
    ('interior reflected', (2.,-.5,1.,1.), [-230.,-3.,-.1,0.,.4,3.,230.]),
    ('near saddle', (1.25,.75,1.,0.), [.749999999,.75,.750000001]),
    ('normal', (1e10,5e9,1.,0.), [-40.,-12.,-3.,0.,3.,12.,40.]),
    ('Cauchy', (1e-8,2e-9,1.,0.), [-1e10,-1e8,-100.,-1.,0.,1.,100.,1e8,1e10]),
    ('shifted IG', (3.3554432e7,math.nextafter(3.3554432e7,0.),1.,0.),
        [-2.,-.5,0.,.5,2.,10.]),
    ('skew-Cauchy', (1.,PREVIOUS_ONE,1.,0.), [-500.,-1.,0.,1.,1e4,1e8,1e12,1e18]),
    ('skew-Cauchy reflected', (1.,-PREVIOUS_ONE,1.,0.), [-1e18,-1e12,-1e8,-1.,0.,1.,500.]),
    ('tiny scale', (2e280,5e279,1e-280,0.), [-230.,-3.,-.4,0.,.4,3.,230.]),
    ('huge scale', (2e-280,5e-281,1e280,0.), [-230.,-3.,-.4,0.,.4,3.,230.]),
    ('overflowed shape', (1e300,0.,1e300,0.), [-40.,-3.,0.,3.,40.]),
    ('underflowed shape', (1e-300,0.,1e-300,0.), [-1e100,-3.,0.,3.,1e100]),
]


def observations(region, theta, points):
    a,b,d,m = map(mp.mpf,theta)
    g = mp.sqrt((a-b)*(a+b))
    if region in ('normal','overflowed shape','shifted IG'):
        mean = d*b/g
        width = a*mp.sqrt(d/g**3)
        # Avoid an astronomical negative-side phase for shifted IG when
        # testing the body. Extreme pre-endpoint probes are separate rows.
        if region=='shifted IG':
            return [float(m+mean*mp.exp(k)) for k in points]
        return [float(m+mean+mp.mpf(k)*width) for k in points]
    return [float(m+d*k) for k in points]


def add_central_rows(result):
    # Physical abscissae near zero for the original law and for its
    # shifted reflection, where the location and displacement cancel.
    for index in (0,1):
        theta = result['parameters'][index]
        ref = build(dict(zip(result['parameter_names'],map(mp.mpf,theta))),None)
        for x in (.002, -1e-6, 1e-9):
            v = mp.mpf(x)
            result['values'].append([index,*map(encode,(v,ref.log_density(v),*ref.tails(v)))])
            for lower in (True,False):
                tail = ref.tails(v)[not lower]
                for logp in (True,False):
                    p = float(tail if logp else mp.exp(tail))
                    lp = mp.mpf(p) if logp else mp.log(mp.mpf(p))
                    q = ref.quantile(lp,lower)
                    acceptance = quantile_acceptance(ref,ref.log_density,q,p,lower,logp)
                    result['quantiles'].append([index,int(lower),int(logp),*map(encode,(p,q,*acceptance))])
    return result


def make_curated(folder):
    with mp.workdps(60):
        return curated_table(folder)


def curated_table(folder):
    result = dict(schema=3,id='nig',digits=60,
                  parameter_names=['alpha','beta','delta','mu'],
                  parameters=[],normalization=[],values=[],quantiles=[],
                  quantile_limits='nearest binary64 with directed bracket',
                  sampler_points=[[0],[0]],historical_sampler_points=[[0]],
                  input_sha256=input_sha256(folder))
    for index,(region,theta,points) in enumerate(GRID):
        ref = build(dict(zip(result['parameter_names'],map(mp.mpf,theta))),None)
        result['parameters'].append(theta)
        result['normalization'].append(dict(point=index,mass='1.0'))
        xs=observations(region,theta,points)
        for x in [-mp.inf,*xs,mp.inf]:
            v=mp.mpf(x)
            ld=ref.log_density(v) if mp.isfinite(v) else -mp.inf
            result['values'].append([index,*map(encode,(v,ld,*ref.tails(v)))])
        inputs = [(True,-800.),(True,-30.),(False,.25)] if index in (0,3,4,5,6,8,9,10,11) else []
        if index==0:
            inputs.extend([(True,-10000.),(True,-100.),(False,.5),(False,.9),
                           (True,-mp.inf),(True,0),(False,0),(False,1)])
        if index==11:
            inputs = [(True,-30.),(False,.25),(False,.5)]
        for lower in (True,False):
            for logp, p in inputs:
                lp=mp.mpf(p) if logp else mp.log(mp.mpf(p))
                q=ref.quantile(lp,lower)
                left,right,ambiguous,floor=quantile_acceptance(ref,ref.log_density,q,p,lower,logp)
                result['quantiles'].append([index,int(lower),int(logp),encode(p),encode(q),
                                           encode(left),encode(right),ambiguous,encode(floor)])
        print(region,flush=True)
    add_central_rows(result)
    golden = json.loads((folder/'golden.json').read_text())
    names = result['parameter_names']
    theta = [golden['estimates'][name] for name in names]
    index = len(result['parameters'])
    result['parameters'].append(theta)
    result['normalization'].append(dict(point=index,mass='1.0'))
    result['sampler_points'][1] = [index]
    ref = build(dict(zip(names,map(mp.mpf,theta))),None)
    for x in observations('interior',theta,[-3.,-1.,0.,1.,3.]):
        v = mp.mpf(x)
        result['values'].append([index,*map(encode,(v,ref.log_density(v),*ref.tails(v)))])
    for lower in (True,False):
        p = .25
        q = ref.quantile(mp.log(mp.mpf(p)),lower)
        acceptance = quantile_acceptance(ref,ref.log_density,q,p,lower,False)
        result['quantiles'].append([index,int(lower),0,*map(encode,(p,q,*acceptance))])
    return result


if __name__=='__main__':
    mp.mp.dps=60
    folder=Path(__file__).resolve().parent
    data=make_curated(folder)
    (folder/'truth.json').write_text(json.dumps(data,indent=2,allow_nan=False)+'\n')
