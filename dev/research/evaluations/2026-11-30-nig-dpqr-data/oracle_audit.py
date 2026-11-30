"""Cross-check the IG-mixture oracle with Temme's contour at 65 digits."""
import json
from pathlib import Path
import sys

import mpmath as mp

HERE = Path(__file__).resolve().parent
FAMILY = HERE.parents[3]/'univariateML-cpp/include/cppunivariate/distributions/nig'
sys.path.insert(0,str(FAMILY))
from truth import GRID, build, observations


def contour(alpha,beta,d,mu,x,lower):
    y = (x-mu)/d
    a,b = alpha*d,beta*d
    if lower:
        b,y = -b,-y
    g = mp.sqrt((a-b)*(a+b))
    q = mp.sqrt(1+y*y)
    z = a*q
    cross = g*y-b
    dot = g+b*y
    e = cross**2/(z+dot) if dot>0 else z-dot
    sign = -1 if cross<0 else 1
    near = e/(2*z)
    far = near+g/z
    gaussian = 1/mp.sqrt(2*z)
    scale = mp.sqrt(far if near==0 else near)
    left = mp.log(min(scale,gaussian))-150
    right = min(mp.log(gaussian)+mp.mpf('2.6'),155+mp.log(max(1,mp.sqrt(far))))
    leading = 2*mp.sqrt(near*far)
    slope = -2*sign*b/a

    def integrand(t):
        w = mp.exp(2*t)
        first = (leading+slope*w)/(w+near) if near else slope
        return mp.exp(t-2*z*w)*first/((w+far)*mp.sqrt(1+w))

    knots = [left,mp.log(scale),mp.log(mp.sqrt(far)),mp.log(min(1,gaussian)),right]
    knots = sorted(set([left,right]+[v for v in knots if left<v<right]))
    panels = [left]
    for l,h in zip(knots,knots[1:]):
        n = int(mp.ceil((h-l)/4))
        panels.extend(l+(h-l)*i/n for i in range(1,n+1))
    area = mp.quadgl(integrand,panels)
    factor = mp.exp(-e)/(2*mp.pi*q)
    if near==0:
        return mp.log(mp.mpf('.5')+factor*area)
    value = -e-mp.log(2*mp.pi*q)+mp.log(area)
    return mp.log(-mp.expm1(value)) if sign<0 else value


def main():
    mp.mp.dps = 65
    samples = []
    for region,theta,coords in GRID:
        t = tuple(map(mp.mpf,theta))
        model = build(dict(zip(('alpha','beta','delta','mu'),t)),None)
        xs = observations(region,theta,coords)
        for i in sorted({0,len(xs)//2,len(xs)-1}):
            x = mp.mpf(xs[i])
            lp = model.tails(x)
            lower = lp[0]<=lp[1]
            ref = lp[not lower]
            check = contour(*t,x,lower)
            relative = abs((check-ref)/ref)
            samples.append(dict(region=region,x=float(x),lower=lower,
                                relative_log_error=float(relative)))
            if relative>mp.mpf('1e-32'):
                raise ArithmeticError(f'{region=} {x=} {relative=}')
        print(region,flush=True)
    (HERE/'oracle-audit.json').write_text(json.dumps(samples,indent=2)+'\n')


if __name__=='__main__':
    main()
