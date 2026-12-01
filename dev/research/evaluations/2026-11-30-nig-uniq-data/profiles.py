"""Exploratory score scan for the masks with free alpha and delta."""
import json
from pathlib import Path

import numpy as np
from scipy.optimize import brentq, minimize
from scipy.special import kve


def profile(x, log_delta, mu, beta):
    delta = np.exp(log_delta)
    y = x - mu
    q = np.hypot(y, delta)
    q0 = np.hypot(np.mean(y), delta)
    minimum = 0. if beta is None else abs(beta)
    # Compute q - q0, including in the near-normal regime.
    difference = (y*y-np.mean(y)**2)/(q+q0)

    def score(gamma):
        a = np.hypot(gamma, minimum)
        z = a*q
        u = 1-kve(0,z)/kve(1,z)
        term = -np.mean(difference) if beta is None else (
            -np.mean(y*y/(q+delta)) + delta*(minimum/gamma)*(minimum/(a+gamma)))
        return term+np.mean(q*u)

    lo = 1e-10/(1+np.mean(q))
    hi = max(1., delta/np.var(x), minimum)
    for _ in range(60):
        if score(hi) < 0:
            break
        hi *= 2
    else:
        return np.nan, np.nan
    if not score(lo) > 0:
        return np.nan, np.nan
    gamma = brentq(score,lo,hi,xtol=1e-14)
    a = np.hypot(gamma,minimum)
    if beta is None:
        exponent = -a*difference
        delta_score = 1 + a*delta*delta*(np.mean(difference/(q*q0))
                                        + np.mean((1-kve(0,a*q)/kve(1,a*q))/q))
    else:
        exponent = -a*y*y/(q+delta)-(minimum/(a+gamma))*minimum*delta + beta*y
        delta_score = (1 - delta*(minimum/(a+gamma))*minimum
                       + a*delta*np.mean(y*y/(q*(q+delta)))
                       + a*delta*delta*np.mean((1-kve(0,a*q)/kve(1,a*q))/q))
    delta_score -= 2*np.mean((delta/q)**2)
    v = np.mean(np.log(a*delta/(np.pi*q))+np.log(kve(1,a*q))+exponent)
    return v, delta_score


def main():
    scores = {}
    grid_samples = [np.array([-d,d]+[-s,s]*count)
                    for s in [.001,.01,.1,.3,.6,1.]
                    for d in [2.,5.,20.,100.]
                    for count in [1,3,7]]
    rng = np.random.default_rng(60107)
    irregular_samples = []
    for j in range(72):
        x = np.exp(rng.uniform(-5,4,size=rng.integers(4,21)))
        if j % 2:
            x *= rng.choice([-1,1],size=len(x),p=[.25,.75])
        irregular_samples.append(x)
    for beta in [None, 0., .3, 2.]:
        maxima_counts = []
        examples = []
        for x in grid_samples+irregular_samples:
            b = np.linspace(np.log(min(abs(x)))-6,np.log(max(abs(x)))+5,100)
            v = [profile(x,t,0,beta)[1] for t in b]
            count = int(sum(left > 1e-9 and right < -1e-9 for left,right in zip(v,v[1:])))
            maxima_counts.append(count)
            if count>=2:
                examples.append([x.tolist(),count])
        scores[str(beta)] = dict(cases=len(maxima_counts),
                                 highest_count=max(maxima_counts),
                                 multiple_maxima_examples=examples[:5])
    # Symmetric beta=0 slice with location free. Record how often
    # off-centre starts beat the fixed locus including the normal face.
    gaps = []
    for s in [.01,.1,.5,1.]:
        for d in [2.,4.,12.,50.]:
            x = np.array([-d,d]+[-s,s]*8)
            normal = -.5*(1+np.log(2*np.pi*np.var(x)))
            centre = max([normal]+[profile(x,z,0,0.)[0] for z in
                                   np.linspace(np.log(s)-4,np.log(d)+5,60)])
            for start in [(np.log(s),s),(np.log(s/10),s),(np.log(d),d/2)]:
                def objective(p):
                    value = profile(x,*p,0.)[0]
                    return -value if np.isfinite(value) else np.inf
                fit = minimize(objective,start,method='Nelder-Mead',
                               bounds=[(np.log(s)-8,np.log(d)+5),(-d,d)],
                               options={'maxiter':150})
                if fit.success:
                    gaps.append(float(-fit.fun-centre))
    scores['beta_zero_location_free'] = dict(converged_starts=len(gaps),
                                            largest_gain_over_center_grid=max(gaps))
    path = Path(__file__).with_name('profiles.json')
    path.write_text(json.dumps(scores,indent=2)+'\n')
    print(json.dumps(scores,indent=2))


if __name__ == '__main__':
    main()
