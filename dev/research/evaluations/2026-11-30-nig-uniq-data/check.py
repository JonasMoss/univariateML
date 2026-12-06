"""Replay likelihood comparisons for TASK-601.7."""
import json
from pathlib import Path

import mpmath as mp

from bounds import verify


def checks(dps):
    mp.mp.dps = dps
    R = mp.mpf
    pi = mp.pi

    def density_terms(x, a, b, d, m):
        y = x-m
        q = mp.sqrt(d*d+y*y)
        z = a*q
        e = d*mp.sqrt((a-b)*(a+b))+b*y-z
        log_prefactor = mp.log(a*d/(pi*q))
        actual = log_prefactor + mp.log(mp.besselk(1, z))+z+e
        lower = max(mp.log(d/(pi*q*q)), log_prefactor+mp.log(pi/(2*z))/2)+e
        return actual, lower

    n = 2002
    outer = R(4)
    upper_radius = R('1.001')
    lambda_ = R(3)/n
    normal = -(1+mp.log(2*pi))/2
    coefficient = ((1-R(2)/n)/(1-lambda_))**(1-lambda_)*(2/(n*lambda_))**lambda_
    side_upper = (normal-mp.log(coefficient*outer**(2*lambda_))/2
                  -3*R(n-2)/(4*n)*mp.log(1-(upper_radius/outer)**2))
    a,b,d,m = map(R, ('10', '9.99', '.01', '-1'))
    def elementary_lower(q, y):
        return (max(mp.log(d/(pi*q*q)), mp.log(d*mp.sqrt(a/(2*pi))/q**R('1.5')))
                + d*mp.sqrt((a-b)*(a+b))+b*y-a*q)
    inner_negative = elementary_lower(mp.sqrt(d*d+(upper_radius-1)**2), 1-upper_radius)
    inner_positive = elementary_lower(mp.sqrt(d*d+(upper_radius+1)**2), 2)
    tails = [density_terms(x,a,b,d,m) for x in [-outer,outer]]
    uniform_lower = (1000*(inner_negative+inner_positive)+sum(v[1] for v in tails))/n
    repeated_actual = (1000*sum(density_terms(R(x),a,b,d,m)[0] for x in [-1,1])
                       +sum(v[0] for v in tails))/n
    assert uniform_lower > max(normal,side_upper)+R('.25')

    # Held delta and beta. Upper bound at mu=0 follows from Jensen and E>=0,
    # retaining the sharper exponent -alpha*(q-delta).
    a,b,d,m = map(R, ('1','0','.01','1'))
    q = mp.sqrt(1+d*d)
    fixed_location_upper_density = (d/(mp.sqrt(2*pi)*q**2)
                                    *mp.sqrt(q/(2*(q-d)*mp.e)+R(3)/4))
    held_location = sum(density_terms(R(x),a,b,d,m)[0] for x in [-1,1])/2
    held_lower = sum(density_terms(R(x),a,b,d,m)[1] for x in [-1,1])/2
    assert held_lower > mp.log(fixed_location_upper_density)+2

    # Held alpha=1 and beta=0. Compare delta <= .1 against the broad
    # witness at the upper s endpoint, and delta >= .1 against a small
    # witness at the lower endpoint. The formulas bound all locations.
    D, sep, lo, hi = map(R, ('1000','.1','1e-500','.01'))
    def cap(q,d):
        return mp.sqrt(d*d/q**3+3*d*d/(4*q**4))/mp.sqrt(2*pi)
    # For all delta >= sep, q >= delta; cap <= this tighter expression.
    large_upper = 8*mp.log(cap(sep,sep))
    broad = [density_terms(x,1,0,D**2,0) for x in [-D,D,-hi,hi]]
    broad_lower = sum(v[1] for v in broad[:2])+6*density_terms(hi,1,0,D**2,0)[1]

    # At the separator at least one outlier is at distance D or greater.
    separator_upper = 7*mp.log(cap(sep,sep))+mp.log(cap(D,sep))+sep-D

    # For delta <= sep and s=hi, intervals of radius hi around the four
    # levels are disjoint, so at most three factors can have q < hi.
    # One outlier always has distance >= D, and joins the remote factors.
    contact_constant = mp.sqrt(sep+R(3)/4)/mp.sqrt(2*pi)
    remote_constant = cap(hi,1)
    far_constant = cap(D,1)
    small_upper = (3*mp.log(contact_constant)+4*mp.log(remote_constant)
                   +mp.log(far_constant)+2*mp.log(sep)+sep-D)
    small_lower = sum(density_terms(x,1,0,lo,0)[1]*w
                      for x,w in [(-D,1),(D,1),(-lo,3),(lo,3)])
    broad_actual = broad[0][0]+broad[1][0]+6*broad[3][0]
    small_actual = sum(density_terms(x,1,0,lo,0)[0]*w
                       for x,w in [(-D,1),(D,1),(-lo,3),(lo,3)])
    assert broad_lower > max(separator_upper,small_upper)+800
    assert small_lower > large_upper+200

    beta_lo = R('1e-1000')
    beta_small_actual = sum(density_terms(x,2,1,beta_lo,0)[0]*w
                            for x,w in [(-D,1),(D,1),(-beta_lo,3),(beta_lo,3)])
    held_location_losses = []
    for distance in [R(4), R('1e12')]:
        s, delta, alpha = map(R, ('1e-48','1e-24','1e-70'))
        value = sum(w*density_terms(x,alpha,0,delta,0)[0]
                    for x,w in [(s,R('.5')),(1,R('.495')),(distance,R('.005'))])
        collapse = -mp.log(pi)-mp.log(distance)/100
        loss = collapse-value
        assert 0 < loss < R('1e-46')
        held_location_losses.append(loss)

    return dict(held_location_crossing=dict(narrow_loss_at_low_D=held_location_losses[0],
                                            narrow_loss_at_high_D=held_location_losses[1]),
                beta_crossing=dict(s_low=beta_lo, s_high=hi,
                                   small_value_at_lower=beta_small_actual),
                all_free=dict(sample_size=n, repeated_mean_loglik=repeated_actual,
                              witness_lower=uniform_lower, side_upper=side_upper,
                              symmetric_upper=normal),
                beta_delta=dict(witness=held_location, witness_lower=held_lower,
                                fixed_location_upper=mp.log(fixed_location_upper_density)),
                scale_crossing=dict(s_low=lo, s_high=hi, broad_value_at_upper=broad_actual,
                                    broad_lower_at_upper=broad_lower,
                                    small_upper_at_upper=small_upper,
                                    separator_upper=separator_upper,
                                    small_value_at_lower=small_actual,
                                    small_lower_at_lower=small_lower, broad_upper=large_upper))


def main():
    first, second = checks(65), checks(100)
    result = {}
    for name, values in second.items():
        result[name] = {}
        for key, value in values.items():
            assert abs(value-first[name][key]) <= mp.mpf('1e-59')*max(1,abs(value))
            result[name][key] = mp.nstr(value, 30)
    result['interval_checks'] = verify()
    path = Path(__file__).with_name('results.json')
    path.write_text(json.dumps(result, indent=2)+'\n')
    print(json.dumps(result, indent=2))


if __name__ == '__main__':
    main()
