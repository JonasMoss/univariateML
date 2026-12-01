"""Interval checks for elementary bounds used in the nonuniqueness proofs."""
from mpmath import iv


def verify():
    iv.dps = 50
    r = iv.mpf
    log = iv.ln
    pi = iv.pi
    sep = r('0.1')
    s_hi = r('0.01')
    distance = r(1000)

    def lower(x, a, b, d, m, contact=False):
        y = x-m
        q = iv.sqrt(d*d+y*y)
        return lower_box(y,q,a,b,d,contact)

    def lower_box(y_lo, q_hi, a, b, d, contact):
        if contact:
            prefactor = d/(pi*q_hi**2)
        else:
            prefactor = d*iv.sqrt(a/(2*pi))/q_hi**r('1.5')
        return log(prefactor)+d*iv.sqrt((a-b)*(a+b))+b*y_lo-a*q_hi

    def cap(q,d):
        return iv.sqrt(d*d/q**3+3*d*d/(4*q**4))/iv.sqrt(2*pi)

    n, outer, t = 2002, r(4), r('1.001')
    lam = r(3)/n
    normal = -(1+log(2*pi))/2
    coefficient = ((1-r(2)/n)/(1-lam))**(1-lam)*(r(2)/(n*lam))**lam
    side = (normal-log(coefficient*outer**(2*lam))/2
            -3*r(n-2)/(4*n)*log(1-(t/outer)**2))
    a,b,d,m = r(10),r('9.99'),r('.01'),r(-1)
    negative = lower_box(1-t,iv.sqrt(d*d+(t-1)**2),a,b,d,True)
    positive = lower_box(r(2),iv.sqrt(d*d+(t+1)**2),a,b,d,False)
    witness = (1000*(negative+positive)+lower(-outer,a,b,d,m)+lower(outer,a,b,d,m))/n
    assert witness > normal+r('.25')
    assert witness > side+r('.25')
    two_point = (lower(r(-1),a,b,d,m,True)+lower(r(1),a,b,d,m))/2
    assert two_point > normal+r('.25')

    q = iv.sqrt(1+d*d)
    fixed_density = d/(iv.sqrt(2*pi)*q**2)*iv.sqrt(q/(2*(q-d)*iv.exp(1))+r(3)/4)
    witness_bd = (lower(r(1),r(1),r(0),d,r(1),True)
                  +lower(r(-1),r(1),r(0),d,r(1)))/2
    assert witness_bd > log(fixed_density)+2

    def small_witness(s,alpha,beta):
        return sum(w*lower(x,alpha,beta,s,r(0),contact)
                   for x,w,contact in [(-distance,1,False),(distance,1,False),
                                       (-s,3,True),(s,3,True)])

    small_held_alpha = small_witness(r('1e-500'),r(1),r(0))
    broad_held_alpha = sum(w*lower(x,r(1),r(0),distance**2,r(0))
                           for x,w in [(-distance,1),(distance,1),(-s_hi,3),(s_hi,3)])
    broad_alpha_upper = 8*log(cap(sep,sep))
    separator_alpha = 7*log(cap(sep,sep))+log(cap(distance,sep))+sep-distance
    small_alpha_upper = (3*log(iv.sqrt(sep+r(3)/4)/iv.sqrt(2*pi))+4*log(cap(s_hi,r(1)))
                         +log(cap(distance,r(1)))+2*log(sep)+sep-distance)
    assert small_held_alpha > broad_alpha_upper+200
    assert broad_held_alpha > separator_alpha+800
    assert broad_held_alpha > small_alpha_upper+800

    beta_normal_floor = -4*(1+log(2*pi*(distance**2+3*s_hi**2)/4))
    far_left = 8*log(3)+6*log(sep)-r('10.5')*log(distance/3)
    sep_power = -8*log(sep)
    small_power = 2*log(sep)-10*log(s_hi)
    separator_beta = [far_left,8*log(3)+sep_power+2*sep-distance,
                      8*log(1+iv.sqrt(2))+sep_power-2*distance/3]
    small_beta = [far_left,8*log(3)+small_power+2*sep-distance,
                  8*log(1+iv.sqrt(2))+small_power-2*distance/3]
    for value in separator_beta+small_beta:
        assert beta_normal_floor > value+4
    broad_beta_upper = 8*log((1+2*distance/sep)**r('1.5')+1/sep)+16/distance**2
    small_held_beta = small_witness(r('1e-1000'),r(2),r(1))
    assert small_held_beta > broad_beta_upper+400

    n2 = 400
    weight = r('0.495')
    outer_weight = r('0.005')
    tiny_s, tiny_sep, narrow_d, narrow_a = map(r, ('1e-48','1e-12','1e-24','1e-70'))
    d_low, d_high, eps = r(4), r('1e12'), r('1e-4')
    variance = tiny_s**2/2+weight+outer_weight*d_low**2
    normal_low = -(1+log(2*pi*variance))/2
    collapse_low = -log(pi)-2*outer_weight*log(d_low)
    collapse_high = -log(pi)-2*outer_weight*log(d_high)
    kurtosis_low = (tiny_s**4/2+weight+outer_weight*d_low**4)/variance**2
    assert normal_low > collapse_low+r('0.01')
    assert kurtosis_low > 5
    assert weight*iv.exp(-1)*log(4/tiny_sep)/4 > 1
    assert iv.exp(-2) > r('.1') and eps/outer_weight < r('.1')
    assert weight*(1-tiny_sep**2/2)-r('.25') > r('.24')
    assert weight/2-10/(outer_weight*d_high**2) > r('.2')
    assert weight*log(2)-10*eps**2/outer_weight > r('.3')
    narrow_loss = (log(1+(tiny_s/narrow_d)**2)/2
                   +weight*log(1+narrow_d**2)
                   +outer_weight*log(1+(narrow_d/d_low)**2)
                   +narrow_a*(d_high+1))
    narrow_loss_upper = ((tiny_s/narrow_d)**2/2+weight*narrow_d**2
                         +outer_weight*(narrow_d/d_low)**2+narrow_a*(d_high+1))
    assert narrow_loss < r('1e-46')
    assert narrow_loss_upper < r('1e-46')
    assert r('1e-46') < r('.2')*tiny_sep**2
    ratio = iv.sqrt(1+1/eps**2)
    very_broad = (log(ratio**r('1.5')+1/eps)+log(1+iv.sqrt(n2))-log(d_high))
    assert very_broad < collapse_high-5

    return dict(witness=str(witness), normal_upper=str(normal), ig_upper=str(side),
                delta_two_point_lower=str(two_point), beta_delta_lower=str(witness_bd), beta_delta_fixed_upper=str(log(fixed_density)),
                beta_crossing_normal_floor=str(beta_normal_floor),
                beta_crossing_separator_upper=[str(value) for value in separator_beta],
                beta_crossing_small_upper_at_upper=[str(value) for value in small_beta],
                beta_crossing_broad_upper=str(broad_beta_upper),
                beta_crossing_small_lower=str(small_held_beta),
                held_location_normal_gain_at_low_D=str(normal_low-collapse_low),
                held_location_kurtosis_at_low_D=str(kurtosis_low),
                held_location_narrow_loss_upper=str(narrow_loss_upper),
                held_location_very_broad_upper_at_high_D=str(very_broad))
