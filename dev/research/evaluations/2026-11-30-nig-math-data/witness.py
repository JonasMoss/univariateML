"""Interval proof of finite attainment on a rational nine-point sample."""
import json
from pathlib import Path

import mpmath as mp

mp.iv.dps = 50
I = mp.iv.mpf
here = Path(__file__).resolve().parent


def enclose_ig(x):
    d = [v-x[0] for v in x]
    n = len(d)
    mean = sum(d)/n
    var = sum((di-mean)**2 for di in d)/n
    log_normal = -I("0.5")*(1 + mp.iv.ln(2*mp.iv.pi*var))
    target = log_normal + I("0.03")

    def h(gap):
        return (mean+gap)**2 / (sum((di-mean)**2/(di+gap) for di in d)/n)

    def upper(lo, hi):
        return ((mp.iv.ln(h(hi)/(2*mp.iv.pi))-1)/2
                - 3*sum(mp.iv.ln(di+lo) for di in d)/(2*n))

    low, high = I("0.001"), I(1024)
    lower_tail_upper = ((mp.iv.ln(n*low*(mean+low)**2/(mean**2*2*mp.iv.pi))-1)/2
                        - 3*(mp.iv.ln(low) + sum(mp.iv.ln(v) for v in d[1:]))/(2*n))
    upper_tail_upper = log_normal + mp.iv.ln((1+mean/high)**2*(1+d[-1]/high))/2
    assert lower_tail_upper < target and upper_tail_upper < target
    boxes = [(low,high)]
    visited = 0
    while boxes:
        lo, hi = boxes.pop()
        visited += 1
        if upper(lo,hi) < target:
            continue
        assert visited < 10000
        mid = (lo+hi)/2
        boxes.extend([(lo,mid),(mid,hi)])
    return str(log_normal), visited


def main():
    sample = ["-4", "-1", "-.5", "-.2", "0", ".2", ".5", "1", "4"]
    x = [I(s) for s in sample]
    log_normal, visits = enclose_ig(x)
    # z K1(z) >= exp(-z) by the integral in the report. This turns
    # the Cauchy comparison into an explicit finite NIG witness.
    delta = I(".5")
    cauchy = sum(mp.iv.ln(delta/(mp.iv.pi*(delta**2+v**2))) for v in x)/len(x)
    var = sum(v**2 for v in x)/len(x)
    normal = -(1+mp.iv.ln(2*mp.iv.pi*var))/2
    assert cauchy > normal + I(".03")
    alpha = I(".01")
    lower = cauchy + alpha*(delta-sum(mp.iv.sqrt(delta**2+v**2) for v in x)/len(x))
    assert lower > normal + I(".03")
    result = dict(sample=sample, normal_mean_loglik=log_normal,
                  ig_upper_gain_over_normal="0.03", ig_cells_each_orientation=visits,
                  cauchy_mean_loglik=str(cauchy), cauchy_gain=str(cauchy-normal),
                  finite_nig={"alpha": "0.01", "beta": "0", "delta": "0.5", "mu": "0",
                              "gain_lower_bound": str(lower-normal)})
    (here/"witness.json").write_text(json.dumps(result, indent=2)+"\n")
    print(json.dumps(result, indent=2))


if __name__ == "__main__":
    main()
