"""Cross-check integer certificates against exact rational transforms."""
from fractions import Fraction as F
from itertools import combinations_with_replacement
from pathlib import Path
import math
import random
import subprocess
import sys
import tempfile
sys.dont_write_bytecode = True
from global_bound import ratio_bound, paired_bound_squared


def check(x):
    y = sorted(map(F, x))
    t = [(v-y[0])/(y[-1]-y[0]) for v in y]
    p = [F(1, len(y))]*len(y)

    def dominates(w):
        return all(2*sum(a*max(b-z, 0) for a, z in zip(w, t)) >= b*b
                   for b in t) and 2*sum(a*b for a, b in zip(w, t)) == 1

    k = len(y)//2
    cluster = len(y)%2 == 0 and 64*sum(y[i]-y[0]+y[-1]-y[-1-i]
                                       for i in range(k)) <= y[-1]-y[0]
    return int(cluster or dominates(p))


def main():
    cases = [x for n in range(2, 9) for x in combinations_with_replacement(range(6), n)
             if x[0] < x[-1]]
    rng = random.Random(114)
    big = sys.float_info.max
    tiny = math.ulp(0.)
    for scale in (tiny, 1., 2.**1016):
        for middle in (1., math.nextafter(1., 2.), 32., math.nextafter(32., 0.)):
            cases.append([0., middle*scale, 64*scale, 64*scale])
        cases.append([-scale, 0., scale])
    cases.extend([[-big, 0., big], [-big, -tiny, big], [-big, -big, big, big]])
    for _ in range(250):
        x = [math.ldexp(rng.uniform(-1, 1), rng.randint(-1074, 1023)) for _ in range(4)]
        cases.append(x + [-v for v in x])
    data = ''.join(f'{len(x)} ' + ' '.join(map(str, x))+'\n' for x in cases)
    here = Path(__file__).resolve().parent
    with tempfile.TemporaryDirectory() as tmp:
        exe = Path(tmp)/'probe'
        subprocess.run(['c++', '-std=c++17', '-O2', '-I',
                        here.parents[2]/'univariateML-cpp/include',
                        here/'global_probe.cpp', '-o', exe], check=True)
        got = subprocess.check_output([exe], text=True, input=data).splitlines()
    assert len(got) == len(cases)
    for x, result in zip(cases, got):
        assert int(result) == check(x), x
    assert paired_bound_squared([0,0,1,1]) == 1
    assert paired_bound_squared([0,0,1,3]) == 81
    assert ratio_bound([0, 1, 2, 3]) == 1
    bound = ratio_bound([0, 1, 2, 3+2.**-20])
    assert 1 < bound < 1+F(1, 10**12)
    print(f'Global uniform tests agreed on {len(cases)} samples, {got.count("1")} positive')


if __name__ == '__main__':
    main()
    import mpmath as mp
    from global_bound import log_supremum
    mp.mp.dps = 100
    assert log_supremum([0., 1., 1.]) is None
    for sample in ([0., 0., 1., 3.], [0., 0., 1., 2., 2.], [1., 2., 3.],
                   [-sys.float_info.max, 0., math.ulp(0.), sys.float_info.max],
                   [math.ulp(0.), 2*math.ulp(0.)],
                   [random.Random(i).gauss(0, 1) for i in range(1200)]):
        low, high = log_supremum(sample, grouped=False, witnesses=False)
        exact = -len(sample)*mp.log(mp.mpf(max(sample))-min(sample))
        paired = len(set(sample)) < len(sample)
        bound = paired_bound_squared(sample) if paired else ratio_bound(sample)
        sup_bound = exact+mp.log(mp.mpf(bound.numerator)/bound.denominator)/(2 if paired else 1)
        assert low <= exact and sup_bound <= high
    print('Log likelihood enclosures passed')
