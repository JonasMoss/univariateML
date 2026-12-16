"""Check two paralogistic profile minima in one gap. Requires mpmath.

These numerical checks illustrate the proof for sufficiently small epsilon.
The three roots solve both original likelihood equations in log coordinates.
"""
from mpmath import mp


def example(eps):
    b, c = mp.mpf(51)/440, mp.mpf(1521)/440

    def limit(t):
        return mp.log(t) + b/t + c/(1+t) - mp.mpf('1.8427')

    a0 = eps/(1-eps)
    w2 = eps**2*c/4
    w1 = (eps-w2/2)*(1+eps*b/4)
    w3 = 1-w1-w2
    weights = [w1, w2, w3]
    low = mp.log(eps*b/4)
    high = (2+w1*low-eps*limit(1))/(2*a0*w3)

    def profile_point(t):
        x = mp.log(t)

        def logits(ratio):
            return [ratio*low-x, -x, ratio*high-x]

        def residual(ratio):
            a = ratio*a0
            return mp.fdot(weights, [mp.sigmoid(-z) for z in logits(ratio)]) - a/(1+a)

        ratio = mp.findroot(residual, 1)
        a = ratio*a0
        z = logits(ratio)
        p = [mp.sigmoid(v) for v in z]
        q = [v*(1-v) for v in p]
        h = [max(0, v)+mp.log1p(mp.exp(-abs(v))) for v in z]
        score = 2-a*mp.fdot(weights, h)+mp.fdot(weights, z)-(1+a)*mp.fdot(
            weights, [v*r for v, r in zip(z, p)])
        # Schur complement in (a, intercept), multiplied by a^2.
        y = [low, 0, high]
        aa = -2-2*a*ratio*mp.fdot(weights, [v*r for v, r in zip(y, p)]) - (
            1+a)*ratio**2*mp.fdot(weights, [v*v*r for v, r in zip(y, q)])
        ab = -a*mp.fdot(weights, p)-(1+a)*ratio*mp.fdot(
            weights, [v*r for v, r in zip(y, q)])
        bb = -(1+a)*mp.fdot(weights, q)
        return score/eps, ratio, aa-ab**2/bb, z

    tests = [mp.mpf(3)/10, mp.mpf(1)/2, mp.mpf(17)/22, mp.one]
    scores = [profile_point(t)[0] for t in tests]
    print('epsilon', eps, 'scaled scores', mp.nstr(scores, 9))
    last_ratio = 0
    for i, (left, right) in enumerate(zip(tests, tests[1:])):
        assert scores[i]*scores[i+1] < 0
        root = mp.findroot(lambda t: profile_point(t)[0], (left, right), solver='anderson')
        score, ratio, curvature, z = profile_point(root)
        assert left < root < right and last_ratio < ratio
        assert z[0] < 0 < z[1] < z[2] and abs(score) < mp.mpf('1e-40')
        assert (-1)**i * curvature > 0
        print('  t, shape ratio, scaled curvature', mp.nstr([root, ratio, curvature], 14))
        last_ratio = ratio


if __name__ == '__main__':
    mp.dps = 65
    for n in (6, 8, 10):
        example(mp.mpf(10)**-n)
