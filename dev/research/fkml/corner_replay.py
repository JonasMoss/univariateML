"""Independent high-precision differentiation of the corner likelihood."""
import subprocess
import mpmath as mp


@mp.workdps(75)
def replay(exe):
    cases = []
    for k in range(12, 21):
        for tied in (True, False):
            y = [0 if tied else i*2.**-21 for i in range(k)] + [1.]
            y += [2**40 if tied else 2**40+i**2 for i in range(k)]
            for sign in (-1, 1):
                cases.append((sign, [sign*(v+0.125)*2.**(k-16) for v in y[::-1]]))
    for k in (10, 11, 12, 20, 21, 25, 32):
        for tied in (True, False):
            y = [0 if tied else i*2.**-14 for i in range(k)] + [1.]
            y += [2.**(k+6 if tied else 7+i) for i in range(k)]
            for sign in (-1, 1):
                cases.append((sign, [sign*v for v in y]))
    data = ''.join(f'{len(x)} ' + ' '.join(map(str, x))+'\n' for _, x in cases)
    rows = subprocess.check_output([exe], input=data, text=True).splitlines()
    assert len(rows) == len(cases)
    worst = mp.mpf(0)
    for (sign, x), row in zip(cases, rows):
        status, *args = row.split()
        assert status == 'certified', row
        m, s, a, b, ll, calls = map(float, args)
        assert (a, b, calls) == (sign, -sign, 59)
        y = sorted(sign*mp.mpf(v) for v in x)
        unit = y[len(y)//2]-y[0]

        def loglik(scale, origin=y[0]):
            # Evaluate the log likelihood using a separate expression
            # for the density, (1-z/sqrt(z^2+4))/(2*scale).
            z = [(v-origin)/scale for v in y]
            return sum(mp.log((1-t/mp.sqrt(t*t+4))/(2*scale)) for t in z)

        root = mp.findroot(lambda t: mp.diff(loglik, t), (.55*unit, .7*unit))
        assert abs(s-root) < root*mp.mpf('1e-13')
        assert abs(sign*m-y[0]-root) < root*mp.mpf('1e-13')
        assert sign*mp.mpf(m)-s <= y[0]
        worst = max(worst, abs(ll-loglik(root)), abs(ll-loglik(mp.mpf(s), sign*mp.mpf(m)-s)))
    assert worst < mp.mpf('9e-11')
    print(f'{len(rows)} corner fits replayed at 75 digits, maximum log error {float(worst):.3g}')
