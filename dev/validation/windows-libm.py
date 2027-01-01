"""Check core/libm.hpp against mpmath. Usage: windows-libm.py OUTPUT...

Each OUTPUT is the stdout of windows-libm.cpp, built for the platform to check.
On Linux, cross-compile with a MinGW-w64 UCRT GCC and run under Wine with the
ucrtbase.dll to test beside the program and WINEDLLOVERRIDES=ucrtbase=n; Wine's
own ucrtbase does not have Microsoft's errors. conda-forge has both the compiler
(gxx_impl_win-64) and the runtime versions (ucrt). Errors are relative, in units
of 2^-53, or absolute in denorm_min for subnormal results. lgamma is judged
against max(1, |value|) because the core adds it to other log terms.
"""
import sys
import mpmath as mp
import numpy as np

mp.mp.dps = 50
F = {0: lambda a, b: mp.power(a, b), 1: lambda a, b: mp.exp(a), 2: lambda a, b: mp.loggamma(a)}


def error(kind, value, truth):
    if not np.isfinite(value):
        return np.inf
    unit = max(abs(truth), 1 if kind == 2 else 0) * mp.mpf(2) ** -53
    return float(abs(mp.mpf(float(value)) - truth) / max(unit, mp.mpf(2) ** -1074))


failed = False
for path in sys.argv[1:]:
    rows = np.fromfile(path).reshape(-1, 6)
    for kind, name in enumerate(("pow", "exp", "lgamma")):
        data = rows[rows[:, 0] == kind][::5]
        truth = [F[kind](mp.mpf(float(a)), mp.mpf(float(b))) for a, b in data[:, 1:3]]
        worst = [max(error(kind, v, t) for v, t in zip(data[:, c], truth)) for c in (3, 4, 5)]
        lost = [int(sum(v == 0 and t > mp.mpf(2) ** -1075 for v, t in zip(data[:, c], truth))) for c in (3, 4)]
        bad = worst[1] > 4 or worst[2] > 4 or lost[1]
        failed |= bool(bad)
        print(f"{path} {name:6s} std {worst[0]:.3g} core {worst[1]:.3g} core, long double {worst[2]:.3g}"
              f" flushed to zero: std {lost[0]} core {lost[1]}{'  FAIL' if bad else ''}")
sys.exit(failed)
