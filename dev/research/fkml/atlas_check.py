"""Cross-check the two mixed-limit spreads in atlas.html with Node and mpmath.

Run python3 dev/research/fkml/atlas_check.py from the repository root.
The reference integrates over the two halves of the probability interval
using the original scores, with no truncation of either tail.
"""
import json
from pathlib import Path
import subprocess

import mpmath as mp


def reference(t, r):
    """Integrate the two squared tangent scores together, then invert."""
    def squared(p, q):
        left, right = p ** (t - 1), q ** (r - 1)
        jac = left + right
        loc = ((1 - r) * right / q - (1 - t) * left / p) / jac**2
        quantile = (p**t - 1) / t - ((q**r - 1) / r if r else mp.log(q))
        scale = quantile * loc - 1
        velocity = (1 - p**t) / t**2 + p**t * mp.log(p) / t
        shape = velocity * loc - left * mp.log(p) / jac
        return (shape - loc / t**2)**2 + 1j * (shape + scale / t)**2

    # Remove the integrable q^(-2r) singularity as r approaches 1/2.
    power = 1 / (1 - 2 * r) if r > 0 else 1

    def integrand(u):
        p, q = u / 2, u**power / 2
        return squared(p, 1 - p) / 2 + squared(1 - q, q) * (power * q / u)

    info = mp.quad(integrand, [0, 1])
    return 1 / mp.sqrt(info.real), 1 / mp.sqrt(info.imag)


def check():
    html = Path(__file__).with_name("atlas.html").read_text()
    js = html[html.index("function fastShapeSD("):html.index("function mixedLaws(")]
    pairs = [(t, r) for t in (0.51, 0.8, 0.99)
             for r in (-1, -0.2, 0, 0.2, 0.21, 0.4, 0.49)]
    js += f"console.log(JSON.stringify({json.dumps(pairs)}.map(([t,r])=>fastShapeSD(t,r))))"
    actual = json.loads(subprocess.check_output(["node", "-e", js], text=True))
    with mp.workdps(40):
        for (t, r), values in zip(pairs, actual, strict=True):
            expected = reference(mp.mpf(str(t)), mp.mpf(str(r)))
            for value, target in zip(values, expected, strict=True):
                assert abs(value - target) < 1e-8, (t, r, value, target)
    print(f"Checked both fast-shape spreads for {len(pairs)} mixed shape pairs.")


if __name__ == "__main__":
    check()
