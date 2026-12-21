"""Compare the native rounding gate to exact binary64 cells over all exponents."""
import math
import random
import subprocess
import sys
from fractions import Fraction as Q
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import cell


def cases():
    tiny = math.ulp(0.)
    for v in (0., -0., tiny, -tiny, 2*tiny, -2*tiny, sys.float_info.max, -sys.float_info.max):
        for lo in (-tiny, 0., tiny):
            for radius in (0., tiny):
                yield v,lo,radius
    rng = random.Random(91)
    for exponent in range(-1074,1024):
        base = math.ldexp(1.,exponent)
        for value in (base,math.nextafter(base,math.inf),rng.uniform(1.,1.999)*base):
            v = rng.choice((-value,value))
            yield v,0.,0.
            for boundary in (cell(v).lower, cell(v).upper):
                cut = float(boundary-Q(v))
                for offset in (cut, math.nextafter(cut,-math.inf),math.nextafter(cut,math.inf)):
                    yield v,offset,0.
                # An arbitrarily small radius can cross a midpoint even
                # when adding it to the offset rounds back to the offset.
                yield v,cut,tiny
                yield v,cut/2,abs(cut/2)
                yield v,cut/2,math.nextafter(abs(cut/2),math.inf)


def check(exe):
    rows = list(cases())
    payload = "".join(f"{v.hex()} {lo.hex()} {radius.hex()}\n" for v,lo,radius in rows)
    result = subprocess.run([exe], input=payload, text=True, stdout=subprocess.PIPE, check=True)
    count = 0
    for (v,lo,radius), answer in zip(rows,result.stdout.splitlines(),strict=True):
        center = Q(v)+Q(lo)
        expected = cell(v).decide(center-Q(radius),center+Q(radius)) == "certified"
        if answer != str(int(expected)):
            raise AssertionError((v.hex(),lo.hex(),radius.hex(),answer,expected))
        count += expected
    print(len(rows), "exact comparisons,", count, "accepted")


if __name__ == "__main__":
    check(sys.argv[1] if len(sys.argv)>1 else "/tmp/cert64")
