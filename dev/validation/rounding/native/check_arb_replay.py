"""Exercise the shared exponential certificate independently of a score."""
from dataclasses import replace
import math
from pathlib import Path
import subprocess
import sys

from arb_replay import exponential_balls, rat, replay

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from verifier import bits


def check(exe):
    # The test driver's exp mode computes exp(-b*x), including for signed x.
    xs = [0., math.ulp(0.), -math.ulp(0.), 1., -1., 1.125, -8.25, 709.,
          -709., 1024., math.nextafter(1024., math.inf), sys.float_info.max]
    query = " ".join(["exp",bits(1.),*map(bits,xs)])+"\n"
    line = subprocess.check_output([exe],input=query,text=True)
    checks = []
    for x,ball in zip(xs,exponential_balls(line,len(xs)),strict=True):
        def valid(proposal):
            return f"ExpBall.Valid {proposal.lean()} {rat(-x)}"
        checks.append(f"#guard decide ({valid(ball)})")
        bad = [replace(ball,value="⟨0,0⟩")]
        if ball.pieces:
            bad.extend([replace(ball,terms=0), replace(ball,base="⟨0,0⟩")])
        else:
            bad.append(replace(ball,pieces=1))
        for proposal in bad:
            checks.append(f"#guard !decide ({valid(proposal)})")
    replay("UnivariateML.Generic.ArbReplay","UnivariateML.Generic.ArbReplay",checks)


if __name__ == "__main__":
    check(Path(sys.argv[1]).resolve())
