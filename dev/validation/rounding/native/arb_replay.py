"""Translate untrusted C++ dyadic proposals to Generic.ArbReplay inputs."""
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path
import subprocess


def rat(x):
    return f"({Fraction(x)} : ℚ)"


def interval(lo, hi, exponent):
    if abs(exponent) > 4096:
        raise ValueError("dyadic witness exceeds replay budget")
    unit = Fraction(2)**exponent
    return f"⟨{rat(lo*unit)}, {rat(hi*unit)}⟩"


@dataclass(frozen=True)
class ExpBall:
    pieces: int
    terms: int
    base: str
    value: str

    def lean(self):
        return f"⟨{self.pieces}, {self.terms}, {self.base}, {self.value}⟩"


def exponential_balls(line, count):
    fields = list(map(int, line.split()))
    if len(fields) != 8*count:
        raise ValueError("wrong number of exponential witness fields")
    balls = []
    for i in range(0, len(fields), 8):
        m, n, *ends = fields[i:i+8]
        if not (0 <= m <= 1025 and (0 <= n <= 64 or (m == 0 and n == 4096))):
            raise ValueError("reduction exceeds replay budget")
        base = interval(*ends[:3])
        value = interval(*ends[3:])
        balls.append(ExpBall(m, n, base, value))
    return balls


def replay(module, namespace, checks):
    src = "\n".join([f"import {module}", f"open {namespace}", *checks])+"\n"
    subprocess.run(["lean", "--stdin"], input=src, text=True, check=True,
                   cwd=Path(__file__).resolve().parents[3]/"lean")
    print("Lean:", src.count("#guard decide"), "accepted,", src.count("#guard !"), "rejected")


def power_ball(line):
    fields = line.split()
    value = interval(*map(int, fields[:3]))
    a, b, c, d = exponential_balls(" ".join(fields[3:]), 4)
    log = f"⟨{value},{a.lean()},{b.lean()}⟩"
    return log, f"⟨{log},{c.lean()},{d.lean()}⟩"
