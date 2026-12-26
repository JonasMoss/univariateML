"""Compare fixed beta transformations with Arb and check the corners in Lean."""
import argparse
from collections import Counter
from fractions import Fraction as Q
import json
import math
from pathlib import Path
import subprocess

from check_gamma64 import HERE, bits, box, decode, log_box, mp, number, vector, verify
from check_beta_transfers import MODELS, masks, cases as reference_cases
from verifier import cell


def cases():
    for family, (base, a, b) in MODELS.items():
        yield "adjacent", family, [1., math.nextafter(1., 2.)], base
        for held in masks(family):
            yield "basic", family, [1., 2., 4.], held
            yield "constant", family, [2., 2.], held
        for xs in ([], [math.inf], [math.nan], [base.get("min", 0.)]):
            yield "invalid", family, xs, base
        for key in (*base, a, b):
            bad = math.inf if key in ("min", "max") else -0.
            yield "invalid", family, [1., 2.], {**base, key: bad}
        if family in ("genbeta", "nsbeta"):
            yield "invalid", family, [1., 8.], base
    yield "invalid", "nsbeta", [1.], dict(min=3., max=2.)
    yield "signed", "nsbeta", [-4., -3.], dict(min=-6., max=-1.)
    yield "signed", "fpareto", [-1., 0., 1.], dict(min=-2., scale=1., shape2=2.)


def campaign():
    for group, family, xs, held, _ in reference_cases():
        yield group, family, xs, held


def params(family, held, zero):
    power = "shape3" if family == "genbeta" else "shape2" if family in ("gb2", "fpareto") else None
    return [held.get(k, zero) for k in ("min", "max", "scale", power)]


def request(family, xs, held):
    _, a, b = MODELS[family]
    key = next((k for k in (a, b) if k in held), "joint")
    return " ".join([family, key, bits(held.get(key, 0.)), *map(bits, params(family, held, 0.)),
                     *map(bits, xs)])


def check(exe, stress=False):
    items = list(campaign() if stress else cases())
    lines = [request(f, xs, h) for _, f, xs, h in items]
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (group, family, xs, held), line in zip(items, output.splitlines(), strict=True):
        status, a, b, domain, l, v, h, w = line.split()
        ref = verify(xs, family, held=held)
        expected = ref.get("decision", ref["outcome"])
        words = ["-", "-"]
        shapes = MODELS[family][1:]
        if expected == "certified":
            words = [bits(held[k]) if k in held else ref["coefficients"][k]["candidate"]
                     for k in shapes]
        valid = expected == "certified" and ref["candidate_in_domain"]
        if (status, [a, b], domain) != (expected, words, str(int(valid))):
            raise AssertionError((group, family, xs, held, line, ref))
        if status == "certified":
            for key, word, lo, hi in zip(shapes, words, (Q(l), Q(v)), (Q(h), Q(w))):
                if not 0 < lo <= hi or cell(decode(word)).decide(lo, hi) != "certified":
                    raise AssertionError((key, line))
                if key in held and not lo == hi == Q(held[key]):
                    raise AssertionError((key, held[key], line))
        elif any(map(Q, (l, v, h, w))):
            raise AssertionError(line)
        yield dict(group=group, family=family, inputs=list(map(bits, xs)), status=status,
                   held={k: bits(y) for k, y in held.items()}, words=words, rectangle=[l, v, h, w])


def logs(family, x, held, prec):
    lower, upper, scale, power = params(family, held, Q(0))
    r = w = (0, 0)
    if family == "nsbeta":
        lo = hi = (x-lower)/(upper-lower)
    elif family == "betapr":
        lo = hi = x/(x+scale)
    else:
        y = (x-lower)/scale
        r = log_box(y, y, prec+44)
        grid = 1 << (prec+24)
        w = Q(int(mp.floor(mp.exp(number(power*r[0]))*grid))-1, grid), Q(
            int(mp.ceil(mp.exp(number(power*r[1]))*grid))+1, grid)
        # Bound both endpoint images so that all propagated uncertainty
        # enters the log witnesses. Lean checks the inequalities afresh.
        if family == "genbeta":
            lo, hi = w
        else:
            lo, hi = (t/(1+t) for t in w)
    u, v = log_box(lo, hi, prec), log_box(1-hi, 1-lo, prec)
    return f"⟨{box(r)},{box(w)},{box(u)},{box(v)}⟩"


def corner(a, b, prec):
    def shifted(t):
        return box(log_box(t+256, t+256, max(prec, 112)))
    return f"⟨{a},{b},{shifted(a)},{shifted(b)},{shifted(a+b)}⟩"


def guards(rows):
    yield "import UnivariateML.Family.BetaTransferCheck"
    yield "open UnivariateML.Beta.Transfer"
    for i, r in enumerate(rows):
        if r["status"] == "invalid_input":
            continue
        family, held = r["family"], r["held"]
        n = len(r["inputs"])
        xs = vector(int(w, 16) for w in r["inputs"])
        spec = ",".join(str(int(w, 16)) for w in params(family, held, "0"))
        yield f"private def s{i} : Spec := ⟨.{family},{spec}⟩"
        yield f"private def x{i} : Fin {n} → ℕ := {xs}"
        values = {k: Q(decode(w)) for k, w in held.items()}
        # Direct log bounds avoid the fixed precision of range reduction.
        large = max(map(Q, r["rectangle"])) > 2**20
        prec, budget = (240, "84 72") if large else (96, "16 48")
        with mp.workprec(384):
            zs = vector(logs(family, Q(decode(x)), values, prec) for x in r["inputs"])
            yield f"private def z{i} : Fin {n} → LogWitness := {zs}"
            if r["status"] == "unbounded":
                yield f"#guard decide (Constant s{i} 16 48 x{i} z{i})"
                yield f"#guard !decide (Constant s{i} 16 48 (fun _ : Fin {n} => 9218868437227405312) z{i})"
                continue
            l, v, h, w = map(Q, r["rectangle"])
            yield f"private def w{i} : Witness {n} := ⟨z{i},{corner(l,v,prec)},{corner(h,w,prec)}⟩"
        holds = " ".join(str(k in held).lower() for k in MODELS[family][1:])
        a, b = (int(w, 16) for w in r["words"])
        pred = f"Accept s{i} {holds} {budget} 256 x{i}"
        yield f"#guard decide ({pred} w{i} {a} {b})"
        field = "max" if family == "nsbeta" else "scale"
        bad = f"({{s{i} with {field} := 9218868437227405312}})"
        yield f"#guard !decide (Accept {bad} {holds} {budget} 256 x{i} w{i} {a} {b})"
        yield f"#guard !decide ({pred} w{i} {a ^ 1} {b})"
        yield f"#guard !decide ({pred} w{i} {a} {b ^ 1})"
        yield f"#guard !decide ({pred} ({{w{i} with hi := w{i}.lo}}) {a} {b})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--campaign", action="store_true")
    args = parser.parse_args()
    rows = list(check(args.exe.resolve(), args.campaign))
    print(len(rows), Counter(r["status"] for r in rows))
    if args.lean:
        source = "\n".join(guards(rows))+"\n"
        subprocess.run(["lean", "--stdin"], text=True, input=source, check=True,
                       cwd=HERE.parents[2]/"lean")
        print("Lean:", source.count("#guard decide"), "accepted,",
              source.count("#guard !decide"), "rejected")
    if args.output:
        args.output.write_text("".join(json.dumps(r, sort_keys=True)+"\n" for r in rows))
