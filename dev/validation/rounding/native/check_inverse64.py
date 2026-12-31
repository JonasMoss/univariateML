"""Compare inverse64 with Fraction and recheck native results in Lean."""
import argparse
from collections import Counter
import json
import math
from pathlib import Path
import random
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from exact import verify
from verifier import bits, decode


def cases():
    tiny, last = math.ulp(0.), sys.float_info.max
    for key in ("invexp", "joint", "mean", "shape"):
        h = 1. if key in ("mean", "shape") else 0.
        for xs in ([1.], [1., 1.], [1., 2., 4.], [tiny, 3*tiny], [tiny, last],
                   [last, math.nextafter(last, 0.)], [1., math.nextafter(1., 2.)],
                   [tiny, 2*tiny], [2*tiny, 3*tiny], [last]):
            yield "edge", key, h, xs
        for xs in ([], [0.], [-0.], [1., -1.], [math.nan], [math.inf]):
            yield "invalid", key, h, xs
        if h:
            for v in (0., -1., math.nan, math.inf):
                yield "invalid", key, v, [1.]
            for v in (tiny, last):
                for xs in ([v], [1.], [tiny, last], [math.nextafter(v, 1.)]):
                    yield "hold", key, v, xs
    rng = random.Random(9011)
    for n in (1, 2, 5, 17):
        for _ in range(6):
            xs = [math.ldexp(rng.uniform(.5, 1.), rng.randint(-1073, 1024)) for _ in range(n)]
            for key in ("invexp", "joint", "mean", "shape"):
                yield "wide", key, xs[-1] if key in ("mean", "shape") else 0., xs
    for n in (8, 65, 256):
        xs = [rng.uniform(1., 2.) for _ in range(n)]
        for key in ("invexp", "joint", "mean", "shape"):
            yield "ordinary", key, .75 if key in ("mean", "shape") else 0., xs


def check(exe):
    items = list(cases())
    lines = [" ".join((key, bits(h), *map(bits, xs))) for _, key, h, xs in items]
    # Validation takes precedence over the cap.
    big = "joint 0" + (" " + bits(1.))*4097
    lines += [big, big+" 0"]
    output = subprocess.check_output([exe], text=True, input="\n".join(lines)+"\n").splitlines()
    if output[-2:] != ["inconclusive 0", "invalid_input 0"]:
        raise AssertionError(output[-2:])
    for (group, key, h, xs), line in zip(items, output[:-2], strict=True):
        family = "invexp" if key == "invexp" else "invgauss"
        held = {key: h} if key in ("mean", "shape") else {}
        ref = verify(xs, family, held=held)
        expected = ref.get("decision", ref["outcome"])
        domain = ref.get("candidate_in_domain", False)
        names = ("scale",) if key == "invexp" else ("mean", "shape")
        target = []
        if expected == "certified":
            target = [bits(h) if k in held else ref["coefficients"][k]["candidate"] for k in names]
        status, valid, *words = line.split()
        if (status, valid, words) != (expected, str(int(domain)), target):
            raise AssertionError((key, xs, h, line, ref))
        yield dict(group=group, mode=key, inputs=list(map(bits, xs)), held=ref["held"],
                   status=status, words=words, in_domain=domain)


def guards(rows):
    yield "import UnivariateML.Family.InverseCheck"
    yield "open UnivariateML.InverseCheck"
    yield "set_option maxRecDepth 4096"
    for j, r in enumerate(rows):
        if r["status"] == "invalid_input":
            continue
        key = r["mode"]
        xs = [int(w, 16) for w in r["inputs"]]
        sample = f"x{j}"
        vector = "fun i => #[" + ", ".join(map(str, xs)) + "][i.val]'i.isLt"
        yield f"private def {sample} : Fin {len(xs)} → ℕ := {vector}"
        name = dict(invexp="InvExp", joint="Joint", mean="HeldMean", shape="HeldShape")[key]
        if r["status"] == "unbounded":
            m = int(r["held"]["mean"], 16) if key == "mean" else xs[0]
            yield f"#guard decide (Constant {sample} {m})"
            yield f"#guard !decide (Constant {sample} {m ^ 1})"
            continue
        if r["status"] == "out_of_range":
            # No coefficients returned on overflow. Supply the mean only as a witness.
            m = r["held"].get("mean")
            if m is None:
                ref = verify(map(decode, r["inputs"]), "invgauss")
                m = ref["coefficients"]["mean"]["candidate"]
            words = [int(m, 16), int(bits(math.inf), 16)]
        else:
            words = [int(w, 16) for w in r["words"]]
        yield f"#guard decide ({name} {sample} {' '.join(map(str, words))})"
        for i in range(len(words)):
            if (i == 0 and key == "mean") or (i == 1 and key == "shape"):
                continue
            wrong = words.copy()
            wrong[i] = words[i]-1 if words[i] == int(bits(math.inf), 16) else words[i] ^ 1
            yield f"#guard !decide ({name} {sample} {' '.join(map(str, wrong))})"


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("exe", type=Path)
    parser.add_argument("--lean", action="store_true")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    rows = list(check(args.exe.resolve()))
    print(len(rows), Counter(r["status"] for r in rows))
    if args.output:
        args.output.write_text("".join(json.dumps(r, sort_keys=True)+"\n" for r in rows))
    if args.lean:
        source = "\n".join(guards(rows))+"\n"
        subprocess.run(["lean", "--stdin"], text=True, input=source, check=True,
                       cwd=HERE.parents[2]/"lean")
        print("Lean:", source.count("#guard decide"), "accepted,",
              source.count("#guard !decide"), "rejected")
