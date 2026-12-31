"""Replay the Q = 0 Prentice model as a lognormal in the same coordinates."""
import subprocess

from mpmath import mp

from check_logtransform64 import HERE, PARAMETERS, bits, guards


def _log_bounds(xs, precision):
    # Lean verifies these proposals against the original binary64 words.
    with mp.workprec(precision + 64):
        for x in xs:
            if x == 1:
                yield from (0, 0)
            else:
                k = int(mp.floor(mp.log(x) * (1 << precision)))
                yield from (k - 2, k + 3)


def _lognormal_rows(rows, lines):
    params = PARAMETERS["lnorm"]
    held_name = {"mu": params[0], "sigma": params[1]}
    for (op, q, h, xs), line in zip(rows, lines, strict=True):
        if q != 0:
            continue
        status, _, *free = line.split()
        if status in ("invalid", "deferred"):
            continue
        if status not in ("certified", "unbounded"):
            raise ValueError(f"unsupported lognormal result: {line}")
        held = {} if op == "joint" else {held_name[op]: bits(h)}
        row = dict(family="lnorm", inputs=list(map(bits, xs)), held=held, status=status)
        if status == "certified":
            words = dict(zip((k for k in params if k not in held),
                             (bits(float.fromhex(w)) for w in free), strict=True))
            words.update(held)
            precision = 128
            row.update(words=[words[k] for k in params], precision=precision,
                       logs=list(_log_bounds(xs, precision)))
        yield row


def replay_zero(rows, lines):
    # The shared guards also flip each free word and corrupt the log bounds.
    source = "\n".join(guards(_lognormal_rows(rows, lines))) + "\n"
    subprocess.run(["lean", "--stdin"], input=source, text=True, check=True,
                   cwd=HERE.parents[2] / "lean")
    print("Lean Q=0:", source.count("#guard decide"), "accepted,",
          source.count("#guard !decide"), "rejected")
