"""Replay both joint count fits and compare the native and numerical candidates."""
import argparse
from collections import Counter
from unittest.mock import patch

import count_nb
import count_fit
from hashlib import sha256
import json
import math
from pathlib import Path
from statistics import median
import subprocess
from time import perf_counter_ns

from count_control import reference
from count_fit import fit, verify
from count_samples import classify, samples
from verifier import bits, decode


def measure(fn):
    expected = fn()
    times = []
    for _ in range(21):
        start = perf_counter_ns()
        actual = fn()
        times.append(perf_counter_ns()-start)
        if actual != expected:
            raise AssertionError("unstable result")
    return expected, [int(median(times)), sorted(times)[19]]


def work(family, xs, seed):
    # Instrument a separate, untimed run. Count profile evaluations,
    # including replay, and the finest log grid attempted.
    with patch("count_fit.shape_sign", wraps=count_fit.shape_sign) as pig, \
         patch("count_nb._harmonic", wraps=count_nb._harmonic) as nb, \
         patch("count_nb._log_bounds", wraps=count_nb._log_bounds) as logs:
        fit(family, xs, seed)
        return dict(scores=pig.call_count + nb.call_count,
                    log_bits=max((c.args[1] for c in logs.call_args_list), default=0),
                    log_retries=logs.call_count - nb.call_count)


def run(exe):
    cases = [(name, family, xs) for name, xs in samples() for family in ("pig", "nbinom")]
    lines = [" ".join(map(str, (family, len(xs), *xs))) for _, family, xs in cases]
    output = subprocess.check_output([exe], input="\n".join(lines)+"\n", text=True)
    for (name, family, xs), line, raw in zip(cases, lines, output.splitlines(), strict=True):
        status, first, second, med, tail = raw.split()
        regime = classify(xs)
        (result, pair), elapsed = measure(lambda: fit(family, xs))
        row = dict(name=name, family=family, n=len(xs), maximum=max(xs),
                   input_sha256=sha256(line.encode()).hexdigest(), regime=regime,
                   result=result, native=status, native_ns=[int(med), int(tail)], fit_ns=elapsed)
        if regime != "finite":
            if result != regime or pair is not None or status != regime:
                raise AssertionError(row)
            yield row
            continue
        start = perf_counter_ns()
        control = reference(family, xs)
        row["control_ns"] = perf_counter_ns()-start
        row["control"] = list(map(bits, control))
        if status == "ok":
            native = decode(first), decode(second)
            verdict, cost = measure(lambda: verify(family, xs, native))
            row.update(native_words=[first, second], native_verdict=verdict, native_verify_ns=cost)
            seeded, cost = measure(lambda: fit(family, xs, native))
            if seeded != (result, pair):
                raise AssertionError((row, seeded))
            row.update(seeded_ns=cost, seeded_work=work(family, xs, native))
            if verdict == "certified" and native != control:
                raise AssertionError(row)
        if name == "max_257":
            if result != "inconclusive" or pair is not None:
                raise AssertionError(row)
            yield row
            continue
        if result != "certified" or pair != control:
            raise AssertionError(row)
        verdict, cost = measure(lambda: verify(family, xs, pair))
        if verdict != "certified":
            raise AssertionError(row)
        row.update(words=list(map(bits, pair)), verify_ns=cost, work=work(family, xs, None))
        for i in range(2):
            for direction in (0., math.inf):
                bad = list(pair)
                bad[i] = math.nextafter(bad[i], direction)
                if verify(family, xs, tuple(bad)) != "excluded":
                    raise AssertionError((row, bad))
        yield row


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    rows = list(run(args.baseline.resolve()))
    print(Counter(row["result"] for row in rows))
    print(Counter((row["family"], row["native_verdict"]) for row in rows if "native_verdict" in row))
    if args.output:
        args.output.write_text("".join(json.dumps(row, sort_keys=True)+"\n" for row in rows))
