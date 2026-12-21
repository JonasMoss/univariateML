"""Replay changed probe records and a third set of ordinary inputs."""
import argparse
import csv
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from campaign_joint import FAMILIES, cases
from check_improvements import SCALAR, SEEDS, arb_control, produce, verify

FRESH = 9029


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fixed", type=Path)
    parser.add_argument("adaptive", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=4)
    args = parser.parse_args()
    previous = set()
    samples = []
    for seed in (*SEEDS, FRESH):
        batch = list(cases(64, seed))
        ordinary = {r for s, r in batch if s == "ordinary"}
        if previous & ordinary or len(ordinary) != len(FAMILIES) * 64:
            raise AssertionError("ordinary samples overlap or are incomplete")
        previous.update(ordinary)
        samples.extend((seed, s, r) for s, r in batch if
                       (s == "ordinary" if seed == FRESH else s != "boundary" and r.family in SCALAR))

    # Distribute large samples over workers. Keep the input order identical
    # for both producers and bind every response to its original request.
    samples.sort(key=lambda x: len(x[2].words), reverse=True)
    chunks = [samples[i::args.jobs] for i in range(args.jobs)]
    samples = [row for chunk in chunks for row in chunk]

    def proposals(exe):
        def run(chunk):
            return produce(exe, [(seed, r) for seed, _, r in chunk])
        with ThreadPoolExecutor(args.jobs) as pool:
            return [row for part in pool.map(run, chunks) for row in part]

    before, after = proposals(args.fixed), proposals(args.adaptive)
    pairs, trials = [], []
    counts = defaultdict(Counter)
    for (seed, s, req), (a, old), (b, new) in zip(samples, before, after, strict=True):
        if (a.status, a.first, a.second) != (b.status, b.first, b.second):
            raise AssertionError(("status or word changed", req))
        c = counts[seed, s, req.family]
        c["requests"] += 1
        if old != new:
            c["changed"] += 1
        if seed == FRESH or old != new:
            if old is None:
                c["deferred"] += 1
                continue
            pairs.extend((old, new))
            trials.append((c, old, new))
    fresh = [(i, seed, r) for i, (seed, _, r) in enumerate(samples) if seed == FRESH]
    arb_control([(seed, r) for _, seed, r in fresh], [after[i] for i, _, _ in fresh], "ordinary")
    verdicts = verify(pairs, args.jobs)
    for c, old, new in trials:
        c["replayed"] += 1
        c["before"] += verdicts[old]
        c["after"] += verdicts[new]
        c["lost"] += verdicts[old] and not verdicts[new]
    fields = ("requests", "changed", "replayed", "deferred", "before", "after", "lost")
    with args.output.open("w", newline="") as sink:
        writer = csv.writer(sink, lineterminator="\n")
        writer.writerow(["seed", "stratum", "family", *fields])
        for key, c in sorted(counts.items()):
            writer.writerow([*key, *[c[f] for f in fields]])
    if any(c["lost"] for c in counts.values()):
        raise AssertionError("previously accepted record lost")


if __name__ == "__main__":
    main()
