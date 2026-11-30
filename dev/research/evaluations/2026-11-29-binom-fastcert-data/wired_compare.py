"""Compare the wired fitter's outputs with the stored references (TASK-599).

Reads, in this folder: stress-wired-{native,double}.txt against stress-truth.txt,
bench-wired-* against the certified sizes in bench-native.txt, and limits-wired-*.
"""
from pathlib import Path

here = Path(__file__).resolve().parent


def table(name):
    return {l.split()[0]: l.split() for l in (here / name).read_text().splitlines() if l.strip()}


truth = {k: int(v[1]) for k, v in table("stress-truth.txt").items()}
bench_ref = {k: int(v[6]) for k, v in table("bench-native.txt").items()}
for mode in ("native", "double"):
    stress = table(f"stress-wired-{mode}.txt")
    assert stress.keys() == truth.keys()
    wrong = [k for k, v in stress.items() if int(float(v[2])) != truth[k]]
    cert = sum(v[3] == "1" and v[4] == "1" for v in stress.values())
    fast = sum(v[5] == "1" for v in stress.values())
    fast_wrong = [k for k, v in stress.items() if v[5] == "1" and int(v[6]) != truth[k]]
    units = max(int(v[12]) for v in stress.values())
    print(f"stress {mode}: {len(stress)} fits, size==reference {len(stress)-len(wrong)}, "
          f"certified singletons {cert}, Taylor complete {fast} (wrong {len(fast_wrong)}), "
          f"max units {units}, mismatches {wrong[:5]}")
    bench = table(f"bench-wired-{mode}.txt")
    bwrong = [k for k, v in bench.items() if int(float(v[3])) != bench_ref[k] or v[6] != str(bench_ref[k])]
    bcert = sum(v[4] == "1" for v in bench.values())
    print(f"bench {mode}: {len(bench)} fits, fitted and Taylor size == stored certified size "
          f"{len(bench)-len(bwrong)}, fitted certified {bcert}, "
          f"units {min(int(v[12]) for v in bench.values())}-{max(int(v[12]) for v in bench.values())}, "
          f"max models {max(int(v[7]) for v in bench.values())}, mismatches {bwrong}")
    print(f"limits {mode}:", "; ".join(" ".join(v) for v in table(f"limits-wired-{mode}.txt").values()))
