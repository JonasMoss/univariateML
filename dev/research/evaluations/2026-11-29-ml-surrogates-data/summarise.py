import json, sys
import numpy as np
res = json.load(open(sys.argv[1]))
cells = sorted({(r["c_true"], r["n"]) for r in res})
print(f"{'c':>4} {'n':>4} {'method':>5} {'bdry%':>6} {'esc%':>5} {"c=1%":>5} | {'med|loc|':>9} {'med c':>7} {'IQR c':>13} {'med lam':>8} {'x1 med':>8}")
for c, n in cells:
    rs = [r for r in res if r["c_true"] == c and r["n"] == n]
    x1 = np.median([r["x1"] for r in rs])
    for m in ("trim", "mps", "ml"):
        f = [r[m] for r in rs]
        div = [False]*len(f); at1 = [q.get("at_c1", False) for q in f]
        ok = [q for q, d in zip(f, div) if not d]
        loc = np.array([abs(q["loc"]) for q in ok]); cc = np.array([q["c"] for q in ok]); lam = np.array([q["lam"] for q in ok])
        print(f"{c:4.1f} {n:4d} {m:>5} {100*np.mean([q['boundary'] for q in f]):6.0f} {100*np.mean([q['escape'] for q in f]):5.0f} {100*np.mean(at1):5.0f} | "
              f"{np.median(loc) if len(ok) else np.nan:9.4f} {np.median(cc) if len(ok) else np.nan:7.3f} "
              f"[{np.quantile(cc,.25) if len(ok) else np.nan:5.2f},{np.quantile(cc,.75) if len(ok) else np.nan:5.2f}] {np.median(lam) if len(ok) else np.nan:8.3f} {x1:8.4f}")
    print()
