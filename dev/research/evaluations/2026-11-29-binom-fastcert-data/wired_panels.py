"""Summarize the review's reference comparison for the Taylor certificate (cert)
and the wired fitter (fit) after TASK-599. Usage: wired_panels.py scratch out.json"""
import json
import sys
from collections import Counter
from pathlib import Path

scratch, target = Path(sys.argv[1]), Path(sys.argv[2])
out = {}
for kind in ("cert", "fit"):
    data = json.loads((scratch / f"solve-{kind}.json").read_text())
    entry = dict(groups=data["groups"], mismatches=data["mismatches"], checks=data["checks"],
                 unresolved_count=len(data["unresolved"]))
    if kind == "fit":
        rows = {mode: {l.split()[0]: l.split() for l in
                       (scratch / "fit" / f"cert-{mode}.txt").read_text().splitlines()}
                for mode in ("native", "double")}
        cert = {mode: {l.split()[0]: l.split() for l in
                       (scratch / "cert" / f"cert-{mode}.txt").read_text().splitlines()}
                for mode in ("native", "double")}
        entry["skipped_over_max_n"] = dict(Counter(k.split("_")[0] for k, v in rows["native"].items()
                                                   if v[-1] == "1"))
        for mode, table in rows.items():
            fitted = {k: v for k, v in table.items() if v[-1] == "0"}
            entry[f"{mode}_outcomes"] = dict(Counter(
                f"status={v[3]} certified={v[4]} singleton={v[5]}" for v in fitted.values()))
            entry[f"{mode}_fit_vs_certificate_differences"] = [
                k for k, v in fitted.items()
                if (v[1] == "1") != (cert[mode][k][1] == "1")
                or (v[1] == "1" and v[2] != cert[mode][k][2])]
            entry[f"{mode}_uncertified_ok"] = [
                dict(name=k, size=int(v[2]), reference=data["special"].get(k, [None])[0])
                for k, v in fitted.items() if v[3] == "0" and v[1] == "0"]
    out[kind] = entry
target.write_text(json.dumps(out, indent=1, default=str) + "\n")
