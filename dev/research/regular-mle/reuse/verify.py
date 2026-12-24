"""Match each saved Lean report in order, allowing subsets of the standard axioms."""
from pathlib import Path
import re

HERE = Path(__file__).resolve().parent
ALLOWED = {"propext", "Classical.choice", "Quot.sound"}
seen = set()
checks = 0
for label in ("Affinity", "Held", "Reach", "Lipschitz", "Join", "DiscreteWeibull", "ShiftedGompertz", "Bhatt"):
    src = (HERE / f"Check{label}.lean").read_text()
    names = re.findall(r"^#print axioms (\S+)$", src, re.M)
    assert names and len(names) == len(set(names)) == src.count("#print axioms"), label
    raw = (HERE / f"{label.lower()}-axioms.txt").read_text()
    report = " ".join(raw.split())
    for name in names:
        row = re.match(re.escape(f"'{name}' ") +
                       r"(?:does not depend on any axioms|depends on axioms: \[([^\]]*)\])(?: |$)", report)
        assert row, (name, report[:120])
        axioms = set(row[1].split(", ")) if row[1] else set()
        assert axioms <= ALLOWED, (name, axioms)
        report = report[row.end():]
    assert not report, report[:120]
    seen.update(names)
    checks += len(names)
    print(label, len(names))
print(checks, "checks on", len(seen), "distinct declarations")
