"""Check saved Lean reports against every requested declaration in order."""
from pathlib import Path
import re

HERE = Path(__file__).resolve().parent
seen = set()
for label in ("Root", "Student", "Ged"):
    source = (HERE / f"Check{label}.lean").read_text()
    names = re.findall(r"^#print axioms (\S+)$", source, re.M)
    assert names and len(names) == source.count("#print axioms"), label
    assert not seen.intersection(names) and len(set(names)) == len(names), label
    seen.update(names)
    output = (HERE / f"{label.lower()}-axioms.txt").read_text()
    expected = " ".join(f"'{name}' depends on axioms: [propext, Classical.choice, Quot.sound]"
                        for name in names)
    assert " ".join(output.split()) == expected, label
    print(label, len(names))
print("Distinct declarations", len(seen))
