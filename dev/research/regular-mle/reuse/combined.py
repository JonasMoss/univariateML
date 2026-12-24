"""Emit a single Lean import and axiom check across the migrated endpoints."""
from pathlib import Path
import re

root = Path(__file__).resolve().parent.parent
imports, names = set(), set()
for folder in ("pair", "parallel", "reuse"):
    for check in (root / folder).glob("Check*.lean"):
        # The original Check.lean predates the pair replacement.
        # CheckJoin defines a conditional specialization inside the test itself.
        if check.name in {"Check.lean", "CheckJoin.lean"}:
            continue
        source = check.read_text()
        imports.update(re.findall(r"^import (\S+)$", source, re.M))
        names.update(re.findall(r"^#print axioms (\S+)$", source, re.M))
for module in sorted(imports):
    print("import", module)
print()
for name in sorted(names):
    print("#print axioms", name)
