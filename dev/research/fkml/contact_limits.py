"""Emit Lean checks for every single-contact fit in both orientations (#142).

From dev/lean with the FKML contact modules built, run
python3 ../research/fkml/contact_limits.py | lake env lean --stdin
"""
from itertools import product
from pathlib import Path


def application(regime, right, loc, scale, contact, opposite):
    """Choose the theorem and discharge the hold conditions for this mask."""
    proof = {"regular": "hr ", "critical": "", "fractional": "hf "}[regime]
    args = f"s {proof}hm h"
    suffix = "_right_limit" if right else "_limit"
    if sum((loc, scale, contact, opposite)) == 1 and not opposite:
        name = "location" if loc else "scale" if scale else "shape_only"
        bound = {
            "regular": "(show t ∈ Ico (-1:ℝ) 1 from ⟨hr.1,by linarith [hr.2]⟩)",
            "critical": "(show (1/2:ℝ) ∈ Ico (-1:ℝ) 1 by constructor <;> norm_num)",
            "fractional": "(show t ∈ Ico (-1:ℝ) 1 from ⟨by linarith [hf.1],hf.2⟩)",
        }[regime]
        params = f"{bound} s" if loc else f"s {bound}"
        return ("right_" if right else "") + name + "_limit", f"{params} hm h"
    if not loc and not scale:
        family = "both_shapes" if contact else "opposite"
    elif not contact:
        family = "_".join(name for name, free in
                          (("loc", loc), ("scale", scale), ("opposite", opposite)) if free)
    elif regime == "regular" or opposite:
        family = "vector" if regime == "regular" else "both"
        args += " rfl" if regime == "regular" else " rfl rfl"
        args += " (.inl rfl)" if loc else " (.inr rfl)"
    elif loc and scale:
        family = "span"
    else:
        family = "pair"
        args = f"(L:={str(loc).lower()}) {args}"
    return f"{regime}_{family}{suffix}", args


def main():
    root = Path(__file__).resolve().parents[2] / "lean" / "Asymptotics.lean"
    for line in root.read_text().splitlines():
        if line.startswith("public import Asymptotics.Families.FKMLContact"):
            print(line.removeprefix("public "))
    print("""open Set MeasureTheory Asymptotics Asymptotics.FKMLFractional Asymptotics.FKMLContact
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
  {t : ℝ} (hr : t ∈ Ico (-1:ℝ) (1/2)) (hf : t ∈ Ioo (1/2:ℝ) 1)
""")
    names = set()
    for regime in ("regular", "critical", "fractional"):
        shape = "(1/2)" if regime == "critical" else "t"
        for right in (False, True):
            fit = "RightFit" if right else "GlobalFit"
            for mask in product((False, True), repeat=4):
                if not any(mask):
                    continue
                name, args = application(regime, right, *mask)
                flags = ",".join(str(flag).lower() for flag in mask)
                print(f"#check fun (h : {fit} s {shape} ⟨{flags}⟩ Q) ↦ {name} {args}")
                names.add(name)
    for name in sorted(names):
        print(f"#print axioms Asymptotics.FKMLContact.{name}")


if __name__ == "__main__":
    main()
