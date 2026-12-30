"""Emit the fixed-truth FKML applications for #142, including both orientations.

Run from dev/lean after building the modules, with the same Lake options.
python3 ../research/fkml/physical_limits.py | lake env lean --stdin
"""
from itertools import product
from pathlib import Path

from contact_limits import application


MASKS = [mask for mask in product((False, True), repeat=4) if any(mask)]
PAIRS = {(0, 1): "locScale", (0, 2): "locLeft", (0, 3): "locRight",
         (1, 2): "scaleLeft", (1, 3): "scaleRight", (2, 3): "shapes"}
REGIMES = {"RE": "regular", "CE": "critical", "FE": "fractional"}


def flag(value):
    return str(value).lower()


def pair(mask, cf):
    loc, scale, fast, slow = mask
    order = (loc, scale, slow, fast) if cf else mask
    indices = tuple(i for i, free in enumerate(order) if free)
    if len(indices) == 1:
        return "locScale" if loc or scale else "shapes"
    return PAIRS[indices]


def contact_units(regime, right, mask):
    """Linear map on both sides of a contact law.

    The first coordinate of a multi-parameter endpoint report is the
    inward displacement. Retain any second endpoint in its own gap units.
    Return signed physical coefficient errors, left shape before right.
    """
    loc, scale, contact, opposite = mask
    swap = False
    if not (loc or scale):
        if not (right and contact and opposite):
            return ""
        fields, swap = ["", ""], True
    elif not contact and not (loc and scale):
        # Location-only and scale-only reports use inward motion.
        fields = ["-σ * " if right or scale else "σ * "] + [""] * opposite
    elif not contact:
        fields = ["σ * "]
        if opposite and regime != "RE":
            fields.append("")
        fields += ["σ * ", "σ * "] + [""] * opposite
    elif regime == "RE":
        fields, swap = ["σ * ", "σ * ", "σ * ", "", ""], right
    elif opposite:
        fields, swap = ["σ * ", "", "σ * ", "σ * ", "", ""], right
    elif loc and scale:
        fields = ["σ * ", "", "σ * ", "σ * ", ""]
    else:
        fields = ["σ * ", "σ * ", ""]
    size = len(fields)
    parts = [factor + "z" + ".2" * i + (".1" if i + 1 < size else "")
             for i, factor in enumerate(fields)]
    if swap:
        parts[-2:] = reversed(parts[-2:])
    domain = " × ".join(["ℝ"] * size)
    result = ", ".join(parts)
    return f""".continuous_comp
    (show Continuous (fun z : {domain} ↦ ({result})) by fun_prop)"""


def contact_case(regime, right, mask, p):
    """Use the same joint report, with the physical fit as the argument."""
    name, args = application(REGIMES[regime], right, *mask)
    bridge = "contact_right" if right else "contact_left"
    # Only named statistics require unfolding. The remaining reports are
    # tuples of elementary Borel functions of the four fitted coordinates.
    unfold = []
    sample = ""
    if "_vector_" in name:
        unfold = ["FKMLContact.Vector.rightStat" if right else "FKMLContact.Vector.stat"]
    elif any(f"_{kind}_" in name for kind in ("pair", "span", "both")) and "_shapes_" not in name:
        kind = name.split("_")[1]
        unfold = [("right" + kind.title() if right else kind) + "Stat"]
        if not right and kind == "both":
            unfold.append("bothShift")
        if not right and kind == "span":
            unfold.append("shift")
    elif "_loc_scale_opposite_" in name and regime != "RE":
        source = "(orientedRight s)" if right else "s"
        shape = "(1/2)" if regime == "CE" else "t"
        sample = f"have hv := aemeasurable_sampleMin (leftGaps {source} 1 {shape}) n; "
        unfold = ["tripleShift"]
        if right:
            unfold += ["FKMLTransition.reflected", "FKMLTransition.reflectChart"]
    if unfold and not right and "tripleShift" not in unfold:
        unfold.append("edge")
    reduce = f"unfold {' '.join(unfold)}; " if unfold else ""
    if "_pair_" in name:
        reduce += ("simp only [↓reduceIte]; " if mask[0] else
                   "simp only [Bool.false_eq_true, ↓reduceIte]; ")
    eq = ", ".join([*unfold, "he"])
    factors = contact_units(regime, right, mask)
    # Normalize the first endpoint and every coefficient on the sample
    # side. The opposite gap keeps the units of its own experiment.
    rules = ["standardized"]
    if factors:
        rules.append("Function.comp_def")
    if "tripleShift" not in unfold:
        rules.extend(unfold)
    if "_pair_" in name:
        if not mask[0]:
            rules.append("Bool.false_eq_true")
        rules.append("↓reduceIte")
    if any(mask[2:]):
        rules.append("standard_shapes")
    if right and all(mask[:2]) and not mask[2] and (mask[3] or regime == "RE"):
        rules.append("sub_sub")
    if any(mask[:2]):
        rules.append("contact_report (m := m) (show 0 < σ from hp.1)")
    return f"""by
  have H := (Completion.law ({bridge} s hm h)
    (fun M hm h ↦ {name} {args})
    (by intro n; have hq := measurable_standardized 1 {p} hm n; {sample}{reduce}fun_prop)
    (by intro M n w he; simp only [{eq}])){factors}
  simp only [{", ".join(rules)}] at H
  exact H"""


def case(regime, right, mask):
    flags = "⟨" + ",".join(map(flag, mask)) + "⟩"
    # The canonical CF chart has its *fast* shape on the right.
    fast_right = not right if regime == "CF" else right
    a, b = {"RC": ("(1/2)", "t"), "CC": ("(1/2)", "(1/2)"),
            "CF": ("(1/2)", "t"), "RE": ("1", "t"), "CE": ("1", "(1/2)"),
            "FE": ("1", "t")}[regime]
    if right:
        a, b = b, a
    p = f"((m,σ),{a},{b})"
    if regime in REGIMES:
        body = contact_case(regime, right, mask, p)
    elif regime == "RC":
        body = f"FKMLCritical.physical_limit s {flag(right)} {flags} hp rfl hr hm h"
    elif regime == "CF" and sum(mask) == 1:
        k = ("location", "scale", "fractional", "critical")[mask.index(True)]
        law = "single_right_physical" if right else "single_physical"
        body = f"{law} s hf .{k} hm h"
    else:
        cf = regime == "CF"
        law = "double" if not cf else ("transition_right" if right else "transition")
        args = f"hf (show FKMLDouble.twoFree {flags} by simp [FKMLDouble.twoFree]) " if cf else ""
        if sum(mask) <= 2:
            k = pair(mask, cf)
            covers = f"(show FKMLUnits.Pair.covers {flag(cf)} {flags} .{k} by exact ⟨rfl,rfl⟩)"
            body = f"FKMLUnits.Pair.{law}_pair s {args}{covers} hm h"
        else:
            body = f"{law}_joint s {args}hm h"
    bits = "".join(str(int(x)) for x in mask)
    label = f"{regime}_{'right' if right else 'left'}_{bits}"
    units_check = ""
    if regime in REGIMES:
        second_gap = regime != "RE" and sum(mask) >= 3
        units_check = f"\n  checkContact ci.type {flag(second_gap)}"
    print(f"""def {label} (hp : {p} ∈ domain)
    (h : FKMLMixed.MultiFit s hp {flag(fast_right)} {flags} Q) :=
  {body}
run_cmd do
  let ci ← Lean.getConstInfo ``{label}
  unless ci.type.getForallBody.isAppOf ``MeasureTheory.TendstoInDistribution do
    throwError "Expected convergence in distribution for {label}"{units_check}
#print axioms {label}
""")
    # RC with only the regular shape free fixes the critical end. Also
    # check simultaneous lower/upper constraints for RE with both free.
    if (regime, bits) in {("RC", "0001"), ("RC", "1111"),
                          ("RE", "0011"), ("RE", "1111")}:
        truth = p.replace("t", "(-1)")
        print(f"""#check fun (hp : {truth} ∈ domain)
    (h : FKMLMixed.MultiFit s hp {flag(fast_right)} {flags} Q) ↦
  {label} (s := s) (hm := hm) (t := -1) (hr := by constructor <;> norm_num) hp h
""")


def main():
    root = Path(__file__).resolve().parents[2] / "lean" / "Asymptotics.lean"
    for line in root.read_text().splitlines():
        if line.startswith("public import Asymptotics.Families.FKMLContact"):
            print(line.removeprefix("public "))
    print("""import Asymptotics.Families.FKMLPhysicalPairs
import Asymptotics.Families.FKMLCriticalPhysical
import Mathlib.Tactic

noncomputable section
open Set Real MeasureTheory ProbabilityTheory Asymptotics Asymptotics.FKMLFractional
open Asymptotics.FKMLGlobal Asymptotics.FKMLUnits Asymptotics.FKMLContact
open Asymptotics.Threshold Asymptotics.Endpoint
namespace PhysicalChecks

-- Use inferred types to check the actual conclusion of each application.
set_option linter.defProp false

-- Every coefficient must be written as an error of the original fit.
-- Only the second gap statistic may retain canonical gap coordinates.
open Lean in
private def checkContact (ty : Expr) (secondGap : Bool) : Elab.Command.CommandElabM Unit := do
  let args := ty.getForallBody.getAppArgs
  -- Last seven arguments are X, filter, limit, and two probability spaces.
  let mut z := args[args.size - 7]!.getLambdaBody
  let mut i := 0
  repeat
    let pair := z.isAppOfArity ``Prod.mk 4
    let entry := if pair then z.getAppArgs[2]! else z
    unless secondGap && i == 1 do
      if entry.getUsedConstants.any (fun n ↦ n == ``standard || n == ``standardized) then
        throwError "Contact coordinate {i} still uses standardized units"
    unless pair do break
    z := z.getAppArgs[3]!
    i := i + 1

attribute [local instance] poissonLaw_probability
local instance : IsProbabilityMeasure (expMeasure (1/2)) :=
  isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
  {m σ t : ℝ} (hr : t ∈ Ico (-1:ℝ) (1/2)) (hf : t ∈ Ioo (1/2:ℝ) 1)
""")
    for regime in ("RC", "CC", "CF", *REGIMES):
        for right in ([False] if regime == "CC" else [False, True]):
            for mask in MASKS:
                case(regime, right, mask)
    print("end PhysicalChecks")


if __name__ == "__main__":
    main()
