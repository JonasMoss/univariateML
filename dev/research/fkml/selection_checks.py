"""Generate typed tests for exact FKML selection (#165). See audit_selection.sh."""
from itertools import product


def emit(name, hypotheses, conclusion, proof):
    print(f"theorem {name} {hypotheses} :\n    {conclusion} := by\n  {proof}")
    print(f"#print axioms {name}\n")


def uniqueness(mask, bits, uniform):
    """Use the true held values. Check both sides of the uniform exception."""
    loc, scale, _, _ = mask
    shapes = "1, 1" if uniform else "a, b"
    p = f"((m, σ), {shapes})"
    values = ("m", "σ", "1", "1") if uniform else ("m", "σ", "a", "b")
    opts = ["none" if free else f"(some {v})" for free, v in zip(mask, values)]
    holds = " ".join(opts)
    hyp = f"(hp : {p} ∈ domain) (s : IIDSample P (Strong.law {p}))"
    proof = f"have h : {p} ∈ FKMLGlobal.holds {holds} := by simp [FKMLGlobal.holds, FKMLGlobal.allowed]\n  "
    if uniform and loc and not scale:
        goal = f"∀ᵐ w ∂P, ∀ n ≥ 2, ∀ᶠ v in 𝓝 m, Winner s {holds} n w ((v, σ), 1, 1)"
        emit(f"interval_{bits}", hyp, goal,
             proof + "exact uniform_interval hp s h rfl rfl (by simp)")
        return
    if not uniform:
        hyp += " (hne : (a, b) ≠ ((1 : ℝ), (1 : ℝ)))"
    hu = "(by simp)" if uniform else "(.inl hne)"
    goal = (f"(∀ᵐ w ∂P, ∀ᶠ n in atTop, ∃! q, Winner s {holds} n w q) ∧\n    "
            f"(∀ᶠ i in highProbability P, ∃! q, Winner s {holds} i.1 i.2 q)")
    kind = "uniform" if uniform else "unique"
    emit(f"{kind}_{bits}", hyp, goal,
         proof + f"exact ⟨eventual_unique hp s h {hu}, unique_highProbability hp s h {hu}⟩")


def uniform_probability(mask, bits):
    """The centered uniform comparison tests equality of both shapes to one."""
    left, right = mask[2:]
    flags = f"(fun j : Bool ↦ if j then {str(right).lower()} else {str(left).lower()})"
    region = f"(Uniform.centered m {flags})"
    hyp = (f"(hs : 0 < σ) (s : IIDSample P (Strong.law (Uniform.param m σ)))\n    "
           f"(Q : ℕ → Ω → Chart) (hm : ∀ n, Measurable (Q n))\n    "
           f"(h : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ {region} ∧\n    "
           f"IsMaxOn (extendedTotal s logE i.1 i.2) {region} (Q i.1 i.2))")
    prob = ("1", "1 / 2", "0")[left + right]
    emit(f"centered_{bits}", hyp,
         f"Tendsto (fun n ↦ P {{w | (Q n w).2 = (1, 1)}}) atTop (𝓝 ({prob}))",
         f"simpa using Uniform.selection_probability s hs {flags} Q hm h")


def contact(mask, bits, right):
    loc, scale, free, opp = mask
    side, shape = ("right", "1") if right else ("left", "2")
    fixed = not (loc or scale)
    shifted = loc != scale and opp and not free
    if not (opp if fixed else free or shifted):
        return
    t = "-1" if fixed or shifted else "t"
    p = f"((m, σ), {t}, 1)" if right else f"((m, σ), 1, {t})"
    flags = "⟨" + ", ".join(str(v).lower() for v in mask) + "⟩"
    hyp = (f"(hp : {p} ∈ domain) (s : IIDSample P unitLaw)\n    "
           "(Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)\n    "
           f"(h : FKMLMixed.MultiFit s hp {str(right).lower()} {flags} Q)")
    if shifted:
        which = "(.inl rfl)" if loc else "(.inr rfl)"
        sample = "(orientedRight s)" if right else "s"
        emit(f"shift_{side}_{bits}", hyp,
             f"(∀ᶠ i in highProbability P, (Q i.1 i.2).2.{shape} = -1 ↔\n    "
             f"normalizedScore {sample} (FKMLRegular.rightScore 1 (-1)) i.1 i.2 ≤ 0) ∧\n    "
             f"Tendsto (fun n ↦ P {{w | (Q n w).2.{shape} = -1}}) atTop (𝓝 (1 / 2))",
             f"exact {side}_shift_selection s {which} hm h")
    elif fixed:
        emit(f"lower_{side}_{bits}", hyp,
             f"Tendsto (fun n ↦ P {{w | (Q n w).2.{shape} = -1}}) atTop (𝓝 (1 / 2))",
             f"exact {side}_lower_probability s hm h")
    else:
        if (loc and scale) or opp:
            slot = 2 if right else 1
            sample = "(orientedRight s)" if right else "s"
            emit(f"fast_face_{side}_{bits}", hyp + " (ht : t ∈ Ico (1/2 : ℝ) 1)",
                 f"(∀ᶠ i in highProbability P, (Q i.1 i.2).2.{slot} = 1 ↔\n    "
                 f"normalizedScore {sample} (FastFace.testScore {flags} t) i.1 i.2 ≤ 0) ∧\n    "
                 f"Tendsto (fun n ↦ P {{w | (Q n w).2.{slot} = 1}}) atTop (𝓝 (1 / 2))",
                 f"exact {side}_fast_face s ht rfl (by simp [FastFace.Adjustable]) hm h")
        else:
            slot = 2 if right else 1
            sample = "(orientedRight s)" if right else "s"
            flag = str(loc).lower()
            tail = "Iic" if loc else "Ici"
            decision = (f"(∀ᶠ i in highProbability P, (Q i.1 i.2).2.{slot} = 1 ↔\n    "
                        f"LinkedFace.signed {sample} {flag} t i.1 i.2 ≤ 0) ∧\n    "
                        f"Tendsto (fun n ↦ P {{w | (Q n w).2.{slot} = 1}}) atTop")
            emit(f"linked_critical_{side}_{bits}", hyp.replace(p, p.replace("t", "(1/2)")),
                 decision.replace(" t i.", " (1/2) i.") + " (𝓝 (1 / 2))",
                 f"simpa [LinkedFace.mass] using {side}_linked_face s (L:={flag}) "
                 "(hp:=hp) (by constructor <;> norm_num) hm h")
            emit(f"linked_fractional_{side}_{bits}", hyp + " (ht : t ∈ Ioo (1/2 : ℝ) 1)",
                 decision + f" (𝓝 ((Endpoint.poissonRootLaw (1/t) : Measure ℝ) ({tail} 0)))",
                 f"simpa only [LinkedFace.mass, ite_eq_right ht.1.ne', Bool.false_eq_true, ↓reduceIte] using "
                 f"{side}_linked_face s (L:={flag}) ⟨ht.1.le,ht.2⟩ hm h")
        hyp += " (ht : t ∈ Ico (-1 : ℝ) 1)"
        q = f"(standardized 1 {p} Q)"
        report = f"(orientedRight s) t (FKMLTransition.reflected {q})" if right else f"s t {q}"
        movable = "(.inl rfl)" if loc else "(.inr rfl)"
        emit(f"clearance_{side}_{bits}", hyp, f"ClearanceLaw {report}",
             f"exact {side}_clearance s ht hm h rfl {movable}")
        emit(f"leading_{side}_{bits}", hyp, f"LeadingClearance {report}",
             f"exact {side}_leading_clearance s ht hm h rfl {movable}")


def single_shape(left):
    """The other shape ranges over the whole fitted interval, including one half."""
    bits, slot, flag = ("0010", 1, "true") if left else ("0001", 2, "false")
    fixed = "none (some t)" if left else "(some t) none"
    name = "FKMLMixed.SingleShape"
    for lower in (False, True):
        r = "-1" if lower else "a"
        pair = f"{r}, t" if left else f"t, {r}"
        p = f"((m, σ), {pair})"
        hyp = (f"(hp : {p} ∈ domain) (s : IIDSample P unitLaw)\n    "
               f"(Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)\n    "
               f"(hf : FKMLMixed.HeldFit s hp m (some σ) {fixed} Q)")
        if lower:
            emit(f"shape_lower_{bits}", hyp,
                 f"Tendsto (fun n ↦ P {{w | (Q n w).2.{slot} = -1}}) atTop (𝓝 (1 / 2))",
                 f"exact {name}.lower_probability s {flag} hp rfl (a := "
                 f"{'none' if left else 'some t'}) (b := {'some t' if left else 'none'}) rfl rfl hf hm")
        else:
            emit(f"shape_gain_{bits}", hyp + " (ha : a ∈ Ico (-1 : ℝ) (1 / 2))",
                 f"TendstoInDistribution (FKMLRegular.sampleGain s {p} Q) atTop\n    "
                 f"({name}.gain ({name}.variance t a) a) (fun _ ↦ P)\n    "
                 f"(ProbabilityTheory.gaussianReal 0 ({name}.variance t a).toNNReal)",
                 f"exact {name}.gain_law s {flag} hp ha (a := "
                 f"{'none' if left else 'some t'}) (b := {'some t' if left else 'none'}) rfl rfl hf hm")


def regular(mask, bits):
    """Check regular physical holds, with one or two active shape bounds."""
    loc, scale, left, right = mask
    base = ["none" if loc else "(some m)", "none" if scale else "(some σ)"]
    reg = "FKMLRegular"
    lower = f"{reg}.Lower"
    for j, enabled in enumerate((left, right)):
        if not enabled:
            continue
        other = (right, left)[j]
        side = ("left", "right")[j]
        flag = ("false", "true")[j]
        shapes = ("-1, t", "t, -1")[j]
        p = f"((m, σ), {shapes})"
        holds = base + ["none" if left else "(some t)", "none" if right else "(some t)"]
        binding = f"(⟨{', '.join(holds)}⟩ : {reg}.Holds)"
        opposite = "Ioo" if other else "Ico"
        hyp = (f"(hp : {p} ∈ domain) (ht : t ∈ {opposite} (-1 : ℝ) (1/2))\n    "
               f"(s : IIDSample P unitLaw) (Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)\n    "
               f"(h : {reg}.GlobalChoice s hp {binding} Q)")
        ht = "⟨ht.1.le,ht.2⟩" if other else "ht"
        fixed = "(by constructor <;> norm_num)"
        args = (f"{fixed} {ht}", f"{ht} {fixed}")[j]
        held = f"(by simp [{reg}.Holds.set, FKMLGlobal.holds, FKMLGlobal.allowed])"
        active = f"(by simp [{lower}.Active, {lower}.shape, {lower}.hold])"
        inactive = f"(by simp [{lower}.Active, {lower}.shape, {lower}.hold, ht.1.ne'])" if other else active
        emit(f"regular_single_{side}_{bits}", hyp,
             f"Tendsto (fun n ↦ P {{w | (Q n w).2.{1+j} = -1}}) atTop (𝓝 (1/2))",
             f"exact {lower}.single s hp {args} {held} hm h (j := {flag}) {active} {inactive}")
    if left and right:
        p = "((m, σ), -1, -1)"
        binding = f"(⟨{', '.join(base)}, none, none⟩ : {reg}.Holds)"
        hyp = (f"(hp : {p} ∈ domain) (s : IIDSample P unitLaw)\n    "
               f"(Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)\n    "
               f"(h : {reg}.GlobalChoice s hp {binding} Q)")
        start = (f"have ha : {p}.2.1 ∈ Ico (-1 : ℝ) (1/2) := by constructor <;> norm_num\n  "
                 f"have hb : {p}.2.2 ∈ Ico (-1 : ℝ) (1/2) := by constructor <;> norm_num\n  ")
        args = f"s hp ha hb {held} hm h"
        opt = f"{reg}.optimizer (q := {p}) {binding} (by constructor <;> norm_num) (by constructor <;> norm_num)"
        for j, side in enumerate(("left", "right")):
            flag = ("false", "true")[j]
            emit(f"regular_pair_{side}_{bits}", hyp,
                 f"(∀ᶠ i in highProbability P, (Q i.1 i.2).2.{1+j} = -1 ↔\n    "
                 f"  ({opt} ({lower}.score s {p} i.1 i.2)) {2+j} = 0) ∧\n    "
                 f"Tendsto (fun n ↦ P {{w | (Q n w).2.{1+j} = -1}}) atTop\n    "
                 f"  (𝓝 ({lower}.mass (q := {p}) (by constructor <;> norm_num) (by constructor <;> norm_num) {binding} {flag}))",
                 start + f"exact {lower}.selection {args} (j := {flag}) {active}")
        emit(f"regular_joint_{bits}", hyp,
             "Tendsto (fun n ↦ P {w | (Q n w).2 = (-1,-1)}) atTop\n    "
             f"  (𝓝 (ProbabilityTheory.multivariateGaussian 0 ({reg}.information (-1) (-1))\n    "
             f"    {{Z | ({opt} Z) 2 = 0 ∧ ({opt} Z) 3 = 0}}))",
             start + f"exact {lower}.joint {args} {active} {active}")


def mixed_lower(mask, bits, right):
    """Use the actual slow coordinate for each orientation and each endpoint rate."""
    if not mask[3]:
        return
    side = ("left", "right")[right]
    index = 1 if right else 2
    flag = str(right).lower()
    flags = "⟨" + ", ".join(str(v).lower() for v in mask) + "⟩"
    hr = "(by constructor <;> norm_num)"
    for regime, t in (("critical", "(1/2)"), ("fractional", "t")):
        p = f"((m, σ), -1, {t})" if right else f"((m, σ), {t}, -1)"
        hyp = ("(ht : t ∈ Ioo (1/2 : ℝ) 1) " if t == "t" else "") + (
            f"(hp : {p} ∈ domain) (s : IIDSample P unitLaw)\n    "
            "(Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)\n    "
            f"(h : FKMLMixed.MultiFit s hp {flag} {flags} Q)")
        ht = "⟨ht.1.le, ht.2⟩" if t == "t" else hr
        emit(f"mixed_{regime}_{side}_{bits}", hyp,
             f"(∀ᶠ i in highProbability P, (Q i.1 i.2).2.{index} = -1 ↔\n    "
             f"(FKMLCritical.projectClosed (t:={t}) (r:=-1) {ht} {hr} {flags}\n    "
             f"(FKMLMixed.central s {flag} {p} i.1 i.2)) 2 = 0) ∧\n    "
             f"Tendsto (fun n ↦ P {{w | (Q n w).2.{index} = -1}}) atTop (𝓝 (1/2))",
             f"exact FKMLMixed.Lower.selection s {flag} hp "
             f"(show {t} ∈ Ico (1/2 : ℝ) 1 from {ht}) "
             f"(show (-1:ℝ) ∈ Ico (-1 : ℝ) (1/2) from {hr}) rfl rfl hm h")


def regular_contact(mask, bits, right):
    """Test the exact events in physical units, including all joint probabilities."""
    loc, scale, fast, slow = mask
    if not (loc or scale):
        return
    side = ("left", "right")[right]
    sample = "(orientedRight s)" if right else "s"
    flags = "⟨" + ", ".join(str(v).lower() for v in mask) + "⟩"
    enabled = "(by simp [RegularFace.Enabled])"
    for j, active in enumerate((fast, slow)):
        if not active:
            continue
        flag = str(bool(j)).lower()
        index = (1 + (j ^ right))
        other = 3 - index
        t = "(-1)" if j else "t"
        p = f"((m, σ), {t}, 1)" if right else f"((m, σ), 1, {t})"
        ht = "(by constructor <;> norm_num)" if j else "ht"
        hyp = ("" if j else "(ht : t ∈ Ico (-1 : ℝ) (1/2)) ") + (
            f"(hp : {p} ∈ domain) (s : IIDSample P unitLaw)\n    "
            "(Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)\n    "
            f"(h : FKMLMixed.MultiFit s hp {str(right).lower()} {flags} Q)")
        name = ("upper", "lower")[j]
        prob = f"RegularFace.mass {t} {flags} {flag}" if fast and slow else "1 / 2"
        proof = f"have hd := RegularFace.{side} s (b:={flag}) {ht} {enabled} (by simp) hm h\n  "
        if not (fast and slow):
            proof += f"rw [RegularFace.half {ht} {enabled} {enabled}] at hd\n  "
        emit(f"moving_{name}_{side}_{bits}", hyp,
             f"(∀ᶠ i in highProbability P, (Q i.1 i.2).2.{index} = {1-2*j} ↔\n    "
             f"RegularFace.coord {flag} (RegularFace.predicted {sample} {t} {flags} i.1 i.2) = 0) ∧\n    "
             f"Tendsto (fun n ↦ P {{w | (Q n w).2.{index} = {1-2*j}}}) atTop (𝓝 ({prob}))",
             proof + "exact hd")
        if j and fast:
            emit(f"moving_joint_{side}_{bits}", hyp,
                 f"Tendsto (fun n ↦ P {{w | (Q n w).2.{other} = 1 ∧ (Q n w).2.{index} = -1}})\n    "
                 f"atTop (𝓝 (RegularFace.joint (-1) {flags}))",
                 f"exact RegularFace.{side}_joint s {ht} {enabled} {enabled} hm h")


def binding_coordinate(mask, bits):
    """The one-contact implication only runs from binding to a small predicted coordinate."""
    loc, scale, fast, slow = mask
    if not (loc or scale):
        return
    flags = "⟨" + ", ".join(str(v).lower() for v in mask) + "⟩"
    for j, enabled in enumerate((fast, slow)):
        if enabled:
            flag = ("false", "true")[j]
            t = ("t", "(-1)")[j]
            ht = "(ht : t ∈ Ico (-1 : ℝ) (1/2)) " if not j else ""
            name = ("contact", "opposite")[j]
            emit(f"coordinate_{name}_{bits}",
                 ht + "(s : IIDSample P unitLaw) (Q : ℕ → Ω → Chart)\n    "
                 f"(hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s {t} {flags} Q) "
                 "(ε : ℝ) (he : 0 < ε)",
                 f"∀ᶠ i in highProbability P, (Q i.1 i.2).2.{1+j} = {1-2*j} →\n    "
                 f"  RegularFace.coord {flag} (RegularFace.predicted s {t} {flags} i.1 i.2) ≤ ε",
                 f"exact RegularFace.bound_coordinate s {'ht' if not j else '(by constructor <;> norm_num)'} "
                 f"(b := {flag}) (by simp [RegularFace.Enabled]) hm h he")


if __name__ == "__main__":
    for module in ("UniqueSample", "ContactLowerSelection", "ContactLeadingClearance",
                   "RegularLowerSelection", "MixedLowerSelection", "ContactRegularFaceSelection",
                   "UniformSelection", "ShapeGain", "ContactFastFaceSelection", "ContactLinkedFaceSelection"):
        print(f"import Asymptotics.Families.FKML{module}")
    print("""
open Set MeasureTheory Filter Topology Asymptotics Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.FKMLFractional Asymptotics.FKMLUnique
open Asymptotics.FKMLContact Asymptotics.FKMLUnits
namespace SelectionChecks
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {m σ a b t : ℝ}
""")
    for mask in product((False, True), repeat=4):
        if any(mask):
            bits = "".join(str(int(v)) for v in mask)
            regular(mask, bits)
            binding_coordinate(mask, bits)
            if mask[:2] == (False, True):
                uniform_probability(mask, bits)
            for flag in (False, True):
                uniqueness(mask, bits, flag)
                contact(mask, bits, flag)
                mixed_lower(mask, bits, flag)
                regular_contact(mask, bits, flag)
    for left in (False, True):
        single_shape(left)
    print("end SelectionChecks")
