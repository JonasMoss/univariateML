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
                 f"simpa only [LinkedFace.mass, if_neg ht.1.ne', Bool.false_eq_true, ↓reduceIte] using "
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


if __name__ == "__main__":
    for module in ("UniqueSample", "ContactLowerSelection", "ContactLeadingClearance",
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
            if mask[:2] == (False, True):
                uniform_probability(mask, bits)
            for flag in (False, True):
                uniqueness(mask, bits, flag)
                contact(mask, bits, flag)
    for left in (False, True):
        single_shape(left)
    print("end SelectionChecks")
