"""Generate typed gain and inversion checks for audit_gains.sh (#164)."""
from itertools import product


def emit(name, proposition):
    print(f"theorem {name} {proposition}\n#print axioms {name}\n")


def regular(bits):
    opts = ["none" if x == "1" else "(some q." + coord + ")"
            for x, coord in zip(bits, ("1.1", "1.2", "2.1", "2.2"))]
    b = "(⟨" + ", ".join(opts) + "⟩ : Holds)"
    emit(f"ratio_{bits}", f"""(hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : GlobalChoice s hq allFree z) (hg : GlobalChoice s hq {b} y)
    (hm : ∀ n, AEMeasurable (z n) P) (hn : ∀ n, AEMeasurable (y n) P) :
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q z n w - sampleGain s q y n w))
      atTop (fun u ↦ 2 * (value allFree ha hb u - value {b} ha hb u))
      (fun _ ↦ P) (multivariateGaussian 0 (information q.2.1 q.2.2)) := by
  apply ratio_law s hq ha hb _ _ hf hg hm hn <;> simp [Holds.set, allFree, holds, allowed]""")


def inversion(label, a, b, loc, reflected):
    tag = ("location" if loc else "scale") + ("_mirror" if reflected else "")
    flag = str(loc).lower()
    x = f"((-m, σ), {b}, {a})" if reflected else f"((m, σ), {a}, {b})"
    y = "(orientedRight s) ⟨hp.1, hp.2.2, hp.2.1⟩" if reflected else "s hp"
    proof = (f"(mirror s hp ht hr {flag} hc hc1).2" if reflected else
             f"physical_coverage s hp ht hr {flag} hc hc1")
    emit(f"{tag}_{label}", f"""(hp : ((m, σ), {a}, {b}) ∈ domain)
    (hc : 0 < c) (hc1 : c < 1) :
    Tendsto (fun n ↦ P.real {{w | physicalTarget {flag} {x} ∈
      confidenceSet (observed (q := {x}) {y}) {flag} c n w}}) atTop (𝓝 c) := by
  have ht : {a} ∈ Frac := by norm_num [Frac]
  have hr : {b} ∈ Frac := by norm_num [Frac]
  exact {proof}""")


def free(bits):
    return "⟨" + ", ".join("true" if v == "1" else "false" for v in bits) + "⟩"


def double(bits):
    """Two critical shapes. The two shape slots are in physical order."""
    f, g = free("1111"), free(bits)
    emit(f"cc_{bits}", f"""(hm : ∀ n, AEMeasurable (z n) P)
    (hf : FKMLDouble.GlobalFit s {f} z)
    (hn : ∀ n, AEMeasurable (y n) P)
    (hg : FKMLDouble.GlobalFit s {g} y) :
    TendstoInDistribution (fun n w ↦ 2 * (FKMLDouble.fittedGain s z n w -
      FKMLDouble.fittedGain s y n w)) atTop
      (fun u ↦ 2 * ((FKMLDouble.report {f} u).2 - (FKMLDouble.report {g} u).2))
      (fun _ ↦ P) FKMLDouble.law :=
  FKMLDouble.ratio_law s hm hf hn hg""")


def transition(bits, right):
    """The labels are in physical order. The fit takes the faster slot first."""
    slots = bits if right else bits[:2] + bits[2:][::-1]
    kind, fit, observed, result = (("fc", "RightFit", "rightTotalRatio", "right_contrast")
                                   if right else ("cf", "GlobalFit", "totalRatio", "contrast"))
    f, g = free("1111"), free(slots)
    singleton = ("location", "scale", "fractional", "critical")
    b = (".one ." + singleton[slots.index("1")] if slots.count("1") == 1 else
         f".many {g} (by simp [FKMLDouble.twoFree])")
    emit(f"{kind}_{bits}", f"""{{t : ℝ}} (ht : t ∈ Frac)
    (hm : ∀ n, AEMeasurable (z n) P)
    (hf : FKMLTransition.{fit} s t {f} z)
    (hn : ∀ n, AEMeasurable (y n) P)
    (hg : FKMLTransition.{fit} s t {g} y) :
    let a : FKMLTransition.Restriction := .many {f} (by simp [FKMLDouble.twoFree])
    let b : FKMLTransition.Restriction := {b}
    TendstoInDistribution (fun n w ↦
        (FKMLTransition.{observed} s t z n w).2 - (FKMLTransition.{observed} s t y n w).2)
      atTop (fun u ↦ FKMLTransition.twiceValue ht a (FKMLTransition.bothReport t u) -
        FKMLTransition.twiceValue ht b (FKMLTransition.bothReport t u))
      (fun _ ↦ P) (FKMLTransition.experiment t) := by
  intro a b
  exact FKMLTransition.{result} s ht a b hm hf hn hg""")


def fast_regular(bits, right, critical):
    """Put the fast shape first in the theorem and label the masks in physical order."""
    flags = bits[:2] + bits[2:][::-1] if right else bits
    f, g = free("1111"), free(flags)
    pair = "cr" if critical else "fr"
    side = pair[::-1] if right else pair
    d = str(right).lower()
    a = f"(FKMLMixed.orient {d} q)"
    if critical:
        cond = "= 1/2"
        value = "FKMLCritical.gainValue hr"
        endpoint = "gaussianReal 0 1"
        t = "(1/2)"
        law = "FKMLCritical.ratio_law"
    else:
        cond = "∈ Ioo (1/2 : ℝ) 1"
        value = "FKMLMixed.limitGain ht hr"
        endpoint = f"Endpoint.poissonLaw (1 / {a}.2.1)"
        t = f"{a}.2.1"
        law = "FKMLMixed.ratio_law"
    emit(f"{side}_{bits}", f"""(hq : q ∈ domain)
    (ht : {a}.2.1 {cond}) (hr : {a}.2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (z n) P) (hf : FKMLMixed.MultiFit s hq {d} {f} z)
    (hn : ∀ n, AEMeasurable (y n) P) (hg : FKMLMixed.MultiFit s hq {d} {g} y) :
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q z n w - sampleGain s q y n w))
      atTop (fun u ↦ 2 * ({value} {f} u - {value} {g} u))
      (fun _ ↦ P) (({endpoint}).prod
        (multivariateGaussian 0 (FKMLMixed.info {t} {a}.2.2))) :=
  {law} s {d} hq ht hr hm hf hn hg""")


def fast_contact(bits, right):
    """Transfer an actual physical maximizing choice into the bounded gain comparison."""
    flags = bits[:2] + bits[2:][::-1] if right else bits
    f = free(flags)
    d = str(right).lower()
    side = "right" if right else "left"
    a = f"(FKMLMixed.orient {d} q)"
    emit(f"window_{side}_{bits}", f"""(hq : q ∈ domain)
    (ha : {a}.2.1 = 1) (ht : {a}.2.2 ∈ Ico (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (z n) P) (h : FKMLMixed.MultiFit s hq {d} {f} z) :
    let u := FKMLContact.sideSample s {d}
    let t := {a}.2.2
    ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ FKMLContact.GlobalFit u t {f} M ∧
      ∀ B > (0:ℝ), ∀ ε > (0:ℝ), ∀ᶠ i in Face.highProbability P,
        let n := i.1
        let w := i.2
        let y := FKMLContact.Vector.witness u t {f} n w (M n w)
        |y.1.2-1|+|y.2.1-1| ≤ B/Real.sqrt (n:ℝ) →
        |FKMLContact.bothShift t (M n w)| ≤ B/FKMLContact.profileRate t n →
        |sampleGain s q z n w - (FKMLContact.spacingGain u t {f} n w +
          FKMLContact.fittedPole u t M n w + FKMLContact.fittedGaussian u t {f} M n w)| ≤
          ε*(1+|FKMLContact.fittedPole u t M n w|) :=
  FKMLContact.physical_window s {d} hq ha ht hm h""")


def coupled_contact(bits, right, regime):
    """Compare the full fit against each mask in physical order, including the null."""
    flags = bits[:2] + bits[2:][::-1] if right else bits
    f, g = free("1111"), free(flags)
    d = str(right).lower()
    side = regime + "e" if right else "e" + regime
    a = f"(FKMLMixed.orient {d} q)"
    if regime == "r":
        bound = "∈ Ico (-1 : ℝ) (1/2)"
        law = f"""(FKMLContact.contactLaw.prod
        (multivariateGaussian 0 (FKMLContact.Vector.info {a}.2.2))) :="""
        gain = f"FKMLContact.Vector.gainValue {a}.2.2"
        prefix = "FKMLContact.Vector."
    elif regime == "c":
        bound = "= 1/2"
        law = """(FKMLContact.contactLaw.prod ((gaussianReal 0 1).prod
        (multivariateGaussian 0 (FKMLJoint.info 1 (1/2))))) :="""
        gain = "FKMLContact.criticalReport"
        prefix = "FKMLContact.critical_"
    else:
        bound = "∈ Ioo (1/2 : ℝ) 1"
        law = f"""((Endpoint.poissonLaw (1/{a}.2.2)).prod (FKMLContact.contactLaw.prod
        (multivariateGaussian 0 (FKMLJoint.info 1 {a}.2.2)))) :="""
        gain = f"FKMLContact.fractionalReport {a}.2.2"
        prefix = "FKMLContact.fractional_"
    fits = f"""(hq : q ∈ domain)
    (ha : {a}.2.1 = 1) (ht : {a}.2.2 {bound})
    (hm : ∀ n, AEMeasurable (z n) P) (hf : FKMLMixed.MultiFit s hq {d} {f} z)
    (hn : ∀ n, AEMeasurable (y n) P) (hg : FKMLMixed.MultiFit s hq {d} {g} y) :"""
    emit(f"{side}_{bits}", f"""{fits}
    TendstoInDistribution (fun n w ↦ (sampleGain s q z n w, sampleGain s q y n w))
      atTop (fun u ↦ ({gain} {f} u, {gain} {g} u)) (fun _ ↦ P)
      {law}
  {prefix}joint_gains s {d} hq ha ht hm hf hn hg""")
    emit(f"{side}_ratio_{bits}", f"""{fits}
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q z n w - sampleGain s q y n w))
      atTop (fun u ↦ 2 * ({gain} {f} u - {gain} {g} u)) (fun _ ↦ P)
      {law}
  {prefix}ratio_law s {d} hq ha ht hm hf hn hg""")


def contact(right):
    """Check the shape reductions and the joint location and scale gain law in both orientations."""
    side, flag, pair = ("right", "true", "a, 1") if right else ("left", "false", "1, a")
    p = "((m, σ), " + pair + ")"
    hyp = f"""{{a : ℝ}} (hp : {p} ∈ domain)
    (hm : ∀ n, AEMeasurable (z n) P)
    (hf : FKMLMixed.MultiFit s hp {flag} ⟨false, false, true, true⟩ z)"""
    emit(f"contact_location_{side}", f"""{{a : ℝ}} (hp : {p} ∈ domain)
    (ha : a ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (z n) P)
    (hf : FKMLMixed.MultiFit s hp {flag} ⟨true, false, false, false⟩ z) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (sampleGain s {p} z) atTop (fun x : ℝ ↦ x / 2)
      (fun _ ↦ P) (expMeasure (1/2)) :=
  FKMLContact.{side}_location_gain s ha hm hf""")
    emit(f"contact_scale_{side}", f"""{{a : ℝ}} (hp : {p} ∈ domain)
    (ha : a ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (z n) P)
    (hf : FKMLMixed.MultiFit s hp {flag} ⟨false, true, false, false⟩ z) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (sampleGain s {p} z) atTop (fun x : ℝ ↦ x / 2)
      (fun _ ↦ P) (expMeasure (1/2)) :=
  FKMLContact.{side}_scale_gain s ha hm hf""")
    emit(f"contact_shared_{side}", f"""{{a : ℝ}} (hp : {p} ∈ domain)
    (ha : a ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (z n) P)
    (hf : FKMLMixed.MultiFit s hp {flag} ⟨false, true, false, false⟩ z)
    (hn : ∀ n, AEMeasurable (y n) P)
    (hg : FKMLMixed.MultiFit s hp {flag} ⟨true, false, false, false⟩ y) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun n w ↦ (sampleGain s {p} y n w, sampleGain s {p} z n w))
      atTop (fun x : ℝ ↦ (x / 2, x / 2)) (fun _ ↦ P) (expMeasure (1/2)) ∧
    TendstoInMeasure P (fun n w ↦ 2 * (sampleGain s {p} y n w - sampleGain s {p} z n w))
      atTop (fun _ ↦ 0) :=
  FKMLContact.{side}_shared_gain s ha hm hf hn hg""")
    emit(f"contact_gain_{side}", hyp + f"""
    (ha : a ∈ Ico (-1 : ℝ) (1 / 2)) :
    let J := FKMLMixed.SingleShape.variance 1 a
    TendstoInDistribution (sampleGain s {p} z) atTop
      (FKMLMixed.SingleShape.gain J a) (fun _ ↦ P) (gaussianReal 0 J.toNNReal) :=
  FKMLContact.both_gain s {flag} hp rfl ha hm hf""")
    emit(f"contact_zero_{side}", hyp + f"""
    (ha : a ∈ Ico (-1 : ℝ) 1)
    (hg : FKMLMixed.MultiFit s hp {flag} ⟨false, false, false, true⟩ y) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      2 * (sampleGain s {p} z n w - sampleGain s {p} y n w) = 0 :=
  FKMLContact.zero_contrast s {flag} hp rfl ha hm hf hg""")


if __name__ == "__main__":
    print("""import Asymptotics.Families.FKMLRegularGain
import Asymptotics.Families.FKMLLinkedPhysical
import Asymptotics.Families.FKMLTransitionContrast
import Asymptotics.Families.FKMLContactShapeGain
import Asymptotics.Families.FKMLContactSharedGain
import Asymptotics.Families.FKMLCriticalRatio
import Asymptotics.Families.FKMLMixedRatio
import Asymptotics.Families.FKMLContactFractionalRatio
import Asymptotics.Edge.Poisson
import Mathlib.Tactic
open Set Filter Topology MeasureTheory ProbabilityTheory Asymptotics
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLRegular Asymptotics.FKMLLinked
namespace GainChecks
attribute [local instance] Endpoint.poissonLaw_probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {q : Chart} {z y : ℕ → Ω → Chart} {m σ c : ℝ}
""")
    for i in range(15):  # All proper restrictions including the simple null.
        regular(f"{i:04b}")
        for right, critical in product((False, True), repeat=2):
            fast_regular(f"{i:04b}", right, critical)
    for loc, reflected in product((False, True), repeat=2):
        for label, a, b in [("lt", "2/3", "3/4"), ("gt", "3/4", "2/3"), ("eq", "2/3", "2/3")]:
            inversion(label, a, b, loc, reflected)
    for i in range(1, 15):
        double(f"{i:04b}")
        for right in (False, True):
            transition(f"{i:04b}", right)
    for right in (False, True):
        contact(right)
        for i in range(16):
            for regime in ("r", "c", "f"):
                coupled_contact(f"{i:04b}", right, regime)
            fast_contact(f"{i:04b}", right)
    print("end GainChecks")
