module

public import Asymptotics.Families.FKMLCrossPaths
public import Asymptotics.Families.FKMLCrossGeometry
public import Asymptotics.Families.FKMLCrossExpansion
public import Asymptotics.Families.FKMLCrossReport
public import Asymptotics.Families.FKMLCrossLR
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Six restricted FKML estimators and likelihood ratio laws

Each fit retains the mobile endpoint gains and no Gaussian gain.

## Deviations
Both true shapes are strictly fractional. Restrictions are at normalized
truth. A Boolean true selects the left shape as the free shape.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld
namespace Asymptotics.FKMLCross

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q T : ℕ → Ω → Chart}

variable {k : Hold} {l : Bool}

omit [IsProbabilityMeasure P] in
private theorem holds (s : IIDSample P unitLaw) (h : Held s t r (model k l t r) T) :
    ∀ᶠ i in highProbability P,
      ((T i.1 i.2).1.1 = 1 ∨ (T i.1 i.2).1.2 = t) ∧
      ((T i.1 i.2).2.1 = t ∨ (T i.1 i.2).2.2 = r) := by
  filter_upwards [h] with i hi
  obtain ⟨hp,hs⟩ := hi.1.2
  constructor
  · cases k
    · exact Or.inl hp
    · exact Or.inr hp
    · exact Or.inl hp.1
  · cases l
    · exact Or.inl hs
    · exact Or.inr hs

theorem rate (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hn : ∀ n, AEMeasurable (T n) P) (h : Held s t r (model k l t r) T) :
    BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ min t r • (T n w - trueParam t r)) :=
  tight_rate ht hr (FKMLHeld.chart_limit s ht hr (mem k l t r) h)
    (report_tight s ht hr hn (control s ht hr h).1) (holds s h)

def endpointLimit (t r : ℝ) (a b : Bool) (z : Experiment) :=
  (keep a (poissonRoot (1/t) z.1), keep b (poissonRoot (1/r) z.2.1))

theorem endpoints (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hn : ∀ n, AEMeasurable (T n) P) (h : Held s t r (model k l t r) T) :
    TendstoInDistribution (report t r T) atTop (endpointLimit t r (mobile k l) (mobile k (!l)))
      (fun _ ↦ P) (experimentLaw t r) := by
  have hp := optimized_joint s ht hr (finite_law s ht hr)
  have hc : Continuous (fun x : Pair × Pair × V ↦
      (keep (mobile k l) x.1.1,keep (mobile k (!l)) x.2.1.1)) := by
    unfold keep
    split_ifs <;> fun_prop
  have hm (n : ℕ) : AEMeasurable (report t r T n) P := by
    have hz := (measurable_toChart t r).comp_aemeasurable (hn n)
    unfold report scaledReport
    exact (aemeasurable_const.mul hz.fst.fst).prodMk (aemeasurable_const.mul hz.fst.snd)
  exact limit_of_sub_tendstoInMeasure (hp.continuous_comp hc) hm
    (FKMLCross.report_close s ht hr (control s ht hr h).1)

theorem restricted_gain (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hn : ∀ n, AEMeasurable (T n) P) (h : Held s t r (model k l t r) T) :
    Tendsto (fun i ↦ gain s t r T i.1 i.2 -
      selectedGain s ht hr (mobile k l) (mobile k (!l)) i.1 i.2)
      (highProbability P) (𝓝 0) := by
  have hc := mem k l t r
  have hl := FKMLHeld.chart_limit s ht hr hc h
  obtain ⟨hf,⟨K,hK,hleft⟩,L,hL,hright⟩ := control s ht hr h
  have hb := report_tight s ht hr hn hf
  have he := FKMLCross.expansion s ht hr hl hb hK hL hleft hright
  have hz := linearize_zero s ht hr (zero_geometry ht hr hl hb (holds s h))
  have htight := boundedInProbability_of_limit (limit_of_sub_tendstoInMeasure
    ((influence_clt s ht hr).continuous_comp (FKMLProfile.continuous_project t r 0))
    (fluctuation_measurable hn) hz)
  have hs := shape_gain ht hr hl (FKMLHeld.competitive s ht hr hc h) htight (d := 0) hz he
  have hv : Tendsto (fun i ↦ fluctuation t r T i.1 i.2) (highProbability P) (𝓝 0) := by
    simp only [FKMLProfile.project_fixed, sub_zero] at hz
    exact highProbability_tendsto hz
  have hq := (show Continuous (quadratic t r) by
    unfold quadratic; fun_prop).continuousAt.tendsto.comp hv
  rw [show quadratic t r 0 = 0 by simp [quadratic]] at hq
  have hh := (hs.add hq).add (gain_error s ht hr hf hb)
  rw [add_zero,add_zero] at hh
  refine hh.congr fun i ↦ ?_
  unfold gain
  rw [total_split s t r (fun n w ↦ toChart t r (T n w))]
  simp only [Function.comp_apply]
  ring

theorem profile (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Held s t r (model k l t r) T) :
    TendstoInDistribution (FKMLProfile.statistic s t r Q T) atTop
      (lrLimit t r (mobile k l) (mobile k (!l))) (fun _ ↦ P) (experimentLaw t r) :=
  lr_limit s ht hr hm h hn (restricted_gain s ht hr hn hf)

theorem wilks (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Held s t r (model k l t r) T)
    (hk : k ≠ .joint) :
    TendstoInDistribution (FKMLProfile.statistic s t r Q T) atTop id (fun _ ↦ P)
      (chiSquareLaw 2) := by
  have he := restricted_gain s ht hr hn hf
  have a : mobile k l = true := by cases k <;> first | rfl | exact (hk rfl).elim
  have b : mobile k (!l) = true := by cases k <;> first | rfl | exact (hk rfl).elim
  rw [a,b] at he
  exact wilks_of_both s ht hr hm h hn he

end Asymptotics.FKMLCross
