module

public import Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# From the mixed global FKML fit to the endpoint limit

## Deviations
Issue #114. Location must be free. The endpoint result assumes a small
aggregate change in the non-pole score between truth and the fitted chart.
The gain in the endpoint result is for the compensated power criterion.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {σ a b : Option ℝ} {Q : ℕ → Ω → Chart}

theorem shift_measurable (d : Bool) (q : Chart) (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (scaledShift d q Q n) P := by
  unfold scaledShift shift lower unit
  cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop

private theorem accurate_null {t r : ℝ} (g : IIDSample P (gapLaw t r)) {Y : Ω → ℝ}
    (hm : AEMeasurable Y P) (n : ℕ) (ε : ℝ) :
    NullMeasurableSet {w | Accurate g n w (Y w) ε} P := by
  have ho (i) := (g.law i).aemeasurable
  simp only [Accurate, Edge.feasible, ofPred_and, ofPred_forall]
  refine NullMeasurableSet.inter ?_ ?_
  · exact NullMeasurableSet.iInter fun i ↦ NullMeasurableSet.iInter fun _ ↦
      nullMeasurableSet_lt aemeasurable_const (by fun_prop)
  apply nullMeasurableSet_lt _ aemeasurable_const
  unfold Edge.score
  fun_prop

def SmallDrift (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) :=
  Tendsto (fun i ↦ driftSum d q (Q i.1 i.2) (fun j ↦ s.obs j i.2) i.1)
    (highProbability P) (𝓝 0)

variable [IsProbabilityMeasure P]

theorem global_accurate (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds none σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s hq σ a b Q)
    (hd : SmallDrift s d q Q) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2) ε := by
  have h := ((remainder_small ht hr (fromSide s d)).add hd).abs
  rw [zero_add, abs_zero] at h
  refine highProbability_of_ae_imp (h.eventually (gt_mem_nhds hε))
    (fun n ↦ accurate_null _ (shift_measurable d q hm n) _ _) ?_
  filter_upwards [global_equation s d hq ht hr hk hf] with w hw
  filter_upwards [hw] with n hn he
  refine ⟨hn.1, ?_⟩
  have hh := hn.2
  rw [add_assoc, add_eq_zero_iff_eq_neg] at hh
  change |residualAt (gaps s d q) n w (scaledShift d q Q n w)| < ε
  rw [hh, abs_neg]
  exact he

def central (s : IIDSample P unitLaw) (d : Bool) (q : Chart) :=
  normalizedScore (fromSide s d) (score (orient d q).2.1 (orient d q).2.2)

theorem global_peak (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds none σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s hq σ a b Q)
    (hd : SmallDrift s d q Q) :
    PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q) := by
  have hr' : (orient d q).2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  refine transfer ht hr' _ _ ?_ (shift_measurable d q hm) (global_accurate s d hq ht hr hk hm hf hd)
  intro m v
  have h := moments ht hr
  exact record_score (fromSide s d) (gaps s d q) (measurable_gap (orient d q).2.1 (orient d q).2.2)
    (by cases d <;> intros <;> rfl) ht hr' h.measurable_score h.memLp (h.clt _) v

end Asymptotics.FKMLMixed
