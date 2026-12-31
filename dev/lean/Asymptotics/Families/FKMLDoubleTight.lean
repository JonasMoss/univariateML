module

public import Asymptotics.Families.FKMLDoubleRay
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tightness for double-critical endpoint fits

## Deviations
Issue #142. The two shapes are fixed. A fit need only beat the truth.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free) {p : ℕ → Ω → V}

theorem rate_pos {n : ℕ} (hn : 1 < n) : 0 < criticalRate n := by
  have h : (1:ℝ) < n := by exact_mod_cast hn
  exact sqrt_pos.mpr (mul_pos (by linarith) (log_pos h))

private theorem sphere {R : ℝ} (hR : 0 ≤ R) :
    ∀ᶠ i in highProbability P, ‖endpointScore (scores s i.1 i.2)‖ ≤ R →
      ∀ e ∈ feasibleEnds s f i.1 i.2, 0 ≤ localGain s i.1 i.2 e → ‖e‖ ≤ 2*R+2 := by
  let B := 2*R+2
  have hB : 0 < B := by unfold B; positivity
  filter_upwards [actual_window s f hB one_pos,highProbability_atTop P
    (eventually_gt_atTop 1)] with i hw hn hz e he hg
  by_contra! hd
  have hp : 0 < ‖e‖ := hB.trans hd
  let t := B / ‖e‖
  have ht : 0 < t := div_pos hB hp
  have hu : t ≤ 1 := (div_le_one hp).mpr hd.le
  let x := t • e
  have hx : ‖x‖ = B := by
    rw [show x = t • e from rfl,norm_smul,norm_eq_abs,abs_of_pos ht]
    exact div_mul_cancel₀ _ hp.ne'
  have hv : 0 ≤ localGain s i.1 i.2 x :=
    shrink s f (by omega) (rate_pos hn) he hg ht hu
  have H := (abs_lt.mp (hw x ((ends f).smul_mem t he.1) hx.le).2).2
  have hi := (real_inner_le_norm (endpointScore (scores s i.1 i.2)) x).trans
    (mul_le_mul_of_nonneg_right hz (norm_nonneg _))
  unfold endCost criterion at H
  rw [ContinuousLinearMap.id_apply,real_inner_self_eq_norm_sq,hx] at H
  rw [hx] at hi
  unfold B at hi H
  linarith only [hi,H,hv,hR]

theorem fixed_tight (h : ∀ᶠ i in highProbability P,
    p i.1 i.2 ∈ feasibleEnds s f i.1 i.2 ∧ 0 ≤ localGain s i.1 i.2 (p i.1 i.2)) :
    BoundedInProbability P p := by
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr⟩ := boundedInProbability_of_limit
    ((joint_score s).continuous_comp continuous_endpointScore) _ hη'
  refine ⟨2*R+2,by positivity,?_⟩
  have hh := highProbability_iff.mp ((sphere s f hR).and h)
  filter_upwards [hr,hh.eventually (Iio_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases hb : R < ‖endpointScore (scores s n w)‖
  · exact Or.inl hb
  · exact Or.inr fun hi ↦ not_lt_of_ge (hi.1 (not_lt.mp hb) _ hi.2.1 hi.2.2) hw

theorem global_limit (hm : ∀ n, AEMeasurable (p n) P)
    (hg : ∀ n, AEMeasurable (fun w ↦ localGain s n w (p n w)) P)
    (hmax : ∀ᶠ i in highProbability P, p i.1 i.2 ∈ feasibleEnds s f i.1 i.2 ∧
      IsMaxOn (localGain s i.1 i.2) (feasibleEnds s f i.1 i.2) (p i.1 i.2)) :
    TendstoInDistribution (fun n w ↦ (p n w,localGain s n w (p n w))) atTop
      (fixedReport f) (fun _ ↦ P) law := by
  refine fixed_limit s f (fixed_tight s f ?_) hm hg ?_
  · filter_upwards [hmax,actual_window s f one_pos one_pos] with i hi hw
    have hz := (hw 0 (ends f).zero_mem (by simp)).1
    have he : localGain s i.1 i.2 0 = 0 := by
      simp [localGain,actual,fixedGain,truth]
    exact ⟨hi.1,he ▸ (show localGain s i.1 i.2 0 ≤ _ from hi.2 hz)⟩
  filter_upwards [hmax] with i hi
  exact ⟨hi.1.1,fun _ hy ↦ hi.2 hy⟩

end Asymptotics.FKMLDouble
