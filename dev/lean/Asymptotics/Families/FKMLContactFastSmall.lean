module

public import Asymptotics.Families.FKMLContactFastApprox
public import Asymptotics.Families.FKMLContactResidual
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Negligible endpoint displacement at the regular scale, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Threshold
namespace Asymptotics.FKMLContact.Fast

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem shift_measurable (t : ℝ) (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (tripleShift s t Q n) P := by
  unfold tripleShift
  have h := aemeasurable_sampleMin (leftGaps s 1 t) n
  fun_prop

private theorem small_of_tight {r a : ℕ → ℝ} {H : ℕ → Ω → ℝ}
    (hb : BoundedInProbability P (fun n w ↦ r n * H n w))
    (ha : Tendsto a atTop (𝓝 0)) (he : ∀ᶠ n in atTop, a n * r n = √(n:ℝ)) :
    Tendsto (fun i : ℕ × Ω ↦ √(i.1:ℝ)*H i.1 i.2) (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded hb
  intro R hR
  have h := ha.abs.mul_const R
  rw [abs_zero,zero_mul] at h
  filter_upwards [highProbability_atTop P he,highProbability_atTop P (h.eventually_lt_const hε)]
    with i hi hi' hR'
  rw [dist_zero_right,← hi,mul_assoc,norm_mul]
  exact (mul_le_mul_of_nonneg_left hR' (norm_nonneg _)).trans_lt hi'

variable [IsProbabilityMeasure P]

theorem fractional_shift_small (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 ((i.1:ℝ)^t*tripleShift s t Q i.1 i.2) ε) :
    Tendsto (fun i : ℕ × Ω ↦ √(i.1:ℝ)*tripleShift s t Q i.1 i.2) (highProbability P) (𝓝 0) := by
  let Y := fun (n : ℕ) w ↦ (n:ℝ)^t*tripleShift s t Q n w
  have hx (n : ℕ) : AEMeasurable (Y n) P := aemeasurable_const.mul (shift_measurable s t hm n)
  have h := fractional_transfer s ht measurable_const (memLp_const _) (null_score s) hx hY
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hb : BoundedInProbability P Y :=
    boundedInProbability_of_limit ((h.continuous_comp continuous_fst).continuous_comp continuous_fst)
  apply small_of_tight (r:=fun n ↦ (n:ℝ)^t) hb
    ((tendsto_rpow_neg_atTop (sub_pos.mpr ht.1)).comp tendsto_natCast_atTop_atTop)
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [Function.comp_apply,← rpow_add (Nat.cast_pos.mpr hn),sqrt_eq_rpow]
  congr 1
  ring

local notation "c" => (1/2:ℝ)

theorem critical_shift_small (hm : ∀ n, AEMeasurable (Q n) P)
    (hY : TendstoInMeasure P (fun n w ↦ criticalRate n * tripleShift s c Q n w -
      reference (rightGaps s 1 c) n w) atTop (fun _ ↦ 0)) :
    Tendsto (fun i : ℕ × Ω ↦ √(i.1:ℝ)*tripleShift s c Q i.1 i.2) (highProbability P) (𝓝 0) := by
  have hx (n : ℕ) : AEMeasurable (fun w ↦ criticalRate n * tripleShift s c Q n w) P :=
    aemeasurable_const.mul (shift_measurable s c hm n)
  have h := limit_of_sub_tendstoInMeasure (reference_limit _
    (show (1:ℝ) ∈ Icc (-1) 1 from ⟨by norm_num,le_rfl⟩)) hx hY
  have hl := tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  apply small_of_tight (r:=criticalRate) (boundedInProbability_of_limit h)
    (tendsto_sqrt_atTop.comp hl).inv_tendsto_atTop
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hp := sqrt_pos.mpr (log_pos (show (1:ℝ) < n by exact_mod_cast hn))
  change (√(log (n:ℝ)))⁻¹ * criticalRate n = _
  rw [criticalRate,sqrt_mul (by positivity : 0 ≤ (n:ℝ))]
  field_simp

end Asymptotics.FKMLContact.Fast
