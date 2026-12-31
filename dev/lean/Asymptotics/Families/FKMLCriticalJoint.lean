module

public import Asymptotics.Families.FKMLCriticalOracle
public import Asymptotics.Families.FKMLCriticalCross
public import Asymptotics.Edge.Joint
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Independent Gaussian limits for the critical and regular FKML scores

## Deviations
Issue #142. Read the iid uniform coordinates from the critical endpoint.
The oracle uses true gaps. The transfer to other shifts requires relative
comparison of the pole gain, with no preliminary tightness assumption.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

private theorem cross_scale :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * (|(criticalRate n)⁻¹| * |(√(n:ℝ))⁻¹|))
      atTop (𝓝 0) := by
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  apply ((Real.tendsto_sqrt_atTop.comp hlog).inv_tendsto_atTop).congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hp : 0 < √(n:ℝ) := Real.sqrt_pos.mpr (by linarith)
  have hl := sqrt_pos.mpr (Real.log_pos hn')
  change (√(log (n:ℝ)))⁻¹ = _
  rw [criticalRate, Real.sqrt_mul (by positivity : 0 ≤ (n:ℝ)),
    abs_of_pos (by positivity), abs_of_pos (by positivity)]
  field_simp
  rw [Real.sq_sqrt (by positivity)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {r : ℝ}

theorem joint_score (hr : r ∈ Ico (-1 : ℝ) (1/2)) :
    TendstoInDistribution (fun n w ↦
      (reference (leftGaps s (1/2) r) n w, normalizedScore s (score (1/2) r) n w))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) r))) := by
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  let u (n : ℕ) := (criticalRate n)⁻¹
  let f := basePole (1/2) r
  have he (n : ℕ) : Edge.Joint.rowSum s f u n =ᵐ[P] reference (leftGaps s (1/2) r) n := by
    have hobs : ∀ᵐ w ∂P, ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1 := by
      apply ae_all_iff.mpr
      intro i
      exact ((s.law i).ae_iff (by have ht : MeasurableSet (Ioo (0:ℝ) 1) := measurableSet_Ioo; fun_prop : Measurable (fun p : ℝ ↦ p ∈ Ioo (0 : ℝ) 1))).mpr (ae_restrict_mem measurableSet_Ioo)
    filter_upwards [hobs] with w hw
    simp only [Edge.Joint.rowSum, reference, Edge.score, leftGaps, u, f, basePole,
      poleTerm, inside, hw, ite_true, add_zero, mul_inv, Finset.sum_sub_distrib,
      Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← Finset.mul_sum]
    ring
  have hF := (reference_limit (leftGaps s (1/2) r) hr').congr
    (fun n ↦ (he n).symm) (ae_of_all _ fun _ ↦ rfl)
  have hm := moments_closed (by constructor <;> norm_num : (1/2:ℝ) ∈ Ico (1/2) 1) hr
  have hj := Edge.Joint.rowSum_score s (basePole_measurable (1/2) r) hm.measurable_score
    (basePole_integrable half_mem hr') (hm.memLp.integrable one_le_two)
    (cross hr) u cross_scale hF (hm.clt s)
  refine hj.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [he n] with w hw using Prod.ext hw rfl

theorem joint_competitive (hr : r ∈ Ico (-1 : ℝ) (1/2)) {z : ℕ → Ω → ℝ}
    (hm : ∀ n, AEMeasurable (z n) P) (hz : Competitive (leftGaps s (1/2) r) z) :
    TendstoInDistribution (fun n w ↦ (z n w, normalizedScore s (score (1/2) r) n w))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) r))) := by
  have hj := joint_score s hr
  refine limit_of_sub_tendstoInMeasure hj (fun n ↦ (hm n).prodMk
    (hj.forall_aemeasurable n).snd) ?_
  have he := competitive_error _ (show r ∈ Icc (-1 : ℝ) 1 from
    ⟨hr.1, by linarith [hr.2]⟩) hz
  rw [tendstoInMeasure_iff_norm] at he ⊢
  simpa [Prod.norm_def] using he

end Asymptotics.FKMLCritical
