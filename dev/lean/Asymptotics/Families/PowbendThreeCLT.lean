module

public import Asymptotics.Families.PowbendThreeMoments
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.Independence.CharacteristicFunction
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The power-bend critical score central limit theorem

The square-root truncation makes each summand negligible on the
critical scale. The centered triangular array converges by the
row-iid Lindeberg theorem. Markov's inequality controls both the
removed ranks and the correction to their centering.

## Deviations

This proof gives the marginal rank limit at exponent three. It
does not assert independence from an exponent estimator.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

variable {n : ℕ}

def row (n k : ℕ) := (kept n k - average n) / sqrt (log (n:ℝ))

theorem row_L2 (n : ℕ) : MemLp (row n) 2 μ := by
  let _ := prob (valid (by norm_num : (1:ℝ)<3) le_rfl)
  unfold row
  simpa only [div_eq_inv_mul, Pi.sub_apply] using
    ((kept_L2 n).sub (memLp_const (average n))).const_mul (sqrt (log (n:ℝ)))⁻¹

theorem row_zero (n : ℕ) : (∫ k, row n k ∂μ) = 0 := by
  let _ := prob (valid (by norm_num : (1:ℝ)<3) le_rfl)
  unfold row
  rw [integral_div,integral_sub (kept_int _) (integrable_const _),
    integral_const,probReal_univ,one_smul,average,sub_self,zero_div]

theorem row_var : Tendsto (fun n ↦ ∫ k, row n k ^ 2 ∂μ) atTop (𝓝 J) := by
  let _ := prob (valid (by norm_num : (1:ℝ)<3) le_rfl)
  apply var_limit.congr'
  filter_upwards [log_top.eventually (eventually_gt_atTop 0)] with n hn
  simp only [row,div_pow,sq_sqrt hn.le,integral_div,average]
  rw [variance_eq_integral (kept_L2 n).aemeasurable]

theorem row_bound (n k : ℕ) : |row n k| ≤ sqrt (n:ℝ) / sqrt (log (n:ℝ)) := by
  let _ := prob (valid (by norm_num : (1:ℝ)<3) le_rfl)
  have hb : average n ≤ sqrt (n:ℝ) := by
    have h := integral_mono (kept_int n) (integrable_const (sqrt (n:ℝ)))
      (fun k ↦ (kept_bounds n k).2.1)
    rwa [integral_const,probReal_univ,one_smul] at h
  rw [row,abs_div,abs_of_nonneg (sqrt_nonneg _)]
  apply div_le_div_of_nonneg_right _ (sqrt_nonneg _)
  exact abs_sub_le_iff.mpr ⟨by linarith [(average_bounds n).1,(kept_bounds n k).2.1],
    by linarith [(kept_bounds n k).1]⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P μ)

def trimmed (sample : IIDSample P μ) (n : ℕ) (ω : Ω) :=
  Uniform.scale n * ∑ i ∈ Finset.range n, row n (sample.obs i ω)

theorem trimmed_clt :
    TendstoInDistribution (trimmed sample) atTop id (fun _ ↦ P) (gaussianReal 0 J.toNNReal) := by
  let Y (n i : ℕ) := row n ∘ sample.obs i
  have hind (n) : iIndepFun (Y n) P :=
    sample.independent.comp (fun _ ↦ row n) (fun _ ↦ Measurable.of_discrete)
  have hid (n i) : IdentDistrib (Y n i) (Y n 0) P P :=
    (sample.identDistrib i 0).comp Measurable.of_discrete
  have hbase (n) : IdentDistrib (Y n 0) (row n) P μ :=
    ((sample.law 0).identDistrib HasLaw.id).comp Measurable.of_discrete
  have hm (n : ℕ) : AEMeasurable (trimmed sample n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hid n i).aemeasurable_fst).const_mul _
  refine ⟨hm,aemeasurable_id,?_⟩
  apply ProbabilityMeasure.tendsto_iff_tendsto_charFun.mpr
  intro t
  let Yt := fun n ω ↦ t * Y n 0 ω
  have hz : ∀ n, MemLp (Yt n) 2 P :=
    fun n ↦ ((sample.law 0).memLp_comp (row_L2 n)).const_mul t
  have hmean (n : ℕ) : (∫ ω, Yt n ω ∂P) = 0 := by
    unfold Yt
    rw [integral_const_mul,(hbase n).integral_eq,row_zero,mul_zero]
  have hv : Tendsto (fun n ↦ ∫ ω, (Yt n ω)^2 ∂P) atTop (𝓝 (t^2 * J)) := by
    apply (row_var.const_mul (t^2)).congr
    intro n
    simp only [Yt,mul_pow,integral_const_mul]
    exact congrArg (fun z ↦ t^2 * z)
      ((hbase n).comp (show Measurable (fun y : ℝ ↦ y^2) by fun_prop)).integral_eq.symm
  have hL : Uniform.Lindeberg (fun _ ↦ P) Yt := by
    intro δ hδ
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [rootLog_top.eventually (eventually_gt_atTop (|t|/δ)),
      rootLog_top.eventually (eventually_gt_atTop 0)] with n hn hp
    have he : {ω | δ*sqrt (n:ℝ) < |Yt n ω|} = ∅ := by
      ext ω
      simp only [mem_ofPred_eq,mem_empty_iff_false,iff_false,not_lt,Yt,abs_mul]
      refine (mul_le_mul_of_nonneg_left (row_bound n (sample.obs 0 ω)) (abs_nonneg t)).trans ?_
      rw [← mul_div_assoc, div_le_iff₀ hp]
      nlinarith [mul_le_mul_of_nonneg_right ((div_lt_iff₀ hδ).mp hn).le (sqrt_nonneg (n:ℝ))]
    simp [he]
  have h := Uniform.tendsto_charFun_row_pow (fun _ ↦ P) hz hmean hv hL
  simp only [ProbabilityMeasure.coe_mk,Measure.map_id,charFun_gaussianReal,Complex.ofReal_zero,
    mul_zero,zero_mul,zero_sub, Real.coe_toNNReal J J_pos.le,← neg_div]
  push_cast at h
  rw [mul_comm ((t:ℂ)^2)] at h
  refine h.congr fun n ↦ ?_
  change _ = charFun (P.map (fun ω ↦ (sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y n i ω)) t
  rw [charFun_inv_sqrt_mul_sum (hind n) (hid n),charFun_map_mul_comp (hid n 0).aemeasurable_fst]
  simp [Uniform.scale,mul_comm]


end
end Asymptotics.Powbend.Three
end
