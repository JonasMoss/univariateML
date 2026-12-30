module

public import Asymptotics.Families.PowbendThreeCLT
import Asymptotics.Face.Halfspace
import Mathlib.Probability.Distributions.Gaussian.Fernique
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Gaussian limit of the untruncated critical score

The total absolute contribution of omitted ranks is controlled in
expectation, including the centering correction. The limit also
determines the exact zero-cutoff contact probability at held exponent.

## Deviations

Only the true exponent three and true cutoff zero are considered.
The fitted exponent requires an additional score comparison.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

variable {n : ℕ}

theorem scale_eq (n : ℕ) : criticalScale n = sqrt (n:ℝ) * sqrt (log (n:ℝ)) :=
  Real.sqrt_mul (by positivity) _

theorem scale_pos (hn : 1 < n) : 0 < criticalScale n := by
  have h : (1:ℝ) < n := by exact_mod_cast hn
  rw [scale_eq]
  exact mul_pos (sqrt_pos.mpr (zero_lt_one.trans h)) (sqrt_pos.mpr (log_pos h))

theorem omitted_limit :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * (mean 3 0 - average n) / criticalScale n) atTop (𝓝 0) := by
  refine squeeze_zero' ?_ ?_ ((tendsto_const_nhds (x := 2 / Z (3,0))).div_atTop rootLog_top)
  · filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    exact div_nonneg (mul_nonneg (Nat.cast_nonneg _) (omitted n).1) (scale_pos hn).le
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hr : 0 < sqrt (n:ℝ) := by positivity
  have hz := z3
  have hl : 0 < sqrt (log (n:ℝ)) := sqrt_pos.mpr (log_pos (by exact_mod_cast hn))
  have hh := (omitted n).2.trans (div_le_div_of_nonneg_right
    (div_le_div_of_nonneg_left two_pos.le hr (cut_ge n)) hz.le)
  refine (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hh
    (Nat.cast_nonneg _)) (scale_pos hn).le).trans_eq ?_
  rw [scale_eq]
  field_simp
  nlinarith [sq_sqrt (show (0:ℝ) ≤ n by positivity)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P μ)

def score (sample : IIDSample P μ) (n : ℕ) (ω : Ω) :=
  (total (data sample n ω) - n * mean 3 0) / criticalScale n

def error (sample : IIDSample P μ) (n : ℕ) (ω : Ω) :=
  ((∑ i ∈ Finset.range n, (rank (sample.obs i ω) - kept n (sample.obs i ω))) +
    n * (mean 3 0 - average n)) / criticalScale n

theorem error_bound (n : ℕ) (ω : Ω) :
    |score sample n ω - trimmed sample n ω| ≤ error sample n ω := by
  let D := ∑ i ∈ Finset.range n, (rank (sample.obs i ω) - kept n (sample.obs i ω))
  let B := n * (mean 3 0 - average n)
  have hD : 0 ≤ D := Finset.sum_nonneg fun _ _ ↦ sub_nonneg.mpr (kept_bounds _ _).2.2
  have hB : 0 ≤ B := mul_nonneg (Nat.cast_nonneg _) (omitted _).1
  have he : score sample n ω - trimmed sample n ω = (D-B) / criticalScale n := by
    unfold score total data trimmed Uniform.scale row D B
    simp only [← Fin.sum_univ_eq_sum_range,← Finset.sum_div,Finset.sum_sub_distrib,
      Finset.sum_const, Finset.card_range,nsmul_eq_mul,scale_eq]
    ring
  rw [he,abs_div,abs_of_nonneg (show 0 ≤ criticalScale n from sqrt_nonneg _)]
  exact div_le_div_of_nonneg_right ((abs_sub _ _).trans_eq
    (by rw [abs_of_nonneg hD,abs_of_nonneg hB])) (sqrt_nonneg _)

theorem error_integral (n : ℕ) :
    Integrable (error sample n) P ∧ (∫ ω, error sample n ω ∂P) =
      2 * ((n:ℝ) * (mean 3 0 - average n) / criticalScale n) := by
  let D (k : ℕ) := rank k - kept n k
  have hi : Integrable D μ := rank_int.sub (kept_int _)
  have hi' (i : ℕ) : Integrable (fun ω ↦ D (sample.obs i ω)) P :=
    (sample.law i).integrable_comp hi
  have he (i : ℕ) : (∫ ω, D (sample.obs i ω) ∂P) = mean 3 0 - average n := by
    have hid := ((sample.law i).identDistrib HasLaw.id).comp
      (show Measurable D from Measurable.of_discrete)
    have hi₀ : (∫ ω, D (sample.obs i ω) ∂P) = (∫ k, D k ∂μ) := hid.integral_eq
    rw [hi₀]
    unfold D
    rw [integral_sub rank_int (kept_int n),expectation,average]
  have hs := integrable_finsetSum (Finset.range n) fun i _ ↦ hi' i
  refine ⟨(hs.add (integrable_const _)).div_const _, ?_⟩
  change (∫ ω, ((∑ i ∈ Finset.range n, D (sample.obs i ω)) +
    n * (mean 3 0 - average n)) / criticalScale n ∂P) = _
  rw [integral_div, integral_add hs (integrable_const _), integral_finsetSum _ (fun i _ ↦ hi' i),
    integral_const,probReal_univ,one_smul]
  simp_rw [he]
  rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  ring

theorem score_clt :
    TendstoInDistribution (score sample) atTop id (fun _ ↦ P) (gaussianReal 0 J.toNNReal) := by
  apply limit_of_sub_tendstoInMeasure (trimmed_clt sample)
  · intro n
    have h : AEMeasurable (data sample n) P :=
      AEMeasurable.of_eval fun i ↦ (sample.law i).aemeasurable
    exact (measurable_of_countable
      (f := fun x : Fin n → ℕ ↦ (total x - n*mean 3 0) / criticalScale n)).comp_aemeasurable h
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hl := ENNReal.tendsto_ofReal ((omitted_limit.const_mul 2).div_const ε)
  rw [mul_zero,zero_div,ENNReal.ofReal_zero] at hl
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl
    (.of_forall fun _ ↦ bot_le) (.of_forall fun n ↦ ?_)
  obtain ⟨hi,he⟩ := error_integral sample n
  have hn : 0 ≤ᵐ[P] error sample n := ae_of_all _ fun ω ↦
    (abs_nonneg _).trans (error_bound sample n ω)
  have hm := mul_meas_ge_le_integral_of_nonneg hn hi ε
  rw [he] at hm
  have hsub : {ω | ε ≤ ‖score sample n ω - trimmed sample n ω - 0‖} ⊆
      {ω | ε ≤ error sample n ω} := by
    intro ω h
    change ε ≤ ‖_ - 0‖ at h
    rw [sub_zero,Real.norm_eq_abs] at h
    exact h.trans (error_bound sample n ω)
  exact (measure_mono hsub).trans ((ENNReal.ofReal_toReal (measure_ne_top _ _)).symm.trans_le
    (ENNReal.ofReal_le_ofReal ((le_div_iff₀' hε).mpr hm)))

theorem half {X : ℕ → Ω → ℝ}
    (h : TendstoInDistribution X atTop id (fun _ ↦ P) (gaussianReal 0 J.toNNReal)) :
    Tendsto (fun n ↦ P {ω | 0 ≤ X n ω}) atTop (𝓝 (1/2 : ℝ≥0∞)) := by
  have hv := (Real.toNNReal_pos.mpr J_pos).ne'
  let _ := nullSingletonClass_gaussianReal (μ := 0) hv
  let Q := gaussianReal 0 J.toNNReal
  have hnull : Q.map id (frontier (Ici (0:ℝ))) = 0 := by
    rw [Measure.map_id,frontier_Ici,measure_singleton]
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hnull
  have hh : Q (Ici 0) = 1/2 := by
    unfold Q
    rw [show Ici (0:ℝ) = (fun x : ℝ ↦ -x) ⁻¹' Iic 0 by ext; simp,
      ← Measure.map_apply (by fun_prop) measurableSet_Iic,gaussianReal_map_neg,
      neg_zero,Face.gaussian_half_nonpositive _ hv]
  change Tendsto (fun n ↦ (P.map (X n)) (Ici 0)) atTop (𝓝 (Q.map id (Ici 0))) at ht
  rw [Measure.map_id,hh] at ht
  exact ht.congr fun n ↦
    Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) measurableSet_Ici

theorem contact_probability :
    Tendsto (fun n ↦ P {ω | IsMaxOn (objective 3 (data sample n ω)) (Ici 0) 0})
      atTop (𝓝 (1/2 : ℝ≥0∞)) := by
  apply (half (score_clt sample)).congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  congr 1
  ext ω
  change 0 ≤ score sample n ω ↔ _
  rw [score,le_div_iff₀ (scale_pos hn), zero_mul, sub_nonneg]
  exact (contact_iff (by norm_num : (2:ℝ)<3) _ (by omega)).symm

end
end Asymptotics.Powbend.Three
end
