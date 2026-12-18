module

public import Asymptotics.Families.TukeyContactDensity
public import Asymptotics.Families.Supp3TukeyJumpScore
import all Asymptotics.Threshold.JumpScaleLimits
import all Asymptotics.Families.TukeyHeldLocationJump
import all Asymptotics.Families.TukeyHeldScaleScore
import all Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyHeldJumpEndpoints

set_option linter.style.header false

/-!
# The score transition and the cost of reflection

## Deviations

The first moment suffices for the contact decision. The second moment
criterion describes the score, without asserting a limit for the likelihood gap.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular.Contact
open UnivariateML.LocScaleTukeyLambda
open UnivariateML.Endpoint
variable {n : ℕ} {l : ℝ}

theorem score_power (hl : 1 < l) (h2 : l < 2) (k : ℕ) (hk : -1 < (l - 2) * k) :
    IntegrableOn (fun u ↦ (jumpLogSlope l u) ^ k) (Ioo 0 1) := by
  let a := (l - 2) * k
  let f := fun u : ℝ ↦ u ^ a
  have hi : IntegrableOn f (Ioo 0 1) :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr hk
  have hr := (volume.measurePreserving_sub_left (1 : ℝ)).restrict_preimage
    (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))
  have he : (fun x : ℝ ↦ 1-x) ⁻¹' Ioo (0:ℝ) 1 = Ioo 0 1 := by
    ext x
    change (0 < 1-x ∧ 1-x < 1) ↔ (0 < x ∧ x < 1)
    constructor <;> intro p <;> constructor <;> linarith [p.1, p.2]
  rw [he] at hr
  have hi' := (integrable_map_measure (g := f) (by rw [hr.map_eq]; exact hi.1)
    hr.measurable.aemeasurable).mp (by rw [hr.map_eq]; exact hi)
  refine (hi.integrable.add hi').mono' (by
    unfold jumpLogSlope jumpWeightSlope jumpWeightDenom
    apply Measurable.aestronglyMeasurable
    fun_prop) ?_
  filter_upwards [ae_restrict_mem (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))] with u hu
  have hv := sub_pos.mpr hu.2
  have hD : 1 ≤ jumpWeightDenom l u := by
    have aux (t : ℝ) (ht : 0 < t) (ht' : t ≤ 1) : t ≤ t^(l-1) := by
      simpa using rpow_le_rpow_of_exponent_ge ht ht' (show l-1 ≤ 1 by linarith)
    unfold jumpWeightDenom
    linarith [aux u hu.1 hu.2.le, aux _ hv (by linarith [hu.1])]
  have hu0 := rpow_nonneg hu.1.le (l-2)
  have hv0 := rpow_nonneg hv.le (l-2)
  have hb : |jumpLogSlope l u| ≤ max (u^(l-2)) ((1-u)^(l-2)) := by
    rw [jumpLogSlope, abs_div, abs_neg, abs_of_nonneg (sq_nonneg (jumpWeightDenom l u))]
    refine le_trans (div_le_self (abs_nonneg _) (by nlinarith only [hD])) ?_
    rw [jumpWeightSlope, abs_mul, abs_of_pos (sub_pos.mpr hl)]
    refine le_trans (mul_le_of_le_one_left (abs_nonneg _) (by linarith)) ?_
    exact abs_le.mpr ⟨by linarith [le_max_right (u^(l-2)) ((1-u)^(l-2))],
      by linarith [le_max_left (u^(l-2)) ((1-u)^(l-2))]⟩
  change ‖_‖ ≤ u^a + (1-u)^a
  rw [Real.norm_eq_abs, abs_pow]
  unfold a
  rw [rpow_mul hu.1.le, rpow_mul hv.le, rpow_natCast, rpow_natCast]
  refine le_trans (pow_le_pow_left₀ (abs_nonneg _) hb k) ?_
  rcases le_total (u^(l-2)) ((1-u)^(l-2)) with he' | he'
  · rw [max_eq_right he']
    exact le_add_of_nonneg_left (pow_nonneg hu0 _)
  · rw [max_eq_left he']
    exact le_add_of_nonneg_right (pow_nonneg hv0 _)

/-- Exact variance cutoff in the uniform quantile coordinate. -/
theorem score_square_iff (hl : 1 < l) (h2 : l < 2) :
    IntegrableOn (fun u ↦ (jumpLogSlope l u)^2) (Ioo 0 1) ↔ 3/2 < l := by
  refine ⟨fun hi ↦ lt_of_not_ge fun hc ↦
    Supp3TukeyJumpScore.jump_score_infinite_second_moment hl hc hi, fun hc ↦ ?_⟩
  exact score_power hl h2 2 (by norm_num; linarith)

theorem score_mean (hl : 1 < l) (h2 : l < 2) :
    let g := jumpLocationScore (zero_lt_one.trans hl)
    let ν := boundedQuantileLaw 0 1 l
    Integrable g ν ∧ (∫ x, g x ∂ν) = 0 := by
  intro g ν
  let h := zero_lt_one.trans hl
  have hg := score_meas h
  constructor
  · unfold ν boundedQuantileLaw Threshold.uniformLaw
    simp only [sub_zero, ENNReal.ofReal_one, inv_one, one_smul, zero_add, one_mul]
    apply (integrable_map_measure hg.aestronglyMeasurable
      (quantile_continuous h).measurable.aemeasurable).mpr
    have hi := score_power hl h2 1 (by norm_num; linarith)
    simp only [pow_one] at hi
    apply hi.integrable.neg.congr
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    exact (jumpLocationScore_quantile h (Ioo_subset_Icc_self hu)).symm
  · have hs : ∀ᵐ x ∂ν, x ∈ Ioo (-1/l) (1/l) := by
      simpa [ν, leftEdge, rightEdge, neg_div] using (bounded_support (m:=0) (s:=1) one_pos h)
    have href : ν.map (fun x ↦ -x) = ν := by
      simpa [ν] using (boundedQuantileLaw_reflect (m:=0) (s:=1) h)
    have he := integral_map (μ:=ν) measurable_neg.aemeasurable hg.aestronglyMeasurable
    rw [href] at he
    have hh : (fun x ↦ g (-x)) =ᵐ[ν] fun x ↦ -g x :=
      hs.mono fun x hx ↦ jumpLocationScore_reflect h (Ioo_subset_Icc_self hx)
    rw [integral_congr_ae hh, integral_neg] at he
    change (∫ x, g x ∂ν) = -(∫ x, g x ∂ν) at he
    linarith


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def data (s : IIDSample P (boundedQuantileLaw 0 1 l)) (n : ℕ) (ω : Ω) (i : Fin n) :=
  s.obs i ω

omit [IsProbabilityMeasure P] in
theorem data_prob (h : 0 < l) (s : IIDSample P (boundedQuantileLaw 0 1 l))
    {F : Set (Fin n → ℝ)} (hm : MeasurableSet F) :
    (Q n l).real F = P.real (data s n ⁻¹' F) := by
  let := boundedQuantileLaw_probability 0 1 h
  have hi := s.independent.precomp (show Function.Injective (Fin.val : Fin n → ℕ)
    from Fin.val_injective)
  have he : P.map (data s n) = Q n l := by
    unfold data Q
    rw [hi.map_fun_eq_pi_map (fun i : Fin n ↦ (s.law i.val).aemeasurable)]
    exact congrArg Measure.pi (funext fun i ↦ (s.law i).map_eq)
  rw [measureReal_def, ← he, Measure.map_apply_of_aemeasurable
    (show AEMeasurable (data s n) P from
      AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable) hm]
  rfl

theorem small_cost (hl : 1 < l) (h2 : l < 2) (s : IIDSample P (boundedQuantileLaw 0 1 l))
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n in atTop, ∀ hn : 0 < n,
      (Q n l).real {x | ε ≤ |cost hn (zero_lt_one.trans hl) x|} < ε := by
  let h := zero_lt_one.trans hl
  let g := jumpLocationScore h
  let := boundedQuantileLaw_probability 0 1 h
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show (0 : ℝ) < 1 from one_pos))
  have hm := s.empiricalMean_tendsto_ae (score_meas h) (score_mean hl h2).1
  rw [(score_mean hl h2).2] at hm
  have hb : TendstoInMeasure P (empiricalMean s g) atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae _ hm
    intro n
    exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦ (score_meas h).comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable
  let A (n : ℕ) (ω : Ω) := (n:ℝ)*(Threshold.sampleMin s n ω - leftEdge 0 1 l) -
    (n:ℝ)*(rightEdge 0 1 l - Threshold.sampleMax s n ω)
  have ht : BoundedInProbability P A := by
    have hj := bounded_extreme_joint one_pos hl s
    exact boundedInProbability_of_limit
      (hj.continuous_comp (g := fun z : ℝ × ℝ ↦ z.1 - z.2) (by fun_prop))
  have hc := Threshold.scale_tight_mul_zero ht hb
  have hc' := (tendstoInMeasure_iff_norm.mp hc ε hε)
  have hr := (ENNReal.continuousAt_toReal (by simp : (0 : ℝ≥0∞) ≠ ∞)).tendsto.comp hc'
  rw [ENNReal.toReal_zero] at hr
  filter_upwards [hr.eventually (Iio_mem_nhds hε)] with n hn' hn
  rw [data_prob h s (F := {x | ε ≤ |cost hn h x|})
    (measurableSet_le measurable_const (cost_meas hn h).norm)]
  have he (ω : Ω) : cost hn h (data s n ω) = A n ω * empiricalMean s g n ω - 0 := by
    unfold A cost empiricalMean data leftEdge rightEdge g
    rw [Threshold.sampleMin_eq_fin s hn ω, Threshold.sampleMax_eq_fin s hn ω,
      ← Fin.sum_univ_eq_sum_range, smul_eq_mul]
    have hn' : (n : ℝ) ≠ 0 := (Nat.cast_pos.mpr hn).ne'
    field_simp
    ring
  have he' : data s n ⁻¹' {x | ε ≤ |cost hn h x|} =
      {ω | ε ≤ ‖A n ω * empiricalMean s g n ω - 0‖} := by
    ext ω
    simp only [mem_preimage, mem_ofPred_eq, he, Real.norm_eq_abs]
  rw [he']
  exact hn'

end Asymptotics.TukeyLambdaRegular.Contact
end
end
