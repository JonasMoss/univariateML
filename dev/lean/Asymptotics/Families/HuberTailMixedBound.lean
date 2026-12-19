module

public import Asymptotics.Families.HuberTailMixed
public import Asymptotics.Basic.Empirical
public import Asymptotics.Face.BoundProbability
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false

/-! # Mixed location and scale errors at the normal Huber face

A single law of large numbers controls the exponential envelope for
all sufficiently large cutoffs. Completing squares absorbs the change
in the tail sum into an arbitrarily small share of the location and
scale cost plus a quarter of the reference tail cost.

## Deviations

Standard normal truth and a fixed box of radius 1/32.
-/

public section

open Real Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.HuberTail
open LeftHuberNormalMoments Face

local notation "N" => gaussianReal 0 1

theorem env_integrable : Integrable env N := by
  rw [gaussianReal_of_var_ne_zero _ one_ne_zero,
    integrable_withDensity_iff_integrable_smul' (measurable_gaussianPDF _ _)
      (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)]
  have h := integrable_exp_neg_mul_sq (by norm_num : (0 : ℝ) < 1/10)
  apply (h.const_mul (sqrt (2*π))⁻¹).congr
  apply ae_of_all
  intro x
  simp only [gaussianPDF, ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _),
    smul_eq_mul]
  simp only [gaussianPDFReal, NNReal.coe_one, sub_zero, mul_one, env]
  rw [mul_assoc, ← exp_add]
  ring_nf

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem env_sum (s : IIDSample P N) :
    ∃ K > (0 : ℝ), ∀ᶠ i in highProbability P,
      (∑ j ∈ Finset.range i.1, env (s.obs j i.2)) ≤ (i.1:ℝ) * K := by
  have hm : Measurable env := by unfold env; fun_prop
  let μ := ∫ x, env x ∂N
  have ht : TendstoInMeasure P (empiricalMean s env) atTop (fun _ ↦ μ) := by
    apply tendstoInMeasure_of_tendsto_ae _ (s.empiricalMean_tendsto_ae hm env_integrable)
    intro n
    exact ((Finset.aemeasurable_fun_sum _ fun j _ ↦ hm.comp_aemeasurable
      (s.law j).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable
  refine ⟨|μ| + 1,by positivity,?_⟩
  have he : ∀ᶠ i in highProbability P, |empiricalMean s env i.1 i.2 - μ| < 1 := by
    rw [highProbability_iff]
    simpa only [not_lt,Real.norm_eq_abs] using tendstoInMeasure_iff_norm.mp ht 1 one_pos
  filter_upwards [he,highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hi hn
  have h : empiricalMean s env i.1 i.2 ≤ |μ| + 1 := by
    linarith only [(abs_lt.mp hi).2,le_abs_self μ]
  rwa [empiricalMean,smul_eq_mul,inv_mul_le_iff₀ (by exact_mod_cast hn : 0 < (i.1:ℝ))] at h

private theorem absorb {c w : ℝ} (hc : 0 < c) (hw : 0 < w) (m v : ℝ) :
    sqrt c / 2 * (|m| + |v|) / sqrt w ≤ c * (m^2 + v^2) + 1/w/4 := by
  have h (x : ℝ) := sq_nonneg (sqrt c * |x| - (sqrt w)⁻¹ / 2)
  simp only [sub_sq, mul_pow, div_pow, inv_pow, sq_sqrt hc.le, sq_sqrt hw.le, sq_abs] at h
  simp only [div_eq_mul_inv] at h ⊢
  linarith only [h m,h v,mul_nonneg hc.le (add_nonneg (sq_nonneg m) (sq_nonneg v))]

/-- Simultaneous control over all sufficiently large cutoffs and the fixed
location and scale neighborhood. -/
theorem mixed_sum (s : IIDSample P N) {c : ℝ} (hc : 0 < c) :
    ∃ A > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a ≥ A, ∀ m σ : ℝ,
      |m| ≤ 1/32 → |σ-1| ≤ 1/32 →
      (∑ j ∈ Finset.range i.1,
        (bump a ((s.obs j i.2 - m)/σ) - bump a (s.obs j i.2))) ≤
        c * (i.1 * (m^2 + (σ-1)^2)) + (i.1:ℝ) / weight a / 4 := by
  obtain ⟨K,hK,hE⟩ := env_sum s
  let ε := sqrt c / 2 / K
  have hε : 0 < ε := by unfold ε; positivity
  obtain ⟨A,hA⟩ := eventually_atTop.mp (mixed_bound ε hε)
  refine ⟨max A 1,by positivity,?_⟩
  filter_upwards [hE] with i hi a ha m σ hm hσ
  have hw : 0 < weight a := by
    have : 0 < a := zero_lt_one.trans_le (le_trans (le_max_right _ _) ha)
    unfold weight
    positivity
  have hp := hA a ((le_max_left _ _).trans ha) m σ hm hσ
  refine (Finset.sum_le_sum fun j _ ↦
    (le_abs_self _).trans (hp (s.obs j i.2))).trans ?_
  rw [← Finset.sum_div, ← Finset.mul_sum]
  refine (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hi
    (show 0 ≤ ε * (|m| + |σ-1|) by positivity)) (sqrt_nonneg _)).trans ?_
  rw [show ε * (|m| + |σ-1|) * (i.1 * K) / sqrt (weight a) =
      i.1 * (sqrt c / 2 * (|m| + |σ-1|) / sqrt (weight a)) by
    unfold ε
    field_simp]
  exact (mul_le_mul_of_nonneg_left (absorb hc hw m (σ-1)) (Nat.cast_nonneg i.1)).trans_eq
    (by ring)

end Asymptotics.HuberTail
end
