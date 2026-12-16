module

public import Asymptotics.Families.BroadJoint
public import Asymptotics.Families.EdgeApprox

set_option linter.style.header false

/-! # Scaled gains for jointly varying log scale and shape

The two regular coordinates have root sample size scaling. The join
and the width move on the faster scale of the sample size. Keeping
the moving shape in the empirical penalty cancels the entire crossing
term in the approximation error.

## Deviations

The uniform approximation does not replace the shape in the crossing
penalty by the true shape. At zero width the gain represents a likelihood
only on the admissible set.
-/

@[expose] public section

open Filter MeasureTheory Real RealInnerProductSpace Topology

namespace Asymptotics.ThinEdge

local notation "E" => JointParam
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

noncomputable def jointTrial (v : ℝ) (n : ℕ) (r : E) :=
  (jointPoint v).truth + (sqrt n)⁻¹ • r

noncomputable def freeGain (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c : ℝ) {n : ℕ} (x : Fin n → ℝ) (D A : ℝ) (r : E) :=
  sampleGain (L (jointTrial v n r 1)) (fun i ↦ c * n * x i) D A (exp (jointTrial v n r 0))
    (∑ i, jointGain N φ v (x i) (D / (n * c)) (jointTrial v n r))

theorem jointTrial_zero (v : ℝ) (n : ℕ) (r : E) :
    jointTrial v n r 0 = r 0 / sqrt n := by
  simp [jointTrial, jointPoint, div_eq_inv_mul]

theorem jointTrial_one (v : ℝ) (n : ℕ) (r : E) :
    jointTrial v n r 1 = v + r 1 / sqrt n := by
  simp [jointTrial, jointPoint, div_eq_inv_mul]

theorem jointTrial_norm (v : ℝ) (n : ℕ) (r : E) :
    ‖jointTrial v n r - (jointPoint v).truth‖ = ‖r‖ / sqrt n := by
  rw [jointTrial, add_sub_cancel_left, norm_smul, Real.norm_eq_abs, abs_of_nonneg (by positivity),
    div_eq_inv_mul]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    {s : IIDSample P ν} {N : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {v c : ℝ} {f : ℝ → E}

theorem JointExpansion.scaled {J : E →L[ℝ] E}
    (h : JointExpansion s N φ v c f J) (hc : 0 < c) {M : ℝ} (hM : 0 < M) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ (D : ℝ) (r : E), |D| ≤ M → ‖r‖ ≤ M →
      |(∑ i : Fin n, jointGain N φ v (s.obs i ω) (D / (n * c)) (jointTrial v n r)) - D -
        ⟪normalizedScore s f n ω, r⟫ + ⟪J r, r⟫ / 2| ≤ ε := by
  filter_upwards [h] with ω hw
  intro ε hε
  let B := M / c + M ^ 2
  have hB : 0 < B := by unfold B; positivity
  obtain ⟨δ, hδ, he⟩ := hw (ε / B) (div_pos hε hB)
  have hd : Tendsto (fun n : ℕ ↦ (M / c) / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have ht : Tendsto (fun n : ℕ ↦ M / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [he, hd.eventually (gt_mem_nhds hδ), ht.eventually (gt_mem_nhds hδ),
    eventually_gt_atTop (0 : ℕ)] with n he' hd' ht' hn D r hD hr
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hd0 : |D / (n * c)| < δ := by
    rw [abs_div, abs_of_pos (mul_pos hn' hc), mul_comm (n : ℝ), ← div_div]
    exact lt_of_le_of_lt (div_le_div_of_nonneg_right
      (div_le_div_of_nonneg_right hD hc.le) hn'.le) hd'
  have hr0 : ‖jointTrial v n r - (jointPoint v).truth‖ < δ := by
    rw [jointTrial_norm]
    exact lt_of_le_of_lt (div_le_div_of_nonneg_right hr (sqrt_nonneg _)) ht'
  have heD : (n : ℝ) * (D / (n * c)) * c = D := by field_simp
  have hlin : ⟪∑ i : Fin n, f (s.obs i ω), jointTrial v n r - (jointPoint v).truth⟫ =
      ⟪normalizedScore s f n ω, r⟫ := by
    rw [normalizedScore, ← Fin.sum_univ_eq_sum_range (fun i ↦ f (s.obs i ω)),
      jointTrial, add_sub_cancel_left, real_inner_smul_left, real_inner_smul_right]
  have hquad : (n : ℝ) * ⟪J (jointTrial v n r - (jointPoint v).truth),
      jointTrial v n r - (jointPoint v).truth⟫ = ⟪J r, r⟫ := by
    rw [jointTrial, add_sub_cancel_left, map_smul, real_inner_smul_left, real_inner_smul_right,
      ← mul_assoc (sqrt n)⁻¹, ← sq, inv_pow, sq_sqrt hn'.le, mul_inv_cancel_left₀ hn'.ne']
  have he0 := he' _ _ hd0 hr0
  rw [heD, hlin, hquad, jointTrial_norm] at he0
  apply he0.trans
  calc
    _ = ε / B * (|D| / c + ‖r‖ ^ 2) := by
      rw [abs_div, abs_of_pos (mul_pos hn' hc), div_pow, sq_sqrt hn'.le]
      field_simp
    _ ≤ ε / B * B := mul_le_mul_of_nonneg_left
      (add_le_add (div_le_div_of_nonneg_right hD hc.le)
        (pow_le_pow_left₀ (norm_nonneg _) hr 2)) (div_pos hε hB).le
    _ = ε := div_mul_cancel₀ _ hB.ne'

theorem JointExpansion.approx {J : Matrix (Fin 2) (Fin 2) ℝ}
    (h : JointExpansion s N φ v c f (op J)) (hc : 0 < c) {M : ℝ} (hM : 0 < M) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ (L : ℝ → ℝ → ℝ) (D A : ℝ) (r : E),
      |D| ≤ M → 0 ≤ A → A ≤ M → ‖r‖ ≤ M →
      |freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) D A r -
        (empirical (L (jointTrial v n r 1)) (depths s c n ω) D A +
          ⟪normalizedScore s f n ω, r⟫ - ⟪op J r, r⟫ / 2)| ≤ ε := by
  filter_upwards [h.scaled hc hM] with ω hw
  intro ε hε
  filter_upwards [hw _ (half_pos hε), scaled_normalizer hM (half_pos hε)]
    with n hn hn' L D A r hd ha ha' hr
  have hb := hn D r hd hr
  have hh := hn' A (r 0) ha ha' ((PiLp.norm_apply_le r 0).trans hr)
  have ht := (abs_sub _ _).trans (add_le_add hb hh)
  rw [add_halves] at ht
  unfold freeGain sampleGain empirical depths
  rw [jointTrial_zero]
  refine le_trans (le_of_eq ?_) ht
  congr 1
  ring

end Asymptotics.ThinEdge

end
