module

public import Asymptotics.Families.SkewTSymMeanBound

set_option linter.style.header false

/-! # Population quadratic expansion at skew-t symmetry

Normalization recovers the population second term from the first
derivative and the diagonal score covariance. A polynomial Student
tail controls the Taylor remainder under the moving density.

## Deviations

Standard normal truth. No differentiability of the inverse cubic chart
at zero is assumed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (V N domain ell)
open Supp3STSymmetric (directPoint centeredEll efficientScore information scoreMoments)
open Singular.SkewNormal (truth direct_truth_mem truth_mem)
noncomputable section


open Chaining
open Supp3STDirectLip (localRadius localBound local_box density_ratio)
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) information

private theorem poly_algebra {u d : ℝ} (hu : 0 < u) (hd : 0 < d) (C K : ℝ) :
    K / u ^ 32 / d * (C * u ^ 13) ^ 2 = K * C ^ 2 / (d * u ^ 6) := by
  field_simp

private theorem envelope_algebra {a b r : ℝ} (ha : a * b ^ 2 ≤ r) (hr : 0 ≤ r) :
    (1 + a) / 2 * b ^ 2 + b ^ 2 / 2 ≤ b ^ 2 + r := by
  linarith

theorem ratio_integrable_envelope {p : N} (hp : p ∈ Singular.SkewNormal.directDomain) (C : ℝ) :
    let B := fun x : ℝ ↦ C * (1 + x ^ 2) ^ 13
    ∃ E : ℝ → ℝ, Integrable E (SkewNormalInterior.law p) ∧
      ∀ q ∈ domain, q ∈ Metric.closedBall (Twopiece3NormalDirect.truth p) (localRadius p) → ∀ x,
        ((1 + exp (ell x q - ell x (Twopiece3NormalDirect.truth p))) / 2) * (B x) ^ 2 +
          (B x) ^ 2 / 2 ≤ E x := by
  intro B
  have hP := SkewNormalInterior.probability hp
  have hA : 1 ≤ localBound p := by
    unfold localBound
    linarith [abs_nonneg (p 0), abs_nonneg (p 1), abs_nonneg (p 2)]
  obtain ⟨K, hK, hTail⟩ := Supp3STDirectLip.density_tail_box (half_pos hp) hA
  let R (x : ℝ) := K * C ^ 2 / (Singular.SkewNormal.density x p * (1 + x ^ 2) ^ 6)
  have hBLp : MemLp B 6 (SkewNormalInterior.law p) :=
    Supp3STDirectLip.polynomial_memLp hp C 13
  have hB₂ : Integrable (fun x ↦ (B x) ^ 2) (SkewNormalInterior.law p) :=
    (hBLp.mono_exponent (by norm_num : (2 : ℝ≥0∞) ≤ 6)).integrable_sq
  have hRi : Integrable R (SkewNormalInterior.law p) := by
    rw [SkewNormalInterior.integrable_law_iff hp]
    have hi := (StudentCommon.kernel_integrable_shift (a := 6) (t := 1) (m := 0)
      (by norm_num) one_pos).const_mul (K * C ^ 2)
    apply hi.congr
    filter_upwards [] with x
    have hden : 0 < 1 + x ^ 2 := by positivity
    simp only [one_mul, sub_zero, Real.rpow_neg hden.le, Real.rpow_ofNat]
    unfold R
    field_simp [(Singular.SkewNormal.density_pos x hp).ne', hden.ne']
  let E (x : ℝ) := (B x) ^ 2 + R x
  have hE : Integrable E (SkewNormalInterior.law p) := hB₂.add hRi
  refine ⟨E, hE, fun q hq hn x ↦ ?_⟩
  obtain ⟨hq1, hqA, hq0, _, hq3⟩ := local_box hp hn
  have htail := hTail x q hq hq1 hqA hq0 hq3
  have hd := Singular.SkewNormal.density_pos x hp
  have hW : 0 < 1 + x ^ 2 := by positivity
  have hBnd : exp (ell x q - ell x (Twopiece3NormalDirect.truth p)) * (B x) ^ 2 ≤ R x := by
    rw [density_ratio hp hq]
    refine (mul_le_mul_of_nonneg_right (div_le_div_of_nonneg_right htail hd.le)
      (sq_nonneg _)).trans_eq ?_
    exact poly_algebra hW hd C K
  exact envelope_algebra hBnd (by unfold R; positivity)

theorem mean_expansion :
    ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ h : V, h ∈ space → ‖h‖ < δ →
      |(∫ x, shellResidual obj efficientScore 0 h x ∂gaussianReal 0 1) +
        ⟪J h, h⟫ / 2| ≤ ε * ‖h‖ ^ 2 := by
  obtain ⟨C, hc, ρ, hρ, hr⟩ := radial_bound
  let B := fun x : ℝ ↦ C * (1 + x ^ 2) ^ 13
  have hb (x : ℝ) : 0 ≤ B x := by unfold B; positivity
  have hbi : Integrable B (gaussianReal 0 1) := by
    have hP := SkewNormalInterior.probability direct_truth_mem
    rw [← law_truth]
    exact (Supp3STDirectLip.polynomial_memLp direct_truth_mem C 13).integrable (by norm_num)
  obtain ⟨E, he, henv⟩ := ratio_integrable_envelope direct_truth_mem C
  rw [law_truth] at he
  have hs (x : ℝ) : ‖efficientScore x‖ ≤ B x := radial_score_bound x hρ (hb x)
    (fun r hm hn ↦ (hr r hm hn).2 x)
  have hsecond (h : V) :
      (∫ x, ⟪efficientScore x, h⟫ ^ 2 ∂gaussianReal 0 1) = ⟪J h, h⟫ := by
    have hi := scoreMoments.square_integrable h
    rw [← scoreMoments.variance h, ← covariance_self hi.aemeasurable,
      covariance_eq_sub hi hi, scoreMoments.centered h]
    simp [Pi.mul_apply, pow_two]
  have hmean := normalized_mean_expansion_within space 0 obj
    (fun x _ ↦ efficientScore x) J hρ obj_measurable (ae_of_all _ obj_derivative)
    scoreMoments.measurable_score B E hb hbi hs
    (fun h hh hn x ↦ by rw [zero_add]; exact (hr h hh hn).2 x)
    he
    (fun h hh hn x ↦ by
      rw [zero_add, obj, obj, phys_zero]
      exact henv _ (phys_mem hh) (hr h hh hn).1 x)
    (fun h hh _ ↦ by
      simp only [zero_add, obj, phys_zero, ← law_truth]
      exact Supp3STDirectLip.ratio_normalized direct_truth_mem (phys_mem hh))
    scoreMoments.square_integrable scoreMoments.centered hsecond
  intro ε hε
  obtain ⟨δ, hδ, h⟩ := hmean ε hε
  refine ⟨min ρ δ, lt_min hρ hδ, fun r hm hn ↦ ?_⟩
  obtain ⟨h₁, h₂⟩ := lt_min_iff.mp hn
  exact h r hm h₁.le h₂

end
end Asymptotics.SkewTSym
end
