module

public import Asymptotics.Families.SkewTFaceLines
public import Asymptotics.Families.StudentCDFChord
public import Asymptotics.Families.SkewTFaceDecision

set_option linter.style.header false

/-! # Skew-t directional curvature up to the skew-normal face

The joint kernel estimates are polynomial in both the observation and
the latent variable. Choose the neighborhood after obtaining the degree,
so the translated CDF bound has the required conditional moment.

## Deviations

The curvature estimate holds in any fixed direction. The score test
using the inverse information requires nonzero slant.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTFace
noncomputable section
open Twopiece3NormalDirect Supp3STDirectLip SkewStudentNormalCDF
open Singular.SkewNormal (directDomain)
open Twopiece3NormalStandardLip StudentKernelCurvature Face.Lines

open StudentConditionalTail Face.ExactSelection
open SkewNormalInterior (law)

variable {p : N} {q : V}

theorem cut_factor (hp : p ∈ directDomain) (w : V) (k : ℕ) :
    (lines p w).Major (fun i ↦ factor k (cut i.x i.q)) := by
  obtain ⟨A, ⟨_, C, hc, l, H⟩, hd⟩ := moving_cut hp w
  have h : (lines p w).Major (fun i ↦ |cut i.x i.q|) := by
    refine ⟨fun _ ↦ abs_nonneg _, C, hc, l, fun i ↦ ?_⟩
    obtain ⟨_, he⟩ := hd i
    simpa [trial] using (he 0 ((lines p w).zero i)).1.trans (H i)
  have hs := h.pow 2
  simp only [sq_abs] at hs
  exact ((Major.const (exp_pos 3).le).mul ((Major.const zero_le_one).add h)).mul
    (((Major.const (by positivity : (0 : ℝ) ≤ 2 * ((k + 1 : ℕ) : ℝ))).add hs).pow (k + 1))

theorem cdf_bound (hp : p ∈ directDomain) (w : V) :
    ∃ δ > 0, ∃ C ≥ (0 : ℝ), ∃ l : ℕ, ∀ q ∈ lineBox p, q 3 ≤ δ →
      ∀ a b : ℝ, 0 < b → b ≤ a → q + a • w ∈ lineBox p → q - b • w ∈ lineBox p → ∀ x,
      let F := fun r ↦ log (ordinaryCDFExt (dfArg r) (cut x r))
      b * (F q - F (q + a • w)) + a * (F q - F (q - b • w)) ≤
        b * a ^ 2 * (C * (1 + x ^ 2) ^ l) := by
  obtain ⟨D, hd, k, H⟩ := (latent_jet hp w).chord
  have hg := (((Major.const hd).mul ((Major.weight (lines p w)).pow k)).mul
    (cut_factor hp w k)).mul (Major.const mass_nonneg)
  obtain ⟨C, hc, l, hC⟩ := hg.2
  refine ⟨1 / (2 * ((k + 1 : ℕ) : ℝ)), by positivity, C, hc, l,
    fun q hq ht a b hb hab hi ho x ↦ ?_⟩
  have hs := (div_le_self hq.1.2.1 (show 1 ≤ 1 + q 3 by linarith [hq.1.2.1])).trans ht
  have h₀ := hC ⟨x, 0, q, hq⟩
  simp only [lines, ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow,
    add_zero, mul_one] at h₀
  refine (cdf_chord (hb.le.trans hab) hb.le (by positivity : 0 ≤ D * (1 + x ^ 2) ^ k)
    (df_mem hp hq) (df_mem hp hi) (df_mem hp ho) (k := k)
    (z := cut x q) (v := cut x (q + a • w)) (w := cut x (q - b • w)) hs ?_).trans
      (mul_le_mul_of_nonneg_left h₀ (by positivity))
  intro y
  have h := H ⟨x, y, q, hq⟩ a b hb hab hi (by
    change q + (-b) • w ∈ lineBox p
    rwa [neg_smul, ← sub_eq_add_neg])
  simpa only [latent, trial, zero_smul, add_zero, sub_self, neg_smul, ← sub_eq_add_neg,
    lines, mul_pow, mul_assoc] using h

private theorem combine {a b c d f g h x y z : ℝ}
    (h₁ : b * (f - g) + a * (f - h) ≤ b * a ^ 2 * c)
    (h₂ : b * (x - y) + a * (x - z) ≤ b * a ^ 2 * d) :
    b * (x + f - (y + g)) + a * (x + f - (z + h)) ≤ b * a ^ 2 * (c + d) := by
  linarith

private theorem poly_integrable (hp : p ∈ directDomain) (C D : ℝ) (l k : ℕ) :
    Integrable (fun x : ℝ ↦ C * (1 + x ^ 2) ^ l + D * (1 + x ^ 2) ^ k) (law p) := by
  have hP := SkewNormalInterior.probability hp
  have h₁ := (polynomial_memLp hp C l).integrable (by norm_num)
  have h₂ := (polynomial_memLp hp D k).integrable (by norm_num)
  exact h₁.add h₂

private theorem base_bound (hp : p ∈ directDomain) (w : V) :
    ∃ D : ℝ, ∃ k : ℕ, ∀ q ∈ lineBox p, ∀ a b : ℝ, 0 < b → b ≤ a →
      q + a • w ∈ lineBox p → q - b • w ∈ lineBox p → ∀ x : ℝ,
        b * (baseLog x q - baseLog x (q + a • w)) + a * (baseLog x q - baseLog x (q - b • w)) ≤
          b * a ^ 2 * (D * (1 + x ^ 2) ^ k) := by
  obtain ⟨D, _, k, hd⟩ := (base_jet hp w).chord
  refine ⟨D, k, fun q hq a b hb hab hi ho x ↦ ?_⟩
  have h₂ := hd ⟨x, 0, q, hq⟩ a b hb hab hi (by
    change q + (-b) • w ∈ lineBox p
    rwa [neg_smul, ← sub_eq_add_neg])
  simpa only [trial, lines, zero_smul, add_zero, neg_smul, ← sub_eq_add_neg,
    ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow, mul_one] using h₂

theorem local_chord (hp : p ∈ directDomain) (w : V) :
    ∃ δ > 0, ∃ B : ℝ → ℝ, Measurable B ∧ Integrable B (law p) ∧
      ∀ q ∈ lineBox p, q 3 ≤ δ → ∀ a b : ℝ, 0 < b → b ≤ a →
      q + a • w ∈ lineBox p → q - b • w ∈ lineBox p → ∀ x,
        b * (ell x q - ell x (q + a • w)) + a * (ell x q - ell x (q - b • w)) ≤
          b * a ^ 2 * B x := by
  obtain ⟨δ, hδ, C, _, l, hc⟩ := cdf_bound hp w
  obtain ⟨D, k, hd⟩ := base_bound hp w
  refine ⟨δ, hδ, fun x ↦ C * (1 + x ^ 2) ^ l + D * (1 + x ^ 2) ^ k, by fun_prop,
    poly_integrable hp C D l k, fun q hq ht a b hb hab hi ho x ↦ ?_⟩
  have h₁ := hc q hq ht a b hb hab hi ho x
  have h₂ := hd q hq a b hb hab hi ho x
  rw [decompose hp hq, decompose hp hi, decompose hp ho]
  exact combine h₁ h₂

theorem directional_curvature (hp : p ∈ directDomain) (w v : V) :
    ∃ R > 0, ∃ B : ℝ → ℝ, Measurable B ∧ Integrable B (law p) ∧
      Chord ell domain (truth p) v w R B := by
  obtain ⟨δ, hδ, B, hm, hi, h⟩ := local_chord hp w
  let R := min δ (localRadius p / (1 + ‖w‖))
  have hR : 0 < R := lt_min hδ (div_pos (radius_pos hp) (by positivity))
  have hr : R * (1 + ‖w‖) ≤ localRadius p :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  refine ⟨R, hR, B, hm, hi, ?_⟩
  intro q hq hd _ a ha b hb hin hout x
  rw [dist_eq_norm] at hd
  have hq' : q ∈ lineBox p := by
    refine ⟨hq, Metric.mem_closedBall.mpr ?_⟩
    rw [dist_eq_norm]
    exact hd.le.trans ((le_mul_of_one_le_right hR.le
      (le_add_of_nonneg_right (norm_nonneg _))).trans hr)
  have ht : q 3 ≤ δ := by
    have h₃ : |q 3 - 0| ≤ ‖q - truth p‖ := coordinate_bound q (truth p) 3
    rw [sub_zero] at h₃
    exact (le_abs_self _).trans (h₃.trans (hd.le.trans (min_le_left _ _)))
  have hc (u : ℝ) (hu : |u| ≤ R) : q + u • w ∈ Metric.closedBall (truth p) (localRadius p) := by
    rw [Metric.mem_closedBall, dist_eq_norm, add_sub_right_comm]
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul, Real.norm_eq_abs]
    exact (add_le_add hd.le (mul_le_mul_of_nonneg_right hu (norm_nonneg _))).trans
      (by simpa only [mul_add, mul_one] using hr)
  refine h q hq' ht a b hb.1 hb.2 ⟨hin, hc a (by rw [abs_of_pos ha.1]; exact ha.2)⟩
    ⟨hout, ?_⟩ x
  rw [sub_eq_add_neg, ← neg_smul]
  exact hc _ (by rw [abs_neg, abs_of_pos hb.1]; exact hb.2.trans ha.2)

theorem curvature (hp : p ∈ directDomain) : Curvature p :=
  directional_curvature hp _ _

end
end Asymptotics.SkewTFace
end
