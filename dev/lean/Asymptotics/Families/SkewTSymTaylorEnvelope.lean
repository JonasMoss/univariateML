module

public import Asymptotics.Families.SkewTSymTaylorKernel
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Polynomial domination of normalized Student kernel corrections

Use the relative tail estimate in the variable natural to each kernel.
Translation preserves the integral of the bounding function.

## Deviations

The reciprocal shape neighborhood is chosen after the polynomial degree.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section
open Twopiece3NormalDirect Supp3STDirectLip SkewStudentNormalCDF
open SkewTFace StudentConditionalTail Face.Lines
local notation "p₀" => Singular.SkewNormal.truth

open Singular.SkewNormal (directDomain)
variable {p : N}

def weight (C : ℝ) (k : ℕ) (x y : ℝ) :=
  C * ((1 + x ^ 2) * (1 + y ^ 2)) ^ k

def budget (x : ℝ) (q r : V) (y : ℝ) :=
  (1 + y ^ 2)⁻¹ + (1 + (shifted x q r y) ^ 2)⁻¹

theorem weight_bound (hp : p ∈ directDomain) {C : ℝ} (hc : 0 ≤ C) (k : ℕ) :
    ∃ δ > 0, ∃ M ≥ (0 : ℝ), ∃ l : ℕ, ∀ q ∈ lineBox p, q 3 ≤ δ →
      ∀ x y : ℝ, y ≤ cut x q →
        cond x q y * weight C k x y ≤ M * (1 + x ^ 2) ^ l * (1 + y ^ 2)⁻¹ := by
  obtain ⟨M, hm, l, H⟩ := (cut_factor hp axis k).2
  refine ⟨1 / (2 * ((k + 1 : ℕ) : ℝ)), by positivity, C * M, mul_nonneg hc hm, k + l,
    fun q hq ht x y hy ↦ ?_⟩
  have hs := (div_le_self hq.1.2.1 (show 1 ≤ 1 + q 3 by linarith [hq.1.2.1])).trans ht
  have h := relative_tail k (df_mem hp hq) hs hy
  have hh : factor k (cut x q) ≤ M * (1 + x ^ 2) ^ l := by
    simpa [lines] using H ⟨x, 0, q, hq⟩
  have he := h.trans (mul_le_mul_of_nonneg_right hh (by positivity))
  unfold weight cond
  rw [mul_pow, pow_add]
  linarith only [mul_le_mul_of_nonneg_left he (show 0 ≤ C * (1 + x ^ 2) ^ k by positivity)]

theorem budget_integral (x : ℝ) (q r : V) {A : ℝ} (ha : 0 ≤ A) :
    Integrable (fun y ↦ A * budget x q r y) (volume.restrict (Iic (cut x q))) ∧
    (∫ y in Iic (cut x q), A * budget x q r y) ≤ A * (mass + mass) := by
  have h := integrable_inv_one_add_sq
  have h' := h.comp_add_right (cut x r - cut x q)
  have hi : Integrable (fun y ↦ A * budget x q r y) volume := (h.add h').const_mul A
  refine ⟨hi.integrableOn, (setIntegral_mono_set (hi.integrableOn (s := univ))
    (ae_of_all _ fun _ ↦ by unfold budget; positivity)
    (ae_of_all _ fun _ _ ↦ mem_univ _)).trans_eq ?_⟩
  unfold budget shifted mass
  rw [setIntegral_univ, integral_const_mul, integral_add h h', integral_add_right_eq_self
    (μ := volume) (fun y : ℝ ↦ (1 + y ^ 2)⁻¹)]

theorem corrected_budget (hp : p ∈ directDomain) (w : V) :
    ∃ δ > 0, ∃ M ≥ (0 : ℝ), ∃ l : ℕ, ∀ q ∈ lineBox p, q 3 ≤ δ →
      ∀ x y : ℝ, y ≤ cut x q → ∃ d : ℝ, ∀ t > 0,
        let r := q + t • w
        let z := shifted x q r y
        r ∈ lineBox p → r 3 ≤ δ →
        |corrected (cond x q y) (cond x r z) (ell x r - ell x q) t - d| ≤
          M * (1 + x ^ 2) ^ l * t * budget x q r y := by
  obtain ⟨C, hc, k, H⟩ := corrected_polynomial hp w
  obtain ⟨δ, hδ, M, hm, l, h⟩ := weight_bound hp hc k
  refine ⟨δ, hδ, M, hm, l, fun q hq h₀ x y hy ↦ ?_⟩
  obtain ⟨d, hd⟩ := H q hq x y
  refine ⟨d, fun t ht hr he ↦ ?_⟩
  let r := q + t • w
  have hz : shifted x q r y ≤ cut x r := by unfold shifted; linarith
  have h' := add_le_add (h q hq h₀ x y hy) (h r hr he x _ hz)
  exact (hd t ht hr).trans ((mul_le_mul_of_nonneg_right h' ht.le).trans_eq (by unfold budget; ring))

theorem axis_taylor (hp : p ∈ directDomain) :
    ∃ δ > 0, ∃ C ≥ (0 : ℝ), ∃ k : ℕ,
    ∀ q ∈ lineBox p, q 3 ≤ δ → ∀ ρ > 0,
      (∀ t ∈ Icc (0 : ℝ) ρ, q + t • axis ∈ lineBox p ∧ (q + t • axis) 3 ≤ δ) →
      ∀ x v : ℝ, HasDerivWithinAt (fun t : ℝ ↦ ell x (q + t • axis)) v (Icc 0 1) 0 →
      ∀ t ∈ Icc (0 : ℝ) ρ, |ell x (q + t • axis) - ell x q - t * v| ≤
        C * (1 + x ^ 2) ^ k * t ^ 2 := by
  obtain ⟨δ, hδ, M, hm, k, H⟩ := corrected_budget hp axis
  refine ⟨δ, hδ, M * (mass + mass), mul_nonneg hm (add_nonneg mass_nonneg mass_nonneg), k,
    fun q hq h₀ ρ hρ hr x v hd ↦ ?_⟩
  let r (t : ℝ) := q + t • axis
  have hz : r 0 = q := by simp [r]
  let R (t y : ℝ) := cond x (r t) (shifted x q (r t) y)
  let E (t y : ℝ) := M * (1 + x ^ 2) ^ k * t * budget x q (r t) y
  let L (t : ℝ) := ell x (r t)
  let μ := volume.restrict (Iic (cut x q))
  have hR : ∀ t ∈ Icc (0 : ℝ) ρ, Integrable (R t) μ ∧ (∫ y, R t y ∂μ) = 1 := by
    intro t ht
    exact (normalized_shift (df_mem hp (hr t ht).1) (cut x q) (cut x (r t))).2.2
  have hE : ∀ t ∈ Ioc (0 : ℝ) ρ, Integrable (E t) μ ∧ (∫ y, E t y ∂μ) ≤
      M * (mass + mass) * (1 + x ^ 2) ^ k * t := by
    intro t ht
    have hi := budget_integral x q (r t) (by positivity [ht.1] : 0 ≤ M * (1 + x ^ 2) ^ k * t)
    exact ⟨hi.1, hi.2.trans_eq (by ring)⟩
  have hs : ∀ᵐ y ∂μ, ∃ d : ℝ, ∀ t ∈ Ioc (0 : ℝ) ρ,
      |corrected (R 0 y) (R t y) (L t - L 0) t - d| ≤ E t y := by
    filter_upwards [ae_restrict_mem measurableSet_Iic] with y hy
    obtain ⟨d, hh⟩ := H q hq h₀ x y hy
    refine ⟨d, fun t ht ↦ ?_⟩
    have h := hr t ⟨ht.1.le, ht.2⟩
    have he : R 0 y = cond x q y := by simp [R, hz, shifted]
    rw [he, show L 0 = ell x q by unfold L; rw [hz]]
    exact hh t ht.1 h.1 h.2
  have h := marginal_integral (L := L) hρ hR hE hs hd
  rw [show L 0 = ell x q by unfold L; rw [hz]] at h
  exact h

end
end Asymptotics.SkewTSym
end
