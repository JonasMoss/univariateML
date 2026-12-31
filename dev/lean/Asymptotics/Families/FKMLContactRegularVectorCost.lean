module

public import Asymptotics.Families.FKMLContactRegularVectorCore
public import Asymptotics.Families.FKMLContactVectorCorrection
public import Asymptotics.Families.FKMLContactGapVectorSample
public import Asymptotics.Families.FKMLContactVectorMean
import Mathlib.Tactic

set_option linter.style.header false

/-! # Quadratic cost at a shifted FKML contact, issue #142

The location and scale scores have opposite nonzero means. Their
second-order coordinate corrections cancel the left boundary flux.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact.Vector

variable {t R ε : ℝ}

private theorem small_errors {n A B C : ℝ} {z : V} (hn : 0 ≤ n)
    (hz : ‖z‖ ≤ 1/4) (hz' : ‖z‖ ≤ ε/8) (hA : |A| ≤ ε)
    (hB : |B| ≤ n*(ε/8)) (hC : |C| ≤ n*(ε/8)) :
    |-A - logCorrection z * B - locCorrection z * C +
      (logCorrection z - locCorrection z + correction z) * (n/2)| ≤ ε*(1+n*‖z‖^2) := by
  obtain ⟨hl,hL⟩ := logCorrection_bound hz
  obtain ⟨hm,hM⟩ := loc_bound hz
  have hD : |logCorrection z - locCorrection z + correction z| ≤
      6*(ε/8)*‖z‖^2 := by
    rw [show logCorrection z - locCorrection z + correction z =
      (logCorrection z + z 0 ^ 2/2) - (locCorrection z - (z 1^2 - z 0*z 1)) by
      unfold correction; ring]
    apply (abs_sub _ _).trans
    linarith only [hl,hm,mul_le_mul_of_nonneg_right hz' (sq_nonneg ‖z‖)]
  apply (abs_add_le _ _).trans
  apply (add_le_add (abs_sub _ _) le_rfl).trans
  apply (add_le_add (add_le_add (abs_sub _ _) le_rfl) le_rfl).trans
  rw [abs_neg,abs_mul,abs_mul,abs_mul,abs_of_nonneg (show 0 ≤ n/2 by positivity)]
  apply (add_le_add (add_le_add (add_le_add hA
    (mul_le_mul hL hB (abs_nonneg _) (sq_nonneg _)))
    (mul_le_mul hM hC (abs_nonneg _) (by positivity)))
    (mul_le_mul_of_nonneg_right hD (by positivity))).trans
  exact le_of_eq (by ring)

private theorem cost_identity (ht : t ∈ Ico (-1:ℝ) (1/2))
    (n : ℕ) (u : ℕ → ℝ) (Z z : V) :
    ((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step z) (u j)) +
      n * form t z z / 2) - (shiftedSum t n u z - shiftedSum t n u 0 +
      cost t Z (√(n:ℝ) • z)) =
    -((∑ j ∈ Finset.range n, ⟪scores t (u j),z⟫) - ⟪Z,√(n:ℝ) • z⟫) -
      logCorrection z * ((∑ j ∈ Finset.range n, scaleScore 1 t (u j)) + n/2) -
      locCorrection z * ((∑ j ∈ Finset.range n, locationScore 1 t (u j)) - n/2) +
      (logCorrection z - locCorrection z + correction z) * (n/2) := by
  have hs : step 0 = 0 := by ext i; fin_cases i <;> simp [step]
  have hi : cost t Z (√(n:ℝ) • z) =
      n * (∫ p, ⟪scores t p,z⟫ ^ 2 ∂unitLaw)/2 - ⟪Z,√(n:ℝ) • z⟫ := by
    unfold cost
    simp_rw [real_inner_smul_right,mul_pow,sq_sqrt (Nat.cast_nonneg n),integral_const_mul]
  rw [hi,form_eq ht]
  simp only [shiftedSum,hs,FKMLRegular.residual,trueParam,step_inner,Finset.sum_sub_distrib,
    Finset.sum_add_distrib,← Finset.mul_sum]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw)

theorem shifted_cost_of_score_on
    (S : (ℕ → ℝ) → (ℕ → ℝ) → ℝ → ℝ → ℕ → Prop)
    (hS : ∀ p u t m n, 0 ≤ m → S p u t m n → Regular.Perturbed p u t m n)
    (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε)
    (hl : ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      S (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ z : V, ‖z‖ ≤ R*logWindow n →
      |(∑ j ∈ Finset.range n, ⟪scores t (u j),z⟫) -
        ⟪normalizedScore s (scores t) n w,√(n:ℝ) • z⟫| ≤ ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      S (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ z : V, ‖z‖ ≤ R*logWindow n →
      |((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step z) (u j)) +
        n * form t z z / 2) - (shiftedSum t n u z - shiftedSum t n u 0 +
        cost t (normalizedScore s (scores t) n w) (√(n:ℝ) • z))| ≤ ε*(1+n*‖z‖^2) := by
  have he' : 0 < ε/8 := by positivity
  have hlim := logWindow_tendsto.const_mul R
  rw [mul_zero] at hlim
  filter_upwards [hl,Triple.scale_mean_shift_perturbed s ht hR he',location_mean_shift_perturbed s ht hR he']
    with w hlin hs hm
  filter_upwards [hlin,hs,hm,hlim.eventually (ge_mem_nhds (lt_min (by norm_num : (0:ℝ) < 1/4) he'))]
    with n h₁ h₂ h₃ hsmall m hm u hu hg z hz
  obtain ⟨hz₁,hz₂⟩ := le_min_iff.mp (hz.trans hsmall)
  rw [cost_identity ht]
  exact small_errors (Nat.cast_nonneg n) hz₁ hz₂ (h₁ m hm u hu hg z hz)
    (h₂ m hm u (hS _ _ _ _ _ hm.1 hu)) (h₃ m hm u (hS _ _ _ _ _ hm.1 hu))

theorem shifted_cost_of_score (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε)
    (hl : ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ z : V, ‖z‖ ≤ R*logWindow n →
      |(∑ j ∈ Finset.range n, ⟪scores t (u j),z⟫) -
        ⟪normalizedScore s (scores t) n w,√(n:ℝ) • z⟫| ≤ ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ z : V, ‖z‖ ≤ R*logWindow n →
      |((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step z) (u j)) +
        n * form t z z / 2) - (shiftedSum t n u z - shiftedSum t n u 0 +
        cost t (normalizedScore s (scores t) n w) (√(n:ℝ) • z))| ≤ ε*(1+n*‖z‖^2) :=
  shifted_cost_of_score_on s Regular.ShiftSample
    (fun _ _ _ _ _ hm hu ↦ hu.perturbed hm) ht hR he hl

end Asymptotics.FKMLContact.Vector
