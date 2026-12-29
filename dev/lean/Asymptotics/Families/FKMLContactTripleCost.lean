module

public import Asymptotics.Families.FKMLContactTripleLinear
public import Asymptotics.Families.FKMLContactTripleScaleMean
public import Asymptotics.Families.FKMLContactTripleStep
public import Asymptotics.Families.FKMLContactGapTripleFit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Quadratic cost after profiling FKML location

Issue #142. The mean scale score cancels the extra curvature from
converting physical scale to logarithmic scale.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact.Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

private theorem cost_identity (ht : t ∈ Ico (-1:ℝ) (1/2))
    (n : ℕ) (u : ℕ → ℝ) (Z z : V) :
    ((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step z) (u j)) +
      n * form t z z / 2) - (shiftedSum t n u z - shiftedSum t n u 0 +
      cost t Z (√(n:ℝ) • z)) =
    -((∑ j ∈ Finset.range n, ⟪pairScore t (u j),z⟫) - ⟪Z,√(n:ℝ) • z⟫) -
      correction z * ((∑ j ∈ Finset.range n, scaleScore 1 t (u j)) + n/2) +
      (correction z + z 0 ^ 2/2) * (n/2) := by
  have hs : step 0 = 0 := by ext i; fin_cases i <;> simp [step]
  have hi : cost t Z (√(n:ℝ) • z) =
      n * (∫ p, ⟪pairScore t p,z⟫ ^ 2 ∂unitLaw)/2 - ⟪Z,√(n:ℝ) • z⟫ := by
    unfold cost
    simp_rw [real_inner_smul_right,mul_pow,sq_sqrt (Nat.cast_nonneg n),integral_const_mul]
  rw [hi,form_eq ht]
  simp only [shiftedSum,hs,FKMLRegular.residual,trueParam,step_inner,Finset.sum_sub_distrib,
    Finset.sum_add_distrib,← Finset.mul_sum]
  ring

theorem shifted_cost (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n → ∀ z : V, ‖z‖ ≤ δ →
      |((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step z) (u j)) +
        n * form t z z / 2) - (shiftedSum t n u z - shiftedSum t n u 0 +
        cost t (normalizedScore s (pairScore t) n w) (√(n:ℝ) • z))| ≤ ε*(1+n*‖z‖^2) := by
  obtain ⟨δ,hδ,hl⟩ := score_shift s ht hR he
  refine ⟨min δ (min (1/4) (ε/2)),lt_min hδ (lt_min (by norm_num) (half_pos he)),?_⟩
  filter_upwards [hl,scale_mean_shift s ht hR (half_pos he)] with w hw hw'
  filter_upwards [hw,hw'] with n h₁ h₂ m hm u hu z hz
  obtain ⟨hzδ,hz'⟩ := le_min_iff.mp hz
  obtain ⟨hz₁,hz₂⟩ := le_min_iff.mp hz'
  obtain ⟨hc,hd⟩ := correction_bound hz₁
  rw [cost_identity ht]
  apply (abs_add_le _ _).trans
  apply (add_le_add (abs_sub _ _) le_rfl).trans
  rw [abs_neg,abs_mul,abs_mul,abs_of_nonneg (show 0 ≤ (n:ℝ)/2 by positivity)]
  have hc' := hc.trans (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left hz₂ (by norm_num : (0:ℝ) ≤ 2)) (sq_nonneg _))
  apply (add_le_add (add_le_add (h₁ m hm u hu z hzδ)
    (mul_le_mul hd (h₂ m hm u hu) (abs_nonneg _) (sq_nonneg _)))
    (mul_le_mul_of_nonneg_right hc' (by positivity))).trans
  exact le_of_eq (by ring)

end Asymptotics.FKMLContact.Triple
