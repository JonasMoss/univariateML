module

public import Asymptotics.Families.FKMLContactShiftFit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Shifted likelihood cost with the original FKML score

Issue #142. A shift of order 1/n changes the linear term by at most a
constant times the size of the shape perturbation, uniformly over the
shifted sample. The constant follows from the integrable score envelope.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact.Regular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t : ℝ}

private theorem shifted_cost_eq (t : ℝ) {n : ℕ} (hn : 0 < n) (w : Ω) (u : ℕ → ℝ) (x : ℝ) :
    ((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (x • slowAxis) (u j)) +
      (n:ℝ)*info t*x^2/2) - (shiftedSum t n u x - shiftedSum t n u 0 +
      cost t (normalizedScore s (rightScore 1 t) n w) (√(n:ℝ)*x)) =
    -x * ∑ j ∈ Finset.range n, (rightScore 1 t (u j) - rightScore 1 t (s.obs j w)) := by
  simp only [FKMLRegular.residual,real_inner_smul_right,slow_inner,Finset.sum_sub_distrib,
    ← Finset.mul_sum,shiftedSum,zero_smul,cost,normalizedScore,smul_eq_mul,mul_pow,
    sq_sqrt (Nat.cast_nonneg n),trueParam]
  field_simp
  ring

theorem shifted_cost_linear (D : (ℕ → ℝ) → (ℕ → ℝ) → ℝ → ℕ → Prop)
    {W : ℝ → ℝ} (hW : Measurable W) (hI : Integrable W unitLaw)
    (hb : ∀ p u m n, D p u m n → ∀ j < n, |rightScore 1 t (u j) - rightScore 1 t (p j)| ≤ m*W (p j))
    (R : ℝ) (hR : 0 < R) :
    ∃ C > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      D (fun j ↦ s.obs j w) u m n → ∀ x : ℝ,
        |((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (x • slowAxis) (u j)) +
          (n:ℝ)*info t*x^2/2) - (shiftedSum t n u x - shiftedSum t n u 0 +
          cost t (normalizedScore s (rightScore 1 t) n w) (√(n:ℝ)*x))| ≤ |x| * C := by
  let B := |∫ p, W p ∂unitLaw|+1
  have hB : 0 < B := by unfold B; positivity
  have h₀ : (∫ p, W p ∂unitLaw) < B := (le_abs_self _).trans_lt (lt_add_one _)
  refine ⟨R*B,by positivity,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hW hI] with w hw
  filter_upwards [hw.eventually_lt_const h₀,eventually_gt_atTop (0:ℕ)] with n hmean hn m hm u hu x
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hsum : ∑ j ∈ Finset.range n, W (s.obs j w) ≤ (n:ℝ)*B := by
    rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn'] at hmean
    exact hmean.le
  have hpoint (j : ℕ) (hj : j ∈ Finset.range n) :
      |rightScore 1 t (u j) - rightScore 1 t (s.obs j w)| ≤ m*W (s.obs j w) := by
    exact hb _ _ _ _ hu j (Finset.mem_range.mp hj)
  rw [shifted_cost_eq s t hn,abs_mul,abs_neg]
  have h : |∑ j ∈ Finset.range n, (rightScore 1 t (u j) - rightScore 1 t (s.obs j w))| ≤ R*B := by
    apply (Finset.abs_sum_le_sum_abs _ _).trans ((Finset.sum_le_sum hpoint).trans ?_)
    rw [← Finset.mul_sum]
    apply (mul_le_mul_of_nonneg_left hsum hm.1).trans
    rw [← mul_assoc]
    exact mul_le_mul_of_nonneg_right ((le_div_iff₀ hn').mp hm.2) hB.le
  exact mul_le_mul_of_nonneg_left h (abs_nonneg _)

theorem shifted_cost_of_bound (D : (ℕ → ℝ) → (ℕ → ℝ) → ℝ → ℕ → Prop)
    {W : ℝ → ℝ} (hW : Measurable W) (hI : Integrable W unitLaw)
    (hb : ∀ p u m n, D p u m n → ∀ j < n, |rightScore 1 t (u j) - rightScore 1 t (p j)| ≤ m*W (p j))
    (R : ℝ) (hR : 0 < R)
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      D (fun j ↦ s.obs j w) u m n → ∀ x : ℝ, |x| ≤ δ →
        |((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (x • slowAxis) (u j)) +
          (n:ℝ)*info t*x^2/2) - (shiftedSum t n u x - shiftedSum t n u 0 +
          cost t (normalizedScore s (rightScore 1 t) n w) (√(n:ℝ)*x))| ≤ ε := by
  obtain ⟨C,hC,h⟩ := shifted_cost_linear s D hW hI hb R hR
  refine ⟨ε/C,by positivity,?_⟩
  filter_upwards [h] with w hw
  filter_upwards [hw] with n hn m hm u hu x hx
  exact (hn m hm u hu x).trans ((le_div_iff₀ hC).mp hx)

theorem shifted_cost (ht : t ∈ Ico (-1:ℝ) (1/2)) (R : ℝ) (hR : 0 < R)
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      ShiftSample (fun j ↦ s.obs j w) u t m n → ∀ x : ℝ, |x| ≤ δ →
        |((∑ j ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (x • slowAxis) (u j)) +
          (n:ℝ)*info t*x^2/2) - (shiftedSum t n u x - shiftedSum t n u 0 +
          cost t (normalizedScore s (rightScore 1 t) n w) (√(n:ℝ)*x))| ≤ ε := by
  obtain ⟨W,hW,hI,hb⟩ := regular_score_shift ht
  refine shifted_cost_of_bound s (fun p u m n ↦ ShiftSample p u t m n) hW hI ?_ R hR ε hε
  intro p u m n hu j hj
  obtain ⟨hp,hv,he,hle,_⟩ := hu j hj
  have h := hb _ hp _ hv hle
  rwa [he,sub_sub_cancel] at h

end Asymptotics.FKMLContact.Regular
