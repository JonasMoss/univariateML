module

public import Asymptotics.Families.FKMLContactPerturbed
public import Asymptotics.Families.FKMLContactLeftVectorMove
public import Asymptotics.Families.FKMLContactRegularVectorRate
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform FKML linear term with the left shape free, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

theorem score_shift_perturbed (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.Perturbed (fun j ↦ s.obs j w) u t m n →
      (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) → ∀ z : V, ‖z‖ ≤ R*logWindow n →
      |(∑ j ∈ Finset.range n, ⟪scores t (u j),z⟫) -
        ⟪normalizedScore s (scores t) n w,√(n:ℝ) • z⟫| ≤ ε := by
  obtain ⟨W,hW,hi,h⟩ := vector_move ht
  let B := |∫ p, W p ∂unitLaw|+1
  have hB : 0 < B := by unfold B; positivity
  have h₀ : (∫ p, W p ∂unitLaw) < B := (le_abs_self _).trans_lt (lt_add_one _)
  filter_upwards [s.empiricalMean_tendsto_ae hW hi] with w hw
  filter_upwards [hw.eventually_lt_const h₀,eventually_ge_atTop (1:ℕ),shift_rate hR hB he,
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop R)]
    with n hmean hn hrate hr m hm u hu hfloor z hz
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast hn
  have hn₀ := zero_lt_one.trans_le hn'
  have hlog := log_nonneg hn'
  have hsum : ∑ j ∈ Finset.range n, W (s.obs j w) ≤ (n:ℝ)*B := by
    rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn₀] at hmean
    exact hmean.le
  have hpoint (j : ℕ) (hj : j ∈ Finset.range n) :
      |⟪scores t (u j),z⟫ - ⟪scores t (s.obs j w),z⟫| ≤
        ‖z‖*((1+log (n:ℝ))*(R/(n:ℝ))^((3:ℝ)/4)*W (s.obs j w)) := by
    obtain ⟨hp,_,⟨r,hr',hg,hd⟩,hle,_⟩ := hu j (Finset.mem_range.mp hj)
    exact h n hn' _ ⟨by positivity,(div_le_one hn₀).mpr hr⟩ r ⟨hr'.1,hr'.2.trans hm.2⟩ _ hp _
      (hfloor j (Finset.mem_range.mp hj)) hle hd hg z
  rw [normalizedScore,real_inner_smul_left,real_inner_smul_right,
    inv_mul_cancel_left₀ (sqrt_pos.mpr hn₀).ne',sum_inner,← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans ((Finset.sum_le_sum hpoint).trans ?_)
  rw [← Finset.mul_sum,← Finset.mul_sum]
  apply le_trans _ hrate
  exact (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hsum (by positivity))
    (norm_nonneg _)).trans (mul_le_mul_of_nonneg_right hz (by positivity))

theorem score_shift (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n →
      (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) → ∀ z : V, ‖z‖ ≤ R*logWindow n →
      |(∑ j ∈ Finset.range n, ⟪scores t (u j),z⟫) -
        ⟪normalizedScore s (scores t) n w,√(n:ℝ) • z⟫| ≤ ε := by
  filter_upwards [score_shift_perturbed s ht hR he] with w hw
  filter_upwards [hw] with n hn m hm u hu
  exact hn m hm u (hu.perturbed hm.1)

end Asymptotics.FKMLContact.Vector
