module

public import Asymptotics.Families.FKMLContactTripleScore
public import Asymptotics.Families.FKMLContactShiftFit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Linear term after profiling the FKML endpoint

Issue #142. An integrable envelope for the change in both scores makes
the linear error uniformly small on a fixed neighborhood of zero.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

theorem score_shift (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n → ∀ z : V, ‖z‖ ≤ δ →
      |(∑ j ∈ Finset.range n, ⟪pairScore t (u j),z⟫) -
        ⟪normalizedScore s (pairScore t) n w,√(n:ℝ) • z⟫| ≤ ε := by
  obtain ⟨A,hA,hI,ha⟩ := anchored_shift ht
  obtain ⟨T,hT,hJ,hb⟩ := regular_score_shift ht
  let W := fun p ↦ A p + T p
  have hW : Measurable W := hA.add hT
  have hi : Integrable W unitLaw := hI.add hJ
  let B := |∫ p, W p ∂unitLaw|+1
  have hB : 0 < B := by unfold B; positivity
  have h₀ : (∫ p, W p ∂unitLaw) < B := (le_abs_self _).trans_lt (lt_add_one _)
  refine ⟨ε/(R*B),by positivity,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hW hi] with w hw
  filter_upwards [hw.eventually_lt_const h₀,eventually_gt_atTop (0:ℕ),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop R)]
    with n hmean hn hr m hm u hu z hz
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hm' : m ∈ Icc (0:ℝ) 1 := ⟨hm.1,hm.2.trans ((div_le_one hn').mpr hr)⟩
  have hsum : ∑ j ∈ Finset.range n, W (s.obs j w) ≤ (n:ℝ)*B := by
    rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn'] at hmean
    exact hmean.le
  have hpoint (j : ℕ) (hj : j ∈ Finset.range n) :
      |⟪pairScore t (u j),z⟫ - ⟪pairScore t (s.obs j w),z⟫| ≤ ‖z‖ * (m*W (s.obs j w)) := by
    obtain ⟨hp,hv,hg,hle,_⟩ := hu j (Finset.mem_range.mp hj)
    have h₁ := ha _ hp _ hv m hm' hg hle
    have h₂ := hb _ hp _ hv hle
    rw [hg,sub_sub_cancel] at h₂
    have aux (i : Fin 2) {x y : ℝ} (hx : |x| ≤ y) : |z i * x| ≤ ‖z‖ * y := by
      rw [abs_mul]
      exact mul_le_mul (PiLp.norm_apply_le z i) hx (abs_nonneg _) (norm_nonneg _)
    rw [pair_inner,pair_inner,add_sub_add_comm,← sub_mul,← sub_mul,
      mul_comm _ (z 0),mul_comm _ (z 1)]
    unfold W
    rw [mul_add,mul_add]
    exact (abs_add_le _ _).trans (add_le_add (aux 0 h₁) (aux 1 h₂))
  rw [normalizedScore,real_inner_smul_left,real_inner_smul_right,
    inv_mul_cancel_left₀ (sqrt_pos.mpr hn').ne',sum_inner,← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans ((Finset.sum_le_sum hpoint).trans ?_)
  rw [← Finset.mul_sum,← Finset.mul_sum]
  refine le_trans (mul_le_mul_of_nonneg_left ?_ (norm_nonneg z)) ((le_div_iff₀ (mul_pos hR hB)).mp hz)
  apply (mul_le_mul_of_nonneg_left hsum hm.1).trans
  rw [← mul_assoc]
  exact mul_le_mul_of_nonneg_right ((le_div_iff₀ hn').mp hm.2) hB.le

end Asymptotics.FKMLContact.Triple
