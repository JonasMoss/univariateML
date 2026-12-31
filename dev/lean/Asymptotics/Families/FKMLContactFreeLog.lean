module

public import Asymptotics.Families.FKMLContactPin
public import Asymptotics.Families.FKMLRegularWindow
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Log distances from a regularized contact

Issue #142. Moving the minimum outward by n⁻² bounds the distance
below by a constant multiple of the squared original probability,
even at tied minima. The resulting logarithmic envelope is integrable.

## Deviations

The sample sum bound is conditional on the window n m ≤ R. It applies
to distances from a contact moved outward by n⁻². The unshifted
distance at a minimum can be zero.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {t R : ℝ}

private theorem log_bound {n m p : ℝ} (ht : t ∈ Ico (-1 : ℝ) 1)
    (hn : 1 ≤ n) (hm : 0 ≤ m) (hr : n * m ≤ R)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hy : m ≤ gap 1 t p) :
    |log (gap 1 t p-m+(n^2)⁻¹)| ≤
      |log (2+(2*R)^2)| + |log 3| + 2*|log p| + |log (1-p)| := by
  let D := gap 1 t p-m+(n^2)⁻¹
  let A := 2+(2*R)^2
  have hA : 0 < A := by unfold A; positivity
  have hn' := zero_lt_one.trans_le hn
  have hp' := hp.1
  have hq := sub_pos.mpr hp.2
  have hpy : p ≤ gap 1 t p := by simpa using power_le_gap one_pos ⟨ht.1,ht.2.le⟩ ⟨hp.1.le,hp.2⟩
  have hD : 0 < D := add_pos_of_nonneg_of_pos (sub_nonneg.mpr hy) (by positivity)
  have hl : p^2/A ≤ D := by
    rw [div_le_iff₀ hA]
    rcases le_total (2*m) (gap 1 t p) with h|h
    · apply le_trans _ (mul_le_mul_of_nonneg_left (show 2 ≤ A by
        unfold A
        linarith [sq_nonneg (2 * R)]) hD.le)
      unfold D
      nlinarith [hp.2,show 0 < (n^2)⁻¹ by positivity]
    have hpR : p*n ≤ 2*R := by nlinarith [mul_le_mul_of_nonneg_left (hpy.trans h) hn'.le]
    have h₂ : p^2 ≤ (n^2)⁻¹*(2*R)^2 := by
      rw [inv_mul_eq_div,le_div_iff₀ (by positivity),← mul_pow]
      exact pow_le_pow_left₀ (by positivity) hpR _
    exact h₂.trans (mul_le_mul (le_add_of_nonneg_left (sub_nonneg.mpr hy))
      (le_add_of_nonneg_left (by norm_num)) (sq_nonneg _) hD.le)
  have hu : D ≤ 3/(1-p) := by
    have h₁ := (FKMLWindows.opposite_bounds ht.1 ht.2.le hp.1.le hp.2).2
    have h₂ := inv_le_one_of_one_le₀ (one_le_pow₀ hn (n:=2))
    unfold D
    rw [gap,rpow_one,one_mul]
    apply le_trans (b:=2+p/(1-p)) (by linarith [hp.2])
    rw [le_div_iff₀ hq,add_mul,div_mul_cancel₀ _ hq.ne']
    linarith
  have h₁ := log_le_log (by positivity) hl
  have h₂ := log_le_log hD hu
  rw [log_div (by positivity) hA.ne',log_pow] at h₁
  rw [log_div (by norm_num) hq.ne'] at h₂
  change |log D| ≤ |log A| + |log 3| + 2*|log p| + |log (1-p)|
  rw [abs_le]
  norm_num at h₁
  constructor <;> linarith [le_abs_self (log A),le_abs_self (log 3),
    neg_le_abs (log p),neg_le_abs (log (1-p)),abs_nonneg (log A),abs_nonneg (log 3),
    abs_nonneg (log p),abs_nonneg (log (1-p))]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)

theorem log_sum (ht : t ∈ Ico (-1 : ℝ) 1) (_hr : 0 < R) :
    ∃ C > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      let m := sampleMin (leftGaps s 1 t) n w
      (n : ℝ) * m ≤ R → ∑ j ∈ Finset.range n,
        (1+|log (((leftGaps s 1 t).obs j w) - m + ((n : ℝ)^2)⁻¹)|) ≤ C * n := by
  let f := fun p : ℝ ↦ 1+(|log (2+(2*R)^2)| + |log 3| + 2*|log p| + |log (1-p)|)
  let C := |∫ p, f p ∂unitLaw| + 1
  have hi : Integrable f unitLaw := (integrable_const _).add
    (((integrable_const _).add ((FKMLJoint.log_memLp.abs.integrable (by norm_num)).const_mul 2)).add
      ((FKMLJoint.log_memLp.comp_measurePreserving reflection).abs.integrable (by norm_num)))
  have hlim := s.empiricalMean_tendsto_ae (show Measurable f by unfold f;fun_prop) hi
  refine ⟨C,by unfold C;positivity,?_⟩
  filter_upwards [hlim,sample_interior s] with w hw hp
  have hlt : (∫ p, f p ∂unitLaw) < C := by unfold C;linarith [le_abs_self (∫ p, f p ∂unitLaw)]
  filter_upwards [hw.eventually_lt_const hlt,eventually_gt_atTop 0] with n hn hn'
  intro m hm
  have hn₀ : 0 < (n : ℝ) := by positivity
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn₀,mul_comm (n : ℝ)] at hn
  let g := leftGaps s 1 t
  have hne := Finset.nonempty_range_iff.mpr hn'.ne'
  have hmin : m = (Finset.range n).inf' hne (fun j ↦ g.obs j w) := dite_eq_left hne
  have hm₀ : 0 ≤ m := by
    rw [hmin,Finset.le_inf'_iff]
    intro j _
    change 0 ≤ gap 1 t (inside (s.obs j w))
    exact (rpow_nonneg (inside_mem _).1.le _).trans
      (power_le_gap one_pos ⟨ht.1,ht.2.le⟩ ⟨(inside_mem _).1.le,(inside_mem _).2⟩)
  refine le_trans (Finset.sum_le_sum ?_) hn.le
  intro j hj
  have hy : m ≤ g.obs j w := by rw [hmin];exact Finset.inf'_le _ hj
  change m ≤ gap 1 t (inside (s.obs j w)) at hy
  change 1+|log (gap 1 t (inside (s.obs j w))-m+((n : ℝ)^2)⁻¹)| ≤ _
  rw [inside,ite_eq_left (hp j)] at hy ⊢
  exact add_le_add le_rfl (log_bound ht (by exact_mod_cast hn') hm₀ hm (hp j) hy)

end Asymptotics.FKMLContact
