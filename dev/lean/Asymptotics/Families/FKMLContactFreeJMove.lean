module

public import Asymptotics.Families.FKMLContactFreeCenter
import all Asymptotics.Families.FKMLContactFreeCenter
import Asymptotics.Families.FKMLJointSensitivity
import Mathlib.Tactic

set_option linter.style.header false

/-! # Moving the fixed-endpoint score at contact

Issue #142. Compare quantile derivatives with the derivative of the
log odds, then pass to the unit shape by continuity.
-/

public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact

variable {a t p v x : ℝ}

private theorem odds_deriv (hx : x ∈ Ioo (0:ℝ) 1) :
    HasDerivAt (fun y : ℝ ↦ log y-log (1-y)) (x*(1-x))⁻¹ x := by
  have h := sub_pos.mpr hx.2
  have h₀ := hx.1
  convert (hasDerivAt_log h₀.ne').sub (((hasDerivAt_id' x).const_sub 1).log h.ne') using 1
  field_simp
  ring

private theorem log_mono_abs (hp : 0 < p) (hv : v ≤ 1) (h : p ≤ v) : |log v| ≤ |log p| := by
  rw [abs_of_nonpos (log_nonpos (hp.le.trans h) hv),
    abs_of_nonpos (log_nonpos hp.le (h.trans hv))]
  exact neg_le_neg (log_le_log hp h)

private theorem component_move (ha : a ∈ ShapeRange) (ht : t ∈ ShapeRange)
    (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1) (h : p < v) :
    |component a t v-component a t p| ≤
      1000*(1+|log p|+|log (1-p)|+|log v|+|log (1-v)|)*
        (|log v-log p|+|log (1-v)-log (1-p)|) := by
  let f := component a t
  let g := fun y : ℝ ↦ log y-log (1-y)
  have hsub : Icc p v ⊆ Ioo (0:ℝ) 1 := fun _ hx ↦
    ⟨hp.1.trans_le hx.1,hx.2.trans_lt hv.2⟩
  obtain ⟨x,hx,he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope f (deriv f) h
    (fun _ hy ↦ (component_quantile_diff ha ht (hsub hy)).continuousAt.continuousWithinAt)
    (fun _ hy ↦ (component_quantile_diff ha ht (hsub (Ioo_subset_Icc_self hy))).hasDerivAt)
    g (fun y ↦ (y*(1-y))⁻¹)
    (fun _ hy ↦ (odds_deriv (hsub hy)).continuousAt.continuousWithinAt)
    (fun _ hy ↦ odds_deriv (hsub (Ioo_subset_Icc_self hy)))
  have hx' := hsub (Ioo_subset_Icc_self hx)
  have h₀ := mul_pos hx'.1 (sub_pos.mpr hx'.2)
  rw [← div_eq_mul_inv,eq_div_iff h₀.ne'] at he
  have hb : |deriv f x| *x*(1-x) ≤
      1000*(1+|log p|+|log (1-p)|+|log v|+|log (1-v)|) := by
    apply (component_quantile_bound ha ht hx').trans
    linarith [log_mono_abs hp.1 hx'.2.le hx.1.le,
      log_mono_abs (sub_pos.mpr hv.2) (sub_le_self _ hx'.1.le) (sub_le_sub_left hx.2.le 1),
      abs_nonneg (log (1-p)),abs_nonneg (log v)]
  have hg : |g v-g p| ≤ |log v-log p|+|log (1-v)-log (1-p)| := by
    unfold g
    rw [sub_sub_sub_comm]
    exact abs_sub _ _
  change |f v-f p| ≤ _
  rw [← he,abs_mul,abs_mul,abs_of_pos h₀]
  rw [mul_assoc] at hb
  rw [mul_comm |g v-g p|,mul_right_comm]
  exact mul_le_mul hb hg (abs_nonneg _) (by positivity)

theorem J_move (ht : t ∈ Ico (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1) :
    |J t v-J t p| ≤ 1000*(1+|log p|+|log (1-p)|+|log v|+|log (1-v)|)*
      (|log v-log p|+|log (1-v)-log (1-p)|) := by
  have ht' : t ∈ ShapeRange := ⟨by linarith [ht.1],ht.2⟩
  have ht₀ : 0 < t := by linarith [ht.1]
  apply le_of_tendsto ((J_limit ht₀ hv).sub (J_limit ht₀ hp)).abs
  filter_upwards [Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)] with a ha
  rcases lt_trichotomy p v with h|h|h
  · exact component_move ha ht' hp hv h
  · simp [h]
  rw [abs_sub_comm,abs_sub_comm (log v),abs_sub_comm (log (1-v))]
  exact (component_move ha ht' hv hp h).trans_eq (by ring)

theorem J_right_bound (ht : t ∈ Ico (1/2:ℝ) 1) (hp : p ∈ Ico (1/2:ℝ) 1) :
    |J t p| ≤ 21+10*|log (1/2)| := by
  have ht' : t ∈ ShapeRange := ⟨by linarith [ht.1],ht.2⟩
  have hp' : p ∈ Ioo (0:ℝ) 1 := ⟨by linarith [hp.1],hp.2⟩
  apply le_of_tendsto (J_limit (by linarith [ht.1] : 0 < t) hp').abs
  filter_upwards [Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)] with a ha
  exact (component_bound_wide ha ht' hp').trans
    (by linarith [log_mono_abs (by norm_num) hp.2.le hp.1])

end Asymptotics.FKMLContact
