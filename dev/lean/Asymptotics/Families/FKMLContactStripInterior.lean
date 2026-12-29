module

public import Asymptotics.Families.FKMLContactStripPower
import Mathlib.Tactic

set_option linter.style.header false

/-! # Polynomial density control inside FKML probability strips

Issue #142. Perturbing the chart first moves the quantile at fixed
probability. The lower bound on its derivative gives an interior
probability in the perturbed chart for the original observation.
-/

public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Strip

variable {d p v : ℝ} {q z : Chart}

private theorem coord {h : ℝ} (hn : ‖q-z‖ ≤ h) :
    |q.1.1-z.1.1| ≤ h ∧ |q.1.2-z.1.2| ≤ h ∧ |q.2.1-z.2.1| ≤ h ∧ |q.2.2-z.2.2| ≤ h := by
  simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,norm_eq_abs,max_le_iff] at hn
  exact ⟨hn.1.1,hn.1.2,hn.2⟩

private theorem weighted {s t x y A B H : ℝ} (ht : t ∈ Icc (1/2:ℝ) 2)
    (hs : |s-t| ≤ H) (hx : |x| ≤ A) (hy : |x-y| ≤ B) :
    |s*x - t*y| ≤ H*A + 2*B := by
  rw [show s*x - t*y = (s-t)*x + t*(x-y) by ring]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul,abs_of_pos (show 0 < t by linarith [ht.1])]
  exact add_le_add (mul_le_mul hs hx (abs_nonneg _) ((abs_nonneg _).trans hs))
    (mul_le_mul ht.2 hy (abs_nonneg _) (by norm_num))

private theorem quantile_bound (hq : q ∈ domain) (hz : z ∈ domain)
    (hs : z.1.2 ∈ Icc (1/2:ℝ) 2) (hd : d ∈ Ioc (0:ℝ) (1/2)) (hp : p ∈ Icc d (1-d))
    (hn : ‖q-z‖ ≤ d^15) : |physical q p - physical z p| ≤ 7*d^12 := by
  obtain ⟨h₁,h₂,h₃,h₄⟩ := coord hn
  have hd0 := hd.1
  have hd1 : d ≤ 1 := by linarith [hd.2]
  have hx : p ∈ Ico d 1 := ⟨hp.1,by linarith [hp.2]⟩
  have hy : 1-p ∈ Ico d 1 := ⟨by linarith [hp.2],by linarith [hp.1]⟩
  have hA := (abs_sub _ _).trans (add_le_add
    (tail_bound hd0 (Ico_subset_Icc_self hy) hq.2.2)
    (tail_bound hd0 (Ico_subset_Icc_self hx) hq.2.1))
  have hB := (abs_sub _ _).trans (add_le_add
    ((tail_diff hd0 hy hq.2.2 hz.2.2).trans (mul_le_mul_of_nonneg_left h₄ (by positivity)))
    ((tail_diff hd0 hx hq.2.1 hz.2.1).trans (mul_le_mul_of_nonneg_left h₃ (by positivity))))
  rw [sub_sub_sub_comm] at hB
  unfold physical
  rw [add_sub_add_comm]
  apply (abs_add_le _ _).trans
  apply (add_le_add h₁ (weighted hs h₂ hA hB)).trans
  calc
    _ = d^15 + (2*d^13 + 4*d^12) := by field_simp; ring
    _ ≤ _ := by
      linarith only [pow_le_pow_of_le_one hd0.le hd1 (by decide : 12 ≤ 15),
        pow_le_pow_of_le_one hd0.le hd1 (by decide : 12 ≤ 13)]

private theorem lower (hq : q ∈ domain) (hs : q.1.2 ∈ Icc (1/2:ℝ) 2)
    (hp : p ∈ Ioo (0:ℝ) 1) :
    1 ≤ q.1.2 * (p ^ (q.2.1 - 1) + (1 - p) ^ (q.2.2 - 1)) := by
  have h₁ := one_le_rpow_of_pos_of_le_one_of_nonpos hp.1 hp.2.le (sub_nonpos.mpr hq.2.1.2)
  have h₂ := one_le_rpow_of_pos_of_le_one_of_nonpos (sub_pos.mpr hp.2)
    (sub_le_self _ hp.1.le) (sub_nonpos.mpr hq.2.2.2)
  exact le_trans (by norm_num : (1:ℝ) ≤ 1/2*(1+1))
    (mul_le_mul hs.1 (add_le_add h₁ h₂) (by norm_num) hq.1.le)

private theorem increase (hq : q ∈ domain) (hs : q.1.2 ∈ Icc (1/2:ℝ) 2)
    (hp : 0 < p) (hv : v < 1) (h : p < v) :
    v-p ≤ physical q v - physical q p := by
  obtain ⟨u,hu,he⟩ := exists_hasDerivAt_eq_slope (physical q)
    (fun x ↦ q.1.2 * (x^(q.2.1-1)+(1-x)^(q.2.2-1))) h
    (fun _ hx ↦ (physical_deriv q ⟨hp.trans_le hx.1,hx.2.trans_lt hv⟩).continuousAt.continuousWithinAt)
    (fun _ hx ↦ physical_deriv q ⟨hp.trans hx.1,hx.2.trans hv⟩)
  have H := lower hq hs (show u ∈ Ioo (0:ℝ) 1 from ⟨hp.trans hu.1,hu.2.trans hv⟩)
  rw [he,le_div_iff₀ (sub_pos.mpr h),one_mul] at H
  exact H

private theorem nearby (hq : q ∈ domain) (hz : z ∈ domain)
    (hs : z.1.2 ∈ Icc (1/2:ℝ) 2) (hd : d ∈ Ioc (0:ℝ) (1/2)) (hp : p ∈ Icc d (1-d))
    (hn : ‖q-z‖ ≤ d^15) :
    ∃ v ∈ Icc (d/2) (1-d/2), |p-v| ≤ 7*d^12 ∧ physical z v = physical q p := by
  let r := 7*d^12
  have hd0 := hd.1
  have hr : 0 < r := by unfold r; positivity
  have hr' : r ≤ d/2 := by
    have hi := pow_le_pow_left₀ hd0.le hd.2 11
    unfold r
    linarith only [mul_le_mul_of_nonneg_right hi hd0.le,hd0]
  have hl : 0 < p-r := by linarith [hp.1]
  have hu : p+r < 1 := by linarith [hp.2]
  have hc : ContinuousOn (physical z) (Icc (p-r) (p+r)) :=
    fun _ hx ↦ (physical_deriv z ⟨hl.trans_le hx.1,hx.2.trans_lt hu⟩).continuousAt.continuousWithinAt
  have h : |physical q p - physical z p| ≤ r := quantile_bound hq hz hs hd hp hn
  obtain ⟨v,hv,hv'⟩ := intermediate_value_Icc (by linarith : p-r ≤ p+r) hc
    (show physical q p ∈ Icc (physical z (p-r)) (physical z (p+r)) from
      ⟨by linarith [(abs_le.mp h).1,increase hz hs hl (show p < 1 by linarith) (sub_lt_self _ hr)],
       by linarith [(abs_le.mp h).2,increase hz hs (show 0 < p by linarith) hu (lt_add_of_pos_right _ hr)]⟩)
  refine ⟨v,⟨by linarith [hv.1,hp.1],by linarith [hv.2,hp.2]⟩,?_,hv'⟩
  change |p-v| ≤ r
  exact abs_le.mpr ⟨by linarith [hv.2],by linarith [hv.1]⟩

private theorem inverse_bound {a b : ℝ} (ha : 1 ≤ a) (hb : 1 ≤ b) :
    a⁻¹ - b⁻¹ ≤ |a-b| := by
  have ha' := zero_lt_one.trans_le ha
  have hb' := zero_lt_one.trans_le hb
  rw [show a⁻¹-b⁻¹ = (b-a)/(a*b) by field_simp,abs_sub_comm]
  apply (div_le_iff₀ (by positivity : 0 < a*b)).mpr
  exact (le_abs_self _).trans (le_mul_of_one_le_right (abs_nonneg _)
    (one_le_mul_of_one_le_of_one_le ha hb))

theorem interior (hq : q ∈ domain) (hz : z ∈ domain)
    (hs : q.1.2 ∈ Icc (1/2:ℝ) 2) (hs' : z.1.2 ∈ Icc (1/2:ℝ) 2)
    (hd : d ∈ Ioc (0:ℝ) (1/2)) (hp : p ∈ Icc d (1-d)) (hn : ‖q-z‖ ≤ d^15) :
    density (physical q p) q - density (physical q p) z ≤ 1000*d := by
  obtain ⟨v,hv,hv',he⟩ := nearby hq hz hs' hd hp hn
  obtain ⟨_,h₂,h₃,h₄⟩ := coord hn
  have hd0 := hd.1
  have hd1 : d ≤ 1 := by linarith [hd.2]
  have hp' : p ∈ Ioo (0:ℝ) 1 := ⟨hd0.trans_le hp.1,by linarith [hp.2]⟩
  have hv₀ : v ∈ Ioo (0:ℝ) 1 := ⟨(half_pos hd0).trans_le hv.1,by linarith [hv.2]⟩
  have hpx : p ∈ Icc (d/2) 1 := ⟨by linarith [hp.1],hp'.2.le⟩
  have hpy : 1-p ∈ Icc (d/2) 1 := ⟨by linarith [hp.2],by linarith [hp'.1]⟩
  have hvx : v ∈ Icc (d/2) 1 := ⟨hv.1,hv₀.2.le⟩
  have hvy : 1-v ∈ Icc (d/2) 1 := ⟨by linarith [hv.2],by linarith [hv₀.1]⟩
  have hA := (abs_add_le _ _).trans (add_le_add
    (show |p^(q.2.1-1)| ≤ ((d/2)^2)⁻¹ by
      rw [abs_of_pos (rpow_pos_of_pos hp'.1 _)]; exact power_bound (half_pos hd0) hpx hq.2.1)
    (show |(1-p)^(q.2.2-1)| ≤ ((d/2)^2)⁻¹ by
      rw [abs_of_pos (rpow_pos_of_pos (sub_pos.mpr hp'.2) _)]; exact power_bound (half_pos hd0) hpy hq.2.2))
  have hy := power_diff (half_pos hd0) hpy hvy hq.2.2 hz.2.2
  rw [sub_sub_sub_cancel_left,abs_sub_comm v p] at hy
  have hB := (abs_add_le _ _).trans (add_le_add
    ((power_diff (half_pos hd0) hpx hvx hq.2.1 hz.2.1).trans
      (mul_le_mul_of_nonneg_left (add_le_add h₃ (mul_le_mul_of_nonneg_left hv' (by norm_num)))
        (by positivity)))
    (hy.trans
      (mul_le_mul_of_nonneg_left (add_le_add h₄ (mul_le_mul_of_nonneg_left hv' (by norm_num)))
        (by positivity))))
  rw [sub_add_sub_comm] at hB
  rw [density_on hq hp',← he,density_on hz hv₀]
  apply (inverse_bound (lower hq hs hp') (lower hz hs' hv₀)).trans
  apply (weighted hs' h₂ hA hB).trans
  calc
    _ = 8*d^13 + 32*d^12 + 448*d^9 := by field_simp; ring
    _ ≤ _ := by
      linarith only [hd0,pow_le_of_le_one hd0.le hd1 (by decide : 13 ≠ 0),
        pow_le_of_le_one hd0.le hd1 (by decide : 12 ≠ 0),
        pow_le_of_le_one hd0.le hd1 (by decide : 9 ≠ 0)]

end Asymptotics.FKMLContact.Strip
