module

public import Asymptotics.Families.FKMLContactFreeHessian
import all Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Logarithmic envelope for trials near a free FKML contact, issue #142

A polynomial floor at both endpoints controls the logarithms of the
trial gaps even for probabilities smaller than the endpoint motions.
-/

public section
noncomputable section
open Real Set Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact

variable {a b t p e h n l x : ℝ}

theorem contact_gap_power (ht : t ∈ Ioc (1 / 3 : ℝ) 1) (hr : r ∈ Ioc (1 / 3 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) : p ≤ gap t r p ∧ gap t r p ≤ 4*p^t := by
  have hp0 := hp.1
  have hv := sub_pos.mpr hp.2
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have h₁ := self_le_rpow_of_le_one hp0.le hp.2.le ht.2
  have h₂ := self_le_rpow_of_le_one hv.le (show 1-p ≤ 1 by linarith) hr.2
  refine ⟨h₁.trans (power_le_gap ht0 ⟨by linarith,hr.2⟩ ⟨hp0.le,hp.2⟩),?_⟩
  rw [gap,FKMLWindows.opposite,ite_eq_right hr0.ne',← mul_div_assoc,
    ← le_sub_iff_add_le',div_le_iff₀ hr0]
  nlinarith [ht.2,hr.1]

theorem contact_gap_sum (ht : t ∈ Ioc (1 / 3 : ℝ) 1) (hr : r ∈ Ioc (1 / 3 : ℝ) 1)
    (p : ℝ) : 1+t/r = gap t r p + t/r * gap r t (1-p) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  simp only [gap, FKMLWindows.opposite,ite_eq_right hr0.ne',ite_eq_right ht0.ne',
    sub_sub_cancel]
  field_simp
  ring

private theorem one_log {k L : ℝ} (ha : a ∈ Ioc (1 / 3 : ℝ) 1) (hb : b ∈ Ioc (1 / 3 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hx : 0 < x) (hL : L ∈ Ioc (0 : ℝ) 6)
    (hk : 1 / 3 ≤ k) (hg : gap a b p = k * x / L) : |log p| ≤ 30-3*log x := by
  have hk0 : 0 < k := by linarith
  have hl := hL.1
  have h := log_le_log (div_pos (mul_pos hk0 hx) hl)
    (hg.symm.trans_le (contact_gap_power ha hb hp).2)
  rw [log_div (by positivity) hl.ne', log_mul hk0.ne' hx.ne',log_mul (by norm_num)
    (rpow_pos_of_pos hp.1 _).ne',log_rpow hp.1] at h
  have h₁ := log_le_sub_one_of_pos (inv_pos.mpr hk0)
  rw [log_inv] at h₁
  have h₂ : k⁻¹ ≤ 3 := by rw [← one_div,div_le_iff₀ hk0]; linarith
  have hp' := log_nonpos hp.1.le hp.2.le
  rw [abs_of_nonpos hp']
  nlinarith [ha.1,log_le_sub_one_of_pos (by norm_num : (0:ℝ)<4), log_le_sub_one_of_pos hl,hL.2]

private theorem log_floor (hn : 0 < n) (hp : 0 < p)
    (hx : n^(-2:ℝ) ≤ x) (hd : p ≤ x+2*n^(-(1:ℝ)/3)) :
    -log x ≤ 18+6*|log p| := by
  have hx0 := (rpow_pos_of_pos hn _).trans_le hx
  have h4 := log_le_sub_one_of_pos (by norm_num : (0:ℝ)<4)
  rcases le_total p (4*n^(-(1:ℝ)/3)) with h|h
  · have hg := log_le_log hp h
    have hL := log_le_log (rpow_pos_of_pos hn _) hx
    rw [log_mul (by norm_num) (rpow_pos_of_pos hn _).ne',log_rpow hn] at hg
    rw [log_rpow hn] at hL
    linarith [neg_le_abs (log p)]
  have hg := log_le_log hp (show p ≤ 4*x by linarith)
  rw [log_mul (by norm_num) hx0.ne'] at hg
  linarith [neg_le_abs (log p),abs_nonneg (log p)]

theorem trial_L_bound (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Ioc (1/3:ℝ) 1)
    (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0:ℝ) 1) (hn : 0 < n)
    (he : |e| ≤ n^(-(1:ℝ)/3)) (hh : |h| ≤ n^(-(1:ℝ)/3))
    (hl : l = 1+(1+h)/t-e) (hl' : l ≤ 6)
    (hx : n^(-2:ℝ) ≤ gap 1 t p-e) (hy : n^(-2:ℝ) ≤ l-(gap 1 t p-e)) :
    let v := trialProb l (gap 1 t p-e) a b
    v ∈ Ioo (0:ℝ) 1 ∧ L v ≤ 170 * L p := by
  have h1 : (1:ℝ) ∈ Ioc (1/3:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  have ht' : t ∈ Ioc (1/3:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have ht0 : 0 < t := by linarith [ht.1]
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hx0 := (rpow_pos_of_pos hn _).trans_le hx
  have hy0 := (rpow_pos_of_pos hn _).trans_le hy
  have hl0 := hx0.trans (sub_pos.mp hy0)
  obtain ⟨hv,hg⟩ := trial_eq ha0 hb0 hl0 ⟨hx0,sub_pos.mp hy0⟩
  have hb' : b ∈ Ioc (1/3:ℝ) 1 := ⟨hb.1,hb.2.le⟩
  have h₁ := one_log ha hb' hv hx0 ⟨hl0,hl'⟩ (by linarith [div_pos ha0 hb0]) hg
  have h₂ := one_log hb' ha ⟨sub_pos.mpr hv.2,sub_lt_self _ hv.1⟩ hy0 ⟨hl0,hl'⟩
    (by linarith [div_pos hb0 ha0] : 1/3 ≤ 1+b/a) (gap_reflect ha0 hb0 hl0 hg)
  have h₃ := log_floor hn hp.1 hx (by
    linarith [(contact_gap_power h1 ht' hp).1,le_abs_self e,abs_nonneg e])
  have h₄ := log_floor hn (sub_pos.mpr hp.2) hy (by
    have hq := (contact_gap_power ht' h1 ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩).1
    have hq' := contact_gap_sum h1 ht' p
    rw [hl]
    field_simp at hq' ⊢
    nlinarith [ht.1,ht.2,neg_le_abs h,abs_nonneg h,hp.2])
  refine ⟨hv,?_⟩
  dsimp only [L]
  linarith [abs_nonneg (log p),abs_nonneg (log (1-p))]

end Asymptotics.FKMLContact
