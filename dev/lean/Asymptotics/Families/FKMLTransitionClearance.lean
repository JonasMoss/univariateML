module

public import Asymptotics.Families.FKMLTransitionEnvelope
import all Asymptotics.Families.FKMLJointMovement
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape scores at arbitrarily small positive fitted gaps

## Deviations
Issue #142. When either gap moves by more than half its true size,
bound each score separately and retain the exact log-distance loss.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
namespace Asymptotics.FKMLTransition

open Asymptotics.FKMLDouble (loss loss_lower)
variable {t r : ℝ}

private theorem shifted_log (ht : t ∈ Range) (hr : r ∈ Range) {p h : ℝ} (hp : p ∈ Ioo (0:ℝ) 1)
    (hh : 0 < gap t r p+h) :
    -log (gap t r p+h) ≤ |log p| + |h| *(gap t r p)⁻¹ + loss (gap t r p) h := by
  let x := gap t r p
  change 0 < x+h at hh
  have hl := (gap_power_sandwich (wide ht) (wide hr) hp).1
  have hx : 0 < x := hp.1.trans_le hl
  have he : log (x+h) = log x + log (1+h/x) := by
    rw [← log_mul hx.ne' (by simpa [add_div,hx.ne'] using (div_pos hh hx).ne')]
    rw [mul_add,mul_one,mul_div_cancel₀ _ hx.ne']
  change -log (x+h) ≤ |log p| + |h| * x⁻¹ + loss x h
  unfold loss
  rw [div_eq_mul_inv h x] at he ⊢
  linarith only [he,log_le_log hp.1 hl,neg_le_abs (log p),
    mul_le_mul_of_nonneg_right (neg_le_abs h) (inv_pos.mpr hx).le]

private theorem crude (ht : t ∈ Range) (hr : r ∈ Range) {a b x y M : ℝ} (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hx : 0 < x) (hy : 0 < y) (he : M = x+t/r*y) (hm : M ≤ 6) :
    ‖vec (score a b (trialProb M x a b))‖ ≤ 42*(61-3*log x-3*log y) := by
  let u := trialProb M x a b
  have hu := (trial_gaps (wide ht) (wide hr) ha hb hx hy he).1
  have ht := trial_log_bound (wide ht) (wide hr) ha hb hx hy he hm
  have hs := score_le ha hb hu
  have h₁ := (norm_fst_le _).trans hs
  have h₂ := (norm_snd_le _).trans hs
  have hv := vec_le (x:=score a b u) (y:=0)
  have hz : vec 0 = 0 := by ext i; fin_cases i <;> rfl
  rw [hz,sub_zero,Prod.fst_zero,Prod.snd_zero,sub_zero,sub_zero] at hv
  rw [norm_eq_abs] at h₁ h₂
  unfold L at h₁ h₂
  dsimp only at ht
  unfold u at hv
  linarith only [hv,h₁,h₂,ht]

private theorem far (ht : t ∈ Range) (hr : r ∈ Range) {p h k : ℝ} (hp : p ∈ Ioo (0:ℝ) 1)
    (hf : ¬ (|h| ≤ gap t r p/2 ∧ |k| ≤ gap r t (1-p)/2)) :
    L p ≤ 2*((|h|+|k|)*envelope t r p) := by
  have hx := (gap_inside (pos ht) (pos hr) hp).1
  have hy := (gap_inside (pos hr) (pos ht)
    (show 1-p ∈ Ioo (0:ℝ) 1 from ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩)).1
  have ha : 1 ≤ 2*((|h|+|k|)*(1+(gap t r p)⁻¹+(gap r t (1-p))⁻¹)) := by
    have h₁ := mul_nonneg (add_nonneg (abs_nonneg h) (abs_nonneg k)) (inv_pos.mpr hx).le
    have h₂ := mul_nonneg (add_nonneg (abs_nonneg h) (abs_nonneg k)) (inv_pos.mpr hy).le
    by_cases hh : |h| ≤ gap t r p/2
    · have hu : 1 ≤ 2*(|h|+|k|)*(gap r t (1-p))⁻¹ := by
        rw [← div_eq_mul_inv,le_div_iff₀ hy]
        linarith [lt_of_not_ge (fun hk ↦ hf ⟨hh,hk⟩),abs_nonneg h]
      linarith only [hu,h₁,abs_nonneg h,abs_nonneg k]
    have hu : 1 ≤ 2*(|h|+|k|)*(gap t r p)⁻¹ := by
      rw [← div_eq_mul_inv,le_div_iff₀ hx]
      linarith [abs_nonneg k]
    linarith only [hu,h₂,abs_nonneg h,abs_nonneg k]
  unfold envelope
  linarith only [mul_le_mul_of_nonneg_left ha (L_pos p).le]

theorem clearance (ht : t ∈ Range) (hr : r ∈ Range) {q : Chart} (ha : q.2.1 ∈ ShapeRange) (hb : q.2.2 ∈ ShapeRange)
    (hm : spanUnits t r q ≤ 6) (p : ℝ)
    (hh : 0 < gap t r (inside p)+q.1.1) (hk : 0 < gap r t (1-inside p)+q.1.2) :
    ‖vec (fittedScore t r q p) - vec (fittedScore t r ((0,0),q.2) p)‖ ≤
      150000000*(|q.1.1|+|q.1.2|)*envelope t r (inside p) +
      126*(loss (gap t r (inside p)) q.1.1 + loss (gap r t (1-inside p)) q.1.2) := by
  let u := inside p
  let x := gap t r u
  let y := gap r t (1-u)
  let h := q.1.1
  let k := q.1.2
  have hp := inside_mem p
  have hp' : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  have hx : 0 < x := (gap_inside (pos ht) (pos hr) hp).1
  have hy : 0 < y := (gap_inside (pos hr) (pos ht) hp').1
  have he := complementary_gap (wide ht) (wide hr) u
  have he' : spanUnits t r q = x+h+t/r*(y+k) := by
    rw [spanUnits,he]; unfold x y h k; ring
  have hl : 1+t/r ≤ 6 := by
    have hu : t/r ≤ 2 := (div_le_iff₀ (pos hr)).mpr (by linarith [ht.2,hr.1])
    linarith
  have hz : 0 ≤ loss x h + loss y k := by
    linarith only [loss_lower hx hh,loss_lower hy hk,sq_nonneg (h/(x+|h|)),sq_nonneg (k/(y+|k|))]
  have hd : 0 ≤ (|h|+|k|)*envelope t r u := by
    unfold envelope
    have := L_pos u
    change 0 ≤ (|h|+|k|)*(L u*(1+x⁻¹+y⁻¹))
    positivity
  unfold fittedScore distance
  rw [show spanUnits t r ((0,0),q.2) = 1+t/r by simp [spanUnits],add_zero]
  change ‖vec (score q.2.1 q.2.2 (trialProb (spanUnits t r q) (x+h) q.2.1 q.2.2)) -
    vec (score q.2.1 q.2.2 (trialProb (1+t/r) x q.2.1 q.2.2))‖ ≤
    150000000*(|h|+|k|)*envelope t r u + 126*(loss x h + loss y k)
  by_cases hf : |h| ≤ x/2 ∧ |k| ≤ y/2
  · have hi := motion (wide ht) (wide hr) ha hb hx hy he hl hh hk he' hm
    have hu := (envelope_bound ht hr hp hf.1 hf.2).2.2
    rw [mul_assoc (2904000*_)] at hi
    apply hi.trans
    have ht := mul_le_mul_of_nonneg_left hu (by positivity : 0 ≤ 2904000*(|h|+|k|))
    unfold x y u h k at *
    linarith only [ht,hd,hz]
  apply (norm_sub_le _ _).trans
  have hu := crude ht hr ha hb hh hk he' hm
  have hv := crude ht hr ha hb hx hy he hl
  have hf' := far ht hr hp hf
  have hw : |h| * x⁻¹ + |k| * y⁻¹ ≤ (|h|+|k|)*envelope t r u := by
    have ht : 1 ≤ L u := by unfold L; linarith [abs_nonneg (log u),abs_nonneg (log (1-u))]
    have H := mul_le_mul_of_nonneg_right ht (by positivity : 0 ≤ 1+x⁻¹+y⁻¹)
    unfold envelope
    change _ ≤ (|h|+|k|)*(L u*(1+x⁻¹+y⁻¹))
    apply le_trans _ (mul_le_mul_of_nonneg_left H (by positivity))
    linarith only [abs_nonneg h,abs_nonneg k,mul_nonneg (abs_nonneg h) (inv_pos.mpr hy).le,
      mul_nonneg (abs_nonneg k) (inv_pos.mpr hx).le]
  have h₁ := shifted_log ht hr hp hh
  have h₂ := shifted_log hr ht hp' hk
  have h₃ := log_le_log hp.1 (gap_power_sandwich (wide ht) (wide hr) hp).1
  have h₄ := log_le_log hp'.1 (gap_power_sandwich (wide hr) (wide ht) hp').1
  unfold L at hf'
  unfold x y u h k at *
  linarith only [hu,hv,hf',hw,h₁,h₂,h₃,h₄,neg_le_abs (log (inside p)),
    neg_le_abs (log (1-inside p)),abs_nonneg (log (inside p)),abs_nonneg (log (1-inside p)),hd]

end Asymptotics.FKMLTransition
