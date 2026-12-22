module

public import UnivariateML.Family.AsymmetricLogisticPublic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exponential reduction and saturation for asymmetric logistic scores

A moderate argument uses a binary shift and a Taylor witness for the
reduced exponential. Beyond ±2048 log 2, monotonicity and the exact
responses at these endpoints enclose the response with only bounded
rational arithmetic.

## Deviations
The result checks one response given an interval for its argument and
a verified log 2 enclosure. The finite shift range and Taylor order
are sufficient tests. Saturation bounds do not assert exact equality
with either limiting response.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Tail

open Real Generic.RationalExp Public

structure Witness where
  e : ℤ
  w : Box

/-- Use the stronger cutoff for extreme shape ratios when the argument
permits it. Keep the original bound for shorter saturated tails. -/
def cutoff (t : Box) : ℤ :=
  if 2304 * logTwoBox.hi ≤ t.lo ∨ t.hi ≤ -2304 * logTwoBox.hi then 2304 else 2048

/-- The two reserved shifts use the zero box. Otherwise the exponent
is a binary shift and the box encloses the reduced exponential. -/
def Valid (t : Box) (v : Witness) : Prop :=
  if v.e = 4097 then
    v.w.lo = 0 ∧ v.w.hi = 0 ∧ (cutoff t : ℚ) * logTwoBox.hi ≤ t.lo
  else if v.e = -4097 then
    v.w.lo = 0 ∧ v.w.hi = 0 ∧ t.hi ≤ -(cutoff t : ℚ) * logTwoBox.hi
  else
    -4096 ≤ v.e ∧ v.e ≤ 4096 ∧ 0 < v.w.lo ∧ v.w.lo ≤ v.w.hi ∧
      PowerCheck 2 48 1 (reduced t v.e) v.w

instance (t : Box) (v : Witness) : Decidable (Valid t v) := by
  unfold Valid
  split_ifs <;> infer_instance

def endpoint (A B : ℚ) (e : ℤ) := A - (A + B) / (1 + 2 ^ e)

def resp (A B : ℚ) (t : Box) (v : Witness) : Box :=
  if v.e = 4097 then ⟨endpoint A B (cutoff t), A⟩
  else if v.e = -4097 then ⟨-B, endpoint A B (-(cutoff t))⟩
  else Check.resp A B (restore v.w v.e)

private theorem cast_endpoint (A B : ℚ) (e : ℤ) :
    (endpoint A B e : ℝ) = psi A B (e * log 2) := by
  unfold endpoint psi
  push_cast
  rw [← log_zpow, exp_log (by positivity)]

private theorem restore_pos {w : Box} (e : ℤ) (hw : 0 < w.lo)
    (ord : w.lo ≤ w.hi) : 0 < (restore w e).lo := by
  have hu : 0 < w.hi := hw.trans_le ord
  unfold restore Logistic.Bounds.product Logistic.Check.pointBox
  simp only [lt_min_iff]
  exact ⟨⟨by positivity, by positivity⟩, ⟨by positivity, by positivity⟩⟩

theorem resp_has {A B : ℚ} {t : Box} {v : Witness} {x : ℝ}
    (ha : 0 < A) (hb : 0 < B) (h2 : DirectLog 6 48 2 logTwoBox)
    (hv : Valid t v) (ht : t.Has x) : (resp A B t v).Has (psi A B x) := by
  have a : (0 : ℝ) < A := Rat.cast_pos.mpr ha
  have b : (0 : ℝ) < B := Rat.cast_pos.mpr hb
  have mono := (psi_strict a b).monotone
  have log2 : logTwoBox.Has (log 2) := by
    simpa using direct_correct (by norm_num : (0 : ℚ) < 2) h2
  have posCut : 0 ≤ (cutoff t : ℝ) := by unfold cutoff; split <;> norm_num
  have bound := mul_le_mul_of_nonneg_left log2.2 posCut
  unfold Valid at hv
  unfold resp
  split_ifs at hv ⊢
  · have cut := (Rat.cast_le (K := ℝ)).mpr hv.2.2
    push_cast at cut
    refine ⟨?_, sub_le_self _ (by positivity)⟩
    rw [cast_endpoint]
    apply mono
    exact bound.trans (cut.trans ht.1)
  · have cut := (Rat.cast_le (K := ℝ)).mpr hv.2.2
    push_cast at cut
    constructor
    · rw [Rat.cast_neg, psi_eq, le_div_iff₀ (by positivity)]
      nlinarith [mul_pos (add_pos a b) (exp_pos x)]
    · rw [cast_endpoint]
      apply mono
      push_cast
      linarith [ht.2]
  · obtain ⟨_, _, pos, ord, power⟩ := hv
    apply Check.resp_has ha hb (restore_pos v.e pos ord)
    exact restored (exp_pos x) (by rwa [log_exp]) h2 power

end UnivariateML.AsymmetricLogistic.Tail
