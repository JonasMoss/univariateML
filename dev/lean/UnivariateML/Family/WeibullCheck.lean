module

public import UnivariateML.Family.WeibullRounding
public import UnivariateML.Generic.RationalExp
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rational witness checker for both Weibull coefficients

## Deviations
This checks a proposed pair on positive nonconstant rational data.
Strict interior cuts suffice. Rejection is inconclusive, including
insufficient precision and unsupported exponential arguments.
-/

@[expose] public section

namespace UnivariateML.Weibull.Check

open Real Set Generic.RationalExp Generic.Binary64

variable {n m d : ℕ}

def data (x : Fin n → ℚ) := fun i ↦ (x i : ℝ)

def total (w : Fin n → Box) : Box :=
  ⟨∑ i, (w i).lo, ∑ i, (w i).hi⟩

private theorem total_has {w : Fin n → Box} {y : Fin n → ℝ}
    (h : ∀ i, (w i).Has (y i)) : (total w).Has (∑ i, y i) := by
  simp only [Box.Has, total, Rat.cast_sum]
  exact ⟨Finset.sum_le_sum fun i _ ↦ (h i).1, Finset.sum_le_sum fun i _ ↦ (h i).2⟩

def term (w t : Box) : Box :=
  ⟨min (w.lo * t.lo) (w.hi * t.lo), max (w.lo * t.hi) (w.hi * t.hi)⟩

private theorem term_has {w t : Box} {u v : ℝ} (hu : w.Has u) (hv : t.Has v)
    (hp : 0 ≤ u) : (term w t).Has (u * v) := by
  unfold Box.Has term
  push_cast
  constructor
  · apply le_trans _ (mul_le_mul_of_nonneg_left hv.1 hp)
    rcases le_total 0 (t.lo : ℝ) with h | h
    · exact min_le_of_left_le (mul_le_mul_of_nonneg_right hu.1 h)
    · exact min_le_of_right_le (mul_le_mul_of_nonpos_right hu.2 h)
  · apply le_trans (mul_le_mul_of_nonneg_left hv.2 hp)
    rcases le_total 0 (t.hi : ℝ) with h | h
    · exact le_max_of_le_right (mul_le_mul_of_nonneg_right hu.2 h)
    · exact le_max_of_le_left (mul_le_mul_of_nonpos_right hu.1 h)

/-- Sign of the score after multiplying by the positive weight sum. -/
def residual (k : ℚ) (z w : Fin n → Box) : Box :=
  let s := total z
  total fun i ↦ term (w i)
    ⟨k⁻¹ + s.lo / n - (z i).hi, k⁻¹ + s.hi / n - (z i).lo⟩

private theorem residual_has {k : ℚ} {z w : Fin n → Box} {y : Fin n → ℝ}
    (hz : ∀ i, (z i).Has (logSample y i))
    (hw : ∀ i, (w i).Has (exp (k * logSample y i))) (hn : 0 < n) :
    (residual k z w).Has (weightSum (logSample y) k * score y k) := by
  have ht := total_has hz
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  have hW : 0 < weightSum (logSample y) k :=
    Finset.sum_pos (fun _ _ ↦ exp_pos _) (Finset.univ_nonempty_iff.mpr
      ⟨⟨0, hn⟩⟩)
  rw [score, weightedMean, mul_sub, mul_div_cancel₀ _ hW.ne', weightSum, Finset.sum_mul,
    ← Finset.sum_sub_distrib]
  simp_rw [← mul_sub]
  apply total_has
  intro i
  apply term_has (hw i) _ (exp_pos _).le
  simp only [Box.Has, avg]
  push_cast
  exact ⟨sub_le_sub (add_le_add_right (div_le_div_of_nonneg_right ht.1 hN.le) _) (hz i).2,
    sub_le_sub (add_le_add_right (div_le_div_of_nonneg_right ht.2 hN.le) _) (hz i).1⟩


structure Probe (n : ℕ) where
  k : ℚ
  w : Fin n → Box
  cutLog : Box
  cutPower : Box

def Probe.Valid (p : Probe n) (m d : ℕ) (z : Fin n → Box) (c : ℚ) :=
  0 < p.k ∧ 0 < c ∧ LogCheck m d c p.cutLog ∧ PowerCheck m d p.k p.cutLog p.cutPower ∧
    ∀ i, PowerCheck m d p.k (z i) (p.w i)

instance (p : Probe n) (m d : ℕ) (z : Fin n → Box) (c : ℚ) :
    Decidable (p.Valid m d z c) := by
  unfold Probe.Valid
  infer_instance

private theorem probe_has {p : Probe n} {z : Fin n → Box} {c : ℚ} {y : Fin n → ℝ}
    (hn : 0 < n) (hy : ∀ i, 0 < y i) (hz : ∀ i, (z i).Has (logSample y i))
    (h : p.Valid m d z c) :
    (residual p.k z p.w).Has (weightSum (logSample y) p.k * score y p.k) ∧
    0 < weightSum (logSample y) p.k ∧
    (total p.w).Has ((scale y p.k) ^ (p.k : ℝ) * n) ∧
    p.cutPower.Has ((c : ℝ) ^ (p.k : ℝ)) := by
  obtain ⟨hk, hc, hl, hp, hw⟩ := h
  have hs := fun i ↦ power_correct hk (hz i) (hw i)
  refine ⟨residual_has hz hs hn, Finset.sum_pos (fun _ _ ↦ exp_pos _)
    (Finset.univ_nonempty_iff.mpr ⟨⟨0, hn⟩⟩), ?_, ?_⟩
  · rw [(heldShape hn hy (show (0 : ℝ) < p.k by exact_mod_cast hk)).2.1, avg,
      div_mul_cancel₀ _ (Nat.cast_ne_zero.mpr hn.ne')]
    apply total_has
    intro i
    rw [Real.rpow_def_of_pos (hy i), mul_comm]
    exact hs i
  · rw [Real.rpow_def_of_pos (by exact_mod_cast hc : (0 : ℝ) < c), mul_comm]
    exact power_correct hk (log_correct hc hl) hp

def lowerCut (w : ℕ) : ℚ := (left w : ℚ) * (2 ^ 1075 : ℚ)⁻¹
def upperCut (w : ℕ) : ℚ := (right w : ℚ) * (2 ^ 1075 : ℚ)⁻¹

private theorem interior {w : ℕ} {t : ℝ} (hl : (lowerCut w : ℝ) < t)
    (hu : t < (upperCut w : ℝ)) :
    t ∈ Generic.Rounding.cell (left w * unit) (right w * unit)
      (mag w % 2 = 0) (ownsRight w) := by
  unfold lowerCut at hl
  unfold upperCut at hu
  push_cast at hl hu
  exact ⟨Or.inl hl, Or.inl hu⟩

def Accept (m d : ℕ) (x : Fin n → ℚ) (z : Fin n → Box) (a b : Probe n) (w v : ℕ) :=
  0 < n ∧ (∀ i, 0 < x i) ∧ (∃ i j, x i ≠ x j) ∧
  (∀ i, LogCheck m d (x i) (z i)) ∧ finite w ∧ finite v ∧
  lowerCut w < a.k ∧ b.k < upperCut w ∧
  a.Valid m d z (lowerCut v) ∧ b.Valid m d z (upperCut v) ∧
  0 ≤ (residual a.k z a.w).lo ∧ (residual b.k z b.w).hi ≤ 0 ∧
  a.cutPower.hi * n < (total a.w).lo ∧ (total b.w).hi < b.cutPower.lo * n

instance (m d : ℕ) (x : Fin n → ℚ) (z : Fin n → Box) (a b : Probe n) (w v : ℕ) :
    Decidable (Accept m d x z a b w v) := by
  unfold Accept finite
  infer_instance


/-- Successful rational checks certify both binary64 words unconditionally. -/
theorem accept_correct {x : Fin n → ℚ} {z : Fin n → Box} {a b : Probe n} {w v : ℕ}
    (h : Accept m d x z a b w v) :
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (fun q ↦ logLik (data x) q.1 q.2) domain p) ∧
      rounds p.1 w ∧ rounds p.2 v := by
  obtain ⟨hn, hx, ⟨i, j, hij⟩, hz, hw, hv, hka, hkb, ha, hb, ra, rb, sa, sb⟩ := h
  have hy : ∀ i, 0 < data x i := fun i ↦ Rat.cast_pos.mpr (hx i)
  have ne : ∃ i j, data x i ≠ data x j := ⟨i, j, by unfold data; exact_mod_cast hij⟩
  have logs : ∀ i, (z i).Has (logSample (data x) i) := fun i ↦ log_correct (hx i) (hz i)
  obtain ⟨fa, pa, wa, ca⟩ := probe_has hn hy logs ha
  obtain ⟨fb, pb, wb, cb⟩ := probe_has hn hy logs hb
  have ka : 0 < (a.k : ℝ) := Rat.cast_pos.mpr ha.1
  have kb : 0 < (b.k : ℝ) := Rat.cast_pos.mpr hb.1
  apply joint_certificate hn hy ne ka kb _ _ hw hv
  · intro t ht
    exact interior ((Rat.cast_lt.mpr hka).trans_le ht.1) (ht.2.trans_lt (Rat.cast_lt.mpr hkb))
  · intro t ht
    have hN : (0 : ℝ) < n := by exact_mod_cast hn
    apply interior
    · apply lt_of_lt_of_le _ ht.1
      apply (Real.rpow_lt_rpow_iff (Rat.cast_pos.mpr ha.2.1).le (heldShape hn hy ka).1.le ka).mp
      apply lt_of_mul_lt_mul_right _ hN.le
      exact lt_of_le_of_lt (mul_le_mul_of_nonneg_right ca.2 hN.le)
        (lt_of_lt_of_le (by exact_mod_cast sa) wa.1)
    · apply lt_of_le_of_lt ht.2
      apply (Real.rpow_lt_rpow_iff (heldShape hn hy kb).1.le (Rat.cast_pos.mpr hb.2.1).le kb).mp
      apply lt_of_mul_lt_mul_right _ hN.le
      exact lt_of_le_of_lt wb.2 (lt_of_lt_of_le (by exact_mod_cast sb)
        (mul_le_mul_of_nonneg_right cb.1 hN.le))
  · exact nonneg_of_mul_nonneg_right ((Rat.cast_nonneg.mpr ra).trans fa.1) pa
  · exact nonpos_of_mul_nonpos_right (fb.2.trans (Rat.cast_nonpos.mpr rb)) pb

def rational (w : ℕ) : ℚ := (coord w : ℚ) * (2 * (2 ^ 1075 : ℚ)⁻¹)

def check (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (a b : Probe n) (w v : ℕ) : Bool :=
  decide ((∀ i, xs i < 2 ^ 64 ∧ mag (xs i) < stop) ∧
    Accept m d (rational ∘ xs) z a b w v)

theorem check_correct {xs : Fin n → ℕ} {z : Fin n → Box} {a b : Probe n} {w v : ℕ}
    (h : check m d xs z a b w v = true) :
    (∀ i, finite (xs i) ∧ 0 < decode (xs i)) ∧
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (fun q ↦ logLik (decode ∘ xs) q.1 q.2) domain p) ∧
      rounds p.1 w ∧ rounds p.2 v := by
  obtain ⟨hf, hc⟩ := of_decide_eq_true h
  have eq : data (rational ∘ xs) = decode ∘ xs := by
    funext i
    simp only [data, Function.comp_apply, rational, decode, unit]
    push_cast
    rfl
  refine ⟨fun i ↦ ⟨hf i, ?_⟩, eq ▸ accept_correct hc⟩
  change 0 < (decode ∘ xs) i
  rw [← eq]
  exact Rat.cast_pos.mpr (hc.2.1 i)

end UnivariateML.Weibull.Check
