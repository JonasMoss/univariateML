module

public import UnivariateML.Family.WeibullRounding
public import UnivariateML.Generic.RationalExp
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rational witness checker for both Weibull coefficients

Each probe may subtract a rational shift from all log observations and
its log cut before exponentiation. The common positive factor cancels in
both sign tests. Log enclosures and residual differences stay unshifted.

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

private theorem residual_has {k : ℚ} {factor : ℝ} (hf : 0 < factor)
    {z w : Fin n → Box} {y : Fin n → ℝ}
    (hz : ∀ i, (z i).Has (logSample y i))
    (hw : ∀ i, (w i).Has (factor * exp (k * logSample y i))) (hn : 0 < n) :
    (residual k z w).Has (factor * weightSum (logSample y) k * score y k) := by
  have ht := total_has hz
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  have hW : 0 < weightSum (logSample y) k :=
    Finset.sum_pos (fun _ _ ↦ exp_pos _) (Finset.univ_nonempty_iff.mpr
      ⟨⟨0, hn⟩⟩)
  rw [mul_assoc, score, weightedMean, mul_sub, mul_div_cancel₀ _ hW.ne', weightSum, Finset.sum_mul,
    ← Finset.sum_sub_distrib, Finset.mul_sum]
  simp_rw [← mul_sub, ← mul_assoc]
  apply total_has
  intro i
  apply term_has (hw i) _ (mul_pos hf (exp_pos _)).le
  simp only [Box.Has, avg]
  push_cast
  exact ⟨sub_le_sub (add_le_add_right (div_le_div_of_nonneg_right ht.1 hN.le) _) (hz i).2,
    sub_le_sub (add_le_add_right (div_le_div_of_nonneg_right ht.2 hN.le) _) (hz i).1⟩


structure Probe (n : ℕ) where
  k : ℚ
  w : Fin n → Box
  cutLog : Box
  cutPower : Box
  shift : ℚ

def shifted (s : ℚ) (z : Box) : Box := ⟨z.lo - s, z.hi - s⟩

private theorem shifted_power {s k : ℚ} {z w : Box} {v : ℝ} (hk : 0 < k)
    (hz : z.Has v) (hp : PowerCheck m d k (shifted s z) w) :
    w.Has (exp (-(k * (s : ℝ))) * exp (k * v)) := by
  rw [← exp_add, show -(k * (s : ℝ)) + k * v = k * (v - s) by ring]
  apply power_correct hk _ hp
  simp only [Box.Has, shifted, Rat.cast_sub]
  exact ⟨sub_le_sub hz.1 le_rfl, sub_le_sub hz.2 le_rfl⟩

def Probe.Powers (p : Probe n) (m d : ℕ) (z : Fin n → Box) :=
  PowerCheck m d p.k (shifted p.shift p.cutLog) p.cutPower ∧
  ∀ i, PowerCheck m d p.k (shifted p.shift (z i)) (p.w i)

instance (p : Probe n) (m d : ℕ) (z : Fin n → Box) : Decidable (p.Powers m d z) := by
  unfold Probe.Powers
  infer_instance

private theorem probe_has {p : Probe n} {z : Fin n → Box} {c : ℝ} {y : Fin n → ℝ}
    (hn : 0 < n) (hy : ∀ i, 0 < y i) (hz : ∀ i, (z i).Has (logSample y i))
    (hk : 0 < p.k) (hl : p.cutLog.Has c) (h : p.Powers m d z) :
    let factor := exp (-(p.k * (p.shift : ℝ)))
    (residual p.k z p.w).Has (factor * weightSum (logSample y) p.k * score y p.k) ∧
    0 < factor * weightSum (logSample y) p.k ∧
    (total p.w).Has (factor * exp (p.k * log (scale y p.k)) * n) ∧
    p.cutPower.Has (factor * exp (p.k * c)) := by
  have hs := fun i ↦ shifted_power hk (hz i) (h.2 i)
  refine ⟨residual_has (exp_pos _) hz hs hn, mul_pos (exp_pos _) (Finset.sum_pos
    (fun _ _ ↦ exp_pos _) (Finset.univ_nonempty_iff.mpr ⟨⟨0, hn⟩⟩)), ?_,
    shifted_power hk hl h.1⟩
  have he := heldShape hn hy (show (0 : ℝ) < p.k by exact_mod_cast hk)
  rw [mul_assoc, mul_comm (p.k : ℝ) (log _), ← Real.rpow_def_of_pos he.1, he.2.1, avg,
    div_mul_cancel₀ _ (Nat.cast_ne_zero.mpr hn.ne'), Finset.mul_sum]
  apply total_has
  intro i
  rw [Real.rpow_def_of_pos (hy i), mul_comm (log _) (p.k : ℝ)]
  exact hs i

/-- Common tests in shape and log scale. The data and cut transforms
are justified separately for each family. -/
def Bracket (m d : ℕ) (z : Fin n → Box) (a b : Probe n) :=
  0 < a.k ∧ 0 < b.k ∧ a.Powers m d z ∧ b.Powers m d z ∧
  0 ≤ (residual a.k z a.w).lo ∧ (residual b.k z b.w).hi ≤ 0 ∧
  a.cutPower.hi * n < (total a.w).lo ∧ (total b.w).hi < b.cutPower.lo * n

instance (m d : ℕ) (z : Fin n → Box) (a b : Probe n) : Decidable (Bracket m d z a b) := by
  unfold Bracket
  infer_instance

theorem bracket_correct {y : Fin n → ℝ} {z : Fin n → Box} {a b : Probe n} {l u : ℝ}
    (hn : 0 < n) (hy : ∀ i, 0 < y i) (hne : ∃ i j, y i ≠ y j)
    (hz : ∀ i, (z i).Has (logSample y i)) (hl : a.cutLog.Has l)
    (hu : b.cutLog.Has u) (h : Bracket m d z a b) :
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (fun q ↦ logLik y q.1 q.2) domain p) ∧
      p.1 ∈ Icc (a.k : ℝ) (b.k : ℝ) ∧ log p.2 ∈ Ioo l u := by
  obtain ⟨ha, hb, hpa, hpb, ra, rb, sa, sb⟩ := h
  obtain ⟨fa, pa, wa, ca⟩ := probe_has hn hy hz ha hl hpa
  obtain ⟨fb, pb, wb, cb⟩ := probe_has hn hy hz hb hu hpb
  have ka : 0 < (a.k : ℝ) := Rat.cast_pos.mpr ha
  have kb : 0 < (b.k : ℝ) := Rat.cast_pos.mpr hb
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  have la : l < log (scale y a.k) := by
    apply (mul_lt_mul_iff_right₀ ka).mp
    apply exp_lt_exp.mp
    apply (mul_lt_mul_iff_right₀ (exp_pos (-(a.k * (a.shift : ℝ))))).mp
    apply lt_of_mul_lt_mul_right _ hN.le
    exact lt_of_le_of_lt (mul_le_mul_of_nonneg_right ca.2 hN.le)
      (lt_of_lt_of_le (by exact_mod_cast sa) wa.1)
  have ub : log (scale y b.k) < u := by
    apply (mul_lt_mul_iff_right₀ kb).mp
    apply exp_lt_exp.mp
    apply (mul_lt_mul_iff_right₀ (exp_pos (-(b.k * (b.shift : ℝ))))).mp
    apply lt_of_mul_lt_mul_right _ hN.le
    exact lt_of_le_of_lt wb.2 (lt_of_lt_of_le (by exact_mod_cast sb)
      (mul_le_mul_of_nonneg_right cb.1 hN.le))
  obtain ⟨p, hp, unique⟩ := jointMLE hn hy hne
  obtain ⟨zero, eq⟩ := at_maximum hn hy hp
  have hk := Generic.Rounding.bracket (score_strictAnti hn y) ka kb hp.1.1 zero
    (nonneg_of_mul_nonneg_right ((Rat.cast_nonneg.mpr ra).trans fa.1) pa)
    (nonpos_of_mul_nonpos_right (fb.2.trans (Rat.cast_nonpos.mpr rb)) pb)
  refine ⟨p, ⟨hp, hk, ?_⟩, fun q hq ↦ unique q hq.1⟩
  rw [eq]
  have mono := scale_mono hn hy
  exact ⟨la.trans_le (Real.log_le_log (heldShape hn hy ka).1 (mono ka hp.1.1 hk.1)),
    lt_of_le_of_lt (Real.log_le_log (heldShape hn hy hp.1.1).1 (mono hp.1.1 kb hk.2)) ub⟩

def lowerCut (w : ℕ) : ℚ := (left w : ℚ) * (2 ^ 1075 : ℚ)⁻¹
def upperCut (w : ℕ) : ℚ := (right w : ℚ) * (2 ^ 1075 : ℚ)⁻¹

theorem interior {w : ℕ} {t : ℝ} (hl : (lowerCut w : ℝ) < t)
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
  0 < lowerCut v ∧ 0 < upperCut v ∧
  LogCheck m d (lowerCut v) a.cutLog ∧ LogCheck m d (upperCut v) b.cutLog ∧
  Bracket m d z a b

instance (m d : ℕ) (x : Fin n → ℚ) (z : Fin n → Box) (a b : Probe n) (w v : ℕ) :
    Decidable (Accept m d x z a b w v) := by
  unfold Accept finite
  infer_instance


/-- Successful rational checks certify both binary64 words unconditionally. -/
theorem accept_correct {x : Fin n → ℚ} {z : Fin n → Box} {a b : Probe n} {w v : ℕ}
    (h : Accept m d x z a b w v) :
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (fun q ↦ logLik (data x) q.1 q.2) domain p) ∧
      rounds p.1 w ∧ rounds p.2 v := by
  obtain ⟨hn, hx, ⟨i, j, hij⟩, hz, hw, hv, hka, hkb, ha, hb, la, lb, br⟩ := h
  have hy : ∀ i, 0 < data x i := fun i ↦ Rat.cast_pos.mpr (hx i)
  have ne : ∃ i j, data x i ≠ data x j := ⟨i, j, by unfold data; exact_mod_cast hij⟩
  have logs : ∀ i, (z i).Has (logSample (data x) i) := fun i ↦ log_correct (hx i) (hz i)
  obtain ⟨p, ⟨hp, hk, hs⟩, _⟩ := bracket_correct hn hy ne logs
    (log_correct ha la) (log_correct hb lb) br
  obtain ⟨q, _, unique⟩ := jointMLE hn hy ne
  refine ⟨p, ⟨hp, signed_cell hw (interior ((Rat.cast_lt.mpr hka).trans_le hk.1)
    (hk.2.trans_lt (Rat.cast_lt.mpr hkb))), signed_cell hv (interior ?_ ?_)⟩,
    fun r hr ↦ (unique r hr.1).trans (unique p hp).symm⟩
  · exact (Real.log_lt_log_iff (Rat.cast_pos.mpr ha) hp.1.2).mp hs.1
  · exact (Real.log_lt_log_iff hp.1.2 (Rat.cast_pos.mpr hb)).mp hs.2

def rational (w : ℕ) : ℚ := (coord w : ℚ) * (2 * (2 ^ 1075 : ℚ)⁻¹)

theorem cast_rational (w : ℕ) : (rational w : ℝ) = decode w := by
  unfold rational decode unit
  push_cast
  rfl

theorem data_rational (xs : Fin n → ℕ) : data (rational ∘ xs) = decode ∘ xs :=
  funext fun i ↦ cast_rational (xs i)

def check (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (a b : Probe n) (w v : ℕ) : Bool :=
  decide ((∀ i, xs i < 2 ^ 64 ∧ mag (xs i) < stop) ∧
    Accept m d (rational ∘ xs) z a b w v)

theorem check_correct {xs : Fin n → ℕ} {z : Fin n → Box} {a b : Probe n} {w v : ℕ}
    (h : check m d xs z a b w v = true) :
    (∀ i, finite (xs i) ∧ 0 < decode (xs i)) ∧
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (fun q ↦ logLik (decode ∘ xs) q.1 q.2) domain p) ∧
      rounds p.1 w ∧ rounds p.2 v := by
  obtain ⟨hf, hc⟩ := of_decide_eq_true h
  have eq := data_rational xs
  refine ⟨fun i ↦ ⟨hf i, ?_⟩, eq ▸ accept_correct hc⟩
  change 0 < (decode ∘ xs) i
  rw [← eq]
  exact Rat.cast_pos.mpr (hc.2.1 i)

end UnivariateML.Weibull.Check
