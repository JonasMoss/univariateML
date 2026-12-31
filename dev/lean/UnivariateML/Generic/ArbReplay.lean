module

public import Mathlib.Analysis.SpecialFunctions.Pow.Real
public import UnivariateML.Generic.RationalExp
public import UnivariateML.Generic.Binary64Search
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Checking exponential balls and nonnegative binary64 results

Arb proposes rational endpoints. An independent Taylor bound validates
the reduced exponential, then exact powers validate the final interval.

## Deviations

Only strict score comparisons at positive cuts are used. Exact midpoint
ties need a separate equality proof. The checker assumes exact rational
input conversion. No correctness assumption about Arb is required.
-/

@[expose] public section
namespace UnivariateML.Generic.ArbReplay
open RationalExp Binary64 Real

structure ExpBall where
  pieces : ℕ
  terms : ℕ
  base : Box
  value : Box

def ExpBall.Valid (e : ExpBall) (x : ℚ) :=
  if e.pieces = 0 then
    let k : ℕ := if e.terms = 4096 then 4096 else 1024
    x ≤ -(k : ℚ) ∧ e.value.lo ≤ 0 ∧ (2^k : ℚ)⁻¹ ≤ e.value.hi
  else
    let y := x / e.pieces
    let z := bounds 1 e.terms y
    Covers 1 e.terms y ∧ 0 ≤ e.base.lo ∧ e.base.lo ≤ z.lo ∧ z.hi ≤ e.base.hi ∧
      e.value.lo ≤ e.base.lo ^ e.pieces ∧ e.base.hi ^ e.pieces ≤ e.value.hi

instance (e : ExpBall) (x : ℚ) : Decidable (e.Valid x) := by
  unfold ExpBall.Valid
  split <;> infer_instance

theorem ExpBall.sound {e : ExpBall} {x : ℚ} (h : e.Valid x) :
    e.value.Has (exp x) := by
  unfold ExpBall.Valid at h
  split at h
  · let k : ℕ := if e.terms = 4096 then 4096 else 1024
    obtain ⟨hx,hl,hu⟩ := h
    change x ≤ -(k : ℚ) at hx
    change ((2 : ℚ)^k)⁻¹ ≤ e.value.hi at hu
    refine ⟨(Rat.cast_nonpos.mpr hl).trans (exp_pos _).le,?_⟩
    have two : (2 : ℝ) ≤ exp 1 := by linarith [add_one_le_exp (1 : ℝ)]
    calc
      exp x ≤ exp (-(↑k * 1 : ℝ)) := exp_le_exp.mpr (by
        rw [mul_one]
        simpa only [Rat.cast_neg,Rat.cast_natCast] using (Rat.cast_le (K := ℝ)).mpr hx)
      _ = ((exp 1)^k)⁻¹ := by rw [exp_neg,exp_nat_mul]
      _ ≤ ((2 : ℝ)^k)⁻¹ := by gcongr
      _ ≤ e.value.hi := by
        simpa only [Rat.cast_inv,Rat.cast_pow,Rat.cast_ofNat] using (Rat.cast_le (K := ℝ)).mpr hu
  · rename_i hm
    obtain ⟨hc,hp,hl,hu,lo,hi⟩ := h
    have bound := bounds_correct hc
    have lower : (e.base.lo : ℝ) ≤ exp ((x / e.pieces : ℚ) : ℝ) :=
      (Rat.cast_le.mpr hl).trans bound.1
    have upper := bound.2.trans (Rat.cast_le.mpr hu)
    have eq : exp x = exp ((x / e.pieces : ℚ) : ℝ) ^ e.pieces := by
      rw [← exp_nat_mul,Rat.cast_div,Rat.cast_natCast,mul_div_cancel₀ _ (by exact_mod_cast hm)]
    rw [eq]
    exact ⟨(by exact_mod_cast lo : (e.value.lo : ℝ) ≤ (e.base.lo : ℝ)^e.pieces).trans
      (pow_le_pow_left₀ (Rat.cast_nonneg.mpr hp) lower _),
      (pow_le_pow_left₀ (exp_pos _).le upper _).trans (by exact_mod_cast hi)⟩

/-- Exponentiate the proposed endpoints to certify a logarithm. -/
structure LogBall where
  value : Box
  low : ExpBall
  high : ExpBall

def LogBall.Valid (l : LogBall) (x : ℚ) :=
  0 < x ∧ l.low.Valid l.value.lo ∧ l.high.Valid l.value.hi ∧
  l.low.value.hi ≤ x ∧ x ≤ l.high.value.lo

instance (l : LogBall) (x : ℚ) : Decidable (l.Valid x) := by
  unfold LogBall.Valid
  infer_instance

theorem LogBall.sound {l : LogBall} {x : ℚ} (ok : l.Valid x) :
    l.value.Has (log x) := by
  obtain ⟨hx,a,b,h,k⟩ := ok
  have pos : (0 : ℝ) < x := Rat.cast_pos.mpr hx
  exact ⟨(le_log_iff_exp_le pos).mpr ((ExpBall.sound a).2.trans (Rat.cast_le.mpr h)),
    (log_le_iff_le_exp pos).mpr ((Rat.cast_le.mpr k).trans (ExpBall.sound b).1)⟩

/-- Positive base and any rational exponent, including negative exponents. -/
structure PowerBall where
  logarithm : LogBall
  low : ExpBall
  high : ExpBall

def PowerBall.value (p : PowerBall) : Box := ⟨p.low.value.lo,p.high.value.hi⟩

def PowerBall.Valid (p : PowerBall) (x y : ℚ) :=
  let l := p.logarithm.value
  p.logarithm.Valid x ∧ p.low.Valid (min (l.lo*y) (l.hi*y)) ∧
    p.high.Valid (max (l.lo*y) (l.hi*y))

instance (p : PowerBall) (x y : ℚ) : Decidable (p.Valid x y) := by
  unfold PowerBall.Valid
  infer_instance

theorem PowerBall.sound {p : PowerBall} {x y : ℚ} (ok : p.Valid x y) :
    p.value.Has ((x : ℝ) ^ (y : ℝ)) := by
  obtain ⟨l,a,b⟩ := ok
  have h := LogBall.sound l
  have low := (ExpBall.sound a).1
  have high := (ExpBall.sound b).2
  simp only [Rat.cast_min,Rat.cast_max,Rat.cast_mul] at low high
  rw [rpow_def_of_pos (Rat.cast_pos.mpr l.1)]
  refine ⟨low.trans (exp_le_exp.mpr ?_), (exp_le_exp.mpr ?_).trans high⟩
  · rcases le_total (0 : ℝ) y with pos|neg
    · exact min_le_of_left_le (mul_le_mul_of_nonneg_right h.1 pos)
    · exact min_le_of_right_le (mul_le_mul_of_nonpos_right h.2 neg)
  · rcases le_total (0 : ℝ) y with pos|neg
    · exact le_max_of_le_right (mul_le_mul_of_nonneg_right h.2 pos)
    · exact le_max_of_le_left (mul_le_mul_of_nonpos_right h.1 neg)

def edge (w : ℕ) : ℚ := cut w * (2^1075 : ℚ)⁻¹

def Cuts (score : ℚ → Box) (out : Option ℕ) : Prop :=
  match out with
  | some w => w < stop ∧ (w = 0 ∨ 0 < (score (edge (w-1))).lo) ∧ (score (edge w)).hi < 0
  | none => 0 < (score (edge (stop-1))).lo
instance (score : ℚ → Box) (out : Option ℕ) : Decidable (Cuts score out) := by
  cases out <;> simp only [Cuts] <;> infer_instance

def Result (out : Option ℕ) (t : ℝ) : Prop :=
  match out with
  | some w => rounds t w
  | none => ∀ w, ¬ rounds t w

/-- A family supplies the enclosure proof and the meaning of the score signs. -/
theorem Cuts.sound {score : ℚ → Box} {out : Option ℕ} {t : ℝ}
    (ok : Cuts score out) (ht : 0 ≤ t) {S : ℝ → ℝ}
    (box : ∀ q : ℚ, 0 < q → (score q).Has (S q))
    (sign : ∀ z > (0 : ℝ), (0 < S z → z < t) ∧ (S z < 0 → t < z)) :
    Result out t := by
  have ep (w) : 0 < edge w := by unfold edge cut; positivity
  have eq (w) : (edge w : ℝ) = (cut w : ℝ) * unit := by simp [edge,unit]
  have lo (w) (h : 0 < (score (edge w)).lo) : (cut w : ℝ) * unit < t := by
    rw [← eq]
    exact (sign _ (Rat.cast_pos.mpr (ep w))).1
      ((Rat.cast_pos.mpr h).trans_le (box _ (ep w)).1)
  cases out with
  | none =>
    apply Search.no_rounds_of_overflow
    rw [abs_of_nonneg ht]
    exact (lo _ ok).le
  | some w =>
    obtain ⟨hw,hl,hu⟩ := ok
    have bit : w < 2^63 := hw.trans (by decide)
    have em : mag w = w := Nat.mod_eq_of_lt bit
    refine ⟨⟨bit.trans (by decide),em.symm ▸ hw⟩,iff_of_true bit ht,?_⟩
    rw [em,abs_of_nonneg ht]
    apply cell_nearest unit_pos
    constructor
    · rcases hl with rfl|hl
      · simpa [lower] using ht.lt_or_eq
      · by_cases hz : w = 0
        · subst w; simpa [lower] using ht.lt_or_eq
        exact Or.inl (by rw [lower,ite_eq_right hz]; exact lo _ hl)
    · left
      rw [← eq]
      exact (sign _ (Rat.cast_pos.mpr (ep w))).2
        ((box _ (ep w)).2.trans_lt (Rat.cast_lt_zero.mpr hu))

end UnivariateML.Generic.ArbReplay
