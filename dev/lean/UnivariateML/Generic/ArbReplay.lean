module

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
    x ≤ -1024 ∧ e.value.lo ≤ 0 ∧ (2^1024 : ℚ)⁻¹ ≤ e.value.hi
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
  · obtain ⟨hx,hl,hu⟩ := h
    refine ⟨(Rat.cast_nonpos.mpr hl).trans (exp_pos _).le,?_⟩
    have two : (2 : ℝ) ≤ exp 1 := by linarith [add_one_le_exp (1 : ℝ)]
    calc
      exp x ≤ exp (-(↑(1024 : ℕ) * 1 : ℝ)) := exp_le_exp.mpr (by norm_num; exact_mod_cast hx)
      _ = ((exp 1)^1024)⁻¹ := by rw [exp_neg,exp_nat_mul]
      _ ≤ ((2 : ℝ)^1024)⁻¹ := by gcongr
      _ ≤ e.value.hi := by simpa using (Rat.cast_le (K := ℝ)).mpr hu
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
