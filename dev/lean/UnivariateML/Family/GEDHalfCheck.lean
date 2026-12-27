module

public import UnivariateML.Family.GEDKnotCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape one half GED in public standard deviation coordinates

The Gamma ratio is 120. Rational bounds on each square root of an absolute
residual suffice to compare the squared optimum to squared scale cuts.
For a reflected pair of winning locations the same scale serves both.

## Deviations

The checker takes exact rational data and locations. Positive scale cuts
require strict comparisons. A tie at a cut can cause rejection.
-/

@[expose] public section
namespace UnivariateML.GEDHalfCheck
open Set Real Generic.RationalExp Generic.ArbReplay Ged GEDKnotCheck

variable {n : ℕ} {x : Fin n → ℚ} {a b u : ℚ} {z : Fin n → Box} {out : Option ℕ}
  {r : Fin n → Fin n} {e : Evidence n}

def Root (d : ℚ) (v : Box) :=
  0 ≤ v.lo ∧ 0 ≤ v.hi ∧ v.lo ^ 2 ≤ d ∧ d ≤ v.hi ^ 2

instance {d : ℚ} {v : Box} : Decidable (Root d v) := by unfold Root; infer_instance

private theorem root_has {d : ℚ} {v : Box} (h : Root d v) : v.Has (√(d : ℝ)) := by
  obtain ⟨_,hu,lo,hi⟩ := h
  have hd : (0 : ℝ) ≤ d := Rat.cast_nonneg.mpr ((sq_nonneg _).trans lo)
  constructor
  · apply le_of_sq_le_sq _ (sqrt_nonneg _)
    rw [sq_sqrt hd]
    exact_mod_cast lo
  · apply le_of_sq_le_sq _ (Rat.cast_nonneg.mpr hu)
    rw [sq_sqrt hd]
    exact_mod_cast hi

private theorem square (y : Fin n → ℝ) (m : ℝ) :
    bestScale (1/2) y m ^ 2 = 120 * ((1/2) * residualSum (1/2) y m / n) ^ 4 := by
  have g : sdFactor (1/2) ^ 2 = 120 := by
    norm_num [sdFactor,Nat.factorial]
  rw [bestScale,mul_pow,g,show ((1/2 : ℝ)⁻¹) = 2 by norm_num,rpow_two,← pow_mul]

def bound (v : Fin n → ℚ) := 120 * ((1/2) * (∑ i, v i) / n) ^ 4

private theorem encloses (hz : ∀ i, Root |x i - a| (z i)) :
    (⟨bound (fun i ↦ (z i).lo),bound (fun i ↦ (z i).hi)⟩ : Box).Has
      (bestScale (1/2) (data x) a ^ 2) := by
  have h (i) := root_has (hz i)
  simp only [Box.Has,mem_Icc,Rat.cast_abs,Rat.cast_sub,sqrt_eq_rpow] at h
  have low : (0 : ℝ) ≤ ∑ i, ((z i).lo : ℝ) :=
    Finset.sum_nonneg fun i _ ↦ Rat.cast_nonneg.mpr (hz i).1
  have lo : ∑ i, ((z i).lo : ℝ) ≤ residualSum (1/2) (data x) a :=
    Finset.sum_le_sum fun i _ ↦ (h i).1
  have hi : residualSum (1/2) (data x) a ≤ ∑ i, ((z i).hi : ℝ) :=
    Finset.sum_le_sum fun i _ ↦ (h i).2
  have mid := low.trans lo
  simp only [Box.Has,mem_Icc,bound,Rat.cast_mul,Rat.cast_ofNat,Rat.cast_div,Rat.cast_one,
    Rat.cast_pow,Rat.cast_sum,Rat.cast_natCast,square]
  constructor <;> gcongr

def Scale (x : Fin n → ℚ) (a : ℚ) (z : Fin n → Box) (out : Option ℕ) :=
  0 < n ∧ (∃ i, x i ≠ a) ∧ (∀ i, Root |x i - a| (z i)) ∧
    Cuts (fun q ↦ ⟨bound (fun i ↦ (z i).lo) - q^2,bound (fun i ↦ (z i).hi) - q^2⟩) out

instance : Decidable (Scale x a z out) := by unfold Scale; infer_instance

theorem Scale.correct (ok : Scale x a z out) :
    Result out (bestScale (1/2) (data x) a) ∧
    ∀ t > 0, IsMaxOn (fun s ↦ logLik (1/2) (data x) (a,s)) (Ioi 0) t ↔
      t = bestScale (1/2) (data x) a := by
  obtain ⟨hn,⟨i,hi⟩,hz,cut⟩ := ok
  obtain ⟨pos,opt⟩ := heldLocation (show (0:ℝ) < 1/2 by norm_num) hn
    (show ∃ i, data x i ≠ (a : ℝ) from ⟨i,by simpa [data] using hi⟩)
  refine ⟨cut.sound pos.le (S := fun q ↦ bestScale (1/2) (data x) a ^ 2 - q^2) ?_ ?_,opt⟩
  · intro q _
    have h := encloses hz
    simp only [Box.Has,mem_Icc,Rat.cast_sub,Rat.cast_pow]
    exact ⟨sub_le_sub h.1 le_rfl,sub_le_sub h.2 le_rfl⟩
  · intro q hq
    constructor <;> intro h <;> nlinarith

def Joint (x : Fin n → ℚ) (a b u : ℚ) (r : Fin n → Fin n) (e : Evidence n)
    (z : Fin n → Box) (out : Option ℕ) :=
  Accept x (1/2) 1 a b u r e ∧ Scale x a z out

instance : Decidable (Joint x a b u r e z out) := by unfold Joint; infer_instance

theorem Joint.correct (ok : Joint x a b u r e z out) :
    Result out (bestScale (1/2) (data x) a) ∧
    ∀ q, q ∈ jointMaximizers (1/2) (data x) ↔
      (q.1 = a ∨ q.1 = b) ∧ q.2 = bestScale (1/2) (data x) a := by
  obtain ⟨knots,sc⟩ := ok
  refine ⟨sc.correct.1,?_⟩
  obtain ⟨i,hi⟩ := sc.2.1
  obtain ⟨j,hj,_⟩ := knots.2.2.2.2.2.2.2.2.1
  have nc : LocationScale.Nonconstant (data x) :=
    ⟨i,j,by simpa [data,hj] using hi⟩
  intro q
  have classify := knots.joint nc q
  simp only [Rat.cast_div,Rat.cast_one,Rat.cast_ofNat] at classify
  rw [classify]
  apply and_congr_right
  rintro (ha|hb)
  · rw [ha]
  · have h := Reflection.eq_loss knots.2.2.2.2.2.2.2.1 (1/2)
    rw [hb]
    simp only [bestScale,h]

end UnivariateML.GEDHalfCheck
