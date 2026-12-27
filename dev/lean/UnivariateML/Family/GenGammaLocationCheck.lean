module

public import UnivariateML.Generic.ArbReplay
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Prentice generalized gamma at fixed shape and scale

For t = Q/s ≠ 0, the stationary location is log(mean(x^t))/t.
The likelihood gap reduces to the strict exponential tangent inequality.

## Deviations

The numerical checker covers finite nonzero signed words with strict
cut separation. It excludes the lognormal case and assumes exact input conversion.
-/

@[expose] public section
namespace UnivariateML.GenGammaLocationCheck

open Generic.ArbReplay Generic.Binary64 Real

variable {n : ℕ}

/-- Total log likelihood up to location-independent terms and a positive
factor 1/Q². Here t = Q/s. -/
noncomputable def objective (x : Fin n → ℝ) (t u : ℝ) :=
  ∑ i, (t * (log (x i) - u) - exp (t * (log (x i) - u)))

theorem location {x : Fin n → ℝ} {t : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (ht : t ≠ 0) :
    ∃ m : ℝ, exp (t * m) * n = ∑ i, x i ^ t ∧
      ∀ u : ℝ, u ≠ m → objective x t u < objective x t m := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  let := Fin.pos_iff_nonempty.mp hn
  let M := (∑ i, x i ^ t) / (n : ℝ)
  have hp : 0 < M := div_pos
    (Finset.sum_pos (fun i _ ↦ rpow_pos_of_pos (hx i) t) Finset.univ_nonempty) hn'
  let m := log M / t
  have hs : ∑ i, (x i)^t = (n : ℝ) * exp (t*m) := by
    unfold m
    rw [mul_div_cancel₀ _ ht,exp_log hp]
    exact (mul_div_cancel₀ _ hn'.ne').symm
  have form (u : ℝ) : objective x t u =
      (∑ i, t * log (x i)) - (n : ℝ) * (t*u) - (n : ℝ) * exp (t*m - t*u) := by
    have e (i) : exp (t * (log (x i) - u)) = (x i)^t / exp (t*u) := by
      rw [mul_sub,exp_sub,rpow_def_of_pos (hx i),mul_comm t]
    simp only [objective,e]
    simp only [Finset.sum_sub_distrib,← Finset.sum_div,hs,exp_sub,
      mul_div_assoc,mul_sub,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  refine ⟨m,by rw [hs,mul_comm],?_⟩
  intro u ne
  have h := mul_lt_mul_of_pos_left (add_one_lt_exp
    (sub_ne_zero.mpr (fun he : t*m = t*u ↦ ne (mul_left_cancel₀ ht he).symm))) hn'
  rw [form,form,sub_self,exp_zero]
  linarith

variable {x : Fin n → ℚ} {Q s : ℚ} {p : Fin n → PowerBall} {l h : ExpBall} {w : ℕ}

def endpoint (z : ℤ) : ℚ := z * (2^1075 : ℚ)⁻¹

def bracket (p : Fin n → PowerBall) (t : ℚ) (a b : ExpBall) (w : ℕ) :=
  a.Valid (t * endpoint (left w)) ∧ b.Valid (t * endpoint (right w)) ∧
  if 0 < t then
    a.value.hi * n < ∑ i, (p i).value.lo ∧ ∑ i, (p i).value.hi < b.value.lo * n
  else
    b.value.hi * n < ∑ i, (p i).value.lo ∧ ∑ i, (p i).value.hi < a.value.lo * n

instance : Decidable (bracket p Q l h w) := by
  unfold bracket
  split <;> infer_instance

/-- Proposals l and h are ordered by magnitude, even for negative words. -/
def Accept (x : Fin n → ℚ) (Q s : ℚ) (p : Fin n → PowerBall) (l h : ExpBall) (w : ℕ) :=
  0 < n ∧ Q ≠ 0 ∧ 0 < s ∧ finite w ∧ mag w ≠ 0 ∧
    (∀ i, (p i).Valid (x i) (Q/s)) ∧
    if w < 2^63 then bracket p (Q/s) l h w else bracket p (Q/s) h l w

instance : Decidable (Accept x Q s p l h w) := by
  unfold Accept finite
  split <;> infer_instance

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

private theorem rounded {t : ℚ} {m : ℝ} (hn : 0 < n) (ht : t ≠ 0) (hw : finite w)
    (hp : ∀ i, (p i).Valid (x i) t) (hm : exp (↑t * m) * n = ∑ i, data x i ^ (t : ℝ))
    (ok : bracket p t l h w) : rounds m w := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have lo : (((∑ i, (p i).value.lo) : ℚ) : ℝ) ≤ exp (↑t * m) * n := by
    rw [hm,Rat.cast_sum]
    exact Finset.sum_le_sum fun i _ ↦ (PowerBall.sound (hp i)).1
  have hi : exp (↑t * m) * n ≤ (((∑ i, (p i).value.hi) : ℚ) : ℝ) := by
    rw [hm,Rat.cast_sum]
    exact Finset.sum_le_sum fun i _ ↦ (PowerBall.sound (hp i)).2
  have below {e : ExpBall} {z : ℤ} (he : e.Valid (t * endpoint z))
      (h : e.value.hi * n < ∑ i, (p i).value.lo) : ↑t * (z * unit) < ↑t * m := by
    have lt := ((Rat.cast_lt (K := ℝ)).mpr h).trans_le lo
    rw [Rat.cast_mul,Rat.cast_natCast] at lt
    have eq : ((t * endpoint z : ℚ) : ℝ) = ↑t * (z * unit) := by simp [endpoint,unit]
    rw [← eq,← exp_lt_exp]
    exact (ExpBall.sound he).2.trans_lt (lt_of_mul_lt_mul_right lt hn'.le)
  have above {e : ExpBall} {z : ℤ} (he : e.Valid (t * endpoint z))
      (h : ∑ i, (p i).value.hi < e.value.lo * n) : ↑t * m < ↑t * (z * unit) := by
    have lt := hi.trans_lt ((Rat.cast_lt (K := ℝ)).mpr h)
    rw [Rat.cast_mul,Rat.cast_natCast] at lt
    have eq : ((t * endpoint z : ℚ) : ℝ) = ↑t * (z * unit) := by simp [endpoint,unit]
    rw [← eq,← exp_lt_exp]
    exact lt_of_lt_of_le (lt_of_mul_lt_mul_right lt hn'.le) (ExpBall.sound he).1
  obtain ⟨a,b,c⟩ := ok
  apply signed_cell hw
  split at c
  · rename_i hpos
    have pos : (0 : ℝ) < t := Rat.cast_pos.mpr hpos
    exact ⟨Or.inl ((mul_lt_mul_iff_right₀ pos).mp (below a c.1)),
      Or.inl ((mul_lt_mul_iff_right₀ pos).mp (above b c.2))⟩
  · have neg : (t : ℝ) < 0 := Rat.cast_lt_zero.mpr (lt_of_le_of_ne (le_of_not_gt ‹¬0 < t›) ht)
    exact ⟨Or.inl (lt_of_not_ge fun le ↦ (above a c.2).not_ge
        (mul_le_mul_of_nonpos_left le neg.le)),
      Or.inl (lt_of_not_ge fun le ↦ (below b c.1).not_ge
        (mul_le_mul_of_nonpos_left le neg.le))⟩

theorem Accept.correct (ok : Accept x Q s p l h w) :
    ∃ m : ℝ, rounds m w ∧
      ∀ u : ℝ, u ≠ m → objective (data x) (Q/s) u < objective (data x) (Q/s) m := by
  obtain ⟨hn,hq,hs,hw,_,hp,cut⟩ := ok
  have ht := div_ne_zero hq hs.ne'
  have hx (i) : 0 < data x i := Rat.cast_pos.mpr (hp i).1.1
  obtain ⟨m,hm,best⟩ := location hn hx (Rat.cast_ne_zero.mpr ht)
  refine ⟨m,?_,by simpa using best⟩
  split at cut <;> exact rounded hn ht hw hp hm cut

end UnivariateML.GenGammaLocationCheck
