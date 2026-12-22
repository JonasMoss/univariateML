module

public import UnivariateML.Family.AsymmetricLogisticPublic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scalar bracket for two asymmetric logistic scores

Eliminating location leaves a strictly increasing product above the
two singularities. Multiplication by its positive denominator lets a
checker use comparisons that remain valid at widely separated shapes.

## Deviations
This result assumes the two real score equations. Establishing them
at a maximum is a separate obligation. The exponential comparisons
use fixed precision and need not succeed for every bracket.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Pair

open Real Generic.RationalExp

variable {A B h u v lo hi : ℝ}

/-- The two inverse responses with denominators cleared. -/
theorem score_eqs (ha : 0 < A) (hb : 0 < B) (hh : 0 < h)
    (hu : psi A B u = h⁻¹) (hv : psi A B v = -h⁻¹) :
    1 < A * h ∧ 1 < B * h ∧ (A * h - 1) * exp u = B * h + 1 ∧ (A * h + 1) * exp v = B * h - 1 := by
  rw [psi_eq] at hu hv
  field_simp at hu hv
  have hu' : (A * h - 1) * exp u = B * h + 1 := by linarith only [hu]
  have hv' : (A * h + 1) * exp v = B * h - 1 := by linarith only [hv]
  refine ⟨?_, ?_, hu', hv'⟩
  · apply sub_pos.mp
    apply pos_of_mul_pos_left _ (exp_pos u).le
    rw [hu']
    positivity
  · apply sub_pos.mp
    rw [← hv']
    positivity

private theorem factor_lt {x y a : ℝ} (ha : 0 < a) (hx : 0 < x) (h : x < y) :
    (a * x - 1) / (a * x + 1) < (a * y - 1) / (a * y + 1) := by
  have hy := hx.trans h
  apply (div_lt_div_iff₀ (by positivity) (by positivity)).mpr
  linarith only [mul_lt_mul_of_pos_left h ha]

private theorem ordered {x y : ℝ} (ha : 0 < A) (hb : 0 < B)
    (hax : 1 < A * x) (hbx : 1 < B * x)
    (hx : (B * x + 1) * (A * x + 1) ≤ (A * x - 1) * (B * x - 1) * exp (2 * x))
    (hy : (A * y - 1) * (B * y - 1) * exp (2 * y) ≤ (B * y + 1) * (A * y + 1)) :
    y ≤ x := by
  by_contra! h
  have px : 0 < x := pos_of_mul_pos_right (zero_lt_one.trans hax) ha.le
  have py := px.trans h
  have ay := hax.trans (mul_lt_mul_of_pos_left h ha)
  have by' := hbx.trans (mul_lt_mul_of_pos_left h hb)
  have lt := mul_lt_mul_of_pos_right (factor_lt ha px h)
      (div_pos (sub_pos.mpr hbx) (by positivity : 0 < B * x + 1))
  have lt' := lt.trans (mul_lt_mul_of_pos_left (factor_lt hb px h)
      (div_pos (sub_pos.mpr ay) (by positivity : 0 < A * y + 1)))
  have lt'' := (mul_lt_mul_of_pos_right lt' (exp_pos (2 * x))).trans
    (mul_lt_mul_of_pos_left (exp_lt_exp.mpr (show 2 * x < 2 * y by linarith))
      (mul_pos (div_pos (sub_pos.mpr ay) (by positivity : 0 < A * y + 1))
        (div_pos (sub_pos.mpr by') (by positivity : 0 < B * y + 1))))
  rw [div_mul_div_comm, div_mul_eq_mul_div, div_mul_div_comm, div_mul_eq_mul_div] at lt''
  rw [mul_comm (B * x + 1)] at hx
  rw [mul_comm (B * y + 1)] at hy
  exact (not_lt_of_ge ((div_le_one (by positivity)).mpr hy |>.trans
    ((one_le_div (by positivity)).mpr hx))) lt''

/-- Convert an upper bound using a decaying exponential to the ordinary comparison. -/
theorem upper_neg
    (hr : (B * hi + 1) * (A * hi + 1) * exp (-(2 * hi)) ≤ (A * hi - 1) * (B * hi - 1)) :
    (B * hi + 1) * (A * hi + 1) ≤ (A * hi - 1) * (B * hi - 1) * exp (2 * hi) := by
  rw [exp_neg, ← div_eq_mul_inv] at hr
  exact (div_le_iff₀ (exp_pos _)).mp hr

/-- Bracket the scalar root using only endpoint comparisons. -/
theorem bracket (ha : 0 < A) (hb : 0 < B) (hh : 0 < h)
    (hu : psi A B u = h⁻¹) (hv : psi A B v = -h⁻¹) (hd : u - v = 2 * h)
    (hl : A * lo ≤ 1 ∨ B * lo ≤ 1 ∨
      (A * lo - 1) * (B * lo - 1) * exp (2 * lo) ≤ (B * lo + 1) * (A * lo + 1))
    (ha' : 1 < A * hi) (hb' : 1 < B * hi)
    (hr : (B * hi + 1) * (A * hi + 1) ≤ (A * hi - 1) * (B * hi - 1) * exp (2 * hi)) :
    lo ≤ h ∧ h ≤ hi := by
  obtain ⟨ah, bh, eq₁, eq₂⟩ := score_eqs ha hb hh hu hv
  have eq : (A * h - 1) * (B * h - 1) * exp (2 * h) = (B * h + 1) * (A * h + 1) := by
    rw [← hd, exp_sub, ← eq₁, ← eq₂]
    field_simp
  refine ⟨?_, ordered ha hb ha' hb' hr eq.le⟩
  rcases hl with l | l | l
  · exact (lt_of_mul_lt_mul_left (l.trans_lt ah) ha.le).le
  · exact (lt_of_mul_lt_mul_left (l.trans_lt bh) hb.le).le
  · exact ordered ha hb ah bh eq.ge l

/-- Capping the argument of the increasing exponential preserves a lower
bound, without asking for arithmetic on exponentially many bits. -/
def upperArg (H : Box) : ℚ :=
  if 128 ≤ H.hi then 256 else if 64 ≤ H.hi then 128
  else if H.lo ≤ 32 ∧ 32 ≤ H.hi then 64 else 2 * H.hi

def reduction (arg : ℚ) : ℕ :=
  if arg ≤ 4 then 4 else if arg ≤ 64 then 64 else if arg ≤ 128 then 128 else 256

def Check (A B : ℚ) (H : Box) : Prop :=
  (A * H.lo ≤ 1 ∨ B * H.lo ≤ 1 ∨
    (Covers (reduction (2 * H.lo)) 48 (2 * H.lo) ∧
      (A * H.lo - 1) * (B * H.lo - 1) * (bounds (reduction (2 * H.lo)) 48 (2 * H.lo)).hi ≤
        (B * H.lo + 1) * (A * H.lo + 1))) ∧
  1 < A * H.hi ∧ 1 < B * H.hi ∧ Covers (reduction (upperArg H)) 48 (upperArg H) ∧
    (B * H.hi + 1) * (A * H.hi + 1) ≤
      (A * H.hi - 1) * (B * H.hi - 1) * (bounds (reduction (upperArg H)) 48 (upperArg H)).lo

instance (A B : ℚ) (H : Box) : Decidable (Check A B H) := by
  unfold Check
  infer_instance

theorem checked {A B : ℚ} {H : Box} (ha : 0 < A) (hb : 0 < B) (hh : 0 < h)
    (hu : psi A B u = h⁻¹) (hv : psi A B v = -h⁻¹) (hd : u - v = 2 * h)
    (hc : Check A B H) : H.Has h := by
  obtain ⟨hl, ha', hb', hr, htop⟩ := hc
  have a : 1 < (A : ℝ) * H.hi := by exact_mod_cast ha'
  have b : 1 < (B : ℝ) * H.hi := by exact_mod_cast hb'
  apply bracket (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb) hh hu hv hd _ a b
  · have arg : upperArg H ≤ 2 * H.hi := by
      unfold upperArg
      split_ifs <;> linarith
    have upper := (bounds_correct hr).1.trans (exp_le_exp.mpr
      (show (upperArg H : ℝ) ≤ 2 * H.hi by exact_mod_cast arg))
    exact le_trans (by exact_mod_cast htop)
      (mul_le_mul_of_nonneg_left upper (mul_nonneg (sub_nonneg.mpr a.le) (sub_nonneg.mpr b.le)))
  · by_cases al : A * H.lo ≤ 1
    · exact Or.inl (by exact_mod_cast al)
    by_cases bl : B * H.lo ≤ 1
    · exact Or.inr (Or.inl (by exact_mod_cast bl))
    obtain ⟨cover, bot⟩ := (hl.resolve_left al).resolve_left bl
    have lower := (bounds_correct cover).2
    push_cast at lower
    have la : 1 < (A : ℝ) * H.lo := by exact_mod_cast lt_of_not_ge al
    have lb : 1 < (B : ℝ) * H.lo := by exact_mod_cast lt_of_not_ge bl
    exact Or.inr (Or.inr (le_trans (mul_le_mul_of_nonneg_left lower
      (mul_nonneg (sub_nonneg.mpr la.le) (sub_nonneg.mpr lb.le))) (by exact_mod_cast bot)))

end UnivariateML.AsymmetricLogistic.Pair
