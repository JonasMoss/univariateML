module

public import UnivariateML.Generic.ArbReplay
public import UnivariateML.Family.TwoPieceGED
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Generalized error location with shape between zero and one

Certify the full set of winning observations by comparing residual powers
at the data knots. Equal winning losses can be witnessed by reflection.

## Deviations

Locations, observations and holds are supplied as exact rationals. The
caller decodes the binary64 words. The checker admits a single winner
or a reflected pair. The joint result characterizes the exact scales
without checking their rounding.
-/

@[expose] public section
namespace UnivariateML.GEDKnotCheck

open Set Real Generic.ArbReplay Generic.RationalExp Ged

abbrev Evidence (n : ℕ) := Fin n → Fin n → Option PowerBall

variable {n : ℕ} {x : Fin n → ℚ} {p s a b u : ℚ} {r : Fin n → Fin n} {e : Evidence n}

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

def Valid (d p : ℚ) (v : Option PowerBall) : Prop :=
  match v with
  | none => d = 0
  | some t => t.Valid d p

instance (d p : ℚ) (v : Option PowerBall) : Decidable (Valid d p v) := by
  cases v <;> unfold Valid <;> infer_instance

def box (v : Option PowerBall) : Box :=
  match v with
  | none => ⟨0,0⟩
  | some t => t.value

def row (e : Evidence n) (i : Fin n) : Box :=
  ⟨∑ j, (box (e i j)).lo, ∑ j, (box (e i j)).hi⟩

def Reflection (x : Fin n → ℚ) (a b : ℚ) (r : Fin n → Fin n) :=
  a = b ∨ ((∀ i j, r i = r j → i = j) ∧ ∀ i, x (r i) = a+b-x i)

instance : Decidable (Reflection x a b r) := by unfold Reflection; infer_instance

def Accept (x : Fin n → ℚ) (p s a b u : ℚ) (r : Fin n → Fin n) (e : Evidence n) :=
  0 < n ∧ 0 < p ∧ p < 1 ∧ 0 < s ∧ 0 < u ∧ a ≤ b ∧
  (∃ j, x j = b) ∧ Reflection x a b r ∧
  (∃ i, x i = a ∧ ∀ j, x j = a ∨ x j = b ∨ (row e i).hi < (row e j).lo) ∧
  ∀ i j, Valid (|x j - x i| / u) p (e i j)

instance : Decidable (Accept x p s a b u r e) := by unfold Accept; infer_instance

private theorem valid_sound {d : ℚ} {v : Option PowerBall} (hp : (0 : ℝ) < p)
    (h : Valid d p v) : (box v).Has ((d : ℝ) ^ (p : ℝ)) := by
  cases v with
  | some t => exact PowerBall.sound h
  | none =>
    change d = 0 at h
    simp [h,box,Box.Has,Real.zero_rpow hp.ne']

private theorem row_sound (hp : (0 : ℝ) < p) (hu : (0 : ℝ) < u)
    (h : ∀ i j, Valid (|x j - x i| / u) p (e i j)) (i : Fin n) :
    (row e i).Has (residualSum p (data x) (data x i) / (u : ℝ) ^ (p : ℝ)) := by
  have bound (j) := valid_sound hp (h i j)
  simp only [Box.Has,mem_Icc,Rat.cast_div,Rat.cast_abs,Rat.cast_sub,
    Real.div_rpow (abs_nonneg _) hu.le] at bound
  simp only [row,Box.Has,mem_Icc,Rat.cast_sum,residualSum,Finset.sum_div]
  exact ⟨Finset.sum_le_sum fun j _ ↦ (bound j).1,Finset.sum_le_sum fun j _ ↦ (bound j).2⟩

theorem Reflection.eq_loss (ok : Reflection x a b r) (p : ℝ) :
    residualSum p (data x) b = residualSum p (data x) a := by
  rcases ok with rfl|⟨inj,refl⟩
  · rfl
  let f := Equiv.ofBijective r (Finite.injective_iff_bijective.mp
    (show Function.Injective r from fun i j ↦ inj i j))
  unfold residualSum
  rw [← Equiv.sum_comp f]
  apply Finset.sum_congr rfl
  intro i _
  have h : data x (f i) - b = (a : ℝ) - data x i := by
    change (x (r i) : ℝ) - b = (a : ℝ) - x i
    rw [refl,Rat.cast_sub,Rat.cast_add]
    ring
  rw [h,abs_sub_comm]

private theorem winners (ok : Accept x p s a b u r e) (m : ℝ) :
    (∃ i, m = data x i ∧ ∀ j,
      residualSum p (data x) (data x i) ≤ residualSum p (data x) (data x j)) ↔
      m = a ∨ m = b := by
  obtain ⟨_,hp,_,_,hu,_,⟨k,hk⟩,hr,⟨i,hi,hcmp⟩,h⟩ := ok
  have hi' : data x i = a := by simp [data,hi]
  have hk' : data x k = b := by simp [data,hk]
  have hu' : (0 : ℝ) < u := Rat.cast_pos.mpr hu
  have sound := row_sound (Rat.cast_pos.mpr hp) hu' h
  let L := residualSum p (data x)
  have tie : L b = L a := hr.eq_loss p
  have classify (j : Fin n) : data x j = a ∨ data x j = b ∨ L a < L (data x j) := by
    rcases hcmp j with ha|hb|lt
    · exact Or.inl (by simp [data,ha])
    · exact Or.inr (Or.inl (by simp [data,hb]))
    right; right
    rw [← hi']
    exact (div_lt_div_iff_of_pos_right (rpow_pos_of_pos hu' (p : ℝ))).mp
      (lt_of_le_of_lt (sound i).2 (lt_of_lt_of_le (Rat.cast_lt.mpr lt) (sound j).1))
  have best (j : Fin n) : L a ≤ L (data x j) := by
    rcases classify j with ha|hb|lt
    · rw [ha]
    · rw [hb,tie]
    · exact lt.le
  constructor
  · rintro ⟨j,rfl,hj⟩
    exact (classify j).imp_right fun or ↦ or.resolve_right fun lt ↦
      lt.not_ge (by rw [← hi']; exact hj i)
  · rintro (rfl|rfl)
    · refine ⟨i,hi'.symm,?_⟩
      rw [hi']
      exact best
    · refine ⟨k,hk'.symm,?_⟩
      rw [hk',hr.eq_loss p]
      exact best

theorem Accept.correct (ok : Accept x p s a b u r e) (m : ℝ) :
    IsMaxOn (fun t ↦ logLik p (data x) (t,s)) univ m ↔ m = a ∨ m = b := by
  exact (TwoPieceGED.heldSd_belowOne (Rat.cast_pos.mpr ok.2.1)
    (by exact_mod_cast ok.2.2.1) (Rat.cast_pos.mpr ok.2.2.2.1) ok.1 (data x) m).trans
    (winners ok m)

theorem Accept.joint (ok : Accept x p s a b u r e) (hx : LocationScale.Nonconstant (data x))
    (q : ℝ × ℝ) :
    q ∈ jointMaximizers p (data x) ↔
      (q.1 = a ∨ q.1 = b) ∧ q.2 = bestScale p (data x) q.1 := by
  rw [TwoPieceGED.heldShape_belowOne (Rat.cast_pos.mpr ok.2.1)
    (by exact_mod_cast ok.2.2.1) ok.1 hx]
  exact and_congr_left' (winners ok q.1)

end UnivariateML.GEDKnotCheck
