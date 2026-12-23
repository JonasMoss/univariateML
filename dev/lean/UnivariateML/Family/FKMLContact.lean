module

public import Std

/-!
# FKML contact and uniform limit criteria

Deterministic optimization for `dev/research/fkml/contact.md`. At uniform truth
with both location and scale free, set `s = 4 Z_L`, `t = 4 Z_R` and
`ρ = 1 - π² / 6`. The shape criterion below is eight times the log gain.
The one-contact criterion is twice the contact contribution.

## Deviations
These are pathwise optimizations over an abstract ordered field. The information
coefficient is a parameter. Convergence to the limit criteria, exact selection
by the sample estimator and the Gaussian quadrant probability require the
separate probabilistic arguments in the note.
-/

@[expose] public section

namespace UnivariateML.FKML.Contact

open Lean.Grind Std

variable {R : Type} [Field R] [LE R] [LT R] [LawfulOrderLT R] [IsLinearOrder R]
  [OrderedRing R]

/-- With the contact row free the unique optimum is at the sample bound. -/
theorem contact_row (e z : R) :
    (-e ≤ z ∧ ∀ u : R, -e ≤ u → -u ≤ -z) ↔ z = -e := by
  constructor
  · rintro ⟨hz, h⟩
    have := h (-e) (by grind)
    grind
  · grind

/-- When the row is also the lone shape increment, it cannot be negative. -/
theorem constrained_contact_row (e z : R) (he : 0 ≤ e) :
    (-e ≤ z ∧ 0 ≤ z ∧ ∀ u : R, -e ≤ u → 0 ≤ u → -u ≤ -z) ↔ z = 0 := by
  constructor
  · rintro ⟨hz, hz', h⟩
    have := h 0 (by grind) (by grind)
    grind
  · grind

def form (ρ x y : R) := x^2 + 2 * ρ * x * y + y^2

def gain (ρ s t x y : R) := 2 * (s*x + t*y) - form ρ x y

def Maximizes (ρ s t x y : R) : Prop :=
  0 ≤ x ∧ 0 ≤ y ∧ ∀ u v : R, 0 ≤ u → 0 ≤ v → gain ρ s t u v ≤ gain ρ s t x y

def KKT (ρ s t x y : R) : Prop :=
  0 ≤ x ∧ 0 ≤ y ∧ s ≤ x + ρ*y ∧ t ≤ y + ρ*x ∧
    (x = 0 ∨ s = x + ρ*y) ∧ (y = 0 ∨ t = y + ρ*x)

private theorem form_pos {ρ x y : R} (hρ : ρ^2 < 1) (h : x ≠ 0 ∨ y ≠ 0) :
    0 < form ρ x y := by
  unfold form
  by_cases hy : y = 0
  · have := OrderedRing.sq_pos (a := x) (by grind)
    grind
  · have := OrderedRing.mul_pos (a := 1 - ρ^2) (by grind) (OrderedRing.sq_pos hy)
    have := OrderedRing.sq_nonneg (a := x + ρ*y)
    have he : x^2 + 2 * ρ * x * y + y^2 = (x+ρ*y)^2 + (1-ρ^2)*y^2 := by grind
    grind

variable {ρ s t x y : R}

private theorem residual {x s w : R} (h : s ≤ w) (he : x = 0 ∨ s = w) :
    (s-w)*x = 0 ∧ ∀ u : R, 0 ≤ u → (s-w)*u ≤ 0 := by
  exact ⟨by grind, fun _ hu => OrderedRing.mul_nonpos_of_nonpos_of_nonneg (by grind) hu⟩

/-- The likelihood gain at a complementary solution equals the information form
in the same units. -/
theorem KKT.value (h : KKT ρ s t x y) : gain ρ s t x y = form ρ x y := by
  rcases h with ⟨_,_,hs,ht,hx,hy⟩
  have := (residual hs hx).1
  have := (residual ht hy).1
  unfold gain form
  grind

theorem KKT.strict (h : KKT ρ s t x y) (hρ : ρ^2 < 1)
    {u v : R} (hu : 0 ≤ u) (hv : 0 ≤ v) (hne : u ≠ x ∨ v ≠ y) :
    gain ρ s t u v < gain ρ s t x y := by
  rcases h with ⟨_,_,hs,ht,hx,hy⟩
  obtain ⟨h₁,h₂⟩ := residual hs hx
  obtain ⟨h₃,h₄⟩ := residual ht hy
  specialize h₂ u hu
  specialize h₄ v hv
  have hp := form_pos (x := u-x) (y := v-y) hρ (by grind)
  unfold gain
  unfold form at *
  grind

theorem KKT.maximizes (h : KKT ρ s t x y) (hρ : ρ^2 < 1) : Maximizes ρ s t x y := by
  refine ⟨h.1,h.2.1,?_⟩
  intro u v hu hv
  by_cases hne : u ≠ x ∨ v ≠ y
  · exact Std.le_of_lt (h.strict hρ hu hv hne)
  · grind

private theorem both_positive (hρ : ρ^2 < 1) (hn : ρ ≤ 0)
    (hs : 0 < s) (ht : ρ*s < t) : ρ*t < s := by
  have := OrderedRing.mul_le_mul_of_nonpos_left (Std.le_of_lt ht) hn
  have := OrderedRing.mul_lt_mul_of_pos_right hρ hs
  grind

private theorem solve {d w : R} (hd : 0 < d) (hw : 0 < w) :
    ∃ z : R, 0 < z ∧ d*z = w := by
  have he := Field.div_mul_cancel (x := w) (y := d) (by grind)
  refine ⟨w / d, ?_, by grind⟩
  have hm : 0 < w / d * d := by grind
  have := OrderedRing.mul_pos_iff.mp hm
  grind

/-- The four active sets exhaust the quadrant. The nonpositive correlation
hypothesis includes the uniform FKML information matrix. -/
theorem exists_kkt (hρ : ρ^2 < 1) (hn : ρ ≤ 0) (s t : R) :
    ∃ x y : R, KKT ρ s t x y := by
  by_cases hz : s ≤ 0 ∧ t ≤ 0
  · exact ⟨0,0,by unfold KKT; grind⟩
  by_cases hl : 0 < s ∧ t ≤ ρ*s
  · exact ⟨s,0,by unfold KKT; grind⟩
  by_cases hr : 0 < t ∧ s ≤ ρ*t
  · exact ⟨0,t,by unfold KKT; grind⟩
  have hst : ρ*t < s ∧ ρ*s < t := by
    by_cases hs : 0 < s
    · exact ⟨both_positive hρ hn hs (by grind),by grind⟩
    · exact ⟨by grind,both_positive hρ hn (by grind) (by grind)⟩
  have hd : 0 < 1-ρ^2 := by grind
  obtain ⟨x,hx,ex⟩ := solve hd (w := s-ρ*t) (by grind)
  obtain ⟨y,hy,ey⟩ := solve hd (w := t-ρ*s) (by grind)
  have he₁ : (1-ρ^2)*(s - (x + ρ*y)) = 0 := by grind
  have he₂ : (1-ρ^2)*(t - (y + ρ*x)) = 0 := by grind
  have cancel : ∀ z : R, (1-ρ^2)*z = 0 → z = 0 := by
    intro z hz
    have := Field.inv_mul_cancel (a := 1 - ρ^2) (by grind)
    grind
  have := cancel _ he₁
  have := cancel _ he₂
  exact ⟨x,y, by unfold KKT; grind⟩

/-- The exact complementary conditions characterize maximization. -/
theorem maximizes_iff (hρ : ρ^2 < 1) (hn : ρ ≤ 0) :
    Maximizes ρ s t x y ↔ KKT ρ s t x y := by
  refine ⟨?_,fun h => h.maximizes hρ⟩
  intro h
  obtain ⟨u,v,hk⟩ := exists_kkt hρ hn s t
  by_cases hne : x ≠ u ∨ y ≠ v
  · have := hk.strict hρ h.1 h.2.1 hne
    have := h.2.2 u v hk.1 hk.2.1
    grind
  · grind

/-- Uniform projection event used for the limiting quadrant probability. -/
theorem uniform_iff (hρ : ρ^2 < 1) (hn : ρ ≤ 0) :
    Maximizes ρ s t 0 0 ↔ s ≤ 0 ∧ t ≤ 0 := by
  rw [maximizes_iff hρ hn]
  unfold KKT
  grind

/-- Uniform truth, free location and scale, right shape held. The other case
follows by reflection. The projected left increment is the positive part of s. -/
theorem one_free_shape (ρ s x : R) :
    (0 ≤ x ∧ ∀ u : R, 0 ≤ u → gain ρ s t u 0 ≤ gain ρ s t x 0) ↔
      (x = 0 ∧ s ≤ 0) ∨ (x = s ∧ 0 < s) := by
  unfold gain form
  constructor
  · rintro ⟨hx, h⟩
    by_cases hs : 0 < s
    · specialize h s (by grind)
      by_cases he : x = s
      · grind
      · have := OrderedRing.sq_pos (a := x-s) (by grind)
        grind
    · specialize h 0 (by grind)
      have := OrderedRing.mul_nonpos_of_nonpos_of_nonneg (a := s) (by grind) hx
      by_cases he : x = 0
      · grind
      · have := OrderedRing.sq_pos he
        grind
  · rintro (⟨rfl, hs⟩|⟨rfl, hs⟩)
    · refine ⟨by grind, ?_⟩
      intro u hu
      have := OrderedRing.mul_nonpos_of_nonpos_of_nonneg hs hu
      have := OrderedRing.sq_nonneg (a := u)
      grind
    · refine ⟨by grind, ?_⟩
      intro u hu
      have := OrderedRing.sq_nonneg (a := u-x)
      grind

/-- Uniform truth, held location, free scale and one free shape. The two
displacements satisfy z ≥ w because the shape increment z-w is nonnegative.
The optimizer has z = -min(e,f) and w = -f. -/
theorem held_location_row (e f z w : R) :
    (-e ≤ z ∧ -f ≤ w ∧ w ≤ z ∧
      ∀ u v : R, -e ≤ u → -f ≤ v → v ≤ u → -u-v ≤ -z-w) ↔
      w = -f ∧ ((e ≤ f ∧ z = -e) ∨ (f ≤ e ∧ z = -f)) := by
  constructor
  · rintro ⟨hz, hw, hwz, h⟩
    by_cases hef : e ≤ f
    · specialize h (-e) (-f) (by grind) (by grind) (by grind)
      grind
    · specialize h (-f) (-f) (by grind) (by grind) (by grind)
      grind
  · grind

/-- At held location and free scale the two free shapes have a common leading
increment. It is the positive part of (s+t)/(2(1+ρ)). -/
theorem held_location_shapes (hρ : -1 < ρ) :
    (0 ≤ x ∧ ∀ u : R, 0 ≤ u → gain ρ s t u u ≤ gain ρ s t x x) ↔
      let z := (s+t)/(2*(1+ρ))
      (x = 0 ∧ z ≤ 0) ∨ (x = z ∧ 0 < z) := by
  let d := 2*(1+ρ)
  have hd : 0 < d := by unfold d; grind
  let z := (s+t)/d
  have he : z*d = s+t := Field.div_mul_cancel (by grind)
  have identity : ∀ u : R, gain ρ s t u u = d * gain ρ z t u 0 := by
    intro u
    unfold gain form
    grind
  have hle : ∀ u v : R, gain ρ s t u u ≤ gain ρ s t v v ↔
      gain ρ z t u 0 ≤ gain ρ z t v 0 := by
    intro u v
    rw [identity, identity]
    exact Field.IsOrdered.mul_le_mul_iff_of_pos_left hd
  simp only [hle]
  exact one_free_shape ρ z x

end UnivariateML.FKML.Contact
