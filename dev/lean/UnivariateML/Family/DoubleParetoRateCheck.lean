module

public import UnivariateML.Family.DoublePareto
public import UnivariateML.Family.GammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Double Pareto rates with fixed scale

## Deviations

The likelihood drops the mean log observation independent of the rates.
The two deviation means must have positive lower bounds for rate replay.
-/

@[expose] public section
namespace UnivariateML.DoublePareto.RateCheck
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Weibull.Check (rational cast_rational)
open Gamma.Check (WordCheck WordResult plus plus_has average average_has)

variable {n s a b m d : ℕ} {xs : Fin n → ℕ}

def Input (xs : Fin n → ℕ) (s : ℕ) :=
  0 < n ∧ finite s ∧ 0 < rational s ∧ ∀ i, finite (xs i) ∧ 0 < rational (xs i)

instance (xs : Fin n → ℕ) (s : ℕ) : Decidable (Input xs s) := by
  unfold Input finite
  infer_instance

noncomputable def logs (xs : Fin n → ℕ) := fun i ↦ log (decode (xs i))

def Missing (xs : Fin n → ℕ) (s : ℕ) :=
  Input xs s ∧ ((∀ i, rational (xs i) ≤ rational s) ∨ (∀ i, rational s ≤ rational (xs i)))

instance (xs : Fin n → ℕ) (s : ℕ) : Decidable (Missing xs s) := by
  unfold Missing
  infer_instance

theorem Missing.correct (h : Missing xs s) :
    ¬ ∃ p ∈ rates, IsMaxOn (rateLik (left (logs xs) (log (decode s)))
      (right (logs xs) (log (decode s)))) rates p := by
  rw [held_sample_exists_iff]
  rintro ⟨⟨i, hi⟩, ⟨j, hj⟩⟩
  simp only [logs, ← cast_rational] at hi hj
  rcases h.2 with le | ge
  · exact hj.not_ge (log_le_log (Rat.cast_pos.mpr (h.1.2.2.2 j).2) (Rat.cast_le.mpr (le j)))
  · exact hi.not_ge (log_le_log (Rat.cast_pos.mpr h.1.2.2.1) (Rat.cast_le.mpr (ge i)))

structure Witness (n : ℕ) where
  x : Fin n → Box
  center : Box
  l : Box
  r : Box

variable {w : Witness n}

def pos (x : Box) : Box := ⟨max x.lo 0, max x.hi 0⟩

def L (w : Witness n) := average fun i ↦ pos (diff w.center (w.x i))
def R (w : Witness n) := average fun i ↦ pos (diff (w.x i) w.center)

def Root (u v : Box) := 0 < v.lo ∧ v.lo ^ 2 ≤ u.lo ∧ u.hi ≤ v.hi ^ 2 ∧ 0 < v.hi

instance (u v : Box) : Decidable (Root u v) := by
  unfold Root
  infer_instance

def Rate (x y : Box) (a : ℕ) :=
  0 < (product x (plus x y)).lo ∧ WordCheck (inverse (product x (plus x y))) a

instance (x y : Box) (a : ℕ) : Decidable (Rate x y a) := by
  unfold Rate
  infer_instance

def Accept (m d : ℕ) (xs : Fin n → ℕ) (s : ℕ) (w : Witness n) (a b : ℕ) :=
  Input xs s ∧ LogCheck m d (rational s) w.center ∧
  (∀ i, LogCheck m d (rational (xs i)) (w.x i)) ∧ Root (L w) w.l ∧ Root (R w) w.r ∧
  Rate w.l w.r a ∧ Rate w.r w.l b

instance (m d : ℕ) (xs : Fin n → ℕ) (s : ℕ) (w : Witness n) (a b : ℕ) :
    Decidable (Accept m d xs s w a b) := by
  unfold Accept
  infer_instance

private theorem pos_has {x : Box} {u : ℝ} (h : x.Has u) :
    (pos x).Has (max u 0) := by
  simp only [pos, Box.Has, Rat.cast_max, Rat.cast_zero]
  exact ⟨max_le_max h.1 le_rfl, max_le_max h.2 le_rfl⟩

private theorem Root.correct {x y : Box} {u : ℝ} (h : Root x y) (hx : x.Has u) :
    0 < u ∧ y.Has (sqrt u) := by
  have lo : (y.lo : ℝ) ^ 2 ≤ u := le_trans (by exact_mod_cast h.2.1) hx.1
  have hi : u ≤ (y.hi : ℝ) ^ 2 := le_trans hx.2 (by exact_mod_cast h.2.2.1)
  have hl := Rat.cast_pos (K := ℝ) |>.mpr h.1
  have hu := (pow_pos hl 2).trans_le lo
  exact ⟨hu, (Real.le_sqrt hl.le hu.le).mpr lo,
    (Real.sqrt_le_iff.mpr ⟨(Rat.cast_pos.mpr h.2.2.2).le, hi⟩)⟩

private theorem Rate.correct {x y : Box} {u v : ℝ} (h : Rate x y a)
    (hx : x.Has u) (hy : y.Has v) : WordResult (u * (u + v))⁻¹ a :=
  h.2.correct (inverse_has h.1 (product_has hx (plus_has hx hy)))

theorem Accept.correct (h : Accept m d xs s w a b) :
    ∃ p : ℝ × ℝ, WordResult p.1 a ∧ WordResult p.2 b ∧ ∀ q,
      q ∈ rates ∧ IsMaxOn (rateLik (left (logs xs) (log (decode s)))
        (right (logs xs) (log (decode s)))) rates q ↔ q = p := by
  obtain ⟨data, center, values, hl, hr, ha, hb⟩ := h
  have hc : w.center.Has (log (decode s)) := by
    rw [← cast_rational]
    exact log_correct data.2.2.1 center
  have hx (i : Fin n) : (w.x i).Has (logs xs i) := by
    rw [logs, ← cast_rational]
    exact log_correct (data.2.2.2 i).2 (values i)
  have l : (L w).Has (left (logs xs) (log (decode s))) :=
    average_has fun i ↦ pos_has (diff_has hc (hx i))
  have r : (R w).Has (right (logs xs) (log (decode s))) :=
    average_has fun i ↦ pos_has (diff_has (hx i) hc)
  obtain ⟨pl, sl⟩ := hl.correct l
  obtain ⟨pr, sr⟩ := hr.correct r
  refine ⟨_, ha.correct sl sr, ?_, conditional_maximizers pl pr⟩
  simpa only [rightRate, radius, add_comm] using hb.correct sr sl

open Filter
open scoped Topology

def Boundary (xs : Fin n → ℕ) (s : ℕ) (below above : Bool) :=
  Missing xs s ∧ (below = true ↔ ∃ i, rational (xs i) < rational s) ∧
    (above = true ↔ ∃ i, rational s < rational (xs i))

instance (xs : Fin n → ℕ) (s : ℕ) (below above : Bool) :
    Decidable (Boundary xs s below above) := by
  unfold Boundary
  infer_instance

private theorem sides {f g : Bool} (h : Boundary xs s f g) :
    (f = true ↔ 0 < left (logs xs) (log (decode s))) ∧
    (g = true ↔ 0 < right (logs xs) (log (decode s))) := by
  have hp : 0 < (rational s : ℝ) := Rat.cast_pos.mpr h.1.1.2.2.1
  have hx (i : Fin n) : 0 < (rational (xs i) : ℝ) :=
    Rat.cast_pos.mpr (h.1.1.2.2.2 i).2
  rw [left_pos_iff, right_pos_iff, h.2.1, h.2.2]
  constructor <;> apply exists_congr <;> intro i <;>
    simp only [logs, ← cast_rational, log_lt_log_iff (hx i) hp, log_lt_log_iff hp (hx i),
      Rat.cast_lt]

private theorem left_zero {g : Bool} (h : Boundary xs s false g) :
    left (logs xs) (log (decode s)) = 0 := by
  have he := mt (sides h).1.mpr (by decide)
  rw [left_pos_iff] at he
  push Not at he
  simp [left, mean, fun i ↦ max_eq_right (sub_nonpos.mpr (he i))]

private theorem right_zero {f : Bool} (h : Boundary xs s f false) :
    right (logs xs) (log (decode s)) = 0 := by
  have he := mt (sides h).2.mpr (by decide)
  rw [right_pos_iff] at he
  push Not at he
  simp [right, mean, fun i ↦ max_eq_right (sub_nonpos.mpr (he i))]

theorem Boundary.unbounded (h : Boundary xs s false false) (M : ℝ) :
    ∃ a b : ℝ, 0 < a ∧ 0 < b ∧ M < logLik (logs xs) (log (decode s)) a b := by
  simp only [logLik, left_zero h, right_zero h]
  exact zero_distances_unbounded M

theorem Boundary.pareto (h : Boundary xs s false true) :
    let r := right (logs xs) (log (decode s))
    let f := logLik (logs xs) (log (decode s))
    (∀ a b : ℝ, 0 < a → 0 < b → f a b < height 0 r) ∧
      Tendsto (fun a ↦ f a r⁻¹) atTop (𝓝 (height 0 r)) := by
  obtain ⟨lt, _, lim⟩ := pareto_face ((sides h).2.mp rfl)
  simp only [logLik, left_zero h]
  exact ⟨lt, lim⟩

theorem Boundary.power (h : Boundary xs s true false) :
    let l := left (logs xs) (log (decode s))
    let f := logLik (logs xs) (log (decode s))
    (∀ a b : ℝ, 0 < a → 0 < b → f a b < height l 0) ∧
      Tendsto (fun b ↦ f l⁻¹ b) atTop (𝓝 (height l 0)) := by
  obtain ⟨lt, _, lim⟩ := power_face ((sides h).1.mp rfl)
  simp only [logLik, right_zero h]
  exact ⟨lt, lim⟩

end UnivariateML.DoublePareto.RateCheck
