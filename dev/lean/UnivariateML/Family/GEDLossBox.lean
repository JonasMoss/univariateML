module

public import UnivariateML.Family.GEDKnotCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Generalized error residual powers over a location interval

The nearest distance is zero inside the interval. A pair of power
certificates for each observation bounds its contribution uniformly in
the location, after division by the common positive unit.

## Deviations

The caller supplies exact rational data and must independently prove
that the location of interest lies in the proposed interval.
-/

@[expose] public section
namespace UnivariateML.GEDLossBox

open Real Set Generic.ArbReplay Generic.RationalExp
open GEDKnotCheck (box)

abbrev Evidence (n : ℕ) := Fin n → Option PowerBall × Option PowerBall

variable {n : ℕ} {x : Fin n → ℚ} {p u : ℚ} {b : Box} {e : Evidence n}

/-- Distances to the nearest and farthest points of a nonempty interval. -/
def distances (z : ℚ) (b : Box) : Box :=
  ⟨max 0 (max (z - b.hi) (b.lo - z)), max (z - b.lo) (b.hi - z)⟩

def Valid (x : Fin n → ℚ) (p u : ℚ) (b : Box) (e : Evidence n) :=
  0 < p ∧ 0 < u ∧ ∀ i,
    GEDKnotCheck.Valid ((distances (x i) b).lo / u) p (e i).1 ∧
    GEDKnotCheck.Valid ((distances (x i) b).hi / u) p (e i).2

instance : Decidable (Valid x p u b e) := by unfold Valid; infer_instance

def loss (p : ℚ) (e : Evidence n) : Box :=
  ⟨p * (∑ i, (box (e i).1).lo) / n, p * (∑ i, (box (e i).2).hi) / n⟩

private theorem power {d : ℚ} {v : Option PowerBall} (hp : (0 : ℝ) < p)
    (h : GEDKnotCheck.Valid d p v) : (box v).Has ((d : ℝ) ^ (p : ℝ)) := by
  cases v with
  | some t => exact PowerBall.sound h
  | none =>
    change d = 0 at h
    simp [h,box,Box.Has,zero_rpow hp.ne']

private theorem distances_has (z : ℚ) {m : ℝ} (hm : b.Has m) :
    (distances z b).Has |(z : ℝ) - m| := by
  simp only [distances,Box.Has,mem_Icc,Rat.cast_max,Rat.cast_zero,Rat.cast_sub]
  constructor
  · refine max_le (abs_nonneg _) (max_le ?_ ?_)
    · exact (sub_le_sub_left hm.2 _).trans (le_abs_self _)
    · rw [abs_sub_comm]
      exact (sub_le_sub_right hm.1 _).trans (le_abs_self _)
  · rw [abs_le]
    constructor
    · have := le_max_right ((z : ℝ) - b.lo) ((b.hi : ℝ) - z)
      linarith [hm.2]
    · exact le_max_of_le_left (sub_le_sub_left hm.1 _)

theorem sound {m : ℝ} (h : Valid x p u b e) (hm : b.Has m) :
    (loss p e).Has ((p : ℝ) * Ged.residualSum p (fun i ↦ (x i : ℝ)) m / n /
      ((u : ℝ) ^ (p : ℝ))) := by
  obtain ⟨hp,hu,ok⟩ := h
  have hp' : (0 : ℝ) < p := Rat.cast_pos.mpr hp
  have hu' : (0 : ℝ) < u := Rat.cast_pos.mpr hu
  have term (i : Fin n) :
      ((box (e i).1).lo : ℝ) ≤ |(x i : ℝ) - m| ^ (p : ℝ) / (u : ℝ) ^ (p : ℝ) ∧
      |(x i : ℝ) - m| ^ (p : ℝ) / (u : ℝ) ^ (p : ℝ) ≤ (box (e i).2).hi := by
    rw [← div_rpow (abs_nonneg _) hu'.le]
    have a := (power hp' (ok i).1).1
    have c := (power hp' (ok i).2).2
    rw [Rat.cast_div] at a c
    have d := distances_has (x i) hm
    have pos : (0 : ℝ) ≤ (distances (x i) b).lo := Rat.cast_nonneg.mpr (le_max_left _ _)
    exact ⟨a.trans (rpow_le_rpow (div_nonneg pos hu'.le)
      (div_le_div_of_nonneg_right d.1 hu'.le) hp'.le),
      (rpow_le_rpow (div_nonneg (abs_nonneg _) hu'.le)
        (div_le_div_of_nonneg_right d.2 hu'.le) hp'.le).trans c⟩
  rw [div_right_comm,mul_div_assoc]
  simp only [Box.Has,mem_Icc,loss,Ged.residualSum,Finset.sum_div,
    Rat.cast_div,Rat.cast_mul,Rat.cast_natCast,Rat.cast_sum]
  constructor <;> apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg n) <;>
    apply mul_le_mul_of_nonneg_left _ hp'.le
  · exact Finset.sum_le_sum fun i _ ↦ (term i).1
  · exact Finset.sum_le_sum fun i _ ↦ (term i).2

end UnivariateML.GEDLossBox
