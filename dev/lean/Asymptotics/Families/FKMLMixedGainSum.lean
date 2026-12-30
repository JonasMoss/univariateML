module

public import Asymptotics.Families.FKMLMixedGainStep
public import Asymptotics.Families.FKMLMixedResidual
public import Asymptotics.Families.FKMLCriticalPeak
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Summing the FKML likelihood at a moving endpoint

A deterministic bound separates the centered inverse gap, the exact
nonlinear endpoint contrast and the centered residual score. The error
uses the same nonlinear contrast at the same sample and shift.

## Deviations
Fixed scale and shapes, a single fast endpoint and an interior sample.
The guard at the opposite endpoint is required only for a positive shape.
-/

@[expose] public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
open Asymptotics.FKMLFractionalDensity (logDensity)
namespace Asymptotics.FKMLMixed

variable {t r R z : ℝ} {n : ℕ} {p u : ℕ → ℝ}

def logChange (t r : ℝ) (n : ℕ) (p u : ℕ → ℝ) :=
  ∑ i ∈ Finset.range n, (logDensity t r (u i) - logDensity t r (p i))

private theorem pole_sum (t r R : ℝ) (n : ℕ) (p : ℕ → ℝ) :
    (∑ i ∈ Finset.range n, basePole t r (p i)) / R =
      Edge.score (gapLaw t r) (1/t) R n (fun i ↦ gap t r (p i)) 0 := by
  simp only [basePole, poleTerm, add_zero, ← Finset.mul_sum, Finset.sum_sub_distrib,
    Finset.sum_const, Finset.card_range, nsmul_eq_mul, Edge.score, mul_inv_rev,
    ← Finset.sum_mul, div_eq_mul_inv]
  ring

theorem sample_gap_bound (ht : t ∈ Ico (1/2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1/2))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ C > (0 : ℝ), ∀ (n : ℕ) (p u : ℕ → ℝ) (R z : ℝ),
      (∀ i < n, p i ∈ Ioo (0 : ℝ) 1) → (∀ i < n, u i ∈ Ioo (0 : ℝ) 1) →
      (∀ i < n, gap t r (u i) = gap t r (p i) + z/R) →
      (∀ i < n, r ≤ 0 ∨ z/R ≤ (1-p i)^r / 2) →
      let d := fun i ↦ gap t r (p i)
      let v := Edge.score (gapLaw t r) (1/t) R n d 0
      let b := (1/t-1) * Edge.Gaussian.logRemainder R n d z
      |logChange t r n p u - z*v - (z/R)*(∑ i ∈ Finset.range n, remainder t r (p i)) - b| ≤
        (∑ i ∈ Finset.range n, (C + 300 * weight r (p i))) * (z/R)^2 / 2 - ε*b := by
  obtain ⟨C,hC,h⟩ := gap_error_bound (q:=((0,1),t,r)) ht hr hε
  refine ⟨C,hC,?_⟩
  intro n p u R z hp hu he hg
  have hr' : r ∈ Icc (-1:ℝ) 1 := ⟨hr.1,by linarith [hr.2]⟩
  have hi (i) (hi : i ∈ Finset.range n) :
      |gapError t r (p i) (u i)| ≤ (C + 300 * weight r (p i)) * (z/R)^2 / 2 -
        ε * gapRemainder t r (p i) (u i) := by
    have hj := Finset.mem_range.mp hi
    have he' := show gap t r (u i) - gap t r (p i) = z/R by rw [he i hj,add_sub_cancel_left]
    simpa only [he'] using h _ (hp i hj) _ (hu i hj) (by rw [he']; exact hg i hj)
  have hsum := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hi)
  have hb : (∑ i ∈ Finset.range n, gapRemainder t r (p i) (u i)) =
      (1/t-1) * Edge.Gaussian.logRemainder R n (fun i ↦ gap t r (p i)) z := by
    rw [Edge.Gaussian.logRemainder, Finset.mul_sum]
    refine Finset.sum_congr rfl fun i hi ↦ ?_
    have hj := Finset.mem_range.mp hi
    rw [gap_remainder_eq ht hr' (hp i hj) (hu i hj) (he i hj),
      show z / R / gap t r (p i) = z / (R * gap t r (p i)) by
        simp [div_eq_mul_inv, mul_comm, mul_assoc]]
  have ha : (∑ i ∈ Finset.range n, gapError t r (p i) (u i)) =
      logChange t r n p u - (z/R)*(∑ i ∈ Finset.range n, basePole t r (p i)) -
        (z/R)*(∑ i ∈ Finset.range n, remainder t r (p i)) -
        ∑ i ∈ Finset.range n, gapRemainder t r (p i) (u i) := by
    simp only [logChange, Finset.mul_sum, ← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun i hi ↦ ?_
    rw [gapError, he i (Finset.mem_range.mp hi),add_sub_cancel_left,remainder]
    ring
  rw [ha, Finset.sum_sub_distrib, ← Finset.sum_div, ← Finset.sum_mul, ← Finset.mul_sum, hb]
    at hsum
  dsimp only
  rw [← pole_sum, show ∀ x : ℝ, z*(x/R) = z/R*x by intro x; ring]
  exact hsum

end Asymptotics.FKMLMixed
