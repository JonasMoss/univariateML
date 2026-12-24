module

public import Asymptotics.Families.FKMLFractionalMoment
public import Asymptotics.Families.FKMLFractionalTransfer
public import Asymptotics.Families.FKMLFractionalDerivative
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Absorbing score errors at a moving support barrier

All reciprocal increments on one side have a common sign. Consequently
even a bound relative to the change in the pole can be absorbed into
the estimating equation. No minimum fitted clearance is assumed.

## Deviations
The per-observation comparison and centering conditions are inputs.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.Edge

namespace Asymptotics.FKMLFractional

theorem absorb {n : ℕ} {A B F E G : ℕ → ℝ} {k d : ℝ}
    (hk : 0 ≤ k) (hk' : k ≤ 1 / 2)
    (hs : (∀ i < n, B i ≤ A i) ∨ (∀ i < n, A i ≤ B i))
    (hz : ∑ i ∈ Finset.range n, E i = 0)
    (he : ∀ i < n, |E i - (A i + F i)| ≤ k * |A i - B i| + d * G i) :
    |∑ i ∈ Finset.range n, A i| ≤ 2 * (|∑ i ∈ Finset.range n, F i| +
      k * |∑ i ∈ Finset.range n, B i| + d * ∑ i ∈ Finset.range n, G i) := by
  have ha : ∑ i ∈ Finset.range n, |A i - B i| =
      |(∑ i ∈ Finset.range n, A i) - ∑ i ∈ Finset.range n, B i| := by
    rw [← Finset.sum_sub_distrib]
    rcases hs with h | h
    · have hp (i) (hi : i ∈ Finset.range n) := sub_nonneg.mpr (h i (Finset.mem_range.mp hi))
      rw [abs_of_nonneg (Finset.sum_nonneg hp)]
      exact Finset.sum_congr rfl fun i hi ↦ abs_of_nonneg (hp i hi)
    · have hp (i) (hi : i ∈ Finset.range n) := sub_nonpos.mpr (h i (Finset.mem_range.mp hi))
      rw [abs_of_nonpos (Finset.sum_nonpos hp), ← Finset.sum_neg_distrib]
      exact Finset.sum_congr rfl fun i hi ↦ abs_of_nonpos (hp i hi)
  have h := (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum (s := Finset.range n) fun i hi ↦ he i (Finset.mem_range.mp hi))
  rw [Finset.sum_sub_distrib, hz, zero_sub, abs_neg, Finset.sum_add_distrib,
    Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum, ha] at h
  let a := ∑ i ∈ Finset.range n, A i
  let b := ∑ i ∈ Finset.range n, B i
  let f := ∑ i ∈ Finset.range n, F i
  have hh : |a| ≤ |a + f| + |f| := by simpa using abs_sub (a + f) f
  linarith only [h, hh, mul_le_mul_of_nonneg_left (abs_sub a b) hk,
    mul_le_mul_of_nonneg_right hk' (abs_nonneg a)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r δ : ℝ}

def Moment (b : ℝ) (f : ℝ → ℝ) : Prop :=
  Measurable f ∧ Integrable f unitLaw ∧ (∫ x, f x ∂unitLaw) = 0 ∧
  ∃ q ∈ Icc (1 : ℝ) 2, 1 < b * q ∧ Integrable (fun x ↦ |f x| ^ q) unitLaw

theorem Moment.small {b : ℝ} {f : ℝ → ℝ} (h : Moment b f) (s : IIDSample P unitLaw) :
    Tendsto (fun i ↦ scaledSum s f b i.1 i.2) (highProbability P) (𝓝 0) := by
  obtain ⟨hm, hi, hz, q, hq, hb, hp⟩ := h
  exact moment_small s hq hb hm hi hz hp

def poleTerm (t r p h : ℝ) :=
  (1 / t - 1) * ((gap t r p + h)⁻¹ - ∫ x, x⁻¹ ∂gapLaw t r)

def basePole (t r p : ℝ) := poleTerm t r p 0

def smoothTerm (t r p : ℝ) := endpointScore t r p / (1 + t / r) - basePole t r p

end Asymptotics.FKMLFractional
