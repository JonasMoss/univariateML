module

public import Asymptotics.Families.FKMLFractionalChart
import all Asymptotics.Confine.AffinityWindow
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global FKML coordinates on the fitted shape square

The sample uses the true left gap unit and origin. Candidates use free
location and positive scale. At shape one the corresponding support
endpoint is included with its interior limiting density.

## Deviations
The likelihood is interpreted on the stated domain only.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

def domain : Set Chart :=
  {q | 0 < q.1.2 ∧ q.2.1 ∈ Icc (-1 : ℝ) 1 ∧ q.2.2 ∈ Icc (-1 : ℝ) 1}

def trueParam (t r : ℝ) : Chart := ((1, t), t, r)

def tail (a u : ℝ) := if a = 0 then -log u else (1 - u ^ a) / a

def physical (q : Chart) (u : ℝ) :=
  q.1.1 + q.1.2 * (tail q.2.2 (1 - u) - tail q.2.1 u)

def weight (q : Chart) (u : ℝ) :=
  (q.1.2 * (u ^ (q.2.1 - 1) + (1 - u) ^ (q.2.2 - 1)))⁻¹

def contact (q : Chart) (x : ℝ) :=
  (q.2.1 = 1 ∧ x = q.1.1 - q.1.2) ∨ (q.2.2 = 1 ∧ x = q.1.1 + q.1.2)

open Classical in
def density (x : ℝ) (q : Chart) : ℝ :=
  if h : ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = x then weight q h.choose
  else if contact q x then (2 * q.1.2)⁻¹ else 0

def logE (x : ℝ) (q : Chart) := AffinityWindow.logL density x q

variable {q : Chart} {t r x u : ℝ}

theorem tail_deriv (a : ℝ) (hu : 0 < u) :
    HasDerivAt (tail a) (-(u ^ (a - 1))) u := by
  unfold tail
  by_cases h : a = 0
  · subst a
    simp only [↓reduceIte, zero_sub, Real.rpow_neg hu.le, Real.rpow_one]
    exact (Real.hasDerivAt_log hu.ne').neg
  simp only [ite_eq_right h]
  convert (((Real.hasDerivAt_rpow_const (x := u) (p := a) (.inl hu.ne')).const_sub 1).div_const a)
    using 1
  field_simp

theorem physical_deriv (q : Chart) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (physical q) (q.1.2 * (u ^ (q.2.1 - 1) + (1 - u) ^ (q.2.2 - 1))) u := by
  have h := (tail_deriv q.2.2 (sub_pos.mpr hu.2)).comp u ((hasDerivAt_id' u).const_sub 1)
  convert ((h.sub (tail_deriv q.2.1 hu.1)).const_mul q.1.2).const_add q.1.1 using 1
  · rfl
  ring

theorem weight_pos (hq : q ∈ domain) (hu : u ∈ Ioo (0 : ℝ) 1) : 0 < weight q u := by
  unfold weight
  have := hq.1
  have := hu.1
  have := sub_pos.mpr hu.2
  positivity

theorem physical_strictMono (hq : q ∈ domain) : StrictMonoOn (physical q) (Ioo 0 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Ioo _ _)
  · exact fun u hu ↦ (physical_deriv q hu).continuousAt.continuousWithinAt
  intro u hu
  have h := interior_subset hu
  rw [(physical_deriv q h).deriv]
  exact inv_pos.mp (weight_pos hq h)

theorem density_on (hq : q ∈ domain) (hu : u ∈ Ioo (0 : ℝ) 1) :
    density (physical q u) q = weight q u := by
  have h : ∃ v ∈ Ioo (0 : ℝ) 1, physical q v = physical q u := ⟨u, hu, rfl⟩
  rw [density, dite_eq_left h, (physical_strictMono hq).injOn h.choose_spec.1 hu h.choose_spec.2]

theorem density_nonneg (hq : q ∈ domain) (x : ℝ) : 0 ≤ density x q := by
  unfold density
  split
  · rename_i h
    exact (weight_pos hq h.choose_spec.1).le
  have := hq.1
  split <;> positivity

theorem true_mem (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    trueParam t r ∈ domain :=
  ⟨by change 0 < t; linarith [ht.1], ⟨by change -1 ≤ t; linarith [ht.1], ht.2.le⟩,
    ⟨by change -1 ≤ r; linarith [hr.1], hr.2.le⟩⟩

theorem true_gap (ht : 0 < t) (r u : ℝ) : physical (trueParam t r) u = gap t r u := by
  simp only [physical, trueParam, gap, FKMLWindows.opposite, tail, ht.ne', ↓reduceIte]
  rw [mul_sub, mul_div_cancel₀ _ ht.ne']
  ring_nf

end Asymptotics.FKMLGlobal
