module

public import Asymptotics.Basic.GaussianPolar

set_option linter.style.header false

/-! # Exceedance bounds for a finite or continuous Gaussian arc

The projections of a Gaussian pair onto unit vectors at angles in an
interval give the process with cosine covariance. Sectors provide
upper and lower probability bounds without counting upcrossings.

## Deviations

The angle interval starts at zero and has length at most pi over two.
For the lower bound, the tested set of angles covers the interval to
the specified accuracy. It need not be a regular grid.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GaussianPolar
noncomputable section

def projection (p : ℝ × ℝ) (t : ℝ) := p.1 * cos t + p.2 * sin t

def excursion (S : Set ℝ) (u : ℝ) := {p | ∃ t ∈ S, u < projection p t}

theorem measurableSet_excursion (S : Set ℝ) (u : ℝ) : MeasurableSet (excursion S u) := by
  have he : excursion S u = ⋃ t ∈ S, {p | u < projection p t} := by
    ext p
    simp [excursion]
  rw [he]
  exact (isOpen_biUnion fun t _ ↦
    isOpen_lt continuous_const (by unfold projection; fun_prop)).measurableSet

variable {S : Set ℝ} {u T h δ : ℝ}

theorem projection_polar {p : ℝ × ℝ} (hp : p ∈ polarCoord.source) (t : ℝ) :
    projection p t = (polarCoord p).1 * cos ((polarCoord p).2 - t) := by
  have he : p = ((polarCoord p).1 * cos (polarCoord p).2,
      (polarCoord p).1 * sin (polarCoord p).2) := (polarCoord.left_inv hp).symm
  unfold projection
  obtain ⟨h₁, h₂⟩ := Prod.mk.inj (show (p.1, p.2) = _ from he)
  rw [cos_sub, h₁, h₂]
  ring

private theorem cos_bound {x : ℝ} (hd : 0 ≤ δ) (hd' : δ ≤ π / 2)
    (hx : δ ≤ |x|) (hx' : |x| ≤ π + π / 2) : cos x ≤ cos δ := by
  rw [← cos_abs x]
  rcases le_total |x| π with h | h
  · exact cos_le_cos_of_nonneg_of_le_pi hd h hx
  rw [← cos_two_pi_sub |x|]
  exact cos_le_cos_of_nonneg_of_le_pi hd (by linarith) (by linarith)

theorem arc_lower (hu : 0 ≤ u) (hT : 0 ≤ T) (hT' : T ≤ π / 2)
    (hh : 0 ≤ h) (hh' : h < π / 2) (hc : ∀ θ ∈ Ioo 0 T, ∃ t ∈ S, |θ - t| ≤ h) :
    T / (2 * π) * exp (-((u / cos h) ^ 2) / 2) ≤ law.real (excursion S u) := by
  have hh'' : 0 < cos h := cos_pos_of_mem_Ioo ⟨by linarith [pi_pos], hh'⟩
  have he := sector_probability (div_nonneg hu hh''.le) (neg_nonpos.mpr pi_pos.le)
    (show T ≤ π by linarith [pi_pos]) hT
  rw [sub_zero] at he
  rw [← he]
  refine measureReal_mono ?_
  rintro p ⟨hp, hr, hθ⟩
  obtain ⟨t, ht, hx⟩ := hc _ hθ
  have h₁ : 0 < (polarCoord p).1 := (polarCoord.map_source hp).1
  have h₂ : cos h ≤ cos ((polarCoord p).2 - t) := by
    rw [← cos_abs ((polarCoord p).2 - t)]
    exact cos_le_cos_of_nonneg_of_le_pi (abs_nonneg _) (by linarith [pi_pos]) hx
  refine ⟨t, ht, ?_⟩
  rw [projection_polar hp]
  exact ((div_lt_iff₀ hh'').mp hr).trans_le (mul_le_mul_of_nonneg_left h₂ h₁.le)

theorem arc_upper (hu : 0 ≤ u) (hT : 0 ≤ T) (hT' : T ≤ π / 2)
    (hd : 0 ≤ δ) (hd' : δ < π / 2) (hs : S ⊆ Icc 0 T) :
    law.real (excursion S u) ≤ (T + 2 * δ) / (2 * π) * exp (-(u ^ 2) / 2) +
      exp (-((u / cos δ) ^ 2) / 2) := by
  have hd'' : 0 < cos δ := cos_pos_of_mem_Ioo ⟨by linarith [pi_pos], hd'⟩
  have he := sector_probability hu (show -π ≤ -δ by linarith [pi_pos])
    (show T + δ ≤ π by linarith) (by linarith)
  rw [show T + δ - -δ = T + 2 * δ by ring] at he
  have ha : law.real (excursion S u) = law.real (polarCoord.source ∩ excursion S u) := by
    apply measureReal_congr
    filter_upwards [source_ae] with p hp
    simp only [mem_inter_iff, hp, true_and]
  rw [ha, ← he, ← radius_probability (div_nonneg hu hd''.le)]
  refine le_trans (measureReal_mono ?_) (measureReal_union_le _ _)
  rintro p ⟨hp, t, ht, he'⟩
  rw [projection_polar hp] at he'
  obtain ⟨ht₁, ht₂⟩ := hs ht
  have hr : 0 < (polarCoord p).1 := (polarCoord.map_source hp).1
  by_cases h : δ ≤ |(polarCoord p).2 - t|
  · right
    have hθ : (polarCoord p).2 ∈ Ioo (-π) π := (polarCoord.map_source hp).2
    have hh : |(polarCoord p).2 - t| ≤ π + π / 2 :=
      abs_le.mpr ⟨by linarith [hθ.1], by linarith [hθ.2]⟩
    exact (div_lt_iff₀ hd'').mpr
      (he'.trans_le (mul_le_mul_of_nonneg_left (cos_bound hd hd'.le h hh) hr.le))
  left
  obtain ⟨h₁, h₂⟩ := abs_lt.mp (lt_of_not_ge h)
  exact ⟨hp, he'.trans_le (mul_le_of_le_one_right hr.le (cos_le_one _)),
    by linarith, by linarith⟩


end
end Asymptotics.GaussianPolar
end
