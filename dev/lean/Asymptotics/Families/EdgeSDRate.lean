module

public import Asymptotics.Families.EdgeSDFamilies
public import Asymptotics.Families.EdgeSDRatio

set_option linter.style.header false

/-! # The two broad-width rates

An exact cancellation occurs at the unique shape with second raw
moment twice the squared mean. At this shape use the second coordinate
of the two-order expansion. Elsewhere the linear coordinate suffices.

## Deviations

The shape is held fixed. The switch of normalization is pointwise and
does not describe a transition under drifting shapes.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

noncomputable def sdRate (q : ℝ) (n : ℕ) : ℝ :=
  if q = 0 then (n : ℝ) ^ 2 else n

noncomputable def sdShift (q A : ℝ) : ℝ :=
  if q = 0 then -A ^ 2 / 2 else -q / 2 * A

theorem sdShift_zero (q A : ℝ) : sdShift q A = 0 ↔ A = 0 := by
  by_cases h : q = 0 <;> simp [sdShift, h]

theorem power_sdRate {v : ℝ} (hv : 0 < v) (n : ℕ) :
    sdRate (sdRatio (halfLaw (power (powerScale v) v) (powerScale v))) n =
      if v = 1 then (n : ℝ) ^ 2 else n := by
  simp only [sdRate, power_sdRatio_eq_zero_iff hv]

theorem student_sdRate {v : ℝ} (hv : 2 < v) (n : ℕ) :
    sdRate (sdRatio (halfLaw (student (studentScale v) v) (studentScale v))) n =
      if v = 4 then (n : ℝ) ^ 2 else n := by
  simp only [sdRate, student_sdRatio_eq_zero_iff hv]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {s : IIDSample P ν} {l φ : ℝ → ℝ} {c q : ℝ}
    {D A r : ℕ → Ω → ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem sd_rate_limit (ht : TendstoInDistribution (sdSample s l φ c q D A r) atTop
    (sdResult l q a) (fun _ ↦ P) spacingLaw) :
    TendstoInDistribution (fun n ω ↦ sdRate q n * (exp (r n ω / sqrt n) - 1))
      atTop (fun w ↦ sdShift q (edgeWidth (a w))) (fun _ ↦ P) spacingLaw := by
  by_cases hq : q = 0
  · subst q
    have h := ht.continuous_comp continuous_snd.snd
    simp only [Function.comp_def, sdSample, sdResult, zero_div, zero_mul, add_zero,
      zero_pow (by decide : 2 ≠ 0), zero_sub] at h
    convert h using 1
    · ext n ω
      simp [sdRate]
      ring
    · ext w
      simp [sdShift]
      ring
  simp only [sdRate, sdShift, ite_eq_right hq]
  exact ht.continuous_comp continuous_snd.fst

end Asymptotics.ThinEdge
