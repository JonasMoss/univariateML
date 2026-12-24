module

public import Asymptotics.Intrinsic.Drift
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Local.RootDensityRatio

set_option linter.style.header false

/-!
# From a fixed-mass loss to a uniform Hellinger gap

A deterministic reduction for the gain versus loss theorem. Each trial may
have its own loss set and penalty, even along an unbounded sequence of peaks.

## Deviations

The empirical deviation bound for the clipped objective is an input.
Integrability and the required loss set must be supplied. No uniform law
of large numbers or two-window family condition is proved here.
-/

public section

open MeasureTheory Asymptotics.LocalRootExtended

namespace Asymptotics.Intrinsic

variable {X : Type*}

/-- Log contrast clipped below at -2-b, including the zero-density case. -/
noncomputable def clipped (p q : X → ℝ) (b : ℝ) (x : X) : ℝ :=
  if 0 < q x then max (Real.log (q x) - Real.log (p x)) (-2 - b) else -2 - b

theorem increment_floor (p q : X → ℝ) (x : X) : -2 ≤ increment p q x := by
  have hr : 0 ≤ densityRatio p q x := by
    unfold densityRatio
    split
    · exact Real.sqrt_nonneg _
    · exact zero_le_one
  unfold increment
  linarith

theorem clipped_le_increment [MeasurableSpace X] {p q : X → ℝ} {x : X} {b : ℝ}
    (hp : 0 < p x) (hb : 0 ≤ b) : clipped p q b x ≤ increment p q x := by
  have hf : -2 - b ≤ increment p q x := by linarith [increment_floor p q x]
  unfold clipped
  split
  next hq =>
    have h := densityLog_le_ratio (f := p) (g := q) hp hq.le
    rw [densityLog, ite_eq_left hq, EReal.coe_le_coe_iff] at h
    exact max_le (sub_le_iff_le_add'.mpr h) hf
  next => exact hf

/-- A single penalty inequality. The loss event is only needed above two.
The input on the empirical average is the unscaled form of the deviation
bound for clipped / (1+b). -/
theorem penalty_gap [MeasurableSpace X] {P : Measure X} [IsProbabilityMeasure P]
    {p q : X → ℝ} {b δ e avg : ℝ}
    (hp : ∀ᵐ x ∂P, 0 < p x) (hb : 0 ≤ b) (he : 0 ≤ e) (hed : e ≤ δ)
    (hi : Integrable (increment p q) P) (hc : Integrable (clipped p q b) P)
    (hloss : 2 < b → ∃ A : Set X, MeasurableSet A ∧ δ ≤ P.real A ∧
      ∀ x ∈ A, clipped p q b x ≤ -b)
    (hemp : avg ≤ (∫ x, clipped p q b x ∂P) + (1 + b) * e) :
    avg ≤ (∫ x, increment p q x ∂P) + 3 * e := by
  have hu : ∀ᵐ x ∂P, clipped p q b x ≤ increment p q x :=
    hp.mono fun _ hx ↦ clipped_le_increment hx hb
  by_cases h : 2 < b
  · obtain ⟨A, hA, hmass, hbad⟩ := hloss h
    have hiA : Integrable (A.indicator (fun _ ↦ b - 2)) P :=
      (integrable_const _).indicator hA
    have hle : ∀ᵐ x ∂P, clipped p q b x + A.indicator (fun _ ↦ b - 2) x ≤
        increment p q x := by
      filter_upwards [hu] with x hx
      by_cases hxA : x ∈ A
      · rw [Set.indicator_of_mem hxA]
        linarith [hbad x hxA, increment_floor p q x]
      · rwa [Set.indicator_of_notMem hxA, add_zero]
    have hint := integral_mono_ae (f := fun x ↦ clipped p q b x + A.indicator (fun _ ↦ b - 2) x)
      (hc.add hiA) hi hle
    rw [integral_add hc hiA, integral_indicator_const _ hA, smul_eq_mul] at hint
    linarith only [hemp, hint, mul_le_mul_of_nonneg_right (hed.trans hmass) (sub_nonneg.mpr h.le)]
  · linarith only [hemp, integral_mono_ae hc hi hu,
      mul_le_mul_of_nonneg_right (le_of_not_gt h) he]

/-- A data-dependent trial beating truth up to an average error has
small squared Hellinger distance once the scaled empirical error is small. -/
theorem penalty_distance [MeasurableSpace X] {μ : Measure X}
    {p q : X → ℝ} {b δ e avg slack : ℝ}
    (hp : Measurable p) (hq : Measurable q)
    (hpn : ∀ y, 0 ≤ p y) (hqn : ∀ y, 0 ≤ q y)
    (hpi : Integrable p μ) (hqi : Integrable q μ)
    (hp1 : (∫ y, p y ∂μ) = 1) (hq1 : (∫ y, q y ∂μ) = 1)
    (hb : 0 ≤ b) (he : 0 ≤ e) (hed : e ≤ δ) (hfit : -slack ≤ avg)
    (P : Measure X) [IsProbabilityMeasure P]
    (hP : P = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hc : Integrable (clipped p q b) P)
    (hloss : 2 < b → ∃ A : Set X, MeasurableSet A ∧ δ ≤ P.real A ∧
      ∀ x ∈ A, clipped p q b x ≤ -b)
    (hemp : avg ≤ (∫ x, clipped p q b x ∂P) + (1 + b) * e) :
    hellingerSq μ p q ≤ slack + 3 * e := by
  have hpos : ∀ᵐ x ∂P, 0 < p x := by
    rw [hP]
    exact (ae_withDensity_iff hp.ennreal_ofReal).mpr
      (ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h)
  have hr : Integrable (densityRatio p q) P := by
    rw [hP]
    exact densityRatio_integrable hp hq hpn hqn hpi hqi
  have hi : Integrable (increment p q) P :=
    (hr.sub (integrable_const 1)).const_mul 2
  have h := penalty_gap hpos hb he hed hi hc hloss hemp
  rw [hP, mean_increment hp hq hpn hqn hpi hqi hp1 hq1] at h
  linarith only [h, hfit]

end Asymptotics.Intrinsic

end
