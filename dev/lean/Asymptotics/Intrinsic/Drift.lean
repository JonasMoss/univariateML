module

public import Asymptotics.Local.RootDensityRatio
import all Asymptotics.Local.RootDensityRatio
public import Asymptotics.Basic.ExtendedMaximizes

set_option linter.style.header false

/-!
# Exact Hellinger drift and localization

The Hellinger convention is the squared L² distance between square roots,
without a factor of one half. The log likelihood can take the value ⊥.

## Deviations

These are population identities and deterministic inequalities for a
finite sample. No uniform empirical process estimate is assumed or proved.
-/

public section

open MeasureTheory Asymptotics.LocalRootExtended

namespace Asymptotics.Intrinsic

variable {X : Type*} [MeasurableSpace X] {μ : Measure X} {p q : X → ℝ}

/-- The doubled root likelihood increment, zero off the truth support. -/
noncomputable def increment (p q : X → ℝ) (x : X) : ℝ :=
  2 * (densityRatio p q x - 1)

/-- Squared Hellinger distance, including any mass outside the truth support. -/
noncomputable def hellingerSq (μ : Measure X) (p q : X → ℝ) : ℝ :=
  ∫ x, (Real.sqrt (q x) - Real.sqrt (p x)) ^ 2 ∂μ

omit [MeasurableSpace X] in
/-- Pointwise accounting identity, even at a zero of the true density. -/
theorem weighted_increment (hp : ∀ x, 0 ≤ p x) (hq : ∀ x, 0 ≤ q x) (x : X) :
    p x * increment p q x =
      q x - p x - (Real.sqrt (q x) - Real.sqrt (p x)) ^ 2 := by
  by_cases h : 0 < p x
  · have hs : p x * densityRatio p q x = Real.sqrt (q x) * Real.sqrt (p x) := by
      rw [densityRatio, ite_eq_left h, Real.sqrt_div (hq x)]
      have ht := (Real.sqrt_pos.mpr h).ne'
      rw [mul_div_assoc', div_eq_iff ht]
      calc
        _ = Real.sqrt (q x) * p x := mul_comm _ _
        _ = _ := by rw [mul_assoc, ← sq, Real.sq_sqrt (hp x)]
    unfold increment
    nlinarith only [hs, Real.sq_sqrt (hp x), Real.sq_sqrt (hq x)]
  · have hz := le_antisymm (le_of_not_gt h) (hp x)
    simp [hz, Real.sq_sqrt (hq x)]

/-- Exact drift of the doubled increment under the true law. -/
theorem mean_increment (hp : Measurable p) (hq : Measurable q)
    (hpn : ∀ x, 0 ≤ p x) (hqn : ∀ x, 0 ≤ q x)
    (hpi : Integrable p μ) (hqi : Integrable q μ)
    (hp1 : (∫ x, p x ∂μ) = 1) (hq1 : (∫ x, q x ∂μ) = 1) :
    (∫ x, increment p q x ∂(μ.withDensity fun x ↦ ENNReal.ofReal (p x))) =
      -hellingerSq μ p q := by
  have hr := densityRatio_integrable hp hq hpn hqn hpi hqi
  rw [integrable_withDensity_iff_integrable_smul' hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hr
  simp only [ENNReal.toReal_ofReal (hpn _), smul_eq_mul] at hr
  have hi : Integrable (fun x ↦ p x * increment p q x) μ := by
    apply ((hr.sub hpi).const_mul 2).congr
    filter_upwards [] with x
    change 2 * (p x * densityRatio p q x - p x) = p x * increment p q x
    unfold increment
    ring
  have he (x : X) : (Real.sqrt (q x) - Real.sqrt (p x)) ^ 2 =
      (q x - p x) - p x * increment p q x := by
    rw [weighted_increment hpn hqn]
    ring
  rw [integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (hpn _), smul_eq_mul, hellingerSq, he]
  have hsub : Integrable (fun x ↦ q x - p x) μ := hqi.sub hpi
  rw [integral_sub hsub hi, integral_sub hqi hpi, hp1, hq1]
  ring

/-- Centered sum under the true law. -/
noncomputable def fluctuation {ι : Type*} (s : Finset ι) (x : ι → X)
    (μ : Measure X) (p q : X → ℝ) : ℝ :=
  (∑ i ∈ s, increment p q (x i)) -
    s.card * (∫ y, increment p q y ∂(μ.withDensity fun y ↦ ENNReal.ofReal (p y)))

/-- Pathwise upper bound for the full trial likelihood. No division by a
possibly zero trial density or subtraction of two infinities is needed. -/
theorem sample_bound {ι : Type*} (s : Finset ι) (x : ι → X)
    (hp : Measurable p) (hq : Measurable q)
    (hpn : ∀ y, 0 ≤ p y) (hqn : ∀ y, 0 ≤ q y)
    (hpi : Integrable p μ) (hqi : Integrable q μ)
    (hp1 : (∫ y, p y ∂μ) = 1) (hq1 : (∫ y, q y ∂μ) = 1)
    (hx : ∀ i ∈ s, 0 < p (x i)) :
    (∑ i ∈ s, densityLog (q (x i))) ≤
      (((∑ i ∈ s, Real.log (p (x i))) + fluctuation s x μ p q -
        s.card * hellingerSq μ p q : ℝ) : EReal) := by
  calc
    _ ≤ ∑ i ∈ s, ((Real.log (p (x i)) + increment p q (x i) : ℝ) : EReal) :=
      Finset.sum_le_sum fun i hi ↦ densityLog_le_ratio (hx i hi) (hqn _)
    _ = _ := by
      rw [← coe_sum_ereal, Finset.sum_add_distrib, fluctuation,
        mean_increment hp hq hpn hqn hpi hqi hp1 hq1]
      congr 1
      ring

end Asymptotics.Intrinsic

end
