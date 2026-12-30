module

public import Asymptotics.ExpFamily.FullSupport
public import Asymptotics.ExpFamily.Held.Basic
public import UnivariateML.Family.PearsonIV
import all Asymptotics.ExpFamily.Held.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV with location and scale held

The natural coordinates are precisely (m, ν). The sufficient statistics are
minus the log quadratic and minus the arctangent. Their projections at
the center and at one scale on either side prove positive information.

## Deviations

The conclusions are for fixed location and scale. The one-dimensional
chart covers holding either shape. Existence is eventual almost surely,
and the pointwise limits apply to measurable estimators maximizing with
probability tending to one.
-/

@[expose] public section

open Set Filter MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV

namespace Asymptotics.PearsonIV

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "W" => EuclideanSpace ℝ (Fin 1)

def statistic (μ σ x : ℝ) : V :=
  !₂[-Real.log (1 + ((x - μ) / σ) ^ 2), -Real.arctan ((x - μ) / σ)]

theorem inner_eq (μ σ x : ℝ) (p : V) :
    ⟪statistic μ σ x, p⟫ = tilt (p 0) (p 1) ((x - μ) / σ) := by
  simp [PiLp.inner_apply, RCLike.inner_apply, Fin.sum_univ_two, statistic, tilt]
  ring

theorem statistic_continuous (μ σ : ℝ) : Continuous (statistic μ σ) := by
  unfold statistic
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · change Continuous (fun x : ℝ ↦ -Real.log (1 + ((x - μ) / σ) ^ 2))
    fun_prop (disch := intro x; positivity)
  · change Continuous (fun x : ℝ ↦ -Real.arctan ((x - μ) / σ))
    fun_prop

def domain : Set V := {p | 1 / 2 < p 0}

def model (μ : ℝ) {σ : ℝ} (hs : 0 < σ) : ExpFamily.Model ℝ 2 where
  base := volume
  statistic := statistic μ σ
  measurable_statistic := (statistic_continuous μ σ).measurable
  domain := domain
  isOpen_domain := isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous
  convex_domain := by
    intro x hx y hy a b ha hb hab
    change 1 / 2 < x 0 at hx
    change 1 / 2 < y 0 at hy
    change 1 / 2 < a * x 0 + b * y 0
    rcases ha.eq_or_lt with h | h
    · rw [← h, zero_add] at hab
      simpa [← h, hab] using hy
    · nlinarith [mul_lt_mul_of_pos_left hx h, mul_le_mul_of_nonneg_left hy.le hb]
  partition p := Real.log σ + Real.log (normalizer (p 0) (p 1))
  normalized p hp := by
    simp_rw [inner_eq]
    exact UnivariateML.PearsonIV.normalized μ hs hp (p 1)

theorem logDensity_eq (μ : ℝ) {σ : ℝ} (hs : 0 < σ) (x : ℝ) (p : V) :
    (model μ hs).logDensity x p = logDensity μ σ (p 0) (p 1) x := by
  change ⟪statistic μ σ x, p⟫ - _ = _
  rw [inner_eq]
  rfl

theorem minimal (μ : ℝ) {σ : ℝ} (hs : 0 < σ) {p : V} (hp : p ∈ domain) :
    (model μ hs).MinimalAt p := by
  refine (model μ hs).minimalOfFullSupport
    (inferInstanceAs (volume : Measure ℝ).IsOpenPosMeasure) (statistic_continuous μ σ) ?_ hp
  intro h he
  have hc (x : ℝ) : tilt (h 0) (h 1) ((x - μ) / σ) = 0 := by
    have hh := he x μ
    change ⟪statistic μ σ x, h⟫ = ⟪statistic μ σ μ, h⟫ at hh
    rw [inner_eq, inner_eq] at hh
    simpa [tilt] using hh
  have he₁ : (μ + σ - μ) / σ = 1 := by rw [add_sub_cancel_left, div_self hs.ne']
  have he₂ : (μ - σ - μ) / σ = -1 := by
    rw [show μ - σ - μ = -σ by ring, neg_div, div_self hs.ne']
  have h₁ := hc (μ + σ)
  have h₂ := hc (μ - σ)
  rw [he₁, tilt] at h₁
  rw [he₂, tilt, Real.arctan_neg] at h₂
  norm_num [Real.arctan_one] at h₁ h₂
  have hl : 0 < Real.log 2 := Real.log_pos (by norm_num)
  have h0 : h 0 = 0 := (mul_eq_zero.mp (show Real.log 2 * h 0 = 0 by
    linarith only [h₁, h₂])).resolve_left hl.ne'
  have h1 : h 1 = 0 := (mul_eq_zero.mp (show Real.pi * h 1 = 0 by
    linarith only [h₁, h₂])).resolve_left Real.pi_ne_zero
  ext i
  fin_cases i
  · exact h0
  · exact h1

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {μ σ : ℝ} {hs : 0 < σ} {p : V}

theorem eventually_exists (hp : p ∈ domain) (sample : IIDSample P ((model μ hs).law p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ q ∈ domain,
      IsMaxOn (sampleLogLikelihood sample (model μ hs).logDensity n ω) domain q :=
  (model μ hs).ae_eventually_exists_mle hp (minimal μ hs hp) sample

theorem mle_limit (hp : p ∈ domain) (sample : IIDSample P ((model μ hs).law p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (model μ hs).logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p ((model μ hs).information p) :=
  (model μ hs).mle_limit hp (minimal μ hs hp) sample m hmax

open ExpFamily.Held

/-- The coordinate directions give the two single-shape fits. -/
theorem line_limit {b v : V} {q : W} (hv : v ≠ 0)
    (hp : b + direction v q ∈ domain)
    (sample : IIDSample P (((model μ hs).affineSlice b (direction v)).law q))
    (m : EstimatorSequence Ω W)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ (model μ hs).logDensity x (b + direction v u))
      ((model μ hs).affineSlice b (direction v)).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      (((model μ hs).affineSlice b (direction v)).information q) :=
  (model μ hs).affineSlice_mle_limit_original b (direction v) hp
    (minimal μ hs hp) (direction_injective hv) sample m hmax

theorem line_eventually_exists {b v : V} {q : W} (hv : v ≠ 0)
    (hp : b + direction v q ∈ domain)
    (sample : IIDSample P (((model μ hs).affineSlice b (direction v)).law q)) :
    let F := (model μ hs).affineSlice b (direction v)
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ u ∈ F.domain,
      IsMaxOn (sampleLogLikelihood sample F.logDensity n ω) F.domain u :=
  ((model μ hs).affineSlice b (direction v)).ae_eventually_exists_mle hp
    ((model μ hs).affineSlice_minimal b (direction v) hp (minimal μ hs hp)
      (direction_injective hv)) sample

end

end Asymptotics.PearsonIV
