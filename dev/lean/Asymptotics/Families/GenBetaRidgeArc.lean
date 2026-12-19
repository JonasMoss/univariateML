module

public import Asymptotics.Families.GenBetaRidgeLocalCorr
public import Asymptotics.Families.GenBetaRidgeGaussian
public import Asymptotics.Basic.CosineGaussian
public import Asymptotics.Basic.Slepian

set_option linter.style.header false

/-! # Short excursions of the stationary Gaussian grid

On a sufficiently short interval the stationary covariance is sandwiched
by two cosine covariances. Slepian's inequality then bounds the chance of
a positive excursion on any finite grid by two planar Gaussian events.
The interval length and the comparisons are uniform in the grid's origin.

## Deviations

The comparison is for one sign on a short log-power interval. It does not
control joint excursions on disjoint intervals.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

open GaussianPolar LindebergReplace

variable {p q : ℝ}

theorem arc_comparison_shift (_hp : 0 < p)
    (hp' : p ^ 2 < 2 * deriv psi 1 / info - 5 / 4)
    (hq : 0 < q) (hq' : 2 * deriv psi 1 / info - 5 / 4 < q ^ 2) :
    ∃ d > (0 : ℝ), q * d ≤ π / 2 ∧ ∀ (s : ℝ) {J : Type*} [Fintype J] (t : J → ℝ),
      (∀ j, t j ∈ Icc 0 d) → ∀ u : ℝ,
      law.real (excursion (range (fun i ↦ p * t i)) u) ≤
        (gridGaussian (fun i ↦ exp (s + t i))).real {x | ∃ i, u < x i} ∧
      (gridGaussian (fun i ↦ exp (s + t i))).real {x | ∃ i, u < x i} ≤
        law.real (excursion (range (fun i ↦ q * t i)) u) := by
  obtain ⟨r, hr, hcorr⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp
    (corr_cos_sandwich hp' hq')
  let d := min r (π / 2 / q)
  have hd : 0 < d := lt_min hr (by positivity)
  have hd' : q * d ≤ π / 2 := (le_div_iff₀' hq).mp (min_le_right _ _)
  refine ⟨d, hd, hd', ?_⟩
  intro s J inst t ht u
  let a := fun i ↦ exp (s + t i)
  have hh (i j : J) :
      cos (q * t j - q * t i) ≤ targetCov (a i) (a j) ∧
      targetCov (a i) (a j) ≤ cos (p * t j - p * t i) := by
    have hb : t j - t i ∈ Metric.closedBall (0 : ℝ) r := by
      rw [Metric.mem_closedBall, Real.dist_eq, sub_zero]
      have hd'' : d ≤ r := min_le_left _ _
      exact abs_le.mpr ⟨by linarith [(ht j).1, (ht i).2], by linarith [(ht i).1, (ht j).2]⟩
    simp only [a, targetCov, (exp_pos _).ne', ↓reduceIte, log_exp,
      add_sub_add_left_eq_sub, ← mul_sub]
    exact hcorr hb
  rw [← cosine_excursion, ← cosine_excursion]
  constructor
  · refine slepian_max (grid_mean a) (cosine_mean _) ?_ ?_ (fun _ ↦ u)
    · intro i
      rw [grid_second, targetCov_self, cosine_second, sub_self, cos_zero]
    · intro i j
      rw [grid_second, cosine_second]
      exact (hh i j).2
  · refine slepian_max (cosine_mean _) (grid_mean a) ?_ ?_ (fun _ ↦ u)
    · intro i
      rw [grid_second, targetCov_self, cosine_second, sub_self, cos_zero]
    · intro i j
      rw [grid_second, cosine_second]
      exact (hh i j).1

theorem arc_comparison (hp : 0 < p)
    (hp' : p ^ 2 < 2 * deriv psi 1 / info - 5 / 4)
    (hq : 0 < q) (hq' : 2 * deriv psi 1 / info - 5 / 4 < q ^ 2) :
    ∃ d > (0 : ℝ), q * d ≤ π / 2 ∧ ∀ {J : Type*} [Fintype J] (t : J → ℝ),
      (∀ j, t j ∈ Icc 0 d) → ∀ u : ℝ,
      law.real (excursion (range (fun i ↦ p * t i)) u) ≤
        (gridGaussian (fun i ↦ exp (t i))).real {x | ∃ i, u < x i} ∧
      (gridGaussian (fun i ↦ exp (t i))).real {x | ∃ i, u < x i} ≤
        law.real (excursion (range (fun i ↦ q * t i)) u) := by
  obtain ⟨d, hd, hd', hh⟩ := arc_comparison_shift hp hp' hq hq'
  refine ⟨d, hd, hd', ?_⟩
  intro J inst t ht u
  simpa only [zero_add] using hh 0 t ht u


/-- On a short log-power interval, an arbitrary grid has an upper bound and a
grid with covering radius at most `h` also has an explicit lower bound. -/
theorem arc_bounds (hp : 0 < p)
    (hp' : p ^ 2 < 2 * deriv psi 1 / info - 5 / 4)
    (hq : 0 < q) (hq' : 2 * deriv psi 1 / info - 5 / 4 < q ^ 2) :
    ∃ d > (0 : ℝ), q * d ≤ π / 2 ∧ ∀ (s T : ℝ), 0 ≤ T → T ≤ d →
      ∀ {J : Type*} [Fintype J] (t : J → ℝ), (∀ j, t j ∈ Icc 0 T) → ∀ u : ℝ, 0 ≤ u →
      (∀ h : ℝ, 0 ≤ h → p * h < π / 2 → (∀ θ ∈ Ioo 0 T, ∃ i, |θ - t i| ≤ h) →
        (p * T) / (2 * π) * exp (-((u / cos (p * h)) ^ 2) / 2) ≤
          (gridGaussian (fun i ↦ exp (s + t i))).real {x | ∃ i, u < x i}) ∧
      (∀ δ : ℝ, 0 ≤ δ → δ < π / 2 →
        (gridGaussian (fun i ↦ exp (s + t i))).real {x | ∃ i, u < x i} ≤
          (q * T + 2 * δ) / (2 * π) * exp (-(u ^ 2) / 2) + exp (-((u / cos δ) ^ 2) / 2)) := by
  obtain ⟨d, hd, hd', hh⟩ := arc_comparison_shift hp hp' hq hq'
  refine ⟨d, hd, hd', ?_⟩
  intro s T hT hT' J inst t ht u hu
  obtain ⟨hl, hr⟩ := hh s t (fun j ↦ ⟨(ht j).1, (ht j).2.trans hT'⟩) u
  have hpq : p ≤ q := by nlinarith
  have hqT : q * T ≤ π / 2 := (mul_le_mul_of_nonneg_left hT' hq.le).trans hd'
  have hpT : p * T ≤ π / 2 := (mul_le_mul_of_nonneg_right hpq hT).trans hqT
  constructor
  · intro h h₀ h₁ hc
    refine le_trans (arc_lower hu (mul_nonneg hp.le hT) hpT (mul_nonneg hp.le h₀) h₁ ?_) hl
    intro θ hθ
    obtain ⟨i, hi⟩ := hc (θ / p) ⟨div_pos hθ.1 hp, (div_lt_iff₀' hp).mpr hθ.2⟩
    refine ⟨p * t i, ⟨i, rfl⟩, ?_⟩
    have ha := mul_le_mul_of_nonneg_left hi hp.le
    rwa [← abs_of_pos hp, ← abs_mul, abs_of_pos hp, mul_sub, mul_div_cancel₀ _ hp.ne'] at ha
  · intro δ hδ hδ'
    refine hr.trans (arc_upper hu (mul_nonneg hq.le hT) hqT hδ hδ' ?_)
    rintro _ ⟨i, rfl⟩
    exact ⟨mul_nonneg hq.le (ht i).1, mul_le_mul_of_nonneg_left (ht i).2 hq.le⟩

end Asymptotics.GenBetaRidge
end
