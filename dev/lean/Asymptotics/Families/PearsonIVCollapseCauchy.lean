module

public import Asymptotics.Families.PearsonIVCollapsePairs
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact Cauchy half-tie decisions with both location and scale free

At the critical multiplicity, pairing bounds the likelihood by the
collapse value. Attainment requires all remaining observations to
coincide. For those balanced two-cluster samples the complete family
of maximizing points lies on an open semicircle.

## Deviations

This result concerns the fixed shape m = 1, ν = 0. It makes no claim
that the same plateau persists if either shape is fitted.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Collapse

variable {n : ℕ} {x : Fin n → ℝ} {t μ σ u : ℝ}

theorem symmetric_pairs (he : margin x t 1 = 0) (μ : ℝ) (hs : 0 < σ) :
    logLik x μ σ 1 0 ≤ face x t 0 1 0 ∧
    (logLik x μ σ 1 0 = face x t 0 1 0 ↔
      ∀ i, x i ≠ t → σ ^ 2 + (t - μ) * (x i - μ) = 0) := by
  rw [logLik, sum_pairs he (logDensity μ σ 1 0), pair_face he]
  have hp (i : Fin n) (hi : i ∈ off x t) :=
    pair_symmetric (y := x i) (t := t) (Finset.mem_filter.mp hi).2 hs μ
  refine ⟨Finset.sum_le_sum (fun i hi ↦ (hp i hi).1), ?_⟩
  rw [Finset.sum_eq_sum_iff_of_le (fun i hi ↦ (hp i hi).1)]
  exact ⟨fun h i hi ↦ (pair_symmetric hi hs μ).2.mp
    (h i (Finset.mem_filter.mpr ⟨Finset.mem_univ _, hi⟩)),
    fun h i hi ↦ (hp i hi).2.mpr (h i (Finset.mem_filter.mp hi).2)⟩

theorem cauchy_max_iff (he : margin x t 1 = 0) (μ : ℝ) (hs : 0 < σ) :
    (∀ b s : ℝ, 0 < s → logLik x b s 1 0 ≤ logLik x μ σ 1 0) ↔
      ∀ i, x i ≠ t → σ ^ 2 + (t - μ) * (x i - μ) = 0 := by
  obtain ⟨h₁, h₂⟩ := symmetric_pairs he μ hs
  rw [← h₂]
  constructor
  · intro h
    apply h₁.antisymm
    exact le_of_tendsto (path_limit he 0 0)
      (eventually_mem_nhdsWithin.mono fun s hs ↦ h _ s hs)
  intro hh b s hs'
  exact (symmetric_pairs he b hs').1.trans_eq hh.symm

theorem cauchy_plateau (he : margin x t 1 = 0) (hu : ∀ i, x i ≠ t → x i = u)
    (hs : 0 < σ) (hc : σ ^ 2 = (μ - t) * (u - μ)) :
    ∀ b s : ℝ, 0 < s → logLik x b s 1 0 ≤ logLik x μ σ 1 0 := by
  apply (cauchy_max_iff he μ hs).mpr
  intro i hi
  rw [hu i hi, hc]
  ring

theorem cauchy_half_iff (hn : 0 < n) (he : margin x t 1 = 0) :
    (∃ μ σ : ℝ, 0 < σ ∧ ∀ b s : ℝ, 0 < s → logLik x b s 1 0 ≤ logLik x μ σ 1 0) ↔
    ∃ u ≠ t, ∀ i, x i ≠ t → x i = u := by
  constructor
  · rintro ⟨μ, σ, hs, h⟩
    obtain ⟨j, hj⟩ := off_center hn he
    have hh := (cauchy_max_iff he μ hs).mp h
    have he' := hh j hj
    have ht : t - μ ≠ 0 := by
      intro hz
      rw [hz, zero_mul, add_zero] at he'
      exact (sq_pos_of_pos hs).ne' he'
    refine ⟨x j, hj, fun i hi ↦ ?_⟩
    exact sub_eq_zero.mp ((mul_eq_zero.mp
      (show (t - μ) * (x i - x j) = 0 by linarith [hh i hi])).resolve_left ht)
  rintro ⟨u, hu, hh⟩
  have hs : 0 < |u - t|/2 := half_pos (abs_pos.mpr (sub_ne_zero.mpr hu))
  refine ⟨(u + t) / 2, |u - t|/2, hs, cauchy_plateau he hh hs ?_⟩
  rw [div_pow, sq_abs]
  ring

end Collapse

end
end Asymptotics.PearsonIV.Mixed
end
