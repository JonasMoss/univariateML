module

public import UnivariateML.Family.BP3Stieltjes
public import UnivariateML.Family.BP2BinomialPeaks
import all UnivariateML.Family.BP2BinomialPeaks
import all UnivariateML.Family.BP2Representation
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Binomial forward-difference zeros counted with multiplicity

The normalized real forward difference is analytic on the open ray
containing all feasible sizes. Every finite set of points on this ray
satisfies the order bound, including the entire finite zero set.

## Deviations

These results concern the forward difference. The continuous profile
score is a different transform.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory

namespace UnivariateML.BP2

open BinomialSize (mean variance)

noncomputable section

variable {n : ℕ} {x : Fin n → ℕ}

/-- On the counting ray the analytic order computes the usual root multiplicity. -/
theorem analyticOnNhd_transform (x : Fin n → ℕ) (hn : 0 < n) :
    AnalyticOnNhd ℝ (transform x) (Ioi (upper x - 1)) := by
  intro z hz
  have h : upper x < z + 1 := sub_lt_iff_lt_add.mp hz
  have hm : mean x + 1 ≤ upper x := le_max_right _ _
  have hμ := mean_nonneg x
  have hp : 0 < z := by linarith
  have he : differenceFormula x =ᶠ[𝓝 z] transform x := by
    filter_upwards [lt_mem_nhds (show upper x - 1 < z from hz)] with t ht
    exact (transform_eq_formula x (sub_lt_iff_lt_add.mp ht)).symm
  refine AnalyticAt.congr ?_ he
  have hlog {u : ℝ → ℝ} (hu : AnalyticAt ℝ u z) (hpos : 0 < u z) :
      AnalyticAt ℝ (fun t ↦ log (u t)) z :=
    (analyticAt_log hpos).comp hu
  have hH {u : ℝ → ℝ} (hu : AnalyticAt ℝ u z) (hpos : 0 < u z) :
      AnalyticAt ℝ (fun t ↦ H (u t)) z :=
    hu.fun_mul (hlog hu hpos)
  have hz' : AnalyticAt ℝ (fun t ↦ t + 1) z := analyticAt_id.add analyticAt_const
  unfold differenceFormula
  apply AnalyticAt.fun_sub
  · apply AnalyticAt.fun_add
    · apply AnalyticAt.fun_div _ analyticAt_const (by exact_mod_cast hn.ne')
      apply Finset.analyticAt_fun_sum
      intro i _
      have hi : (x i : ℝ) ≤ upper x :=
        (by exact_mod_cast le_maxCount x i : (x i : ℝ) ≤ maxCount x).trans (le_max_left _ _)
      exact (hlog hz' (by linarith)).fun_sub
        (hlog (u := fun t ↦ t + 1 - (x i : ℝ)) (hz'.sub analyticAt_const) (by linarith))
    · exact (hH (u := fun t ↦ t + 1 - mean x) (hz'.sub analyticAt_const) (by linarith)).fun_sub
        (hH (u := fun t ↦ t - mean x) (analyticAt_id.sub analyticAt_const) (by linarith))
  · exact (hH hz' (by linarith)).fun_sub (hH analyticAt_id hp)

private lemma order_shift (x : Fin n → ℕ) (z : ℝ) :
    analyticOrderAt (transform x) z =
      analyticOrderAt (Stieltjes.transform (kernel x) 0 (upper x)) (z + 1) := by
  have he : transform x =
      (Stieltjes.transform (kernel x) 0 (upper x)) ∘ (fun t ↦ t + 1) := by
    funext t
    rw [Function.comp_apply, Stieltjes.transform, setIntegral_eq_integral_of_forall_compl_eq_zero
      (fun y hy ↦ by rw [kernel_eq_zero_off x hy, zero_div])]
    rfl
  rw [he]
  exact analyticOrderAt_comp_of_deriv_ne_zero
    (show AnalyticAt ℝ (fun t ↦ t + 1) z from analyticAt_id.add analyticAt_const)
    (by simp)

private theorem sum_order_le {s : List ℝ} (hn : 0 < n) (hv : variance x < mean x)
    (hs : Stieltjes.SignSeparated (kernel x) 0 (upper x) s)
    (S : Finset ℝ) (hS : ∀ z ∈ S, upper x - 1 < z) :
    ∑ z ∈ S, analyticOrderAt (transform x) z ≤ ((s.length - 1 : ℕ) : ℕ∞) := by
  let e : ℝ ↪ ℝ := ⟨fun z ↦ z + 1, fun _ _ h ↦ add_right_cancel h⟩
  have he : ∀ c ∈ S.map e, upper x < c := by
    intro c hc
    obtain ⟨z, hz, rfl⟩ := Finset.mem_map.mp hc
    exact sub_lt_iff_lt_add.mp (hS z hz)
  have h := Stieltjes.sum_order_le_of_integral_eq_zero (integrable_kernel x).integrableOn
    (restricted_kernel_nonzero x hn hv) hs (restricted_kernel_integral x) _ he
  rw [Finset.sum_map] at h
  simp_rw [order_shift]
  exact h

/-- The real forward difference has at most three zeros with multiplicity. -/
theorem transform_sum_order_le_three (x : Fin n → ℕ) (hn : 0 < n)
    (hv : variance x < mean x) (S : Finset ℝ) (hS : ∀ z ∈ S, upper x - 1 < z) :
    ∑ z ∈ S, analyticOrderAt (transform x) z ≤ 3 := by
  obtain ⟨s, hs, h⟩ := kernel_four_separators x hn
  exact (sum_order_le hn hv h S hS).trans (by exact_mod_cast (show s.length - 1 ≤ 3 by omega))

/-- Below the mean plus one the bound drops to two. At equality it drops to one. -/
theorem transform_sum_order_near_mean (x : Fin n → ℕ) (hn : 0 < n)
    (hv : variance x < mean x) (S : Finset ℝ) (hS : ∀ z ∈ S, upper x - 1 < z) :
    ((maxCount x : ℝ) < mean x + 1 → ∑ z ∈ S, analyticOrderAt (transform x) z ≤ 2) ∧
      ((maxCount x : ℝ) = mean x + 1 → ∑ z ∈ S, analyticOrderAt (transform x) z ≤ 1) := by
  constructor
  · intro hm
    obtain ⟨s, hs, h⟩ := kernel_three_separators x hn hm
    exact (sum_order_le hn hv h S hS).trans (by exact_mod_cast (show s.length - 1 ≤ 2 by omega))
  · intro hm
    obtain ⟨s, hs, h⟩ := kernel_two_separators x hn hm
    exact (sum_order_le hn hv h S hS).trans (by exact_mod_cast (show s.length - 1 ≤ 1 by omega))

end
end UnivariateML.BP2
