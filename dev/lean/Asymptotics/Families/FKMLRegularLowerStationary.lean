module

public import Asymptotics.Families.FKMLRegularWeightedSample
public import Asymptotics.Families.FKMLRegularGain
import all Asymptotics.Families.FKMLRegularGlobal
import all Asymptotics.Families.FKMLRegularLikelihood
public import Asymptotics.Face.ActiveSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# An inward likelihood step from a regular FKML maximum

At a fit strictly above the lower bound a two-sided line is locally
feasible. Its score vanishes exactly. Recenter the quadratic bound
there before taking an inward step of order one over root n.

## Deviations
The observation probabilities at the fit must satisfy the weighted
window conditions. No global concavity is assumed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal RealInnerProductSpace
open Asymptotics.Face
namespace Asymptotics.FKMLRegular.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {q z : Chart} {b : Holds} {w : Ω} {n : ℕ} {v : ScoreSpace}

open Asymptotics.FKMLRegular.Window

private theorem station (hq : q ∈ domain) (hz : z ∈ domain ∩ b.set)
    (hm : IsMaxOn (extendedTotal (observed s hq) logE n w) (domain ∩ b.set) z)
    (hv : ∀ᶠ r : ℝ in 𝓝 0, move z (r • v) ∈ domain ∩ b.set)
    {u W : ℕ → ℝ}
    (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = physical q (s.obs i w) ∧
      Ready z.2.1 z.2.2 (u i) (W i)) :
    (∑ i ∈ Finset.range n, ⟪scoreVector z.2.1 z.2.2 (u i), v⟫) = 0 := by
  have hp : ∀ᶠ r : ℝ in 𝓝 0,
      ∀ i ∈ Finset.range n, 0 < density ((observed s hq).obs i w) (move z (r • v)) := by
    apply (eventually_all_finset _).mpr
    intro i hi
    obtain ⟨hi', heq, hw⟩ := hu i (Finset.mem_range.mp hi)
    have hc : Continuous (fun r : ℝ ↦ ‖r • v‖ * W i) := by fun_prop
    filter_upwards [hv, hc.continuousAt.eventually (ge_mem_nhds
      (by simp : ‖(0 : ℝ) • v‖ * W i < 1 / 100))] with r hr he
    obtain ⟨p, hp, he', _⟩ := Window.inverse hz.1 hi' hw he
    change 0 < density (physical q _) _
    rw [← heq, ← he', density_formula hr.1.1 hp]
    exact weight_pos hr.1 hp
  have hl : IsLocalMax (fun r : ℝ ↦ ∑ i ∈ Finset.range n, logAt z (u i) (r • v)) 0 := by
    filter_upwards [hv, hp] with r hr hh
    have ha := isMaxOn_iff.mp hm _ hr
    have hy (r : ℝ) : (∑ i ∈ Finset.range n, logAt z (u i) (r • v)) =
        ∑ i ∈ Finset.range n, log (density ((observed s hq).obs i w) (move z (r • v))) :=
      Finset.sum_congr rfl fun i hi ↦ by
        rw [logAt, (hu i (Finset.mem_range.mp hi)).2.1]
        rfl
    have h₀ := hp.self_of_nhds
    rw [zero_smul, move_zero] at h₀
    rw [total_real _ _ _ _ (fun i hi ↦ hh i (Finset.mem_range.mpr hi)),
      total_real _ _ _ _ (fun i hi ↦ h₀ i (Finset.mem_range.mpr hi)), EReal.coe_le_coe_iff] at ha
    rw [hy, hy, zero_smul, move_zero]
    exact ha
  exact hl.hasDerivAt_eq_zero (HasDerivAt.fun_sum (u := Finset.range n)
    fun i hi ↦ logAt_deriv hz.1.1 (hu i (Finset.mem_range.mp hi)).1 v)

theorem trial_bound (hq : q ∈ domain) (hz : z ∈ domain ∩ b.set)
    (hm : IsMaxOn (extendedTotal (observed s hq) logE n w) (domain ∩ b.set) z)
    (hv : ∀ᶠ r : ℝ in 𝓝 0, move z (r • v) ∈ domain ∩ b.set)
    {r : ℝ} {W : ℕ → ℝ}
    (hc : ∀ i < n, Center q (s.obs i w) z (W i))
    (hs : ∀ i < n, ‖r • v‖ * W i ≤ 1 / 100) :
    (∑ i ∈ Finset.range n, log (density (physical q (s.obs i w)) z)) ≤
      (∑ i ∈ Finset.range n, log (density (physical q (s.obs i w)) (move z (r • v)))) +
      181 * ‖r • v‖ ^ 2 * (∑ i ∈ Finset.range n, W i ^ 2) := by
  unfold Center at hc
  choose! u hu using hc
  have h₀ := station s hq hz hm hv hu
  have ht (i : ℕ) (hi : i ∈ Finset.range n) :
      log (density (physical q (s.obs i w)) z) + r * ⟪scoreVector z.2.1 z.2.2 (u i), v⟫ ≤
        log (density (physical q (s.obs i w)) (move z (r • v))) + 181 * ‖r • v‖ ^ 2 * W i ^ 2 := by
    obtain ⟨ha, he, hw⟩ := hu i (Finset.mem_range.mp hi)
    have he' := (abs_le.mp (residual_estimate hz.1 ha hw (hs i (Finset.mem_range.mp hi)))).1
    rw [residual, logAt, logAt, move_zero, he, real_inner_smul_right, mul_pow] at he'
    linarith
  have hsum := Finset.sum_le_sum ht
  rwa [Finset.sum_add_distrib, Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum, h₀,
    mul_zero, add_zero] at hsum

end Asymptotics.FKMLRegular.Lower
