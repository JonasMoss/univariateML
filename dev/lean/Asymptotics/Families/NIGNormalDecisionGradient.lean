module

public import Asymptotics.Families.NIGNormalDecisionLaw
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-! # Exact NIG decisions under a gradient approximation

Use linear coordinates on each cone. If the true chart criterion at
a local optimum has the gradient of the quadratic with a perturbed
score, then that optimum is exactly the projected perturbed score.
A perturbation vanishing in probability therefore also transfers the
component indicators, including the two orientations of the IG face.

## Deviations

The gradient approximation on the scaled chart is an assumption.
This does not establish localization or control the likelihood remainder.
The transfer concerns estimates and exact flags. Likelihood gains require
a separate value approximation.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGNormalDecision
open NIGBoundaryNormalInformation

theorem convex_cone (m : Mask) : Convex ℝ (cone m) := by
  intro x hx y hy a b ha hb _
  refine ⟨?_,?_⟩
  · have hx' := hx.1
    have hy' := hy.1
    cases m with
    | free => trivial
    | location k =>
      simp only [tangent,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul] at hx' hy' ⊢
      rw [hx',hy']
      ring
    | both k =>
      simp only [tangent,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul] at hx' hy' ⊢
      rw [hx'.1,hy'.1,hx'.2,hy'.2]
      constructor <;> ring
  · exact add_nonneg (mul_nonneg ha hx.2) (mul_nonneg hb hy.2)

theorem fit_of_variational {m : Mask} {x u : V} (hx : x ∈ cone m)
    (hv : ∀ y ∈ cone m, ⟪u, y - x⟫ - bil x (y - x) ≤ 0) :
    x = fit m u := by
  apply (unique m u).mp
  refine ⟨hx,fun y hy ↦ ?_⟩
  change objective u y ≤ objective u x
  rcases eq_or_ne y x with h | h
  · exact (congrArg (objective u) h).le
  have he : objective u y - objective u x =
      ⟪u, y - x⟫ - bil x (y - x) - bil (y - x) (y - x)/2 := by
    simp [objective,bil,inner_sub_right]
    ring
  linarith only [he,hv y hy,bil_pos (sub_ne_zero.mpr h)]

/-- The perturbed score may contain the error of the gradient expansion.
Only directions belonging to the linear chart are tested. -/
def Stationary (m : Mask) (x u : V) : Prop :=
  x ∈ cone m ∧ ∃ (L : V → ℝ) (A : V →L[ℝ] ℝ),
    IsLocalMaxOn L (cone m) x ∧ HasFDerivWithinAt L A (cone m) x ∧
      ∀ y ∈ cone m, A (y - x) = ⟪u, y - x⟫ - bil x (y - x)

theorem Stationary.eq_fit {m : Mask} {x u : V} (h : Stationary m x u) :
    x = fit m u := by
  obtain ⟨hx,L,A,hm,hd,he⟩ := h
  apply fit_of_variational hx
  intro y hy
  rw [← he y hy]
  exact hm.hasFDerivWithinAt_nonpos hd
    (sub_mem_posTangentConeAt_of_segment_subset ((convex_cone m).segment_subset hx hy))

/-- Chart estimate and the four indicators read from its exact coordinates. -/
noncomputable def choice (x : V) := (x,flags (component x))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem choice_limit (m : Mask) (s : IIDSample P (gaussianReal 0 1))
    (x u : ℕ → Ω → V) (hx : ∀ n, AEMeasurable (fun ω ↦ choice (x n ω)) P)
    (hu : ∀ n, AEMeasurable (u n) P)
    (he : TendstoInMeasure P (fun n ω ↦ u n ω - normalizedScore s score n ω) atTop
      (fun _ ↦ 0))
    (hs : Tendsto (fun n ↦ P {ω | ¬ Stationary m (x n ω) (u n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ choice (x n ω))
      atTop (fun z ↦ choice (fit m z)) (fun _ ↦ P) law := by
  have hc := joint_of_score m (limit_of_sub_tendstoInMeasure (scoreMoments.clt s) hu he)
  let f := fun r : Report ↦ (r.1,r.2.2.2)
  have hf : Continuous f := by unfold f; fun_prop
  refine limit_of_sub_tendstoInMeasure (hc.continuous_comp hf) hx ?_
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hs
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hω hstat
  change ε ≤ dist (choice (x n ω) - choice (fit m (u n ω))) 0 at hω
  rw [hstat.eq_fit,sub_self,dist_self] at hω
  exact hε.not_ge hω

theorem choice_probability {m : Mask} {x : ℕ → Ω → V}
    (h : TendstoInDistribution (fun n ω ↦ choice (x n ω))
      atTop (fun z ↦ choice (fit m z)) (fun _ ↦ P) law) (c : Component) :
    Tendsto (fun n ↦ P {ω | component (x n ω) = c}) atTop (𝓝 (probability m c)) := by
  rw [← winner_probability]
  apply BinaryDecision.indicator_tendsto
  exact h.continuous_comp (show Continuous (fun r : V × (Component → ℝ) ↦ r.2 c) by fun_prop)

end Asymptotics.NIGNormalDecision
