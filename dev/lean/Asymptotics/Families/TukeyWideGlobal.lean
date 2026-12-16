module

public import Asymptotics.Families.TukeyWideWald
public import Asymptotics.Families.TukeyWideAttain
public import Asymptotics.Families.TukeyPositiveUnique

set_option linter.style.header false

/-! # Global Tukey lambda fits below the uniform face

The fitted branch has a lower shape bound exactly when both shape and
location vary. Separation on this branch gives existence with probability
tending to one and consistency of measurable near maximizers. For fixed
nonnegative shape, strict concavity also gives uniqueness.

## Deviations

These are pointwise statements in probability. They do not prove almost
sure eventual attainment, a convergence rate, or uniqueness for free shape.
The near-maximizer corollaries use total log-likelihood error tending to
zero in probability.
-/

public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular
open Frechet (ExtendedMaximizes ExtendedNearMaximizes)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : ℕ} {p : V}

theorem trialDomain_locallyClosed (e : Fin k ↪ Fin 3) : IsLocallyClosed (trialDomain e) := by
  unfold trialDomain
  split
  · exact fitDomain_locallyClosed
  · exact wideDomain_locallyClosed

/-- Global fit on the original coordinates, including truth at the lower bound. -/
theorem full_global (hp : p ∈ fitDomain) (hl : p 2 < 1) (s : IIDSample P (law p)) :
    (∃ m, ExtendedMaximizes s logE fitDomain m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s logE fitDomain m slack → Consistent P m.estimate p := by
  apply wide_attainment hl s (fun _ h ↦ fit_wide h) hp fitDomain_locallyClosed
  apply wide_excludes (fit_wide hp) hl s (fun _ h ↦ fit_wide h)
  left
  refine ⟨-1,?_⟩
  rintro _ ⟨q,hq,rfl⟩
  exact hq.2.1

/-- Every held-coordinate fit on the actual fitted branch, in reported coordinates. -/
theorem slice_global (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (hl : p 2 < 1)
    (s : IIDSample P (law p)) :
    (∃ m, ExtendedMaximizes s (fun x z ↦ logE x (slice e p z)) (slice e p ⁻¹' trialDomain e) m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z))
          (slice e p ⁻¹' trialDomain e) m slack → Consistent P m.estimate (Held.freeTruth e p) :=
  wide_slice_attainment hl s (trialDomain_wide e) hp (trialDomain_locallyClosed e) e
    (trialDomain_excludes e hp hl s)

/-- The bounded-shape formulation used by the earlier negative and logistic results. -/
theorem fitted_slice_global (e : Fin k ↪ Fin 3) (hp : p ∈ fitDomain) (hl : p 2 < 1)
    (s : IIDSample P (law p)) :
    (∃ m, ExtendedMaximizes s (fun x z ↦ logE x (slice e p z)) (slice e p ⁻¹' fitDomain) m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z))
          (slice e p ⁻¹' fitDomain) m slack → Consistent P m.estimate (Held.freeTruth e p) := by
  apply wide_slice_attainment hl s (fun _ h ↦ fit_wide h) hp fitDomain_locallyClosed e
  intro r hr
  obtain ⟨δ,hδ,hE⟩ := cutoff_excludes (fit_wide hp) hl s (le_refl 1) hr
  exact ⟨δ,hδ,hE.mono (fun _ h ↦ ⟨⟨fit_wide h.1.1,h.1.1.2.1⟩,h.2⟩) le_rfl⟩

/-- Unique global maximization with probability tending to one, with no
external assumption that maximizers exist or can be selected. -/
theorem fixed_shape_global_unique (hs : 0 < p 1) (hl : 0 ≤ p 2) (hu : p 2 < 1)
    (s : IIDSample P (law p)) (e : Fin k ↪ Fin 3) (he : 2 ∉ range e) :
    Tendsto (fun n ↦ P {w | ¬ ∃! z, z ∈ slice e p ⁻¹' fitDomain ∧
      IsMaxOn (fun q ↦ ∑ i ∈ Finset.range n, logE (s.obs i w) (slice e p q))
        (slice e p ⁻¹' fitDomain) z}) atTop (𝓝 0) := by
  obtain ⟨m,hm⟩ := (fitted_slice_global e ⟨hs,by linarith,hu.le⟩ hu s).1
  exact fixed_shape_unique hs hl hu s e he m hm

end Asymptotics.TukeyLambdaRegular
