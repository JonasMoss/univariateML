module

public import Asymptotics.Threshold.Contact
public import Asymptotics.Basic.Limit
import Asymptotics.Inference.Pivot

set_option linter.style.header false

/-!
# From a nuisance limit at the minimum to a global joint law

Use the full sample including the observation at the fitted endpoint.
The limiting distribution of the two coordinates can be arbitrary.

## Deviations

A fixed atomless sampling law and a scalar nuisance are assumed. The
theorem requires a joint limit at the minimum for every maximizing
nuisance sequence and unique finite fits on sufficiently large samples
of nonnegative excesses with a single zero.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {Q : Measure (ℝ × ℝ)} [IsProbabilityMeasure Q]

/-- A measurable, eventually unique joint fit and the limit for any pair
that maximizes the inclusive likelihood with probability tending to one. -/
def ContactLaw (s : IIDSample P ν) (ell : ℝ → ℝ → ℝ) (D : Set ℝ)
    (μ θ : ℝ) (Q : Measure (ℝ × ℝ)) [IsProbabilityMeasure Q] : Prop :=
  (∃ m : EstimatorSequence Ω (ℝ × ℝ), ContactMaximizes s ell D m ∧
    ∀ᶠ n in atTop, ∀ᵐ w ∂P, ∀ a, ContactFit (fun i : Fin n ↦ s.obs i w) ell D a ↔
      a = m.estimate n w) ∧
  ∀ m, ContactMaximizes s ell D m →
    Consistent P (fun n w ↦ (m.estimate n w).1) μ ∧
    Consistent P (fun n w ↦ (m.estimate n w).2) θ ∧
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) * ((m.estimate n w).1 - μ), Real.sqrt (n : ℝ) * ((m.estimate n w).2 - θ)))
      atTop id (fun _ ↦ P) Q

theorem contact_law [NullSingletonClass ν] (s : IIDSample P ν)
    {ell : ℝ → ℝ → ℝ} {D : Set ℝ} (hD : IsSigmaCompact D) (hne : D.Nonempty)
    (hc : ContinuousOn (Function.uncurry ell) (Ici 0 ×ˢ D))
    (hd : ∀ q ∈ D, StrictAntiOn (fun y ↦ ell y q) (Ici 0))
    (hu : ∀ᶠ n in atTop, ∀ y : Fin n → ℝ, (∀ i, 0 ≤ y i) → (∃! i, y i = 0) →
      ∃! q, q ∈ D ∧ IsMaxOn (fun z ↦ ∑ i, ell (y i) z) D q)
    {μ θ : ℝ} (hl : ∀ a, JumpMaximizes s ell D a →
      Consistent P a.estimate θ ∧ TendstoInDistribution (fun (n : ℕ) w ↦
        ((n : ℝ) * (sampleMin s n w - μ), rootNError a.estimate θ n w))
        atTop id (fun _ ↦ P) Q) :
    ContactLaw s ell D μ θ Q := by
  obtain ⟨a, ha⟩ := contact_rule s hD hne hc hd hu
  refine ⟨⟨a, ?_, ha⟩, ?_⟩
  · rw [ContactMaximizes, Face.highProbability_iff]
    apply tendsto_const_nhds.congr'
    filter_upwards [ha] with n hn
    exact (ae_iff.mp (hn.mono fun w hw ↦ (hw _).mpr rfl)).symm
  intro m hm
  obtain ⟨he, hnu⟩ := contact_reduction s hd hm
  obtain ⟨hcons, hlim⟩ := hl _ hnu
  let X := fun (n : ℕ) w ↦
    ((n : ℝ) * ((m.estimate n w).1 - μ), Real.sqrt (n : ℝ) * ((m.estimate n w).2 - θ))
  have hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q := by
    apply limit_of_sub_tendstoInMeasure hlim
    · intro n
      exact (((m.measurable_estimate n).fst.sub_const μ).const_mul _).aemeasurable.prodMk
        (((m.measurable_estimate n).snd.sub_const θ).const_mul _).aemeasurable
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (Face.highProbability_iff.mp he) (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    intro w hw eq
    have h : (m.estimate n w).1 = sampleMin s n w := eq
    simp [X, h, rootNError, nuisance, hε.not_ge] at hw
  have hμ := Inference.consistent_of_tight_rate (P := P)
    (X := fun n w ↦ (m.estimate n w).1) (x := μ) tendsto_natCast_atTop_atTop
    (boundedInProbability_of_limit (hX.continuous_comp continuous_fst))
  exact ⟨hμ, hcons, hX⟩

end Asymptotics.Threshold

end
