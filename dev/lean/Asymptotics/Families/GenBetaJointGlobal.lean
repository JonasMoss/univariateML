module

public import Asymptotics.Families.GenBetaJointSelection
public import Asymptotics.Families.GenBetaJointAffinity
public import Asymptotics.Families.GenBetaJointKernel
public import Asymptotics.Families.BetaEmpirical

set_option linter.style.header false

/-!
# Global exclusion on every beta slice with a held moving-edge shape

Five interior density values separate all trials outside an arbitrary
neighborhood in the full family. Log concavity in the observation
coordinate turns the resulting affinity gap into one empirical bound
on every strictly feasible trial. Infeasible trials have log likelihood
minus infinity. A continuous left inverse passes the bound to a slice.

## Deviations

The moving-edge shape is held strictly above one. Global attainment and
the uniform comparison are asserted on events of probability tending
to one, at each fixed truth. The consistency result permits total log
likelihood loss tending to zero in probability.
-/

@[expose] public section
open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GenBetaJoint

open GenBetaMoving GenBetaPowerLocal GenBetaJointKernel GenBetaJointAffinity

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {p : V}

section
variable {E : Type*} [TopologicalSpace E] {φ : E → ℝ × V} {ψ : ℝ × V → E} {b : E}

theorem exterior (hp : p ∈ positiveDomain) (hq : 1 < p 2) (ht : φ b = (0, p))
    (he : ∀ z, (φ z).2 2 = p 2) (hi : Function.LeftInverse ψ φ) (hc : Continuous ψ)
    (s : IIDSample P (law p)) :
    ∀ K ∈ 𝓝 b, ∃ δ > 0, ExteriorGap P (extendedTotal s (criterion φ)) (region φ) K δ := by
  intro K hK
  have hU : ψ ⁻¹' K ∈ 𝓝 ((0 : ℝ), p) := by
    rw [← ht]
    exact hc.continuousAt.preimage_mem_nhds (by rwa [hi b])
  obtain ⟨η,hη,hgap⟩ := affinity_gap hp hq hU
  let := physicalLaw_probability hp 0
  let : NullSingletonClass (physicalLaw 0 p) := by unfold physicalLaw; infer_instance
  obtain ⟨hm,hf,hA,hD⟩ := truth hp
  obtain ⟨δ,hδ,G,hG,hcomp⟩ := BetaEmpirical.excludes_event (physicalSample 0 p s) hm hf hA hD hη
  refine ⟨δ / 2, half_pos hδ, fun n ↦ if 0 < n then G n else ∅, ?_, ?_⟩
  · apply hG.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [ite_eq_left hn]
  intro n ω hw z hz
  change ω ∈ (if 0 < n then G n else ∅) at hw
  split_ifs at hw with hn
  swap
  · exact False.elim hw
  refine ⟨b,mem_of_mem_nhds hK,?_⟩
  rw [total_eq, total_eq, ht]
  rw [ite_eq_left (show ∀ i : Fin n, 0 < exp (s.obs i ω) from fun i ↦ exp_pos _)]
  simp only [sub_zero]
  split_ifs with hfeas
  swap
  · rw [EReal.bot_add]
    exact EReal.bot_lt_coe _
  have hv : (φ z).2 ∈ positiveDomain := hz.1
  have hq' : 1 < (φ z).2 2 := (he z).symm ▸ hq
  have hout : φ z ∉ ψ ⁻¹' K := by simpa only [mem_preimage,hi z] using hz.2
  have hsep := hgap (φ z).1 (φ z).2 hv (he z) hout
  have hint := ratio_integrable hp hv (φ z).1
  rw [GenBetaJointAffinity.ratio, integral_indicator measurableSet_Ioi] at hsep
  rw [GenBetaJointAffinity.ratio, integrable_indicator_iff measurableSet_Ioi] at hint
  obtain ⟨hgm,hgc,hgi,hgn⟩ := eligible hv hq' (φ z).1
  have h := hcomp n ω hw (φ z).1 (fun x ↦ logKernel (φ z).2 (x - (φ z).1))
    (by simpa only [physicalSample_obs,zero_add] using hfeas) hgm hgc hgi hgn hint hsep
  simp only [physicalSample_obs,zero_add] at h
  rw [← EReal.coe_add, EReal.coe_lt_coe_iff]
  linarith only [h, mul_pos (show 0 < (n : ℝ) by positivity) hδ]

variable [MeasurableSpace E] [PolishSpace E] [BorelSpace E] [LocallyCompactSpace E]

theorem exists_global_fit (hp : p ∈ positiveDomain) (hq : 1 < p 2) (ht : φ b = (0, p))
    (he : ∀ z, (φ z).2 2 = p 2) (hi : Function.LeftInverse ψ φ) (hc : Continuous ψ)
    (hφ : Continuous φ) (s : IIDSample P (law p)) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion φ)) (region φ) m :=
  fit_of_exterior hp ht hφ (fun z ↦ by rw [he]; exact hq) s (exterior hp hq ht he hi hc s)
end

variable {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E]
  {φ : E → ℝ × V} {ψ : ℝ × V → E} {b : E}

theorem global_near_consistent (hp : p ∈ positiveDomain) (hq : 1 < p 2) (ht : φ b = (0, p))
    (he : ∀ z, (φ z).2 2 = p 2) (hi : Function.LeftInverse ψ φ) (hc : Continuous ψ)
    (hφ : Continuous φ) (s : IIDSample P (law p)) (m : EstimatorSequence Ω E)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion φ)) (region φ) m slack) :
    Consistent P m.estimate b := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  have hb : b ∈ region φ := by simpa [region,ht] using hp
  obtain ⟨δ,hδ,hg⟩ := exterior hp hq ht he hi hc s (region φ ∩ Metric.ball b ε)
    (inter_mem ((open_region hφ).mem_nhds hb) (Metric.ball_mem_nhds b hε))
  have hr := hg.restrict hδ inter_subset_left hs hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hr (fun _ ↦ bot_le)
  intro n
  exact measure_mono (fun ω hw h ↦ (not_lt_of_ge hw) (Metric.mem_ball.mp h.1.2))

theorem global_consistent (hp : p ∈ positiveDomain) (hq : 1 < p 2) (ht : φ b = (0, p))
    (he : ∀ z, (φ z).2 2 = p 2) (hi : Function.LeftInverse ψ φ) (hc : Continuous ψ)
    (hφ : Continuous φ) (s : IIDSample P (law p)) (m : EstimatorSequence Ω E)
    (hm : ExactMaximum P (extendedTotal s (criterion φ)) (region φ) m) :
    Consistent P m.estimate b :=
  global_near_consistent hp hq ht he hi hc hφ s m GenBetaEndpointGlobal.zero_slack
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion φ) (region φ) m from hm))

end Asymptotics.GenBetaJoint
end
