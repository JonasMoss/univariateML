module

public import Asymptotics.Families.GenBetaFixedRecover
public import Asymptotics.Families.GenBetaJointAffinity
import all Asymptotics.Families.GenBetaJointAffinity

set_option linter.style.header false

/-!
# Hellinger separation at fixed-scale generalized beta truths

Affinity approaching one gives a subsequence of almost everywhere
convergent log densities. On the log distance scale, monotonicity of
their derivatives allows the same conclusion for slopes. Four slopes
identify the regular parameters, so distant trials lose affinity.

## Deviations

The scale stays fixed and the true second beta shape differs from one.
The comparison includes every positive trial triple, even on the
nonidentifiable ridge.
-/

public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaFixed

open GenBetaPowerLocal GenBetaMoving

variable {p : V}

/-- The lattice origin can be chosen anywhere in a set of full measure
in the unit interval. -/
theorem recover_ae {v : ℕ → V} (hp : p ∈ domain)
    (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ logKernel (v n) x) atTop
      (𝓝 (logKernel p x))) :
    Tendsto v atTop (𝓝 p) := by
  have hd := slope_ae hp.1 hv h
  have ht : ∀ᵐ x : ℝ ∂volume, ∀ i : ℕ, 0 < x + i →
      Tendsto (fun n ↦ slopeValue (v n) (x + i)) atTop (𝓝 (slopeValue p (x + i))) :=
    ae_all_iff.mpr fun i ↦
      (measurePreserving_add_right volume (i : ℝ)).quasiMeasurePreserving.ae hd
  obtain ⟨x, hx, hi⟩ := Measure.exists_mem_of_measure_ne_zero_of_ae
    (show volume (Ioo (0 : ℝ) 1) ≠ 0 by simp) (ae_restrict_of_ae ht)
  exact recover hx.1 hp hv (fun i _ ↦ hi i (add_pos_of_pos_of_nonneg hx.1 (Nat.cast_nonneg _)))

/-- Uniform affinity gap off every neighborhood in the ordinary
three-parameter chart. -/
theorem affinity_gap (hp : p ∈ domain) {U : Set V} (hU : U ∈ 𝓝 p) :
    ∃ η > 0, ∀ v ∈ positiveDomain, v ∉ U →
      (∫ x, GenBetaJointAffinity.ratio p 0 v x ∂physicalLaw 0 p) ≤ 1 - η := by
  by_contra! hn
  choose v hv hout ha using fun n : ℕ ↦ hn (1 / ((n : ℝ) + 1)) (by positivity)
  let := physicalLaw_probability hp.1 0
  obtain ⟨f, -, hf⟩ := affinity_subseq
    (fun n ↦ (GenBetaJointAffinity.error_bound hp.1 (hv n) 0).1)
    (fun n ↦ (GenBetaJointAffinity.error_bound hp.1 (hv n) 0).2) ha
  have hm := (density_measurable hp.1 0).ennreal_ofReal
  have ht : Tendsto (v ∘ f) atTop (𝓝 p) := by
    apply recover_ae hp (fun n ↦ hv (f n))
    filter_upwards [(ae_withDensity_iff (μ := volume) hm).mp hf] with x hx
    intro hpos
    have hr := hx (ENNReal.ofReal_ne_zero_iff.mpr (density_pos p hpos))
    simpa only [sub_zero, Function.comp_apply] using (GenBetaJointAffinity.ratio_to_log
      (u := fun _ ↦ 0) (v := v ∘ f) (x := x) hr).2
  obtain ⟨n, hn⟩ := (ht.eventually hU).exists
  exact hout (f n) hn

end Asymptotics.GenBetaFixed
end
