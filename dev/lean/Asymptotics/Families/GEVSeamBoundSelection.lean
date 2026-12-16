module

public import Asymptotics.Families.GEVSeamReported
public import Asymptotics.Families.FrechetBoundSelection

set_option linter.style.header false

/-!
# Measurable GEV fits at shape zero

At a Gumbel truth the simultaneous gap for the full fitted shape range
passes to each coordinate slice of the standard problem. Rescaling the
selected fit preserves every likelihood comparison on the reported slice,
since each summand gains the same finite log Jacobian.

## Deviations

The sample is standard Gumbel and the likelihood is evaluated on the
location-scale transformed observations. The fixed truth may be used to
construct a measurable sequence. It maximizes the exact extended likelihood
with probability tending to one. No finite-sample uniqueness is asserted.
-/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal Matrix

namespace Asymptotics.GEVRegular.Seam

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "F" => EuclideanSpace ℝ (Fin d)
local notation "p₀" => (!₂[0, 1, 0] : V)

/-- A global fit in the reported coordinates with any subset held at truth. -/
theorem reported_held_fit_exists (μ : ℝ) {σ : ℝ} (hsσ : 0 < σ)
    (s : IIDSample P Frechet.standardLaw) (e : Fin d ↪ Fin 3) :
    ∃ m, Frechet.ExtendedMaximizes s
      (fun x z ↦ reportedLog μ σ x (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) z))
      (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) ⁻¹' seamFitDomain) m := by
  let f := Held.chart (Held.includeCoordinates e) p₀ (Held.freeTruth e p₀)
  let g := Held.chart (Held.includeCoordinates e) (report μ σ p₀)
    (Held.freeTruth e (report μ σ p₀))
  have hp : p₀ ∈ seamFitDomain := seam_truth_mem
  have hex : ∃ m, Frechet.ExtendedMaximizes s (fun x z ↦ seamVectorLog x (f z))
      (f ⁻¹' seamFitDomain) m := by
    refine Frechet.gev_chart_fit_exists
      (Endpoint.GEV.domain_locallyClosed.preimage Frechet.continuous_physicalV)
      hp s Frechet.continuous_physicalV.continuousOn (fun _ h ↦ h) measurable_neg
      (fun _ _ _ ↦ rfl) ?_ (fun _ hr ↦ seam_full_domain_excludes s hr)
      (Held.includeCoordinates e) (Held.includeCoordinates_isometry e) (Held.freeTruth e p₀)
    exact ae_of_all _ fun _ _ ↦ seam_truth_logE _
  obtain ⟨m, hm⟩ := hex
  let M : EstimatorSequence Ω F := ⟨fun n w ↦ freeReport e μ σ (m.estimate n w),
    fun n ↦ (measurable_freeReport e μ σ).comp (m.measurable_estimate n)⟩
  have hfg (z : F) : g (freeReport e μ σ z) = report μ σ (f z) := report_chart e μ σ z
  have hmem (z : F) : g (freeReport e μ σ z) ∈ seamFitDomain ↔ f z ∈ seamFitDomain := by
    rw [hfg, report_domain μ hsσ]
  refine ⟨M, tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro w hbad hgood
  apply hbad
  have hmD : f (m.estimate n w) ∈ seamFitDomain := hgood.1
  refine ⟨(hmem _).mpr hmD, ?_⟩
  intro z hz
  obtain ⟨u, rfl⟩ : ∃ u, freeReport e μ σ u = z :=
    ⟨freeBack e μ σ z, freeReport_back e μ hsσ z⟩
  have hu : f u ∈ seamFitDomain := (hmem u).mp hz
  change (∑ i ∈ Finset.range n, reportedLog μ σ (s.obs i w) (g (freeReport e μ σ u))) ≤
    ∑ i ∈ Finset.range n, reportedLog μ σ (s.obs i w) (g (freeReport e μ σ (m.estimate n w)))
  simp_rw [hfg, log_report μ hsσ _ hu, log_report μ hsσ _ hmD]
  rw [Finset.sum_add_distrib, Finset.sum_add_distrib]
  exact add_le_add_left (hgood.2 (show u ∈ f ⁻¹' seamFitDomain from hu)) _

/-- The identity inclusion gives the full GEV fitting domain. -/
theorem reported_fit_exists (μ : ℝ) {σ : ℝ} (hsσ : 0 < σ)
    (s : IIDSample P Frechet.standardLaw) :
    ∃ m, Frechet.ExtendedMaximizes s (reportedLog μ σ) seamFitDomain m := by
  let e := Function.Embedding.refl (Fin 3)
  have hc : Held.chart (Held.includeCoordinates e) (report μ σ p₀)
      (Held.freeTruth e (report μ σ p₀)) = id := by
    funext z
    ext i
    exact Held.chart_free e (report μ σ p₀) z i
  simpa only [hc, id_eq, preimage_id] using reported_held_fit_exists μ hsσ s e

/-- The exact-fit counterpart to the reported near-maximum law. -/
theorem reported_held_mle_limit (μ : ℝ) {σ : ℝ} (hsσ : 0 < σ)
    (s : IIDSample P Frechet.standardLaw) (e : Fin d ↪ Fin 3) (m : EstimatorSequence Ω F)
    (hm : Frechet.ExtendedMaximizes s
      (fun x z ↦ reportedLog μ σ x (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) z))
      (Held.chart (Held.includeCoordinates e) (report μ σ p₀)
        (Held.freeTruth e (report μ σ p₀)) ⁻¹' seamFitDomain) m) :
    Consistent P m.estimate (Held.freeTruth e (report μ σ p₀)) ∧
      Efficient P m.estimate (Held.freeTruth e (report μ σ p₀))
        (Reparam.targetInformation (reportMatrix e σ) (seamInformation.submatrix e e)) :=
  reported_held_mle_limit_near μ hsσ s e m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

end Asymptotics.GEVRegular.Seam

end
