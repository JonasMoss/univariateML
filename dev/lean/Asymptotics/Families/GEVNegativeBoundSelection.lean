module

public import Asymptotics.Families.FrechetBoundSelection
public import Asymptotics.Families.GEVNegativeHeldReported

set_option linter.style.header false

/-!
# Exact GEV fits at regular negative shape

For a fixed upper endpoint a, write observations as a minus iid positive
distances. Translation in the reported location coordinate leaves the
fitted domain invariant. The full exterior gap at the centered truth
therefore gives an exact fit on every affine isometric slice through
the translated truth.

## Deviations

The shape is strictly between −1/2 and zero. The selector is pointwise
and may depend on the true parameter. The probability of failure tends
to zero. Uniqueness and exact attainment for each sample size are open
in this argument.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.GEVRegular.Negative

open Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- An exact optimizer with high probability over the full fitted shape
range intersected with any affine isometric reported chart through truth. -/
theorem gev_chart_fit_exists_at {p : V} (hp : p ∈ vectorDomain) (hzero : p 1 = 0)
    (a : ℝ) (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A) (t : F) :
    ∃ m, Frechet.ExtendedMaximizes s
      (fun d z ↦ gevVectorLog (d - a) (Held.chart A (gevReport p + locationShift a) t z))
      (Held.chart A (gevReport p + locationShift a) t ⁻¹' gevVectorDomain) m := by
  have hshift (z : F) : Held.chart A (gevReport p + locationShift a) t z =
      Held.chart A (gevReport p) t z + locationShift a := by
    unfold Held.chart
    abel
  have hdom : Held.chart A (gevReport p + locationShift a) t ⁻¹' gevVectorDomain =
      Held.chart A (gevReport p) t ⁻¹' gevVectorDomain := by
    ext z
    rw [mem_preimage, mem_preimage, hshift, shift_domain]
  rw [hdom]
  simp_rw [hshift, shift_log]
  refine Frechet.gev_chart_fit_exists (GEV.domain_locallyClosed.preimage continuous_physicalV)
    (gevReport_mem hp) s continuous_physicalV.continuousOn (fun _ h ↦ h) measurable_id
    (fun _ _ _ ↦ rfl) ?_ (fun _ hr ↦ gev_vector_full_excludes hp hzero s hr) A ha t
  filter_upwards [all_above_truth_ae hp hzero s] with w hw
  intro i
  have hd : 0 < s.obs i w := by simpa [hzero] using hw i
  have hα : 1 < -p 0 := by linarith [hp.1]
  have hpos : 0 < GEV.distanceDensity (p 2) (-p 0) (s.obs i w) := by
    rw [GEV.distanceDensity, ite_eq_left hd]
    unfold GEV.coefficient
    have hs := hp.2
    have hk := zero_lt_one.trans hα
    positivity
  simp only [id_eq]
  rw [gevReport_truth hp hzero, GEV.logDensity, GEV.density_chart hp.2 hα (by simpa using hd),
    zero_add, ite_eq_left hpos]

/-- All-free global fitting and the efficient reported-coordinate limit. -/
theorem gev_negative_fit_exists_at {p : V} (hp : p ∈ vectorInterior) (hzero : p 1 = 0)
    (a : ℝ) (s : IIDSample P (law (physicalV p))) :
    ∃ m, Frechet.ExtendedMaximizes s (fun d q ↦ gevVectorLog (d - a) q) gevVectorDomain m ∧
      Consistent P m.estimate (gevReport p + locationShift a) ∧
      Efficient P m.estimate (gevReport p + locationShift a)
        (Reparam.targetInformation (gevJacobian p) (Frechet.information (p 0) (p 2))) := by
  let q := gevReport p + locationShift a
  have h := gev_chart_fit_exists_at hp hzero a s (ContinuousLinearMap.id ℝ V) isometry_id q
  have hi : Held.chart (ContinuousLinearMap.id ℝ V) q q = id := by
    funext x
    simp [Held.chart]
  change ∃ m, Frechet.ExtendedMaximizes s
    (fun d z ↦ gevVectorLog (d - a) (Held.chart (ContinuousLinearMap.id ℝ V) q q z))
    (Held.chart (ContinuousLinearMap.id ℝ V) q q ⁻¹' gevVectorDomain) m at h
  rw [hi] at h
  obtain ⟨m, hm⟩ := h
  exact ⟨m, hm, gev_negative_mle_limit_at hp hzero a s m hm⟩

/-- Fix any single reported coordinate at truth and optimize over the
other two. The covariance is the inverse of the free information block. -/
theorem gev_held_fit_exists_at {p : V} (hp : p ∈ vectorInterior) (hzero : p 1 = 0)
    (a : ℝ) (s : IIDSample P (law (physicalV p))) (e : Fin 2 ↪ Fin 3) :
    let q := gevReport p + locationShift a
    let t := Held.freeTruth e q
    let f := Held.chart (Held.includeCoordinates e) q t
    ∃ m, Frechet.ExtendedMaximizes s (fun d z ↦ gevVectorLog (d - a) (f z))
      (f ⁻¹' gevVectorDomain) m ∧ Consistent P m.estimate t ∧ Efficient P m.estimate t
        ((Reparam.targetInformation (gevJacobian p)
          (Frechet.information (p 0) (p 2))).submatrix e e) := by
  intro q t f
  obtain ⟨m, hm⟩ := gev_chart_fit_exists_at hp hzero a s (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e) t
  exact ⟨m, hm, gev_held_mle_limit_near_at hp hzero a s e m (fun _ _ ↦ 0)
    (fun _ _ ↦ le_rfl) (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge])
    hm.near_zero⟩

end Asymptotics.GEVRegular.Negative

end
