module

public import Asymptotics.Families.SkewStudentLimit
public import Asymptotics.Local.OneBound

set_option linter.style.header false

/-!
# Global skew Student fits with a free degrees-of-freedom parameter

In the physical coordinates ξ, ω, α, ν the fitted constraint is ν ≥ 1.
The density is smooth on both sides of 1. Every free coordinate slice
inherits the exterior gap, with the same radius and margin.

## Deviations

Fixed truths and correctly held coordinates. The result concerns measurable
exact fits with vanishing failure probability. It gives no uniformity in ν
and assumes no particular numerical search procedure.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.SkewStudentCDF

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

theorem convex_slice_fit (e : Fin k ↪ Fin 4) (p : V) :
    Convex ℝ (slice e p ⁻¹' fitDomain) := by
  intro x hx y hy a b ha hb hab
  have h : slice e p (a • x + b • y) = a • slice e p x + b • slice e p y := by
    unfold slice Held.chart
    rw [map_sub, map_add, map_smul, map_smul, map_sub, map_sub]
    simp only [smul_add, smul_sub]
    have hp (q : V) : a • q + b • q = q := by rw [← add_smul, hab, one_smul]
    nth_rw 1 [← hp p]
    nth_rw 1 [← hp (Held.includeCoordinates e (Held.freeTruth e p))]
    abel
  change slice e p _ ∈ fitDomain
  rw [h]
  have hc : Convex ℝ fitDomain :=
    (convex_halfSpace_gt (EuclideanSpace.proj (𝕜 := ℝ) (ι := Fin 4) 1).toLinearMap.isLinear 0).inter
      (convex_halfSpace_ge (EuclideanSpace.proj (𝕜 := ℝ) (ι := Fin 4) 3).toLinearMap.isLinear 1)
  exact hc hx hy ha hb hab

theorem slice_gap (hp : p ∈ fitDomain) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (r : ℝ) (hr : 0 < r) :
    ∃ δ > 0, Excludes P (meanGap s (fun x z ↦ logDensity x (slice e p z)) (Held.freeTruth e p))
      ((slice e p ⁻¹' fitDomain) \ Metric.ball (Held.freeTruth e p) r) δ := by
  obtain ⟨δ, hδ, G, hG, h⟩ := excludes_outside_ball hp s hr
  refine ⟨δ, hδ, G, hG, ?_⟩
  intro n ω hω z hz
  have he := (slice_isometry e p).dist_eq z (Held.freeTruth e p)
  rw [slice_truth] at he
  have hn : slice e p z ∉ Metric.ball p r :=
    fun hz' ↦ hz.2 (Metric.mem_ball.mpr (he ▸ Metric.mem_ball.mp hz' : dist z _ < r))
  simp only [meanGap, slice_truth]
  exact h n ω hω _ ⟨hz.1, hn⟩

theorem slice_lower (hp : p ∈ fitDomain) (hν : p 3 = 1)
    (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i = 3) :
    ∀ᶠ z in 𝓝 (Held.freeTruth e p), z ∈ slice e p ⁻¹' fitDomain ↔
      0 ≤ ⟪EuclideanSpace.single i (1 : ℝ), z - Held.freeTruth e p⟫ := by
  have hc := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 1).comp
    (slice_isometry e p).continuous
  have ht : 0 < slice e p (Held.freeTruth e p) 1 := by rw [slice_truth]; exact hp.1
  filter_upwards [hc.continuousAt.eventually (lt_mem_nhds ht)] with z hz
  have he : slice e p z 3 = z i := hi ▸ Held.chart_free e p z i
  have hf : Held.freeTruth e p i = 1 := by change p (e i) = 1; rw [hi, hν]
  change 0 < slice e p z 1 ∧ 1 ≤ slice e p z 3 ↔ _
  change 0 < slice e p z 1 at hz
  rw [and_iff_right hz, he]
  simp [EuclideanSpace.inner_single_left, PiLp.sub_apply, hf, sub_nonneg]

/-- All masks retaining ν, including the all-free fit, at the lower bound. -/
theorem slice_bound (hp : p ∈ fitDomain) (hν : p 3 = 1)
    (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i = 3) :
    GlobalBoundLaw s (fun x z ↦ logDensity x (slice e p z)) (slice e p ⁻¹' fitDomain)
      (Held.freeTruth e p) (EuclideanSpace.single i 1) ((information p).submatrix e e) := by
  have hp' := fitDomain_subset hp
  let := probability hp'
  obtain ⟨h⟩ := localLikelihood hp'
  have ha := Held.includeCoordinates_isometry e
  have h' := Held.local_restrict h _ ha (Held.freeTruth e p)
  have hJ := Held.scoreMoments_restrict (scoreMoments hp') _ ha.injective
  have hm := Held.mean_hessian_restrict h (Held.includeCoordinates e) (mean_hessian hp')
  rw [Held.includeCoordinates_information] at hJ hm
  refine h'.global_bound_limit ?_ ?_ s _ ?_ (convex_slice_fit e p) (slice_lower hp hν e i hi)
    (fun q hq ↦ (logDensity_continuous hq).measurable) (slice_gap hp s e)
  · simpa only [Held.point, parameter, Held.chart, sub_self, map_zero, add_zero] using hJ
  · simpa only [Held.point, parameter, Held.chart, sub_self, map_zero, add_zero] using hm
  · intro he
    simpa using congrArg (fun u : F ↦ u i) he

/-- In the interior the global fit exists and is unique with high probability.
Every such fitting sequence has the efficient Gaussian limit. -/
theorem slice_interior (hp : p ∈ fitInterior) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4) :
    let L := fun x z ↦ logDensity x (slice e p z)
    let D := slice e p ⁻¹' fitDomain
    let t := Held.freeTruth e p
    (∃ m, MaximizesInProbability s L D m) ∧
      Tendsto (fun n ↦ P {ω | ¬ ∃! z, z ∈ D ∧ IsMaxOn (sampleLogLikelihood s L n ω) D z})
        atTop (𝓝 0) ∧
      ∀ m, MaximizesInProbability s L D m → Consistent P m.estimate t ∧
        Efficient P m.estimate t ((information p).submatrix e e) := by
  intro L D t
  have hpD := fitInterior_subset hp
  have hp' := fitDomain_subset hpD
  let := probability hp'
  obtain ⟨h⟩ := localLikelihood hp'
  have ha := Held.includeCoordinates_isometry e
  have h' := Held.local_restrict h _ ha t
  have hJ := Held.scoreMoments_restrict (scoreMoments hp') _ ha.injective
  have hm := Held.mean_hessian_restrict h (Held.includeCoordinates e) (mean_hessian hp')
  have ht : t ∈ slice e p ⁻¹' fitInterior := by
    change slice e p (Held.freeTruth e p) ∈ fitInterior
    rwa [slice_truth]
  have hn : D ∈ 𝓝 t := mem_of_superset
    ((fitInterior_open.preimage (slice_isometry e p).continuous).mem_nhds ht)
    (preimage_mono fitInterior_subset)
  have hc : ∃ r > (0 : ℝ), IsClosed (D ∩ Metric.closedBall t r) := by
    obtain ⟨r, hr, hrD⟩ := Metric.mem_nhds_iff.mp hn
    have hs := (Metric.closedBall_subset_ball (half_lt_self hr)).trans hrD
    refine ⟨r / 2, half_pos hr, ?_⟩
    rw [inter_eq_self_of_subset_right hs]
    exact Metric.isClosed_closedBall
  have hh := h'.bound_attainment hJ.posDef (by
    simpa only [Held.point, parameter, Held.chart, sub_self, map_zero, add_zero] using hm)
    s (convex_slice_fit e p) (mem_of_mem_nhds hn) hc
    (fun q hq ↦ (logDensity_continuous hq).measurable) (slice_gap hpD s e)
  exact ⟨hh.1, hh.2.2, held_limit_interior hp s e⟩

/-- When all coordinates are free, the last component is the physical ν. -/
theorem mle_bound (hp : p ∈ fitDomain) (hν : p 3 = 1) (s : IIDSample P (law p)) :
    GlobalBoundLaw s logDensity fitDomain p (EuclideanSpace.single 3 1) (information p) := by
  have h := slice_bound hp hν s (Function.Embedding.refl (Fin 4)) 3 rfl
  have he : slice (Function.Embedding.refl (Fin 4)) p = id := by
    funext z
    ext i
    exact Held.chart_free (Function.Embedding.refl (Fin 4)) p z i
  rw [he] at h
  exact h

/-- Selection in the original fitted coordinate, including held nuisance masks. -/
theorem slice_nu_selection (hp : p ∈ fitDomain) (hν : p 3 = 1)
    (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i = 3)
    (m : EstimatorSequence Ω F)
    (hfit : MaximizesInProbability s (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' fitDomain) m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω i = 1}) atTop (𝓝 (1 / 2)) := by
  have h := ((slice_bound hp hν s e i hi).2.2 m hfit).2.2.2
  have ht : Held.freeTruth e p i = 1 := by change p (e i) = 1; rw [hi, hν]
  simpa [EuclideanSpace.inner_single_left, PiLp.sub_apply, ht, sub_eq_zero] using h

end Asymptotics.SkewStudentCDF

end
