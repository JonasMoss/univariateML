module

public import Asymptotics.Families.ShiftedGompertzMoments
public import Asymptotics.Held.Limit
public import Asymptotics.Held.Coordinates

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.ShiftedGompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem physical_dist_bound (p q : V) : dist p q ≤ 2*dist (physical p) (physical q) := by
  have h0 : |p 0-q 0| ≤ dist (physical p) (physical q) := by
    rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq]
    exact le_max_left _ _
  have h1 : |p 1-q 1| ≤ dist (physical p) (physical q) := by
    rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq]
    exact le_max_right _ _
  rw [dist_eq_norm]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_two]
  change (p 0-q 0)^2+(p 1-q 1)^2 ≤ _
  have h0' := pow_le_pow_left₀ (abs_nonneg _) h0 2
  have h1' := pow_le_pow_left₀ (abs_nonneg _) h1 2
  rw [sq_abs] at h0' h1'
  nlinarith

theorem full_domain_excludes_vector {p : V} (hp : p ∈ fitDomain)
    (s : IIDSample P (law (physical p))) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s L p) (fitDomain ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨δ,hδ,G,hG,h⟩ := full_domain_excludes hp s (show 0<ε/2 by positivity)
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  exact h n w hw (physical q) ⟨hq.1,by
    have hh := physical_dist_bound q p
    have he : ε ≤ dist q p := hq.2
    change ε/2 ≤ dist (physical q) (physical p)
    linarith⟩

theorem consistent_of_vector_gap {p : V} (hp : p ∈ fitDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ fitDomain ∧
      meanGap s L p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=fitDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes_vector hp s hε

theorem consistent_mle {p : V} (hp : p ∈ fitDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L fitDomain m) : Consistent P m.estimate p := by
  apply consistent_of_vector_gap hp s m (slack:=fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 hp) (by positivity))⟩

/-- An estimator consistent at an interior point of a restricted fit
domain is also its maximizer with probability tending to one. -/
theorem maximizes_interior {d : ℕ} {p : EuclideanSpace ℝ (Fin d)}
    {DF DI : Set (EuclideanSpace ℝ (Fin d))} (hsub : DI ⊆ DF)
    (hI : IsOpen DI) (hp : p ∈ DI)
    {ν : Measure ℝ} {s : IIDSample P ν} {ℓ : ℝ → EuclideanSpace ℝ (Fin d) → ℝ}
    {m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d))}
    (hc : Consistent P m.estimate p) (hm : MaximizesInProbability s ℓ DF m) :
    MaximizesInProbability s ℓ DI m := by
  obtain ⟨r,hr,hrb⟩ := Metric.isOpen_iff.mp hI p hp
  have ht := (tendstoInMeasure_iff_dist.mp hc) r hr
  have hbad : Tendsto (fun n ↦ P {w | m.estimate n w ∉ DI}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun w hw ↦ by
      change r ≤ dist (m.estimate n w) p
      exact le_of_not_gt fun h ↦ hw (hrb h)
  have hsum := hbad.add hm
  simp only [add_zero] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra h
  have hi : m.estimate n w ∈ DI := by
    by_contra hh
    exact h (Or.inl hh)
  have hf : m.estimate n w ∈ DF ∧ IsMaxOn (sampleLogLikelihood s ℓ n w) DF (m.estimate n w) := by
    by_contra hh
    exact h (Or.inr hh)
  exact hw ⟨hi,fun q hq ↦ hf.2 (hsub hq)⟩

/-- The all-free result in the physical rate and shape coordinates.
The fit domain contains the exponential face. -/
theorem mle_limit {p : V} (hp : p ∈ interior)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L fitDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := consistent_mle (interior_subset hp) s m hm
  have hI := maximizes_interior interior_subset (point p hp).isOpen_domain hp hc hm
  have S := scoreMoments hp
  have h := (localLikelihood hp).efficient (sample:=s) m S.posDef (mean_hessian hp)
    S.measurable_score S.square_integrable S.centered S.variance hc hI.tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩

/-- Either held coordinate: the full slice (including eta=0 when
shape is free) is used for consistency and then the interior slice for
the same score/Hessian likelihood theorem. -/
theorem held_mle_limit {p : V} (hp : p ∈ interior)
    (s : IIDSample P (law (physical p))) (i : Fin 2) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ L x (Held.chart (Held.coordinate i) p (Held.scalar (p i)) z))
      (Held.chart (Held.coordinate i) p (Held.scalar (p i)) ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.scalar (p i)) ∧
      Efficient P m.estimate (Held.scalar (p i))
        ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i)) := by
  let A := Held.coordinate i
  let t := Held.scalar (p i)
  let f := Held.chart A p t
  have hf : Isometry f := Held.chart_isometry A (Held.coordinate_isometry i) p t
  have hft : f t = p := by simp [f,Held.chart]
  have hc : Consistent P m.estimate t := by
    apply Held.consistent_of_excludes s hf (by rw [hft]; exact interior_subset hp) (K:=fitDomain) ?_ ?_ m hm
    · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
      intro n w hw q hq
      exact False.elim (hq.2 hq.1)
    · intro ε hε
      rw [hft]
      exact full_domain_excludes_vector (interior_subset hp) s hε
  let hpoint := Held.point A (point p hp) t
  have hsub : hpoint.domain ⊆ f ⁻¹' fitDomain := fun z hz ↦ interior_subset hz
  have hI := maximizes_interior hsub hpoint.isOpen_domain hpoint.truth_mem hc hm
  rw [← Held.coordinate_information]
  exact Held.mle_limit_of_consistent (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) A (Held.coordinate_isometry i) t m hc hI

end Asymptotics.ShiftedGompertz

end
