module

public import Asymptotics.Families.BhattRank
public import Asymptotics.Families.ShiftedGompertzLimit
public import Asymptotics.Held.Limit
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.Bhatt

local notation "V" => EuclideanSpace ℝ (Fin 3)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]


theorem physical_dist_bound (p q : V) : dist p q ≤ 2*dist (physical p) (physical q) := by
  have h0 : |p 0-q 0| ≤ dist (physical p) (physical q) := by
    rw [Prod.dist_eq,Real.dist_eq]
    exact le_max_left _ _
  have h1 : |p 1-q 1| ≤ dist (physical p) (physical q) := by
    rw [Prod.dist_eq,Prod.dist_eq,Real.dist_eq,Real.dist_eq,Real.dist_eq]
    exact (le_max_left _ _).trans (le_max_right _ _)
  have h2 : |p 2-q 2| ≤ dist (physical p) (physical q) := by
    rw [Prod.dist_eq,Prod.dist_eq,Real.dist_eq,Real.dist_eq,Real.dist_eq]
    exact (le_max_right _ _).trans (le_max_right _ _)
  rw [dist_eq_norm]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
  change (p 0-q 0)^2+(p 1-q 1)^2+(p 2-q 2)^2 ≤ _
  have h0' := pow_le_pow_left₀ (abs_nonneg _) h0 2
  have h1' := pow_le_pow_left₀ (abs_nonneg _) h1 2
  have h2' := pow_le_pow_left₀ (abs_nonneg _) h2 2
  rw [sq_abs] at h0' h1' h2'
  nlinarith
theorem full_domain_excludes_vector {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s L p) (vectorDomain ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨δ,hδ,G,hG,h⟩ := full_domain_excludes hp s (show 0<ε/2 by positivity)
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  exact h n w hw (physical q) ⟨hq.1,by
    have hh := physical_dist_bound q p
    have he : ε ≤ dist q p := hq.2
    change ε/2 ≤ dist (physical q) (physical p)
    linarith⟩

theorem consistent_of_vector_gap {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ vectorDomain ∧
      meanGap s L p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=vectorDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes_vector hp s hε

theorem consistent_mle {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L vectorDomain m) : Consistent P m.estimate p := by
  apply consistent_of_vector_gap hp s m (slack:=fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 hp) (by positivity))⟩

/-- The all-free result in the physical width, location and Gaussian scale coordinates.
The fit domain contains the normal seam. -/
theorem mle_limit {p : V} (hp : p ∈ interior)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := consistent_mle (interior_subset hp) s m hm
  have hI := ShiftedGompertz.maximizes_interior interior_subset (point p hp).isOpen_domain hp hc hm
  have S := scoreMoments hp
  have h := (localLikelihood hp).efficient (sample:=s) m S.posDef (mean_hessian hp)
    S.measurable_score S.square_integrable S.centered S.variance hc hI.tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩


/-- Every free-coordinate subset, with the full slice for consistency
and its interior for the local theorem. -/
theorem held_mle_limit {k : ℕ} {p : V} (hp : p ∈ interior)
    (s : IIDSample P (law (physical p))) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ L x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let A := Held.includeCoordinates e
  let t := Held.freeTruth e p
  let f := Held.chart A p t
  have hf : Isometry f := Held.chart_isometry A (Held.includeCoordinates_isometry e) p t
  have hft : f t = p := by simp [f,Held.chart]
  have hc : Consistent P m.estimate t := by
    apply Held.consistent_of_excludes s hf (by rw [hft]; exact interior_subset hp) (K:=vectorDomain) ?_ ?_ m hm
    · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
      intro n w hw q hq
      exact False.elim (hq.2 hq.1)
    · intro ε hε
      rw [hft]
      exact full_domain_excludes_vector (interior_subset hp) s hε
  let hpoint := Held.point A (point p hp) t
  have hsub : hpoint.domain ⊆ f ⁻¹' vectorDomain := fun z hz ↦ interior_subset hz
  have hI := ShiftedGompertz.maximizes_interior hsub hpoint.isOpen_domain hpoint.truth_mem hc hm
  rw [← Held.includeCoordinates_information]
  exact Held.mle_limit_of_consistent (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) A (Held.includeCoordinates_isometry e) t m hc hI

end Asymptotics.Bhatt

end
