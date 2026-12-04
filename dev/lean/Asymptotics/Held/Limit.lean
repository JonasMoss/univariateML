module

public import Asymptotics.Held.Affine
public import Asymptotics.Held.Consistency

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.Held

variable {d k : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem chart_isometry (A : F →L[ℝ] E) (ha : Isometry A) (p : E) (t : F) :
    Isometry (chart A p t) := by
  apply Isometry.of_dist_eq
  intro x y
  simp [chart, dist_eq_norm, ← map_sub, ha.norm_map_of_map_zero (map_zero A)]

/-- Assemble the restricted derivatives, covariance, and consistency argument. -/
theorem mle_limit_of_consistent {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hmean : (∫ x, H x p.truth ∂ν) = -op J)
    (hs : ScoreMoments ν (fun x ↦ g x p.truth) J)
    (A : F →L[ℝ] E) (ha : Isometry A) (t : F)
    (m : EstimatorSequence Ω F)
    (hc : Consistent P m.estimate t)
    (hm : MaximizesInProbability sample (fun x z ↦ L x (chart A p.truth t z))
      (point A p t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t (information A J) := by
  have hs' := scoreMoments_restrict hs A ha.injective
  have h' := local_restrict h A ha t
  have he := h'.efficient (sample := sample) m hs'.posDef
    (by simpa [point, chart] using mean_hessian_restrict h A hmean)
    (by simpa [point, chart] using hs'.measurable_score)
    (by simpa [point, chart] using hs'.square_integrable)
    (by simpa [point, chart] using hs'.centered)
    (by simpa [point, chart] using hs'.variance)
    hc hm.tendsto_failure_isMaxOn
  exact ⟨hc, he.2⟩

/-- The slice theorem with uniform exclusion and compact separation. -/
theorem mle_limit_confined {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hmean : (∫ x, H x p.truth ∂ν) = -op J)
    (hs : ScoreMoments ν (fun x ↦ g x p.truth) J)
    {K : Set E}
    (hconf : ∃ δ > 0, Excludes P (meanGap sample L p.truth) (p.domain \ K) δ)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap sample L p.truth)
      (K ∩ {z | ε ≤ dist z p.truth}) δ)
    (A : F →L[ℝ] E) (ha : Isometry A) (t : F)
    (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x z ↦ L x (chart A p.truth t z))
      (point A p t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t (information A J) := by
  apply mle_limit_of_consistent h hmean hs A ha t m ?_ hm
  apply consistent_of_excludes sample (chart_isometry A ha p.truth t)
    (by simpa [chart] using p.truth_mem) (K := K) ?_ ?_ m hm
  · simpa [chart] using hconf
  · simpa [chart] using hsep

/-- The same conclusion when consistency is given on a Wald compactification. -/
theorem mle_limit_wald {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hmean : (∫ x, H x p.truth ∂ν) = -op J)
    (hs : ScoreMoments ν (fun x ↦ g x p.truth) J)
    {K : Type*} [TopologicalSpace K] [CompactSpace K] {embed : E → K}
    (he : IsEmbedding embed) (hw : WaldCondition ν embed p.truth L)
    (A : F →L[ℝ] E) (ha : Isometry A) (t : F)
    (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x z ↦ L x (chart A p.truth t z))
      (point A p t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t (information A J) := by
  apply mle_limit_of_consistent h hmean hs A ha t m ?_ hm
  have hw' : WaldCondition ν (embed ∘ chart A p.truth t) t
      (fun x z ↦ L x (chart A p.truth t z)) :=
    wald_restrict _ (by simpa [chart] using hw)
  exact hw'.consistent_of_isMaxOn (he.comp (chart_isometry A ha p.truth t).isEmbedding)
    sample m (point A p t).truth_mem hm.tendsto_failure_isMaxOn

end Asymptotics.Held

end
