module

public import Asymptotics.Confine.Pullback
public import Asymptotics.Families.BurrInformation
public import Asymptotics.Held.CoordinateGeneral

import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FinCases
import Asymptotics.Held.ProjectionCLT
import Asymptotics.Confine.MeanGapSlack

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.Burr

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

omit [IsProbabilityMeasure P] in
theorem reported_excludes (s : IIDSample P (reportedLaw p)) {S : Set Chart} {δ : ℝ}
    (h : Excludes P (meanGap s logDensity (toChart p)) S δ) :
    Excludes P (meanGap s reportedLogDensity p) (toChart ⁻¹' S) δ := by
  obtain ⟨G,hG,hb⟩ := h
  exact ⟨G,hG,fun n w hw q hq ↦ hb n w hw (toChart q) hq⟩

theorem report_mem {q : Chart} (hq : q ∈ domain) : report q ∈ reportedDomain :=
  ⟨hq.1,hq.2.1,Real.exp_pos _⟩

/-- Full-domain uniform margins in the reported coefficients. -/
theorem reported_confines (hp : p ∈ reportedDomain) (s : IIDSample P (reportedLaw p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ reportedDomain ∧ ∃ δ > 0,
      Excludes P (meanGap s reportedLogDensity p) (reportedDomain \ K) δ := by
  exact compact_confinement_of_leftInvOn toChart report (fun _ h ↦ toChart_mem h)
    (fun _ h ↦ report_mem h) continuous_report.continuousOn (fun _ h ↦ report_toChart h)
    (fun _ _ _ _ ↦ le_rfl) (confines s (toChart_mem hp))

theorem reported_compact_separation (hp : p ∈ reportedDomain)
    (s : IIDSample P (reportedLaw p)) {A : Set Parameter}
    (hA : IsCompact A) (hAd : A ⊆ reportedDomain) (hpA : p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap s reportedLogDensity p) A δ := by
  have hC : ContinuousOn toChart A := by
    intro q hq
    have hs : 0 < q 2 := (hAd hq).2.2
    have h₀ := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0
    have h₁ := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1
    have h₂ := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2
    exact ((h₀.continuousAt.prodMk (h₁.continuousAt.prodMk
      (h₂.continuousAt.log hs.ne')))).continuousWithinAt
  refine compact_separation_pullback toChart hA hC (fun _ h ↦ toChart_mem (hAd h)) hpA
    ?_ (fun _ _ _ _ ↦ le_rfl) (compact_separation s (toChart_mem hp))
  intro q hq he
  simpa only [report_toChart (hAd hq),report_toChart hp] using congrArg report he

theorem consistent (hp : p ∈ reportedDomain) (s : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s reportedLogDensity reportedDomain m) :
    Consistent P m.estimate p := by
  obtain ⟨K,hK,hKd,δ,hδ,hconf⟩ := reported_confines hp s
  apply consistent_of_positive_excludes m (K := K) (domain := reportedDomain)
    (C := meanGap s reportedLogDensity p) (slack := fun _ _ ↦ 0)
    ⟨δ,hδ,hconf⟩ ?_ ?_ ?_
  · exact excludes_away_of_compact (p := p) hK continuous_id
      (fun hA hAK ↦ reported_compact_separation hp s hA (hAK.trans hKd))
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · exact hm.meanGap_le_slack hp fun _ _ ↦ le_rfl

/-- Unrestricted Burr XII in physical coefficient coordinates, with
log observations (a parameter-independent Jacobian is omitted). -/
theorem mle_limit_log (hp : p ∈ reportedDomain) (sample : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample reportedLogDensity reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let op := Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)
  have hJ := information_posDef hp
  let J : Parameter ≃L[ℝ] Parameter := ContinuousLinearEquiv.equivOfInverse
    (op (information p)) (op (information p)⁻¹) (Held.op_inv_left hJ) (Held.op_inv_right hJ)
  have H : WaldLocalLikelihood (Q := multivariateGaussian 0 (information p)⁻¹)
      sample (reportedInterior p hp) reportedLogDensity (fun y ↦ score y p) J id := by
    refine ⟨fun m hm ↦ consistent hp sample m hm,score,hessian,rfl,localLikelihood hp,mean_hessian hp,?_⟩
    exact (scoreMoments hp).inverse_information_clt sample
  have h := H.mle_limit m hmax
  exact ⟨h.2.1,hJ,h.2.2⟩

/-- Every nonempty coordinate subset has the ordinary principal information
submatrix, with all remaining coefficients held at their true values. -/
theorem mle_limit_held_log {k : ℕ} (e : Fin k ↪ Fin 3)
    (hp : p ∈ reportedDomain) (sample : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun y z ↦ reportedLogDensity y (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (reportedInterior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨K,hK,hKd,δ,hδ,hconf⟩ := reported_confines hp sample
  have hsep := excludes_away_of_compact (p := p) hK continuous_id
    (fun hA hAK ↦ reported_compact_separation hp sample hA (hAK.trans hKd))
  have h := Held.mle_limit_confined (localLikelihood hp) (mean_hessian hp) (scoreMoments hp)
    ⟨δ,hδ,hconf⟩ hsep (Held.includeCoordinates e) (Held.includeCoordinates_isometry e)
    (Held.freeTruth e p) m hm
  simpa only [Held.includeCoordinates_information] using h

end Asymptotics.Burr

end
