module

public import Asymptotics.Families.BurrInformation
public import Asymptotics.Held.CoordinateGeneral

import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FinCases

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
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := confines s (toChart_mem hp)
  refine ⟨report '' K,hK.image continuous_report,?_,δ,hδ,(reported_excludes s hE).mono ?_ le_rfl⟩
  · rintro q ⟨a,ha,rfl⟩
    exact report_mem (hKd ha)
  · intro q hq
    refine ⟨toChart_mem hq.1,?_⟩
    intro h
    exact hq.2 ⟨toChart q,h,report_toChart hq.1⟩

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
  have hCA : IsCompact (toChart '' A) := hA.image_of_continuousOn hC
  have hCd : toChart '' A ⊆ domain := by
    rintro _ ⟨q,hq,rfl⟩
    exact toChart_mem (hAd hq)
  have hpCA : toChart p ∉ toChart '' A := by
    rintro ⟨q,hq,hEq⟩
    apply hpA
    have h := congrArg report hEq
    rw [report_toChart (hAd hq),report_toChart hp] at h
    exact h ▸ hq
  obtain ⟨δ,hδ,hE⟩ := compact_separation s (toChart_mem hp) hCA hCd hpCA
  exact ⟨δ,hδ,(reported_excludes s hE).mono (fun q hq ↦ ⟨q,hq,rfl⟩) le_rfl⟩

theorem consistent (hp : p ∈ reportedDomain) (s : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s reportedLogDensity reportedDomain m) :
    Consistent P m.estimate p := by
  obtain ⟨K,hK,hKd,δ,hδ,hconf⟩ := reported_confines hp s
  apply consistent_of_positive_excludes m (K := K) (domain := reportedDomain)
    (C := meanGap s reportedLogDensity p) (slack := fun _ _ ↦ 0)
    ⟨δ,hδ,hconf⟩ ?_ ?_ ?_
  · intro ε hε
    let A := K ∩ {q | ε ≤ dist q p}
    have hA : IsCompact A := hK.inter_right
      (isClosed_le continuous_const (continuous_id.dist continuous_const))
    have hpA : p ∉ A := by
      intro h
      have hh := h.2
      change ε ≤ dist p p at hh
      rw [dist_self] at hh
      exact (not_le_of_gt hε) hh
    exact reported_compact_separation hp s hA (inter_subset_left.trans hKd) hpA
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hg
    apply hw
    refine ⟨hg.1,?_⟩
    have hh := hg.2 hp
    change sampleLogLikelihood s reportedLogDensity n w p ≤
      sampleLogLikelihood s reportedLogDensity n w (m.estimate n w) at hh
    unfold meanGap empiricalMean
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hh (by positivity : 0 ≤ (n:ℝ)⁻¹))

/-- Unrestricted Burr XII in physical coefficient coordinates, with
log observations (a parameter-independent Jacobian is omitted). -/
theorem mle_limit_log (hp : p ∈ reportedDomain) (sample : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample reportedLogDensity reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let op := Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)
  have hJ := information_posDef hp
  have hunit := (Matrix.isUnit_iff_isUnit_det (information p)).mp hJ.isUnit
  have hmid (x : Parameter) : op (information p) (op (information p)⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : Parameter) : op (information p)⁻¹ (op (information p) x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : Parameter ≃L[ℝ] Parameter :=
    ContinuousLinearEquiv.equivOfInverse (op (information p)) (op (information p)⁻¹) hleft hmid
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
  have hsep (ε : ℝ) (hε : 0 < ε) :
      ∃ d > 0, Excludes P (meanGap sample reportedLogDensity p)
        (K ∩ {q | ε ≤ dist q p}) d := by
    apply reported_compact_separation hp sample
      (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
      (inter_subset_left.trans hKd)
    intro h
    have hh := h.2
    change ε ≤ dist p p at hh
    rw [dist_self] at hh
    exact (not_le_of_gt hε) hh
  have h := Held.mle_limit_confined (localLikelihood hp) (mean_hessian hp) (scoreMoments hp)
    ⟨δ,hδ,hconf⟩ hsep (Held.includeCoordinates e) (Held.includeCoordinates_isometry e)
    (Held.freeTruth e p) m hm
  simpa only [Held.includeCoordinates_information] using h

end Asymptotics.Burr

end
