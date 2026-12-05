module

public import Asymptotics.Families.GenBetaGapCurvature
public import Asymptotics.Families.SupportRegularQuadratic
public import Asymptotics.Families.GenBetaHeldPowerMixed

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GenBetaFreeNuisance

open GenBetaPowerLocal GenBetaMoving
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
@[expose] noncomputable def nuisanceScore (p : V) (d : ℝ) : V := GenBetaPowerLocal.score (log d) p

theorem log_map_distance (p : V) : (physicalLaw 0 p).map log = GenBetaPowerLocal.law p := by
  rw [GenBetaMoving.physicalLaw_map,Measure.map_map measurable_log (by fun_prop)]
  simp [Function.comp_def]

theorem nuisanceMoments {p : V} (hp : p∈GenBetaPowerLocal.domain) :
    ScoreMoments (physicalLaw 0 p) (nuisanceScore p) (GenBetaPowerLocal.information p) := by
  have h := GenBetaPowerLocal.scoreMoments hp
  have hm : Measurable (nuisanceScore p) := h.measurable_score.comp measurable_log
  refine ⟨h.posDef,hm,?_,?_,?_⟩
  · intro v
    have hv : Measurable (fun x : ℝ ↦ ⟪GenBetaPowerLocal.score x p,v⟫) := by exact continuous_inner.measurable.comp (h.measurable_score.prodMk measurable_const)
    have hL := h.square_integrable v
    rw [← log_map_distance p,memLp_map_measure_iff
      hv.aestronglyMeasurable
      measurable_log.aemeasurable] at hL
    exact hL
  · intro v
    have hv : Measurable (fun x : ℝ ↦ ⟪GenBetaPowerLocal.score x p,v⟫) := by exact continuous_inner.measurable.comp (h.measurable_score.prodMk measurable_const)
    have hL := h.centered v
    rw [← log_map_distance p,integral_map measurable_log.aemeasurable
      hv.aestronglyMeasurable] at hL
    exact hL
  · intro v
    have hv : Measurable (fun x : ℝ ↦ ⟪GenBetaPowerLocal.score x p,v⟫) := by exact continuous_inner.measurable.comp (h.measurable_score.prodMk measurable_const)
    have hL := h.variance v
    rw [← log_map_distance p,variance_map
      hv.aemeasurable
      measurable_log.aemeasurable] at hL
    exact hL

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

@[expose] noncomputable def freeInformation (p : V) (e : Fin k ↪ Fin 3) :=
  (GenBetaPowerLocal.information p).submatrix e e

@[expose] noncomputable def freeScore (p : V) (e : Fin k ↪ Fin 3) (d : ℝ) : F :=
  (Held.includeCoordinates e).adjoint (nuisanceScore p d)

theorem freeMoments {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3) :
    ScoreMoments (physicalLaw 0 p) (freeScore p e) (freeInformation p e) := by
  have H := Held.scoreMoments_restrict (nuisanceMoments hp) (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e).injective
  rwa [Held.includeCoordinates_information] at H

/-- Inverse-information score, not an estimator at a fitted endpoint. -/
@[expose] noncomputable def influence (p : V) (e : Fin k ↪ Fin 3) (d : ℝ) : F :=
  op (freeInformation p e)⁻¹ (freeScore p e d)

theorem influence_measurable {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3) :
    Measurable (influence p e) :=
  (op (freeInformation p e)⁻¹).continuous.measurable.comp (freeMoments hp e).measurable_score

theorem influence_memLp {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3) :
    MemLp (influence p e) 2 (physicalLaw 0 p) := by
  apply (op (freeInformation p e)⁻¹).comp_memLp'
  apply MemLp.of_eval_piLp
  intro i
  convert (freeMoments hp e).square_integrable (EuclideanSpace.basisFun (Fin k) ℝ i) using 1
  funext x
  change freeScore p e x i = ⟪freeScore p e x, EuclideanSpace.basisFun (Fin k) ℝ i⟫
  rw [real_inner_comm,EuclideanSpace.basisFun_inner]

theorem influence_clt {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) :
    TendstoInDistribution (normalizedScore s (influence p e)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (freeInformation p e)⁻¹) := by
  have H := (freeMoments hp e).inverse_information_clt s
  convert H using 2
  funext w
  simp [influence,normalizedScore,map_sum,map_smul]


noncomputable def logSample (p : V) (s : IIDSample P (physicalLaw 0 p)) :
    IIDSample P (GenBetaPowerLocal.law p) :=
  log_map_distance p ▸ Threshold.mapSample s log measurable_log

theorem logSample_obs (p : V) (s : IIDSample P (physicalLaw 0 p)) (i : ℕ) (w : Ω) :
    (logSample p s).obs i w=log (s.obs i w) :=
  SupportEdge.transport_obs (log_map_distance p) _ i w

noncomputable def scaledNuisance (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) (v : F) : V :=
  p+(sqrt (n:ℝ))⁻¹•Held.includeCoordinates e v

noncomputable def regularScore (p : V) (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p))
    (n : ℕ) (w : Ω) := normalizedScore s (freeScore p e) n w

theorem regular_quadratic_restrict {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ v : F, ‖v‖≤M ∧
      ε≤|(∑ i : Fin n,(GenBetaPowerLocal.logDensity (log (s.obs i w)) (scaledNuisance p e n v)-
        GenBetaPowerLocal.logDensity (log (s.obs i w)) p))-⟪regularScore p e s n w,v⟫+
        ⟪op (freeInformation p e) v,v⟫/2|}) atTop (𝓝 0) := by
  let A := Held.includeCoordinates e
  let ss := logSample p s
  have H := SupportRegularQuadratic.uniform_quadratic (GenBetaPowerLocal.localLikelihood hp) ss
    (op (GenBetaPowerLocal.information p)) (GenBetaPowerLocal.mean_hessian hp) M ε hM hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  rintro w ⟨v,hv,herr⟩
  refine ⟨A v,?_ ,?_⟩
  · simpa [A,(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _)] using hv
  · have hscore : ⟪normalizedScore ss (fun y ↦ GenBetaPowerLocal.score y p) n w,A v⟫=
        ⟪regularScore p e s n w,v⟫ := by
      unfold regularScore normalizedScore
      simp only [freeScore,nuisanceScore]
      rw [real_inner_smul_left,real_inner_smul_left,sum_inner,sum_inner]
      congr 1
      apply Finset.sum_congr rfl
      intro i _
      rw [show ss.obs i w=log (s.obs i w) from logSample_obs p s i w]
      exact (ContinuousLinearMap.adjoint_inner_left A v _).symm
    have hinfo : ⟪op (GenBetaPowerLocal.information p) (A v),A v⟫=⟪op (freeInformation p e) v,v⟫ := by
      rw [← Held.information_quadratic A (GenBetaPowerLocal.information p),
        show Held.information A (GenBetaPowerLocal.information p)=freeInformation p e from by simpa [A,freeInformation] using Held.includeCoordinates_information e (GenBetaPowerLocal.information p)]
    change ε≤|sampleLogLikelihood ss GenBetaPowerLocal.logDensity n w (scaledNuisance p e n v)-
      sampleLogLikelihood ss GenBetaPowerLocal.logDensity n w p-
      ⟪normalizedScore ss (fun y ↦ GenBetaPowerLocal.score y p) n w,A v⟫+
      ⟪op (GenBetaPowerLocal.information p) (A v),A v⟫/2|
    rw [hscore,hinfo]
    unfold sampleLogLikelihood
    simp_rw [show ∀ i : ℕ, ss.obs i w=log (s.obs i w) from fun i ↦ logSample_obs p s i w]
    rw [← Finset.sum_sub_distrib,← Fin.sum_univ_eq_sum_range]
    exact herr



end Asymptotics.GenBetaFreeNuisance
