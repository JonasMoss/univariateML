module

public import Asymptotics.Confine.Basic
public import Asymptotics.Singular.SkewNormalConsistency

set_option linter.style.header false

public section

open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal

namespace Asymptotics.Singular.SkewNormal

open Real

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N0" => gaussianReal 0 1

/-- Reassembly of the original exact-fit result using confinement and
the generic compact Wald argument in direct coordinates. -/
theorem consistent_via_confinement {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    Consistent P m.estimate truth := by
  obtain ⟨M,hM,G,hG,hconf⟩ := competitive_confinement sample
  let K := rectangle M
  apply consistent_of_excludes m toDirect toCentered
    (C := meanGap sample directLogDensity truth) (domain := directDomain) (K := K)
    (δ := 0) (slack := fun _ _ ↦ 0)
  · refine ⟨G,hG,?_⟩
    intro n w hw p hp
    unfold meanGap
    have hn : ¬ averageLog sample n w truth ≤ averageLog sample n w p :=
      fun h ↦ hp.2 (hconf n w hw p hp.1 h)
    exact sub_pos.mpr (lt_of_not_ge hn)
  · intro ε hε
    let A := K ∩ {p : V | ε ≤ dist (toCentered p) truth}
    have hA : IsCompact A := (rectangle_compact hM).inter_right
      (isClosed_le continuous_const (continuous_toCentered.dist continuous_const))
    have ht : truth ∉ A := by
      intro h
      have hh := h.2
      change ε ≤ dist (toCentered truth) truth at hh
      rw [toCentered_truth,dist_self] at hh
      linarith
    obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA inter_subset_left ht
      (directLogDensity_measurable truth) (directLogDensity_integrable direct_truth_mem)
      (fun p _ ↦ directLogDensity_measurable p)
      (fun p hp ↦ directLogDensity_integrable (rectangle_subset M hp))
      (fun x ↦ (directLogDensity_continuousOn x).mono (rectangle_subset M))
      (fun z _ ↦ ⟨Set.univ,fun _ ↦ logConstant-log confa,isOpen_univ,mem_univ z,
        integrable_const _,ae_of_all _ fun x p hp ↦ by
          have hu := directLogDensity_upper x (rectangle_subset M hp.1)
          have hs := log_le_log confa_pos hp.1.1
          linarith [sq_nonneg ((x-p 0)/p 1),div_nonneg (sq_nonneg ((x-p 0)/p 1))
            (by norm_num : (0:ℝ) ≤ 2)]⟩)
      (fun p hp hne ↦ direct_expected_gap (rectangle_subset M hp) hne)
    exact hE.mono Subset.rfl hδ.le
  · simp
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hf
    apply hw
    refine ⟨toDirect_mem hf.1,toCentered_toDirect hf.1,?_⟩
    have h := hf.2 truth_mem
    change sampleLogLikelihood sample logDensity n w truth ≤
      sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
    have he : sampleLogLikelihood sample logDensity n w truth =
        sampleLogLikelihood sample directLogDensity n w truth := by
      unfold sampleLogLikelihood
      simp [logDensity,toDirect_truth]
    rw [he] at h
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)

end Asymptotics.Singular.SkewNormal

end
