module

public import Asymptotics.Families.CuspCriticalMle
public import Asymptotics.Families.SgedFixedSkewCuspReported
import all Asymptotics.Families.SgedFixedSkewCuspReported
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspCriticalRateTools

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GedSubunit
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem location_critical_contrast {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2) :
    Cusp.CriticalContrast (law p) (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) p.1
      (locationCriticalI p 1) := by
  let := law_isProbabilityMeasure hp
  let J := locationCriticalI p 1
  have ha : 0<p.2.1^(-p.2.2) := rpow_pos_of_pos hp.1 _
  have hJ : 0<J := by unfold J locationCriticalI; have h : 0<density p p.1 := exp_pos _; positivity
  refine ⟨location_critical_increments hp hv,hJ,fun s t ↦ ?_⟩
  have H := location_critical_difference hp hv s t
  have ht : (((p.2.1^(-p.2.2))^2+(p.2.1^(-p.2.2))^2)*density p p.1/4*(s-t)^2)=2*J*(s-t)^2 := by
    unfold J locationCriticalI
    ring
  rw [ht] at H
  exact H

theorem location_critical_mle_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p.1))
      atTop (fun z : ℝ ↦ z/locationCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (locationCriticalI p 1).toNNReal) := by
  let := law_isProbabilityMeasure hp
  exact Cusp.critical_mle_limit_from_contrasts (location_critical_contrast hp hv) sample m hm
    (location_critical_rate hp hv sample m hm).2

theorem joint_location_critical_mle_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) {q | 0<q.2} m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*((m.estimate n w).1-p.1))
      atTop (fun z : ℝ ↦ z/locationCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (locationCriticalI p 1).toNNReal) := by
  let a : EstimatorSequence Ω ℝ := ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  exact location_critical_mle_limit hp hv sample a (joint_location_maximizes hp sample m hm)

end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width logDensity density law density_pos logDensity_measurable)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem join_critical_contrast {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) :
    Cusp.CriticalContrast (law p) (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) p.2.1
      (joinCriticalI p 1) := by
  let := probability hp
  let J := joinCriticalI p 1
  have ha : 0<p.2.2.1^(-p.1) := rpow_pos_of_pos hp.2.1 _
  have hb : 0<p.2.2.2^(-p.1) := rpow_pos_of_pos hp.2.2 _
  have hJ : 0<J := by unfold J joinCriticalI; have h : 0<density p p.2.1 := exp_pos _; positivity
  refine ⟨join_critical_increments hp hv,hJ,fun s t ↦ ?_⟩
  have H := join_critical_difference hp hv s t
  have ht : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/4*(s-t)^2)=2*J*(s-t)^2 := by
    unfold J joinCriticalI
    ring
  rw [ht] at H
  exact H

theorem join_critical_mle_limit {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p.2.1))
      atTop (fun z : ℝ ↦ z/joinCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (joinCriticalI p 1).toNNReal) := by
  let := probability hp
  exact Cusp.critical_mle_limit_from_contrasts (join_critical_contrast hp hv) sample m hm
    (join_critical_rate hp hv sample m hm).2

theorem joint_join_critical_mle_limit {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*((m.estimate n w).1-p.2.1))
      atTop (fun z : ℝ ↦ z/joinCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (joinCriticalI p 1).toNNReal) := by
  let a : EstimatorSequence Ω ℝ := ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  exact join_critical_mle_limit hp hv sample a (joint_join_maximizes hp sample m hm)

end Asymptotics.SgedSubunit

namespace Asymptotics.SgedRegular
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem held_mean_critical_mle_limit {p : V}
    (hσ : 0<p 1) (hv2 : p 2=1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p 0))
      atTop (fun z : ℝ ↦ z/SgedSubunit.joinCriticalI (chart p) 1)
      (fun _ ↦ P) (gaussianReal 0 (SgedSubunit.joinCriticalI (chart p) 1).toNNReal) := by
  have hv : 0<p 2 := by rw [hv2]; norm_num
  let q := chart p
  have hw := fraction_mem hξ
  have hB : 0<p 1/sdFactor (p 2) (fraction (p 3)) :=
    div_pos hσ (sdFactor_pos hv hw)
  have hq : q ∈ SgedSubunit.domain :=
    ⟨hv,mul_pos hB hw.1,mul_pos hB (sub_pos.mpr hw.2)⟩
  let k := joinOffset (p 2) (p 3)*p 1
  have hqj : q.2.1 = p 0-k := chart_join_eq p
  have hqv : q.1=p 2 := rfl
  have he (t : ℝ) : chart (WithLp.toLp 2 ![t,p 1,p 2,p 3]) =
      (q.1,t-k,q.2.2.1,q.2.2.2) := by
    apply Prod.ext
    · rfl
    apply Prod.ext
    · rw [chart_join_eq]
      rfl
    · rfl
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ m.estimate n ω-k,fun n ↦ (m.measurable_estimate n).sub_const k⟩
  have ha : MaximizesInProbability sample
      (fun x t ↦ SgedKernel.logDensity x (q.1,t,q.2.2.1,q.2.2.2)) univ a := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hfit
    apply hbad
    refine ⟨mem_univ _,?_⟩
    intro t _
    have hh := hfit.2 (mem_univ (t+k))
    change sampleLogLikelihood sample (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3]))
      n ω (t+k) ≤ _ at hh
    unfold sampleLogLikelihood logDensity at hh
    simp_rw [he,add_sub_cancel_right] at hh
    exact hh
  have hr := SgedSubunit.join_critical_mle_limit hq (show q.1=1/2 from hv2) sample a ha
  have hdiff (n : ℕ) (w : Ω) : a.estimate n w-q.2.1 = m.estimate n w-p 0 := by
    rw [hqj]; dsimp [a]; ring
  simpa only [hdiff] using hr

theorem fixed_skew_critical_join_limit {p : V} (hσ : 0<p 1) (hv : p 2=1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*
      ((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)))
      atTop (fun z : ℝ ↦ z/SgedSubunit.joinCriticalI (chart p) 1)
      (fun _ ↦ P) (gaussianReal 0 (SgedSubunit.joinCriticalI (chart p) 1).toNNReal) := by
  have hq := chart_mem_positive hσ (show 0<p 2 by rw [hv]; norm_num) hξ
  have ha := fixed_skew_kernel_maximizes hσ sample m hm
  have h := SgedSubunit.joint_join_critical_mle_limit hq (show (chart p).1=1/2 from hv)
    sample (fixedSkewKernelEstimate p m) ha
  have he (n : ℕ) (w : Ω) :
      ((fixedSkewKernelEstimate p m).estimate n w).1-(chart p).2.1 =
      (m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1) := by
    rw [chart_join_eq]
    dsimp [fixedSkewKernelEstimate]
    ring
  simpa only [he] using h

end Asymptotics.SgedRegular
end
