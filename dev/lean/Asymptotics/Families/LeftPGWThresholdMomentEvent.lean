module
public import Asymptotics.Families.LeftPGWThresholdPath

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdMomentEvent
open LeftPGWThresholdTruth LeftPGWThresholdScore LeftPGWThresholdLinear LeftPGWThresholdDrift
open PowerLayerExperiment
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem moment_event (ha : 0<a) (s : IIDSample P (conditionalLaw a)) {e : ℝ} (he : 0<e) :
    ∃ C>0,∃ J : ℕ→Set Ω,Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) ∧
    ∀ n w,(hn : 0<n) → w∈J n →
      |((∑ i : Fin n,(exp (a*s.obs i w)-1))/(n:ℝ))-1|<e ∧
      (∑ i : Fin n,exp (2*a*s.obs i w))/(n:ℝ)≤C ∧
      (∑ i : Fin n,s.obs i w*exp (2*a*s.obs i w))/(n:ℝ)≤C := by
  let _ := conditionalLaw_probability ha
  let f (d : ℝ) := exp (a*d)-1
  let g (d : ℝ) := exp (2*a*d)
  let h (d : ℝ) := d*exp (2*a*d)
  have hfi : Integrable f (conditionalLaw a) := (exp_moment ha a).sub (integrable_const 1)
  have hgi : Integrable g (conditionalLaw a) := exp_moment ha (2*a)
  have hhi : Integrable h (conditionalLaw a) := by
    apply (exp_moment ha (2*a+1)).mono' (by unfold h; fun_prop)
    filter_upwards [support_ae a] with d hd
    unfold h
    rw [Real.norm_of_nonneg (mul_nonneg hd (exp_pos _).le),add_mul,one_mul,exp_add]
    have H := add_one_le_exp d
    nlinarith only [mul_le_mul_of_nonneg_left (show d≤exp d by linarith) (exp_pos (2*a*d)).le]
  have hf : Measurable f := by unfold f; fun_prop
  have hg : Measurable g := by unfold g; fun_prop
  have hh : Measurable h := by unfold h; fun_prop
  let F (n : ℕ) := {w | |empiricalMean s f n w-∫ d,f d ∂conditionalLaw a|<e}
  let G (n : ℕ) := {w | |empiricalMean s g n w-∫ d,g d ∂conditionalLaw a|<1}
  let H (n : ℕ) := {w | |empiricalMean s h n w-∫ d,h d ∂conditionalLaw a|<1}
  have hF := mean_event s hf hfi he
  have hG := mean_event s hg hgi one_pos
  have hH := mean_event s hh hhi one_pos
  let C := 1+|∫ d,g d ∂conditionalLaw a|+|∫ d,h d ∂conditionalLaw a|
  refine ⟨C,by unfold C; positivity,fun n ↦ F n∩G n∩H n,
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hF hG) hH,?_⟩
  intro n w hn hw
  have hF' := hw.1.1
  have hG' := hw.1.2
  have hH' := hw.2
  change |empiricalMean s f n w-∫ d,f d ∂conditionalLaw a|<e at hF'
  change |empiricalMean s g n w-∫ d,g d ∂conditionalLaw a|<1 at hG'
  change |empiricalMean s h n w-∫ d,h d ∂conditionalLaw a|<1 at hH'
  rw [show (∫ d,f d ∂conditionalLaw a)=1 from hazard_mean ha] at hF'
  have hmean (u : ℝ→ℝ) : empiricalMean s u n w=(∑ i : Fin n,u (s.obs i w))/(n:ℝ) := by
    unfold empiricalMean
    rw [← Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ u (s.obs i w)),smul_eq_mul]
    ring
  rw [hmean] at hF' hG' hH'
  refine ⟨hF',?_,?_⟩
  · change (∑ i : Fin n,g (s.obs i w))/(n:ℝ)≤C
    unfold C
    linarith [(abs_lt.mp hG').2,le_abs_self (∫ d,g d ∂conditionalLaw a),abs_nonneg (∫ d,h d ∂conditionalLaw a)]
  · change (∑ i : Fin n,h (s.obs i w))/(n:ℝ)≤C
    unfold C
    linarith [(abs_lt.mp hH').2,le_abs_self (∫ d,h d ∂conditionalLaw a),abs_nonneg (∫ d,g d ∂conditionalLaw a)]

#print axioms moment_event
end Asymptotics.LeftPGWThresholdMomentEvent
