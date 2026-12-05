module
public import Asymptotics.Families.GPDHeldScaleProfile
public import Asymptotics.Families.GPDHeldScaleResidual
import all Asymptotics.Families.GPDHeldScaleProfile
import all Asymptotics.Families.GPDHeldScaleResidual
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Endpoint.GPDJoint
open Asymptotics.Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Joint reported limit after centering: transfer the independent oracle
limit to the actual threshold and actual shape, not merely their marginals. -/
theorem heldScale_centered_reported_joint {α : ℝ} (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X)
    (r : ℕ→ℝ) (hr : Tendsto r atTop atTop)
    (hr0 : Tendsto (fun n : ℕ ↦ r n/(n:ℝ)) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (ho : TendstoInDistribution (fun n ω ↦ r n*((endpointOracle s).estimate n ω-1))
      atTop id (fun _ ↦ P) Q)
    (he : TendstoInMeasure P (fun n ω ↦ r n*(-(1/α)/X.estimate n ω-
      (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0)) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,r n*(X.estimate n ω+1/α)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/α)) (fun _ ↦ P) ((expMeasure α).prod Q) := by
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  let a n ω := -(1/α)/X.estimate n ω
  have hameas (n : ℕ) : Measurable (a n) := measurable_const.div (X.measurable_estimate n)
  have hv (n : ℕ) : AEMeasurable (fun ω ↦ r n*(a n ω-1)) P :=
    ((hameas n).sub_const 1).const_mul _ |>.aemeasurable
  have hu (n : ℕ) : AEMeasurable (fun ω ↦ (n:ℝ)*M.estimate n ω) P :=
    ((M.measurable_estimate n).const_mul _).aemeasurable
  have hmin := sample_min_limit hα s
  have hem : TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ)*M.estimate n ω-
    (n:ℝ)*sampleMin s n ω) atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae
      (fun n ↦ ((hu n).sub (hmin.forall_aemeasurable n)).aestronglyMeasurable)
    filter_upwards [heldScale_negative_profile_ae hα s M X hm] with ω h
    apply tendsto_const_nhds.congr'
    filter_upwards [h] with n hn
    simp only [Pi.sub_apply,hn.1,sub_self]
  have hW : TendstoInMeasure P (fun n ω ↦ r n*(a n ω-1)-
    r n*((endpointOracle s).estimate n ω-1)) atTop (fun _ ↦ 0) := by
    convert he using 1
    ext n ω
    dsimp [a]
    ring
  have hwidth : TendstoInDistribution (fun n ω ↦ r n*(a n ω-1)) atTop id (fun _ ↦ P) Q :=
    limit_of_sub_tendstoInMeasure ho hv hW
  have hj := heldScale_oracle_joint hα s r hr hr0 ho
  have hj' : TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,r n*(a n ω-1)))
      atTop id (fun _ ↦ P) ((expMeasure α).prod Q) := by
    apply limit_of_sub_tendstoInMeasure hj (fun n ↦ (hu n).prodMk (hv n))
    exact pair_error_negligible hem hW
  have hc : Consistent P a 1 :=
    Inference.consistent_of_tight_rate hr (boundedInProbability_of_limit hwidth)
  have hi : Consistent P (fun n ω ↦ (a n ω)⁻¹) 1 := by
    simpa using consistent_map_real hc (continuousAt_inv₀ (by norm_num : (1:ℝ)≠0))
  have hl' : TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,(r n*(a n ω-1))*(a n ω)⁻¹/α))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/α)) (fun _ ↦ P) ((expMeasure α).prod Q) := by
    simpa only [Function.comp_def,mul_one,id_eq] using
      hj'.continuous_comp_prodMk_of_tendstoInMeasure_const
        (g:=fun p : (ℝ×ℝ)×ℝ ↦ (p.1.1,p.1.2*p.2/α)) (by fun_prop) hi
        (fun n ↦ (hameas n).inv.aemeasurable)
  apply limit_of_sub_tendstoInMeasure hl'
    (fun n ↦ (hu n).prodMk (((X.measurable_estimate n).add_const (1/α)).const_mul _ |>.aemeasurable))
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    ((tendstoInMeasure_iff_norm.mp hc) (1/2) (by norm_num)) (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hw
  by_contra hh
  have ha : a n ω ≠ 0 := by
    intro hz
    apply hh
    change (1:ℝ)/2≤‖a n ω-1‖
    rw [hz]; norm_num
  have hx : X.estimate n ω ≠ 0 := by
    intro hz
    apply ha
    simp [a,hz]
  have hz : r n*(X.estimate n ω+1/α)-r n*(a n ω-1)*(a n ω)⁻¹/α=0 := by
    dsimp [a]
    field_simp [hx,show α≠0 by linarith]
    ring
  change ε≤‖((n:ℝ)*M.estimate n ω-(n:ℝ)*M.estimate n ω,
    r n*(X.estimate n ω+1/α)-r n*(a n ω-1)*(a n ω)⁻¹/α)-(0,0)‖ at hw
  rw [hz,sub_self,show ((0,0):ℝ×ℝ)=0 by rfl,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

theorem heldScale_fractional_centered_joint {α : ℝ} (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    let := poissonLaw_probability α
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,endpointScale α n*(X.estimate n ω+1/α)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/α)) (fun _ ↦ P)
      ((expMeasure α).prod ((poissonLaw α).map (poissonRoot α))) := by
  let := poissonLaw_probability α
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  have ho := endpointOracle_limit hα h2 s
  have hw : TendstoInDistribution (fun n ω ↦ endpointScale α n*((endpointOracle s).estimate n ω-1))
      atTop id (fun _ ↦ P) ((poissonLaw α).map (poissonRoot α)) :=
    ⟨ho.forall_aemeasurable,measurable_id.aemeasurable,by simpa only [Measure.map_id] using ho.tendsto⟩
  exact heldScale_centered_reported_joint hα s M X hm _ (endpointScale_tendsto_atTop (by linarith))
    (fractional_rate_sublinear hα) hw (heldScale_fractional_centered_error hα h2 s M X hm)

theorem heldScale_critical_centered_joint
    (s : IIDSample P (powerBetaLaw 2)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/2) M X) :
    let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<2)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,criticalRate n*(X.estimate n ω+1/2)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/2)) (fun _ ↦ P)
      ((expMeasure 2).prod (gaussianReal 0 1)) := by
  exact heldScale_centered_reported_joint (by norm_num) s M X hm _ criticalRate_atTop
    critical_rate_sublinear (critical_endpointOracle_limit s) (heldScale_critical_centered_error s M X hm)

end Asymptotics.Endpoint.GPDJoint
end
