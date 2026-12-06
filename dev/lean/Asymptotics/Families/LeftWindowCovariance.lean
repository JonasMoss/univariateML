module
public import Asymptotics.Families.RateupFiniteVector
import Mathlib.MeasureTheory.Integral.DominatedConvergence
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftWindowCovariance

/-- A shrinking-window cross moment in an arbitrary bounded density
continuous at the window center. This is the covariance calculation
shared by the GB2 kink and the Huber Laplace core. -/
theorem scaled_product (p f g : ℝ→ℝ) (hp : Continuous p) (hf : Continuous f) (hg : Continuous g)
    (hf0 : ∀ x,0≤f x) (hg0 : ∀ x,0≤g x) {M : ℝ} (hM : 0≤M)
    (hpM : ∀ x,|p x|≤M) (hI : Integrable (fun x ↦ f x*g x)) :
    Tendsto (fun w : ℝ ↦ (∫ x,p x*(w*f (x/w))*(w*g (x/w)))/w^3)
      (𝓝[>] 0) (𝓝 (p 0*(∫ x,f x*g x))) := by
  have hMeas (w : ℝ) : AEStronglyMeasurable (fun x ↦ p (w*x)*(f x*g x)) volume := ((hp.comp (continuous_const.mul continuous_id)).mul (hf.mul hg)).aestronglyMeasurable
  have hD := tendsto_integral_filter_of_dominated_convergence
    (l:=𝓝[>] (0:ℝ)) (fun x ↦ M*(f x*g x))
    (Eventually.of_forall hMeas)
    (Eventually.of_forall fun w ↦ ae_of_all _ fun x ↦ by
      rw [norm_mul,Real.norm_eq_abs,Real.norm_of_nonneg (mul_nonneg (hf0 x) (hg0 x))]
      exact mul_le_mul_of_nonneg_right (hpM (w*x)) (mul_nonneg (hf0 x) (hg0 x)))
    (hI.const_mul M) (f:=fun x ↦ p 0*(f x*g x)) (ae_of_all _ fun x ↦ by
      have H : ContinuousAt (fun w : ℝ ↦ p (w*x)*(f x*g x)) 0 := by fun_prop
      simpa using H.tendsto.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds))
  rw [integral_const_mul] at hD
  apply hD.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0<w := hw
  let F (x : ℝ) := p x*(w*f (x/w))*(w*g (x/w))
  have H := Measure.integral_comp_mul_left F w
  rw [abs_of_pos (inv_pos.mpr hw')] at H
  have hE (x : ℝ) : F (w*x)=w^2*(p (w*x)*(f x*g x)) := by
    unfold F
    rw [show w*x/w=x by field_simp [hw'.ne']]
    ring
  simp_rw [hE,integral_const_mul] at H
  change _=(∫ x,F x)/w^3
  apply (eq_div_iff (pow_ne_zero _ hw'.ne')).mpr
  have H' := congrArg (fun v : ℝ ↦ w*v) H
  simp only [smul_eq_mul] at H'
  rw [← mul_assoc w w⁻¹,mul_inv_cancel₀ hw'.ne',one_mul] at H'
  rw [← H']
  ring

variable {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]

/-- Centering/normalization constants of quadratic order do not
affect the cubic cross-moment of the two actual log contrasts. -/
theorem normalized_cross (f g : ℝ→X→ℝ) (c d : ℝ→ℝ)
    (hf : ∀ w>0,MemLp (f w) 2 ν) (hg : ∀ w>0,MemLp (g w) 2 ν)
    {mF mG cF cG K : ℝ}
    (hF : Tendsto (fun w ↦ (∫ x,f w x ∂ν)/w^2) (𝓝[>] 0) (𝓝 mF))
    (hG : Tendsto (fun w ↦ (∫ x,g w x ∂ν)/w^2) (𝓝[>] 0) (𝓝 mG))
    (hcF : Tendsto (fun w ↦ c w/w^2) (𝓝[>] 0) (𝓝 cF))
    (hcG : Tendsto (fun w ↦ d w/w^2) (𝓝[>] 0) (𝓝 cG))
    (hK : Tendsto (fun w ↦ (∫ x,f w x*g w x ∂ν)/w^3) (𝓝[>] 0) (𝓝 K)) :
    Tendsto (fun w ↦ (∫ x,(c w-f w x)*(d w-g w x) ∂ν)/w^3) (𝓝[>] 0) (𝓝 K) := by
  have hw : Tendsto (fun w : ℝ ↦ w) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have H := hK.add (hw.mul (hcF.mul hcG)) |>.sub (hw.mul (hcF.mul hG)) |>.sub (hw.mul (hcG.mul hF))
  simp only [zero_mul,add_zero,sub_zero] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw'
  have hw0 : 0<w := hw'
  have hI := (hf w hw0).integrable (by norm_num)
  have hJ := (hg w hw0).integrable (by norm_num)
  have hP : Integrable (fun x ↦ f w x*g w x) ν := (hf w hw0).integrable_mul (hg w hw0)
  have he (x : X) : (c w-f w x)*(d w-g w x)=f w x*g w x+c w*d w-c w*g w x-d w*f w x := by ring
  simp_rw [he]
  rw [integral_sub (f:=fun x ↦ f w x*g w x+c w*d w-c w*g w x)
      ((hP.add (integrable_const _)).sub (hJ.const_mul _)) (hI.const_mul _),
    integral_sub (f:=fun x ↦ f w x*g w x+c w*d w) (hP.add (integrable_const _)) (hJ.const_mul _),
    integral_add hP (integrable_const _),integral_const,integral_const_mul,integral_const_mul]
  simp [measureReal_def,smul_eq_mul]
  field_simp [hw0.ne']

#print axioms scaled_product
#print axioms normalized_cross
end Asymptotics.LeftWindowCovariance
