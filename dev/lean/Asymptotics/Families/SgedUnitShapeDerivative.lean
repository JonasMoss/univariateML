module
public import Asymptotics.Families.SgedUnitScore
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law density width)
theorem unitLogPower_integral {p : Parameter} (hp : p∈domain) (hv : p.1=1) :
    (∫ x,unitLogPower p x ∂law p)=deriv Gamma 2 := by
  let := probability hp
  rw [law,integral_withDensity_eq_integral_toReal_smul (SgedKernel.density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (SgedKernel.density_pos p _).le,smul_eq_mul]
  let f (t : ℝ) := t*log t*exp (-t)
  have hΓ : (∫ t in Ioi (0:ℝ),f t)=deriv Gamma 2 := by
    rw [(hasDerivAt_Gamma_of_pos (show (0:ℝ)<2 by norm_num)).deriv]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro t ht
    norm_num [f]; ring
  have ht := (measurePreserving_add_right (volume : Measure ℝ) p.2.1).integral_comp
    (Homeomorph.addRight p.2.1).measurableEmbedding (fun x ↦ density p x*unitLogPower p x)
  rw [← ht]
  let g (y : ℝ) := density p (y+p.2.1)*unitLogPower p (y+p.2.1)
  change (∫ y,g y)=_
  have hi : Integrable g := by
    have h := ((unitLogPower_memLp hp).integrable (by norm_num))
    rw [law,integrable_withDensity_iff_integrable_smul' (SgedKernel.density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    simp only [ENNReal.toReal_ofReal (SgedKernel.density_pos p _).le,smul_eq_mul] at h
    exact ((measurePreserving_add_right (volume : Measure ℝ) p.2.1).integrable_comp_of_integrable h)
  have hsplit := integral_add_compl (measurableSet_Ioi : MeasurableSet (Ioi (0:ℝ))) hi
  rw [compl_Ioi,integral_Iic_eq_integral_Iio] at hsplit
  rw [← hsplit]
  have hright : (∫ y in Ioi (0:ℝ),g y)= (width p)⁻¹*p.2.2.2*deriv Gamma 2 := by
    have he (y : ℝ) (hy : y∈Ioi (0:ℝ)) : g y=(width p)⁻¹*f (y/p.2.2.2) := by
      have hx : p.2.1<y+p.2.1 := by simpa using hy
      unfold g unitLogPower
      rw [density_eq hp,loss_right hp hx.le,unitLoss_right hx,add_sub_cancel_right,hv]
      norm_num [Gamma_nat_eq_factorial,f]; ring
    rw [setIntegral_congr_fun measurableSet_Ioi he,integral_const_mul]
    have hs := integral_comp_mul_left_Ioi f 0 (inv_pos.mpr hp.2.2)
    simp only [zero_mul,inv_inv,smul_eq_mul,mul_comm (p.2.2.2)⁻¹] at hs
    simp_rw [div_eq_mul_inv]; rw [hs,hΓ]; ring
  have hleft : (∫ y in Iio (0:ℝ),g y)= (width p)⁻¹*p.2.2.1*deriv Gamma 2 := by
    have hn : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
      ⟨measurable_neg,Measure.map_neg_eq_self volume⟩
    have hpre : (fun x : ℝ ↦ -x) ⁻¹' Iio (0:ℝ)=Ioi 0 := by ext x;simp
    have hh := hn.setIntegral_preimage_emb (Homeomorph.neg ℝ).measurableEmbedding
      (s := Iio (0:ℝ)) g
    rw [hpre] at hh
    rw [← hh]
    have he (y : ℝ) (hy : y∈Ioi (0:ℝ)) : g (-y)=(width p)⁻¹*f (y/p.2.2.1) := by
      have hx : -y+p.2.1<p.2.1 := by linarith [show 0<y from hy]
      unfold g unitLogPower
      rw [density_eq hp,loss_left hp hx.le,unitLoss_left hx,show p.2.1-(-y+p.2.1)=y by ring,hv]
      norm_num [Gamma_nat_eq_factorial,f]; ring
    rw [setIntegral_congr_fun measurableSet_Ioi he,integral_const_mul]
    have hs := integral_comp_mul_left_Ioi f 0 (inv_pos.mpr hp.2.1)
    simp only [zero_mul,inv_inv,smul_eq_mul,mul_comm (p.2.2.1)⁻¹] at hs
    simp_rw [div_eq_mul_inv]; rw [hs,hΓ]; ring
  rw [hright,hleft]
  have hW : width p≠0 := (width_pos hp).ne'
  field_simp [hW]
  unfold width
  ring
end Asymptotics.SgedSubunit
end
