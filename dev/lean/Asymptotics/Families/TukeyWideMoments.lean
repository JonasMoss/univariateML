module

public import Asymptotics.Families.TukeyBoundedCap
public import Asymptotics.Families.TukeyLambdaHeldMuConfine
import all Asymptotics.Families.TukeyBoundedCap
import all UnivariateML.Family.TL3HeldMu
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false

/-! # Tukey lambda log moments through the uniform face

In quantile coordinates the absolute log density is bounded by an affine
function of the two endpoint logarithms. The bound depends on the true shape
and covers the entire held-location range. For the log residual, bounded
density handles the singularity at the center, and the radial density
inequality controls the tails by the absolute log density.

## Deviations

None. Both results are pointwise in the true parameter.
-/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular

theorem wide_withDensity_integrable_iff {p : V} (hp : p ∈ wideDomain)
    (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p * f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (fitted_density_measurable hp).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg_wide hp _),smul_eq_mul]

theorem wide_integrable_law_iff {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ IntegrableOn (fun u ↦ f (physical p u)) (Ioo 0 1) := by
  let A := physical p '' Ioo 0 1
  have hA : MeasurableSet A := physical_image_measurable hp.1
  have hcap : p ∈ boundedCap (p 2) := ⟨hp,le_rfl⟩
  have hEq : A.indicator (fun x ↦ density x p * f x)=fun x ↦ density x p * f x := by
    funext x
    by_cases hx : x ∈ A
    · exact indicator_of_mem hx _
    · rw [indicator_of_notMem hx,boundedCap_density_off_image hl hcap hx,zero_mul]
  have hd (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) :
      HasDerivWithinAt (physical p) (p 1*(u^(p 2-1)+(1-u)^(p 2-1))) (Ioo 0 1) u :=
    (physical_deriv hu).hasDerivWithinAt
  rw [wide_withDensity_integrable_iff hp,←hEq,integrable_indicator_iff hA]
  unfold A
  rw [integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioo hd (physical_inj hp.1)]
  apply integrable_congr
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [abs_of_pos (by positivity [hp.1,hu.1,sub_pos.mpr hu.2]),smul_eq_mul,
    ←mul_assoc,density_mul_jac hp hu,one_mul]

theorem wide_log_graph_bound {p : V} (hp : p ∈ wideDomain) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    |log (density (physical p u) p)| ≤
      |log (p 1)|+log 2+(1-p 2)*(|log u|+|log (1-u)|) := by
  have hv := sub_pos.mpr hu.2
  have hvl : 1-u≤1 := sub_le_self _ hu.1.le
  let a := u^(p 2-1)
  let b := (1-u)^(p 2-1)
  have ha : 1≤a := one_le_rpow_of_pos_of_le_one_of_nonpos hu.1 hu.2.le (sub_nonpos.mpr hp.2)
  have hb : 1≤b := one_le_rpow_of_pos_of_le_one_of_nonpos hv hvl (sub_nonpos.mpr hp.2)
  have hab : 0<a+b := by linarith
  have hle : a+b≤2*a*b := by nlinarith [mul_nonneg (sub_nonneg.mpr ha) (sub_nonneg.mpr hb)]
  have hlog := Real.log_le_log hab hle
  rw [Real.log_mul (by positivity : (2:ℝ)*a≠0) (by linarith : b≠0),
    Real.log_mul two_ne_zero (by linarith : a≠0),
    show log a=(p 2-1)*log u from Real.log_rpow hu.1 _,
    show log b=(p 2-1)*log (1-u) from Real.log_rpow hv _] at hlog
  have he : density (physical p u) p = (p 1*(a+b))⁻¹ :=
    eq_inv_of_mul_eq_one_right (density_mul_jac hp hu)
  rw [he,log_inv,abs_neg,Real.log_mul hp.1.ne' hab.ne']
  refine (abs_add_le _ _).trans ?_
  rw [abs_of_nonneg (Real.log_nonneg (by linarith : 1≤a+b)),
    abs_of_nonpos (log_nonpos hu.1.le hu.2.le),abs_of_nonpos (log_nonpos hv.le hvl)]
  linarith only [hlog]

theorem wide_log_integrable {p : V} (hp : p ∈ wideDomain) :
    Integrable (fun x ↦ Real.log (density x p)) (law p) := by
  rcases hp.2.eq_or_lt with hu | hl
  · let := fitted_probability hp
    refine (integrable_const (log (1 / (2 * p 1)))).congr ?_
    filter_upwards [fitted_density_positive_ae hp] with x hx
    by_cases h : |x - p 0| ≤ p 1
    · simp [density, hu, h]
    · simp [density, hu, h] at hx
  rw [wide_integrable_law_iff hp hl]
  have h1 : IntegrableOn (fun u : ℝ ↦ log u) (Ioo 0 1) :=
    (intervalIntegral.intervalIntegrable_log' (a:=0) (b:=1)).1.mono_set Ioo_subset_Ioc_self
  have h2 : IntegrableOn (fun u : ℝ ↦ log (1-u)) (Ioo 0 1) := by
    have h : IntervalIntegrable (fun u : ℝ ↦ log (1-u)) volume 0 1 := by
      simpa [sub_eq_add_neg,add_comm] using
        (intervalIntegral.intervalIntegrable_log' (a:=1) (b:=0)).comp_sub_left 1
    exact h.1.mono_set Ioo_subset_Ioc_self
  let : IsFiniteMeasure (volume.restrict (Ioo (0 : ℝ) 1)) := ⟨by simp⟩
  apply ((integrable_const (|log (p 1)|+log 2)).add ((h1.abs.add h2.abs).const_mul (1-p 2))).mono'
  · have hc := boundedCap_fixed_density_continuous hl (show p ∈ boundedCap (p 2) from ⟨hp,le_rfl⟩)
    apply AEMeasurable.aestronglyMeasurable
    apply (Real.measurable_log.comp hc.measurable).comp_aemeasurable
    apply ContinuousOn.aemeasurable (s:=Ioo (0 : ℝ) 1) _ measurableSet_Ioo
    exact fun u hu ↦ (physical_deriv (p:=p) hu).continuousAt.continuousWithinAt
  · filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    exact wide_log_graph_bound hp hu

theorem wide_density_peak {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1) (x : ℝ) :
    density x p ≤ 1/(2*p 1) := by
  rcases le_total (p 2) 0 with hn|hn
  · exact negative_density_peak hp hn x
  · exact fitted_density_peak ⟨hp.1,by linarith,hl.le⟩ x

theorem wide_density_residual {p : V} (hp : p ∈ wideDomain) (x : ℝ) :
    |x-p 0| * density x p ≤ 1 := by
  rcases hp.2.eq_or_lt with hu | hl
  · by_cases hx : |x - p 0| ≤ p 1
    · rw [density, ite_eq_left hu, ite_eq_left hx, ← mul_div_assoc,
        div_le_iff₀ (by positivity [hp.1])]
      linarith [hp.1]
    · simp [density, hu, hx]
  by_cases hx : x ∈ physical p '' Ioo 0 1
  · obtain ⟨u,hu,rfl⟩ := hx
    have h := (UnivariateML.TL3HeldMu.uniform_radial_tail (A := -p 2)
      (by simp) hp.2 hu (by norm_num : (0 : ℝ) <1/2) le_rfl).1
    rw [density_on_graph_wide hp hu,physical,add_sub_cancel_left,abs_mul,abs_of_pos hp.1]
    refine le_trans (le_of_eq ?_) h
    field_simp [hp.1.ne']
  · rw [boundedCap_density_off_image hl (show p ∈ boundedCap (p 2) from ⟨hp,le_rfl⟩) hx,mul_zero]
    exact zero_le_one

theorem wide_residual_log_integrable {p : V} (hp : p ∈ wideDomain) :
    Integrable (fun x ↦ Real.log |x-p 0|) (law p) := by
  let S := Icc (p 0-1) (p 0+1)
  have hS : MeasurableSet S := measurableSet_Icc
  have hc := fitted_density_measurable hp
  have hm : Measurable (fun x : ℝ ↦ log |x-p 0|) :=
    Real.measurable_log.comp (continuous_id.sub continuous_const).abs.measurable
  have hi : IntegrableOn (fun x : ℝ ↦ log (x-p 0)) S := by
    have h := (intervalIntegral.intervalIntegrable_log' (a:= -1) (b:=1)).comp_sub_right (p 0)
    apply intervalIntegrable_iff_integrableOn_Icc_of_le (by dsimp [S]; linarith) |>.mp
    simpa [S,add_comm,sub_eq_add_neg] using h
  have hi' : IntegrableOn (fun x : ℝ ↦ log |x-p 0|) S := by
    simpa only [Real.log_abs] using hi
  rw [wide_withDensity_integrable_iff hp,←integrableOn_univ,←union_compl_self S,
    integrableOn_union]
  constructor
  · apply (hi'.abs.const_mul (1/(2*p 1))).mono' (hc.mul hm).aestronglyMeasurable
    filter_upwards [] with x
    rw [Real.norm_eq_abs,Pi.mul_apply,abs_mul,abs_of_nonneg (density_nonneg_wide hp x)]
    exact mul_le_mul_of_nonneg_right (wide_fitted_density_peak hp x) (abs_nonneg _)
  · have hI := (wide_withDensity_integrable_iff hp _).mp (wide_log_integrable hp)
    apply hI.abs.restrict.mono' (hc.mul hm).aestronglyMeasurable
    filter_upwards [ae_restrict_mem hS.compl] with x hx
    have hfar : 1≤|x-p 0| := by
      by_contra! h
      apply hx
      exact ⟨by linarith [(abs_lt.mp h).1],by linarith [(abs_lt.mp h).2]⟩
    rw [Real.norm_eq_abs,Pi.mul_apply,abs_mul,abs_mul,abs_of_nonneg (log_nonneg hfar)]
    by_cases hz : density x p = 0
    · simp [hz]
    have hpos := lt_of_le_of_ne (density_nonneg_wide hp x) (Ne.symm hz)
    have hb := log_nonpos (mul_nonneg (abs_nonneg _) hpos.le) (wide_density_residual hp x)
    rw [log_mul (zero_lt_one.trans_le hfar).ne' hz] at hb
    exact mul_le_mul_of_nonneg_left (by linarith only [hb,neg_le_abs (log (density x p))])
      (abs_nonneg _)

end Asymptotics.TukeyLambdaRegular
