module

public import Asymptotics.Families.TukeyShapeCurvature
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyLambdaBase
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Information identity for shape at fixed endpoints

Differentiate the centered score times density under Lebesgue measure.
The logarithmic curvature bound supplies an integrable dominating function
throughout a fixed compact shape interval.

## Deviations

Both endpoints are held fixed on the standardized support (0,2).
The information is for the shape direction in that chart.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.MovingShape

variable {p r s x : ℝ}

noncomputable def weightLog (x : ℝ) := 1 + log (min x (2-x)) ^ 2

theorem weightLog_int : IntegrableOn weightLog (Ioo 0 2) := by
  have h := TukeyUniformShapeScore.log_square_integrable
  have h' : IntervalIntegrable (fun x : ℝ ↦ log (2-x) ^ 2) volume 1 2 := by
    simpa [show (2 : ℝ)-1=1 by norm_num] using h.symm.comp_sub_left 2
  have hl : IntervalIntegrable weightLog volume 0 1 := by
    refine ((intervalIntegrable_const (c := (1 : ℝ))).add h).congr ?_
    intro x hx
    rw [uIoc_of_le zero_le_one] at hx
    simp [weightLog,min_eq_left (show x ≤ 2-x by linarith [hx.2])]
  have hr : IntervalIntegrable weightLog volume 1 2 := by
    refine ((intervalIntegrable_const (c := (1 : ℝ))).add h').congr ?_
    intro x hx
    rw [uIoc_of_le (by norm_num : (1 : ℝ) ≤ 2)] at hx
    simp [weightLog,min_eq_right (show 2-x ≤ x by linarith [hx.1])]
  exact (hl.trans hr).1.mono_set Ioo_subset_Ioc_self

private theorem off (hs : 0 < s) (h1 : s < 1) (hx : x ∉ Ioo (0 : ℝ) 2) :
    density x (subuniformParam s) = 0 :=
  boundedCap_density_off_image h1 (subuniformParam_cap hs h1)
    (by rwa [subuniformParam_image hs])

theorem integral_eq (hs : 0 < s) (h1 : s < 1) (g : ℝ → ℝ) :
    (∫ x, g x ∂law (subuniformParam s)) =
      ∫ x in Ioo (0 : ℝ) 2, density x (subuniformParam s) * g x := by
  have h := subuniformParam_cap hs h1
  rw [law,integral_withDensity_eq_integral_toReal_smul
    (boundedCap_fixed_density_continuous h1 h).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (density_nonneg_wide h.1 _),smul_eq_mul]
  exact (setIntegral_eq_integral_of_forall_compl_eq_zero
    (fun x hx ↦ by rw [off hs h1 hx,zero_mul])).symm

private theorem density_bound (hs : s ∈ Icc p r) (hp : 0 < p) (hr : r < 1) (x : ℝ) :
    ‖density x (subuniformParam s)‖ ≤ 1/(2*p) := by
  have h := (subuniformParam_cap (hp.trans_le hs.1) (hs.2.trans_lt hr)).1
  rw [Real.norm_of_nonneg (density_nonneg_wide h _)]
  exact (wide_fitted_density_peak h x).trans
    (one_div_le_one_div_of_le (by positivity) (by change 2*p ≤ 2*s; linarith [hs.1]))

theorem weightLog_law (hs : 0 < s) (h1 : s < 1) :
    Integrable weightLog (law (subuniformParam s)) := by
  have h := subuniformParam_cap hs h1
  rw [law,integrable_withDensity_iff_integrable_smul'
    (boundedCap_fixed_density_continuous h1 h).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (density_nonneg_wide h.1 _),smul_eq_mul]
  apply IntegrableOn.integrable_of_forall_notMem_eq_zero (s := Ioo (0 : ℝ) 2)
  · apply (weightLog_int.const_mul (1/(2*s))).mono'
    · have := (boundedCap_fixed_density_continuous h1 h).measurable
      unfold weightLog
      fun_prop
    filter_upwards [] with x
    rw [norm_mul,Real.norm_of_nonneg (show 0 ≤ weightLog x by unfold weightLog; positivity)]
    exact mul_le_mul_of_nonneg_right (density_bound (left_mem_Icc.mpr le_rfl) hs h1 _)
      (by unfold weightLog; positivity)
  exact fun x hx ↦ by rw [off hs h1 hx,zero_mul]

theorem quadratic_bound (hp : 0 < p) (hr : r < 1) :
    ∃ C > 0, ∀ t ∈ Icc p r, ∀ x ∈ Ioo (0 : ℝ) 2,
      |hess t x| + score t x ^ 2 ≤ C * weightLog x := by
  obtain ⟨A,hA,ha⟩ := hess_bound hp hr
  obtain ⟨B,hB,hb⟩ := uniform_shape_envelope hp hr
  let M := B + 1/p + 1/p^2
  have hM : 0 < M := by unfold M; positivity
  refine ⟨2*A + 2*M^2, by positivity, ?_⟩
  intro t ht x hx
  let z := |log (min x (2-x))|
  have hz : 0 ≤ z := abs_nonneg _
  have ht' := hp.trans_le ht.1
  have hg : |score t x| ≤ M * (1+z) := by
    have hb' := hb t ht ht' x hx
    have h0 : |score t x + 1/t + log (min x (2-x))/t^2| ≤ B := by
      rw [score_eq ht' hx]
      exact (le_add_of_nonneg_right (abs_nonneg _)).trans hb'
    have h2 := one_div_le_one_div_of_le (sq_pos_of_pos hp) (pow_le_pow_left₀ hp.le ht.1 2)
    have h3 : |log (min x (2-x))/t^2| ≤ z * (1/p^2) := by
      rw [abs_div, abs_of_pos (sq_pos_of_pos ht'),div_eq_mul_one_div]
      exact mul_le_mul_of_nonneg_left h2 hz
    have h4 := one_div_le_one_div_of_le hp ht.1
    have h5 : 1/p^2 ≤ M := by unfold M; linarith [one_div_pos.mpr hp]
    have h6 : B + 1/p ≤ M := by unfold M; linarith [one_div_pos.mpr (sq_pos_of_pos hp)]
    apply abs_le.mpr
    constructor <;> linarith [abs_le.mp h0,abs_le.mp h3,mul_le_mul_of_nonneg_left h5 hz,
      one_div_pos.mpr ht']
  have hh := (ha t ht x hx).2
  have he : weightLog x = 1 + z^2 := by simp [weightLog,z]
  rw [he]
  have hsq := pow_le_pow_left₀ (abs_nonneg _) hg 2
  rw [sq_abs] at hsq
  change |hess t x| ≤ A*(1+z) at hh
  nlinarith only [hh,hsq,mul_nonneg hA.le (sq_nonneg (z-1)),mul_nonneg hA.le (sq_nonneg z),
    mul_nonneg hA.le hz,mul_nonneg (sq_nonneg M) (sq_nonneg (z-1))]


theorem density_pos (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    0 < density x (subuniformParam s) := by
  obtain ⟨u,hu,rfl⟩ := (show x ∈ physical (subuniformParam s) '' Ioo 0 1 by
    rwa [subuniformParam_image hs])
  exact density_graph_pos (show subuniformParam s ∈ fitDomain from
    ⟨hs,show -1 ≤ s by linarith,h1.le⟩) hu

private theorem density_deriv (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    HasDerivAt (fun t ↦ density x (subuniformParam t))
      (density x (subuniformParam s) * score s x) s := by
  have hd := (log_deriv hs h1 hx).exp
  rw [exp_log (density_pos hs h1 hx)] at hd
  apply hd.congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds hs h1] with t ht
  exact (exp_log (density_pos ht.1 ht.2 hx)).symm

theorem hess_mean (hs : 0 < s) (h1 : s < 1) :
    (∫ x, hess s x ∂law (subuniformParam s)) =
      -Var[physicalFixedEndpointShapeScore s hs; law (subuniformParam s)] := by
  obtain ⟨p,hp,hps⟩ := exists_between hs
  obtain ⟨r,hsr,hr⟩ := exists_between h1
  obtain ⟨C,hC,hb⟩ := quadratic_bound hp hr
  let μ := volume.restrict (Ioo (0 : ℝ) 2)
  let d (t x : ℝ) := density x (subuniformParam t)
  let G (t x : ℝ) := d t x * score t x
  let H (t x : ℝ) := d t x * (hess t x + score t x ^ 2)
  have hc (t : ℝ) (ht : t ∈ Icc p r) : Continuous (d t) :=
    boundedCap_fixed_density_continuous (ht.2.trans_lt hr)
      (subuniformParam_cap (hp.trans_le ht.1) (ht.2.trans_lt hr))
  have hsc (t : ℝ) (ht : t ∈ Icc p r) : ContinuousOn (score t) (Ioo (0 : ℝ) 2) := by
    intro x hx
    exact ((score_smooth (hp.trans_le ht.1) hx).continuousAt.comp
      (f:=fun y ↦ (t,y)) (continuousAt_const.prodMk_nhds continuousAt_id)).continuousWithinAt
  have hhc : ContinuousOn (hess s) (Ioo (0 : ℝ) 2) := by
    intro x hx
    exact ((hess_cont hs hx).comp (f:=fun y ↦ (s,y))
      (continuousAt_const.prodMk_nhds continuousAt_id)).continuousWithinAt
  have henv (t : ℝ) (ht : t ∈ Icc p r) (x : ℝ) (hx : x ∈ Ioo (0 : ℝ) 2) :
      ‖d t x * hess t x‖ + ‖d t x * score t x ^ 2‖ ≤ 1/(2*p) * C * weightLog x := by
    rw [norm_mul,norm_mul,← mul_add,Real.norm_eq_abs (hess t x),
      Real.norm_of_nonneg (sq_nonneg _),mul_assoc]
    exact mul_le_mul (density_bound ht hp hr x) (hb t ht x hx) (by positivity) (by positivity)
  have hsm : s ∈ Icc p r := ⟨hps.le,hsr.le⟩
  have hi : Integrable (fun x ↦ 1/(2*p) * C * weightLog x) μ :=
    weightLog_int.const_mul _
  have hd (t : ℝ) (ht : t ∈ Icc p r) (x : ℝ) (hx : x ∈ Ioo (0 : ℝ) 2) :
      HasDerivAt (fun t ↦ G t x) (H t x) t := by
    have ht0 := hp.trans_le ht.1
    apply ((density_deriv ht0 (ht.2.trans_lt hr) hx).mul (score_deriv ht0 hx)).congr_deriv
    unfold H d
    ring
  have hv (t : ℝ) (ht : t ∈ Icc p r) : ∫ x, G t x ∂μ = 0 := by
    have ht0 := hp.trans_le ht.1
    have ht1 := ht.2.trans_lt hr
    rw [show (∫ x, G t x ∂μ) = ∫ x, score t x ∂law (subuniformParam t) from
      (integral_eq ht0 ht1 _).symm]
    exact (integral_congr_ae ((subuniform_support ht0 ht1).mono fun _ hx ↦
      score_eq ht0 hx)).trans (physicalFixedEndpointShapeScore_moments ht0 ht1).2
  have hG : Integrable (G s) μ := by
    have hm := (physicalFixedEndpointShapeScore_moments hs h1).1
    let := boundedCap_probability h1 (subuniformParam_cap hs h1)
    have hh : Integrable (score s) (law (subuniformParam s)) :=
      (hm.integrable (by norm_num)).congr
        ((subuniform_support hs h1).mono fun _ hx ↦ (score_eq hs hx).symm)
    rw [law,integrable_withDensity_iff_integrable_smul' (hc s hsm).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    simp_rw [d,ENNReal.toReal_ofReal (density_nonneg_wide (subuniformParam_cap hs h1).1 _),
      smul_eq_mul] at hh
    exact hh.integrableOn
  have hS : Icc p r ∈ 𝓝 s := Icc_mem_nhds hps hsr
  obtain ⟨_,hder⟩ := hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F := G) (F' := H) hS
    (by
      filter_upwards [hS] with t ht
      exact ((hc t ht).continuousOn.mul (hsc t ht)).aestronglyMeasurable measurableSet_Ioo)
    hG (((hc s hsm).continuousOn.mul
      (hhc.add ((hsc s hsm).pow 2))).aestronglyMeasurable measurableSet_Ioo)
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx t ht
      unfold H
      rw [mul_add]
      exact (norm_add_le _ _).trans (henv t ht x hx)) hi
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx t ht using hd t ht x hx)
  have he : (fun _ ↦ (0 : ℝ)) =ᶠ[𝓝 s] fun t ↦ ∫ x, G t x ∂μ := by
    filter_upwards [hS] with t ht using (hv t ht).symm
  have hh := (hder.congr_of_eventuallyEq he).unique (hasDerivAt_const s (0 : ℝ))
  have hH : Integrable (fun x ↦ d s x * hess s x) μ :=
    hi.mono' (((hc s hsm).continuousOn.mul hhc).aestronglyMeasurable measurableSet_Ioo)
      ((ae_restrict_mem measurableSet_Ioo).mono fun x hx ↦
        (le_add_of_nonneg_right (norm_nonneg _)).trans (henv s hsm x hx))
  have hI : Integrable (fun x ↦ d s x * score s x ^ 2) μ :=
    hi.mono' (((hc s hsm).continuousOn.mul ((hsc s hsm).pow 2)).aestronglyMeasurable
      measurableSet_Ioo) ((ae_restrict_mem measurableSet_Ioo).mono fun x hx ↦
        (le_add_of_nonneg_left (norm_nonneg _)).trans (henv s hsm x hx))
  unfold H at hh
  simp_rw [mul_add] at hh
  rw [integral_add hH hI] at hh
  rw [variance_eq_integral (physicalFixedEndpointShapeScore_measurable hs).aemeasurable,
    (physicalFixedEndpointShapeScore_moments hs h1).2]
  simp only [sub_zero]
  rw [integral_eq hs h1,integral_eq hs h1]
  refine (eq_neg_of_add_eq_zero_left hh).trans (congrArg Neg.neg (integral_congr_ae ?_))
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
  rw [score_eq hs hx]

end Asymptotics.TukeyLambdaRegular.MovingShape
