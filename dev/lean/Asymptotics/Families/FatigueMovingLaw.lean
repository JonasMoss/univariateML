module

public import Asymptotics.Families.FatigueFixedThresholdLocal
public import Asymptotics.Families.LocalRootExtended
public import Asymptotics.Families.LocalRootClip
public import Asymptotics.Families.ParetoClanJointMajorant
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.FatigueMoving

open FatigueFixedThresholdLocal
local notation "V" => FatigueFixedThresholdLocal.V

noncomputable def density (t : ℝ) (p : V) (x : ℝ) : ℝ :=
  if t<x then exp (logDensity (log (x-t)) p-log (x-t)) else 0

theorem density_nonneg (t : ℝ) (p : V) (x : ℝ) : 0≤density t p x := by
  unfold density
  split_ifs <;> positivity

theorem density_pos {t x : ℝ} (p : V) (h : t<x) : 0<density t p x := by
  rw [density,ite_eq_left h]
  positivity

theorem density_measurable {p : V} (hp : p∈domain) (t : ℝ) : Measurable (density t p) := by
  unfold density
  apply Measurable.ite (measurableSet_lt measurable_const measurable_id)
  · exact (((continuous_log hp).measurable.comp
      (measurable_log.comp (measurable_id.sub_const t))).sub
      (measurable_log.comp (measurable_id.sub_const t))).exp
  · exact measurable_const

noncomputable def physicalLaw (t : ℝ) (p : V) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density t p x))

theorem physicalLaw_map (t : ℝ) (p : V) :
    physicalLaw t p = (law p).map (fun y ↦ t+exp y) := by
  let e : ℝ → ℝ := fun y ↦ t+exp y
  have hm : Measurable e := measurable_const.add measurable_exp
  have hi : Function.Injective e := fun _ _ h ↦ exp_injective (add_left_cancel h)
  ext A hA
  rw [physicalLaw,withDensity_apply _ hA,Measure.map_apply hm hA,law,LocalDensity.law,
    withDensity_apply _ (hm hA)]
  have he : e '' (e ⁻¹' A)=A ∩ Ioi t := by
    ext x
    constructor
    · rintro ⟨y,hy,rfl⟩
      exact ⟨hy,lt_add_of_pos_right _ (exp_pos _)⟩
    · rintro ⟨hx,hxt⟩
      have h : e (log (x-t))=x := by
        dsimp [e]
        rw [exp_log (sub_pos.mpr hxt)]
        ring
      exact ⟨log (x-t),by simpa [h] using hx,h⟩
  have h := lintegral_image_eq_lintegral_abs_deriv_mul (hm hA)
    (fun y _ ↦ ((hasDerivAt_exp y).const_add t).hasDerivWithinAt)
    hi.injOn (fun x ↦ ENNReal.ofReal (density t p x))
  rw [he] at h
  have heq (y : ℝ) : |exp y| * density t p (e y)=exp (logDensity y p) := by
    rw [abs_of_pos (exp_pos y),density,ite_eq_left (lt_add_of_pos_right t (exp_pos y))]
    change exp y*exp (logDensity (log (t+exp y-t)) p-log (t+exp y-t))=_
    rw [add_sub_cancel_left,log_exp,← exp_add]
    congr 1
    ring
  simp_rw [← ENNReal.ofReal_mul (abs_nonneg _)] at h
  change _ = (∫⁻ y in e ⁻¹' A, ENNReal.ofReal (|exp y| * density t p (e y))) at h
  simp_rw [heq] at h
  rw [← h,← lintegral_indicator hA,← lintegral_indicator (hA.inter measurableSet_Ioi)]
  apply lintegral_congr
  intro x
  by_cases hx : x∈A <;> by_cases ht : t<x <;> simp [hx,ht,density]

theorem physicalLaw_probability {p : V} (hp : p∈domain) (t : ℝ) :
    IsProbabilityMeasure (physicalLaw t p) := by
  rw [physicalLaw_map]
  let := law_isProbabilityMeasure hp
  exact (Measure.isProbabilityMeasure_map_iff
    (measurable_const.add measurable_exp).aemeasurable).mpr inferInstance

theorem inverse_gap_moment {p : V} (hp : p∈domain) (n : ℕ) (t : ℝ) :
    Integrable (fun x ↦ ((x-t)⁻¹)^n) (physicalLaw t p) := by
  rw [physicalLaw_map,integrable_map_measure (by fun_prop)
    (show Measurable (fun y : ℝ ↦ t+exp y) by fun_prop).aemeasurable]
  apply (profile_pow_integrable hp n).mono' (by fun_prop)
  exact ae_of_all _ fun y ↦ by
    change ‖((t+exp y-t)⁻¹)^n‖≤profile y^n
    rw [add_sub_cancel_left,← exp_neg,Real.norm_of_nonneg (by positivity)]
    apply pow_le_pow_left₀ (exp_pos _).le
    unfold profile
    linarith [exp_pos y]

theorem lower_edge_bound {p : V} (hp : p∈domain) (t : ℝ) {a : ℝ} (ha : 0<a) :
    physicalLaw t p (Iic (t+a)) ≤ ENNReal.ofReal
      ((∫ x, ((x-t)⁻¹)^4 ∂physicalLaw t p)*a^4) := by
  rw [physicalLaw_map,Measure.map_apply (by fun_prop) measurableSet_Iic]
  have hi := profile_pow_integrable hp 4
  have hm : Integrable (fun y : ℝ ↦ exp (-y)^4) (law p) := by
    apply hi.mono' (by fun_prop)
    exact ae_of_all _ fun y ↦ by
      rw [Real.norm_of_nonneg (by positivity)]
      apply pow_le_pow_left₀ (exp_pos _).le
      unfold profile
      linarith [exp_pos y]
  have hpre : (fun y : ℝ ↦ t+exp y) ⁻¹' Iic (t+a) = {y | exp y≤a} := by
    ext y
    simp
  rw [hpre]
  have he : (∫ x, ((x-t)⁻¹)^4 ∂physicalLaw t p) = ∫ y, exp (-y)^4 ∂law p := by
    rw [physicalLaw_map,integral_map (by fun_prop) (by fun_prop)]
    apply integral_congr_ae
    exact ae_of_all _ fun y ↦ by simp [exp_neg]
  rw [physicalLaw_map] at he
  rw [he]
  have hni : ∀ᵐ y ∂law p, 0≤exp (-y)^4 := ae_of_all _ fun _ ↦ by positivity
  rw [ENNReal.ofReal_mul (integral_nonneg_of_ae hni),
    ofReal_integral_eq_lintegral_ofReal hm hni]
  · 
    calc
      (law p) {y | exp y≤a} = ∫⁻ y, {y | exp y≤a}.indicator (fun _ ↦ 1) y ∂law p := by
        simp [lintegral_indicator (measurableSet_le measurable_exp measurable_const)]
      _ ≤ ∫⁻ y, ENNReal.ofReal (exp (-y)^4)*ENNReal.ofReal (a^4) ∂law p := by
        apply lintegral_mono
        intro y
        by_cases hy : exp y≤a
        · rw [Set.indicator_of_mem (show y∈{y | exp y≤a} from hy)]
          change 1≤ENNReal.ofReal (exp (-y)^4)*ENNReal.ofReal (a^4)
          rw [← ENNReal.ofReal_mul (by positivity),← ENNReal.ofReal_one]
          apply ENNReal.ofReal_le_ofReal
          rw [← mul_pow,← one_pow 4,exp_neg]
          apply pow_le_pow_left₀ zero_le_one
          rw [inv_mul_eq_div,le_div_iff₀ (exp_pos _),one_mul]
          exact hy
        · simp [Set.indicator_of_notMem (show y∉{y | exp y≤a} from hy)]
      _ = _ := lintegral_mul_const _ (by fun_prop)

theorem clearance {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈domain) (t : ℝ)
    (s : IIDSample P (physicalLaw t p)) :
    ∃ a : ℕ → ℝ, (∀ n,0<a n) ∧ Tendsto a atTop (𝓝 0) ∧
      Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*a n) atTop atTop ∧
      Tendsto (fun n ↦ P {w | ∃ i : Fin n,s.obs i w≤t+a n}) atTop (𝓝 0) := by
  apply LocalRootExtended.polynomial_clearance s
    (C:=∫ x, ((x-t)⁻¹)^4 ∂physicalLaw t p) (α:=4) (β:=1/3)
    (integral_nonneg fun _ ↦ by positivity) (by norm_num) (by norm_num) (by norm_num)
  intro a ha
  simpa [Real.rpow_natCast] using lower_edge_bound hp t ha

local notation "W" => EuclideanSpace ℝ (Fin 3)

noncomputable def thresholdScore (y : ℝ) (p : V) : ℝ :=
  (1-obsDerivative y p)*exp (-y)

noncomputable def jointScore (y : ℝ) (p : V) : W :=
  WithLp.toLp 2 (Fin.cases (thresholdScore y p) (fun i ↦ score y p i))

theorem thresholdScore_gap {p : V} (hp : p∈domain) {d : ℝ} (hd : 0<d) :
    thresholdScore (log d) p =
      -(d+p 1)⁻¹+3/(2*d)+rateA p-rateD p/d^2 := by
  unfold thresholdScore obsDerivative
  rw [exp_log hd,exp_neg,exp_log hd]
  field_simp [hd.ne',(add_pos hd hp.2).ne']
  ring

theorem jointScore_independent {p : V} (hp : p∈domain) (v : W)
    (h : ∃ c : ℝ,∀ y,⟪jointScore y p,v⟫_ℝ=c) : v=0 := by
  obtain ⟨c,hc⟩ := h
  let a := p 0
  let b := p 1
  let A := v 1/(a^3*b)+v 2/(2*a^2*b^2)
  let D := v 1*b/a^3-v 2/(2*a^2)+3*v 0/2
  let E := -v 1/a-2*v 1/a^3-v 2/(2*b)+v 0*rateA p-c
  let F := -v 0*rateD p
  let G := v 2-v 0
  have he (d : ℝ) (hd : 0<d) :
      A*d^4+(A*b+E)*d^3+(E*b+D+G)*d^2+(D*b+F)*d+F*b=0 := by
    have hh := hc (log d)
    simp [jointScore,PiLp.inner_apply,Fin.sum_univ_succ,Fin.sum_univ_two,score,exp_log hd] at hh
    rw [thresholdScore_gap hp hd] at hh
    have hpoly : A*d+D/d+E+F/d^2+G/(d+b)=0 := by
      dsimp [A,D,E,F,G,a,b]
      field_simp [hp.1.ne',hp.2.ne',hd.ne',(add_pos hd hp.2).ne'] at hh ⊢
      nlinarith only [hh]
    have hb : 0<b := hp.2
    field_simp [hd.ne',(add_pos hd hb).ne'] at hpoly
    nlinarith only [hpoly]
  have h1 := he 1 (by norm_num)
  have h2 := he 2 (by norm_num)
  have h3 := he 3 (by norm_num)
  have h4 := he 4 (by norm_num)
  have h5 := he 5 (by norm_num)
  have hF : F*b=0 := by linarith
  have hv0 : v 0=0 := by
    have hF' := (mul_eq_zero.mp hF).resolve_right hp.2.ne'
    exact neg_eq_zero.mp ((mul_eq_zero.mp hF').resolve_right (rateD_pos hp).ne')
  let w : V := WithLp.toLp 2 (fun i ↦ v i.succ)
  have hw : w=0 := by
    apply score_independent hp
    refine ⟨c,fun y ↦ ?_⟩
    have hh := hc y
    simpa [jointScore,PiLp.inner_apply,Fin.sum_univ_succ,Fin.sum_univ_two,hv0,w] using hh
  ext i
  refine Fin.cases hv0 (fun j ↦ ?_) i
  exact congrArg (fun z : V ↦ z j) hw

theorem thresholdScore_continuous {p : V} (hp : p∈domain) :
    Continuous (fun y ↦ thresholdScore y p) := by
  unfold thresholdScore obsDerivative
  have hb : ∀ y : ℝ, exp y+p 1≠0 := fun y ↦ (add_pos (exp_pos y) hp.2).ne'
  fun_prop

theorem thresholdScore_bound {p : V} (hp : p∈domain) (y : ℝ) :
    |thresholdScore y p|≤(1+3/2+|rateA p|+|rateD p|)*profile y^2 := by
  have ht : 0<exp y := exp_pos _
  have he := thresholdScore_gap hp ht
  rw [log_exp] at he
  rw [he]
  let r := profile y
  have hr : 1≤r := profile_one_le _
  have hr0 : 0≤r := by linarith
  have hi : 0≤(exp y)⁻¹ := by positivity
  have hri : (exp y)⁻¹≤r := by
    rw [← exp_neg]
    unfold r profile
    linarith
  have hg : (exp y+p 1)⁻¹≤(exp y)⁻¹ := by
    apply inv_anti₀ ht
    linarith [hp.2]
  have h1 : |-(exp y+p 1)⁻¹|≤r^2 := by
    rw [abs_neg,abs_of_nonneg (by positivity [hp.2])]
    exact hg.trans (hri.trans (by nlinarith))
  have h2 : |3/(2*exp y)|≤(3/2)*r^2 := by
    rw [abs_of_nonneg (by positivity),show 3/(2*exp y)=3/2*(exp y)⁻¹ by ring]
    exact mul_le_mul_of_nonneg_left (hri.trans (by nlinarith)) (by norm_num)
  have h3 : |rateA p|≤|rateA p| *r^2 := by
    nlinarith [mul_nonneg (abs_nonneg (rateA p)) (show 0≤r^2-1 by nlinarith)]
  have h4 : |rateD p/exp y^2|≤|rateD p| *r^2 := by
    rw [abs_div,abs_of_pos (show 0<exp y^2 by positivity),div_eq_mul_inv,← inv_pow]
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hi hri 2) (abs_nonneg _)
  calc
    _ ≤ |-(exp y+p 1)⁻¹+3/(2*exp y)+rateA p|+|rateD p/exp y^2| := abs_sub _ _
    _ ≤ |-(exp y+p 1)⁻¹+3/(2*exp y)|+|rateA p|+|rateD p/exp y^2| :=
      add_le_add_left (abs_add_le _ _) _
    _ ≤ |-(exp y+p 1)⁻¹|+|3/(2*exp y)|+|rateA p|+|rateD p/exp y^2| := by
      gcongr
      exact abs_add_le _ _
    _ ≤ _ := by change _ ≤ (1+3/2+|rateA p|+|rateD p|)*r^2; linarith

theorem thresholdScore_sq_integrable {p : V} (hp : p∈domain) :
    Integrable (fun y ↦ (thresholdScore y p)^2) (law p) := by
  let C := 1+3/2+|rateA p|+|rateD p|
  apply ((profile_pow_integrable hp 4).const_mul (C^2)).mono'
    ((thresholdScore_continuous hp).pow 2).aestronglyMeasurable
  exact ae_of_all _ fun y ↦ by
    change ‖(thresholdScore y p)^2‖ ≤ C^2*profile y^4
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    have h := pow_le_pow_left₀ (abs_nonneg _) (thresholdScore_bound hp y) 2
    rw [sq_abs,mul_pow,← pow_mul] at h
    exact h

noncomputable def weightedDensity (p : V) (k y : ℝ) :=
  exp (logDensity y p+k*y)

theorem weightedDensity_bound {p : V} (hp : p∈domain) (k y : ℝ) :
    weightedDensity p k y ≤ exp (log (1+p 1)+intercept p+
      (3/2+|k|)*|y|-min (rateA p) (rateD p)*y^2/2) := by
  unfold weightedDensity
  rw [logDensity_rates y p hp]
  apply exp_le_exp.mpr
  have hlog : log (exp y+p 1)≤log (1+p 1)+|y| := by
    rw [← log_exp |y|,← log_mul (by linarith [hp.2]) (exp_pos _).ne']
    apply log_le_log (add_pos (exp_pos _) hp.2)
    have h1 := exp_le_exp.mpr (le_abs_self y)
    have h2 := one_le_exp_iff.mpr (abs_nonneg y)
    nlinarith [mul_nonneg hp.2.le (sub_nonneg.mpr h2)]
  have hpow := pow_div_factorial_le_exp |y| (abs_nonneg _) 2
  norm_num at hpow
  have hm : 0<min (rateA p) (rateD p) := lt_min (rateA_pos hp) (rateD_pos hp)
  have hdec : min (rateA p) (rateD p)*y^2/2≤rateA p*exp y+rateD p*exp (-y) := by
    by_cases hy : 0≤y
    · rw [abs_of_nonneg hy] at hpow
      nlinarith [mul_le_mul_of_nonneg_left hpow hm.le,
        mul_le_mul_of_nonneg_right (min_le_left (rateA p) (rateD p)) (exp_pos y).le,
        mul_pos (rateD_pos hp) (exp_pos (-y))]
    · have hpow' : y^2/2≤exp (-y) := by simpa [abs_of_neg (lt_of_not_ge hy)] using hpow
      nlinarith [mul_le_mul_of_nonneg_left hpow' hm.le,
        mul_le_mul_of_nonneg_right (min_le_right (rateA p) (rateD p)) (exp_pos (-y)).le,
        mul_pos (rateA_pos hp) (exp_pos y)]
  have hk : k*y≤|k| * |y| := by rw [← abs_mul]; exact le_abs_self _
  nlinarith [neg_abs_le y]

theorem weightedDensity_eventually_bound {p : V} (hp : p∈domain) (k : ℝ) :
    ∃ R : ℝ, ∀ y, R≤|y| → weightedDensity p k y≤exp (log (1+p 1)+intercept p-|y|) := by
  let m := min (rateA p) (rateD p)
  have hm : 0<m := lt_min (rateA_pos hp) (rateD_pos hp)
  refine ⟨2*(5/2+|k|)/m,fun y hy ↦ (weightedDensity_bound hp k y).trans ?_⟩
  apply exp_le_exp.mpr
  have h := (div_le_iff₀ hm).mp hy
  nlinarith [mul_nonneg (abs_nonneg y) (sub_nonneg.mpr h),sq_abs y]

theorem weightedDensity_top {p : V} (hp : p∈domain) (k : ℝ) :
    Tendsto (weightedDensity p k) atTop (𝓝 0) := by
  obtain ⟨R,hR⟩ := weightedDensity_eventually_bound hp k
  have H : Tendsto (fun y : ℝ ↦ exp (log (1+p 1)+intercept p-y)) atTop (𝓝 0) :=
    by
      have h : Tendsto (fun y : ℝ ↦ log (1+p 1)+intercept p-y) atTop atBot := by
        simpa only [sub_eq_add_neg] using (tendsto_atBot_add_const_left _ (log (1+p 1)+intercept p) tendsto_neg_atTop_atBot)
      exact tendsto_exp_atBot.comp h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ (exp_pos _).le)
  filter_upwards [eventually_ge_atTop (max R 0)] with y hy
  have hy0 := (le_max_right R 0).trans hy
  change weightedDensity p k y≤exp (log (1+p 1)+intercept p-y)
  simpa only [abs_of_nonneg hy0] using hR y (by rw [abs_of_nonneg hy0]; exact (le_max_left R 0).trans hy)

theorem weightedDensity_bot {p : V} (hp : p∈domain) (k : ℝ) :
    Tendsto (weightedDensity p k) atBot (𝓝 0) := by
  obtain ⟨R,hR⟩ := weightedDensity_eventually_bound hp k
  have H : Tendsto (fun y : ℝ ↦ exp (log (1+p 1)+intercept p+y)) atBot (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_atBot_add_const_left _ _ tendsto_id)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ (exp_pos _).le)
  filter_upwards [eventually_le_atBot (-(max R 0))] with y hy
  have hy0 : y≤0 := by linarith [le_max_right R 0]
  change weightedDensity p k y≤exp (log (1+p 1)+intercept p+y)
  simpa only [abs_of_nonpos hy0,sub_neg_eq_add] using hR y (by rw [abs_of_nonpos hy0]; linarith [le_max_left R 0])

theorem thresholdScore_integrable {p : V} (hp : p∈domain) :
    Integrable (fun y ↦ thresholdScore y p) (law p) := by
  let := law_isProbabilityMeasure hp
  exact ((memLp_two_iff_integrable_sq (thresholdScore_continuous hp).aestronglyMeasurable).mpr
    (thresholdScore_sq_integrable hp)).integrable (by norm_num)

theorem integral_density_mul {p : V} (hp : p∈domain) (f : ℝ → ℝ) :
    (∫ y,f y ∂law p)=∫ y,exp (logDensity y p)*f y := by
  rw [law,LocalDensity.law,integral_withDensity_eq_integral_toReal_smul
    (continuous_log hp).measurable.exp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]

theorem integrable_density_mul {p : V} (hp : p∈domain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun y ↦ exp (logDensity y p)*f y) := by
  rw [law,LocalDensity.law,integrable_withDensity_iff_integrable_smul'
    (continuous_log hp).measurable.exp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]

theorem weightedDensity_deriv {p : V} (hp : p∈domain) (k y : ℝ) :
    HasDerivAt (weightedDensity p k) ((obsDerivative y p+k)*weightedDensity p k y) y := by
  have h := (((hasDerivAt_observation hp y).add ((hasDerivAt_id y).const_mul k))).exp
  convert h using 1
  · ext x
    simp [weightedDensity,L,safe_eq hp]
  · simp [weightedDensity,L,safe_eq hp,mul_comm]

theorem thresholdScore_centered {p : V} (hp : p∈domain) :
    (∫ y,thresholdScore y p ∂law p)=0 := by
  have hder (y : ℝ) : HasDerivAt (weightedDensity p (-1))
      (-(exp (logDensity y p)*thresholdScore y p)) y := by
    convert weightedDensity_deriv hp (-1) y using 1
    unfold weightedDensity thresholdScore
    rw [exp_add]
    ring_nf
  have hi := ((integrable_density_mul hp _).mp (thresholdScore_integrable hp)).neg
  have he := integral_of_hasDerivAt_of_tendsto hder hi (weightedDensity_bot hp _) (weightedDensity_top hp _)
  rw [integral_neg,sub_self,neg_eq_zero] at he
  rw [integral_density_mul hp]
  exact he

local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def tail (v : W) : V := WithLp.toLp 2 (fun i ↦ v i.succ)

theorem shapeMoments {p : V} (hp : p∈domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (FatigueFixedThresholdLocal.information p) := by
  have h := FatigueFixedThresholdLocal.scoreMoments hp
  simpa only [law_eq_safe hp,S,safe_eq hp] using h

theorem law_volume_ac {p : V} (hp : p∈domain) : (volume : Measure ℝ)≪law p := by
  apply withDensity_absolutelyContinuous' ((continuous_log hp).measurable.exp.ennreal_ofReal.aemeasurable)
  exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'

theorem score_zero (y : ℝ) (p : V) : jointScore y p 0=thresholdScore y p := rfl

theorem score_succ (y : ℝ) (p : V) (i : Fin 2) : jointScore y p i.succ=FatigueFixedThresholdLocal.score y p i := rfl

theorem projected_score (y : ℝ) (p : V) (v : W) :
    ⟪jointScore y p,v⟫_ℝ=thresholdScore y p*v 0+⟪FatigueFixedThresholdLocal.score y p,tail v⟫_ℝ := by
  rw [PiLp.inner_apply,Fin.sum_univ_succ,PiLp.inner_apply]
  simp [score_zero,score_succ,tail,mul_comm]

theorem continuous_jointScore {p : V} (hp : p∈domain) : Continuous (fun y ↦ jointScore y p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · exact thresholdScore_continuous hp
  · exact (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) j).comp (FatigueFixedThresholdLocal.continuous_score hp)

theorem projection_memLp {p : V} (hp : p∈domain) (v : W) :
    MemLp (fun y ↦ ⟪jointScore y p,v⟫_ℝ) 2 (law p) := by
  have hs := (memLp_two_iff_integrable_sq
    (thresholdScore_continuous hp).aestronglyMeasurable).mpr
    (thresholdScore_sq_integrable hp)
  have h := (hs.mul_const (v 0)).add ((shapeMoments hp).square_integrable (tail v))
  change MemLp (fun y ↦ thresholdScore y p*v 0+⟪FatigueFixedThresholdLocal.score y p,tail v⟫_ℝ) 2
    (law p) at h
  simpa only [projected_score] using h

theorem projection_mean {p : V} (hp : p∈domain) (v : W) :
    (∫ y,⟪jointScore y p,v⟫_ℝ ∂law p)=0 := by
  let := law_isProbabilityMeasure hp
  simp_rw [projected_score]
  rw [integral_add ((thresholdScore_integrable hp).mul_const _)
    (((shapeMoments hp).square_integrable (tail v)).integrable (by norm_num)),
    integral_mul_const,thresholdScore_centered hp,
    (shapeMoments hp).centered,zero_mul,add_zero]

theorem coordinate_memLp {p : V} (hp : p∈domain) (i : Fin 3) :
    MemLp (fun y ↦ jointScore y p i) 2 (law p) := by
  have h := projection_memLp hp (EuclideanSpace.single i 1)
  simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Finset.sum_mul,Pi.single_apply] using h

theorem coordinate_mean {p : V} (hp : p∈domain) (i : Fin 3) :
    (∫ y,jointScore y p i ∂law p)=0 := by
  have h := projection_mean hp (EuclideanSpace.single i 1)
  simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Finset.sum_mul,Pi.single_apply] using h

noncomputable def jointInformation (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun y ↦ jointScore y p i,fun y ↦ jointScore y p j;law p]

theorem projection_variance {p : V} (hp : p∈domain) (v : W) :
    Var[fun y ↦ ⟪jointScore y p,v⟫_ℝ;law p]=⟪op (jointInformation p) v,v⟫_ℝ := by
  let := law_isProbabilityMeasure hp
  have h := coordinate_memLp hp
  rw [← covariance_self (projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (jointInformation p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,jointInformation]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {p : V} (hp : p∈domain) :
    (jointInformation p).PosDef := by
  let := law_isProbabilityMeasure hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,jointInformation,covariance_comm]
  intro x hx
  let v : W := WithLp.toLp 2 x
  suffices hv : 0<Var[fun y ↦ ⟪jointScore y p,v⟫_ℝ;law p] by
    rw [projection_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ)≪law p := law_volume_ac hp
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((continuous_jointScore hp).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (jointScore_independent hp v ⟨_,congrFun he⟩))

theorem jointScoreMoments {p : V} (hp : p∈domain) :
    ScoreMoments (law p) (fun y ↦ jointScore y p) (jointInformation p) :=
  ⟨information_posDef hp,(continuous_jointScore hp).measurable,
    projection_memLp hp,projection_mean hp,projection_variance hp⟩


theorem profile_le_exp (y : ℝ) : profile y≤3*exp |y| := by
  have h1 := exp_le_exp.mpr (le_abs_self y)
  have h2 := exp_le_exp.mpr (neg_le_abs y)
  have h3 := one_le_exp_iff.mpr (abs_nonneg y)
  unfold profile
  linarith

theorem weighted_mul_tail {p : V} (hp : p∈domain) (k : ℝ)
    {f : ℝ → ℝ} {C : ℝ} (hC : 0≤C) {N : ℕ}
    (hf : ∀ y, |f y|≤C*profile y^N) :
    Tendsto (fun y ↦ f y*weightedDensity p k y) atTop (𝓝 0) ∧
    Tendsto (fun y ↦ f y*weightedDensity p k y) atBot (𝓝 0) := by
  have hb (y : ℝ) : ‖f y*weightedDensity p k y‖≤
      C*3^N*exp ((N:ℝ)*|y|)*weightedDensity p k y := by
    rw [norm_mul,Real.norm_eq_abs,Real.norm_of_nonneg (show 0≤weightedDensity p k y from (exp_pos _).le)]
    apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    calc
      _ ≤ C*profile y^N := hf y
      _ ≤ C*(3*exp |y|)^N := mul_le_mul_of_nonneg_left
        (pow_le_pow_left₀ (le_trans zero_le_one (profile_one_le _)) (profile_le_exp y) N) hC
      _ = _ := by rw [mul_pow,← exp_nat_mul]; ring
  constructor
  · apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [mul_zero] using ((weightedDensity_top hp (k+N)).const_mul (C*3^N)))
      (Eventually.of_forall fun _ ↦ norm_nonneg _)
    filter_upwards [eventually_ge_atTop (0:ℝ)] with y hy
    have h := hb y
    rw [abs_of_nonneg hy] at h
    exact h.trans_eq (by unfold weightedDensity; rw [mul_assoc,← exp_add]; congr 2; ring)
  · apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [mul_zero] using ((weightedDensity_bot hp (k-N)).const_mul (C*3^N)))
      (Eventually.of_forall fun _ ↦ norm_nonneg _)
    filter_upwards [eventually_le_atBot (0:ℝ)] with y hy
    have h := hb y
    rw [abs_of_nonpos hy] at h
    exact h.trans_eq (by unfold weightedDensity; rw [mul_assoc,← exp_add]; congr 2; ring)

theorem growth_integrable {p : V} (hp : p∈domain) {f : ℝ → ℝ}
    (hf : Continuous f) {C : ℝ} {N : ℕ} (hb : ∀ y,|f y|≤C*profile y^N) :
    Integrable f (law p) := by
  apply ((profile_pow_integrable hp N).const_mul C).mono' hf.aestronglyMeasurable
  exact ae_of_all _ fun y ↦ by simpa [Real.norm_eq_abs] using hb y

theorem expGrowth (K : Set V) : Growth K 0 (fun y _ ↦ exp y) :=
  ⟨1,one_pos.le,1,fun y _ _ ↦ by
    rw [abs_of_pos (exp_pos _),pow_one,one_mul]
    unfold profile; linarith [exp_pos (-y)]⟩

theorem invExpGrowth (K : Set V) : Growth K 0 (fun y _ ↦ exp (-y)) :=
  ⟨1,one_pos.le,1,fun y _ _ ↦ by
    rw [abs_of_pos (exp_pos _),pow_one,one_mul]
    unfold profile; linarith [exp_pos y]⟩

theorem sumInvGrowth {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    Growth K 0 (fun y p ↦ (exp y+p 1)⁻¹) := by
  obtain ⟨C,hC,N,hN⟩ := Growth.coeff (B:=0) hK
    ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn.inv₀
      (fun p hp ↦ (hKD hp).2.ne'))
  refine ⟨C,hC,N,fun y p hp ↦ ?_⟩
  have hb := (hKD hp).2
  rw [abs_of_pos (inv_pos.mpr (add_pos (exp_pos _) hb))]
  have h := hN y p hp
  change |(p 1)⁻¹| ≤ C*profile y^N at h
  rw [abs_of_pos (inv_pos.mpr hb)] at h
  exact ((inv_le_inv₀ (add_pos (exp_pos _) hb) hb).mpr (by linarith [exp_pos y])).trans h

noncomputable def obsSecond (y : ℝ) (p : V) :=
  exp y*p 1*((exp y+p 1)⁻¹)^2-rateA p*exp y-rateD p*exp (-y)

theorem obsDerivative_deriv {p : V} (hp : p∈domain) (y : ℝ) :
    HasDerivAt (fun x ↦ obsDerivative x p) (obsSecond y p) y := by
  have he := hasDerivAt_exp y
  have h := (((he.div (he.add_const (p 1)) (add_pos (exp_pos _) hp.2).ne').sub_const (1/2)).sub
    (he.const_mul (rateA p))).add ((((hasDerivAt_id y).neg).exp).const_mul (rateD p))
  convert h using 1
  · rfl
  · unfold obsSecond
    simp
    field_simp [(add_pos (exp_pos y) hp.2).ne']
    ring

theorem obsDerivative_growth {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    Growth K 0 obsDerivative := by
  have hA := Growth.coeff (B:=0) hK (continuousOn_rateA.mono hKD)
  have hD := Growth.coeff (B:=0) hK (continuousOn_rateD.mono hKD)
  have h := ((((expGrowth K).mul (sumInvGrowth hK hKD)).sub (Growth.const (1/2))).sub
    (hA.mul (expGrowth K))).add (hD.mul (invExpGrowth K))
  exact h

theorem obsSecond_growth {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    Growth K 0 obsSecond := by
  have hb := Growth.coeff (B:=0) hK (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn
  have hA := Growth.coeff (B:=0) hK (continuousOn_rateA.mono hKD)
  have hD := Growth.coeff (B:=0) hK (continuousOn_rateD.mono hKD)
  exact ((((expGrowth K).mul hb).mul ((sumInvGrowth hK hKD).pow 2)).sub
    (hA.mul (expGrowth K))).sub (hD.mul (invExpGrowth K))

noncomputable def thresholdHessian (y : ℝ) (p : V) :=
  (1-obsDerivative y p+obsSecond y p)*exp (-2*y)

theorem thresholdHessian_integrable {p : V} (hp : p∈domain) :
    Integrable (fun y ↦ thresholdHessian y p) (law p) := by
  have hd := singleton_subset_iff.mpr hp
  have hg := (((Growth.const (S:={p}) (B:=0) 1).sub
    (obsDerivative_growth isCompact_singleton hd)).add
    (obsSecond_growth isCompact_singleton hd)).mul ((invExpGrowth {p}).pow 2)
  obtain ⟨C,hC,N,hb⟩ := hg
  apply growth_integrable hp (C:=C) (N:=N)
  · unfold thresholdHessian obsDerivative obsSecond
    have h : ∀ y : ℝ, exp y+p 1≠0 := fun y ↦ (add_pos (exp_pos _) hp.2).ne'
    fun_prop
  · intro y
    have h := hb y p (mem_singleton p)
    simpa only [thresholdHessian,← exp_nat_mul,Nat.cast_ofNat,show (2:ℝ)* -y= -2*y by ring] using h

theorem threshold_mean_hessian {p : V} (hp : p∈domain) :
    (∫ y,thresholdHessian y p ∂law p)= -(∫ y,(thresholdScore y p)^2 ∂law p) := by
  let G (y : ℝ) := (obsDerivative y p-1)*weightedDensity p (-2) y
  have hder (y : ℝ) : HasDerivAt G
      (exp (logDensity y p)*(thresholdHessian y p+(thresholdScore y p)^2)) y := by
    have H := ((obsDerivative_deriv hp y).sub_const 1).mul (weightedDensity_deriv hp (-2) y)
    convert H using 1
    unfold weightedDensity thresholdScore thresholdHessian
    rw [exp_add,mul_pow,← exp_nat_mul]
    norm_num
    ring
  have hi := (integrable_density_mul hp _).mp ((thresholdHessian_integrable hp).add
    (thresholdScore_sq_integrable hp))
  obtain ⟨C,hC,N,hb⟩ := (obsDerivative_growth (K:={p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)).sub (Growth.const 1)
  obtain ⟨ht,hb'⟩ := weighted_mul_tail hp (-2) hC (N:=N) (fun y ↦ hb y p (mem_singleton p))
  have he := integral_of_hasDerivAt_of_tendsto hder hi hb' ht
  rw [sub_self,← integral_density_mul hp] at he
  have H := integral_add (thresholdHessian_integrable hp) (thresholdScore_sq_integrable hp)
  change (∫ y,thresholdHessian y p+(thresholdScore y p)^2 ∂law p)=_ at H
  rw [H] at he
  linarith

noncomputable def obsScore (y : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![(exp y*(p 1)⁻¹-exp (-y)*p 1)*((p 0)⁻¹)^3,
    -exp y*((exp y+p 1)⁻¹)^2+
      (exp y*((p 1)⁻¹)^2+exp (-y))*(((p 0)⁻¹)^2*(1/2))]

theorem obsScore_deriv {p : V} (hp : p∈domain) (y : ℝ) (i : Fin 2) :
    HasDerivAt (fun x ↦ score x p i) (obsScore y p i) y := by
  have h := hasDerivAt_exp y
  have hi := ((hasDerivAt_id y).neg).exp
  have hInv := (h.add_const (p 1)).inv (add_pos (exp_pos _) hp.2).ne'
  fin_cases i
  · have H := ((((h.const_mul (p 1)⁻¹).add (hi.const_mul (p 1))).sub_const 2).const_mul
      (((p 0)⁻¹)^3)).const_add (-(p 0)⁻¹)
    convert H using 1
    · funext x; simp [score,exp_neg]; ring
    · simp [obsScore]; ring
  · have H := (hInv.sub_const ((1/2)*(p 1)⁻¹)).add
      (((h.const_mul (((p 1)⁻¹)^2)).sub hi).const_mul (((p 0)⁻¹)^2*(1/2)))
    convert H using 1
    · funext x; simp [score,exp_neg]; ring
    · simp [obsScore]; ring

theorem obsScore_growth {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) (i : Fin 2) :
    Growth K 0 (fun y p ↦ obsScore y p i) := by
  have gc (i : Fin 2) := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).continuousOn (s:=K)
  have ga := Growth.coeff (B:=0) hK ((gc 0).inv₀ fun p hp ↦ (hKD hp).1.ne')
  have gb := Growth.coeff (B:=0) hK ((gc 1).inv₀ fun p hp ↦ (hKD hp).2.ne')
  have gB := Growth.coeff (B:=0) hK (gc 1)
  have gt := expGrowth K
  have gi := invExpGrowth K
  fin_cases i
  · exact ((gt.mul gb).sub (gi.mul gB)).mul (ga.pow 3)
  · exact (gt.neg.mul ((sumInvGrowth hK hKD).pow 2)).add
      (((gt.mul (gb.pow 2)).add gi).mul ((ga.pow 2).mul (Growth.const (1/2))))

theorem cross_integrable {p : V} (hp : p∈domain) (i : Fin 2) :
    Integrable (fun y ↦ -obsScore y p i*exp (-y)) (law p) := by
  obtain ⟨C,hC,N,hb⟩ := (obsScore_growth (K:={p}) isCompact_singleton
    (singleton_subset_iff.mpr hp) i).neg.mul (invExpGrowth {p})
  apply growth_integrable hp (C:=C) (N:=N)
  · apply Continuous.mul _ (continuous_exp.comp continuous_neg)
    apply Continuous.neg
    fin_cases i <;> simp only [obsScore,Fin.isValue,PiLp.toLp_apply,Matrix.cons_val_zero,
      Matrix.cons_val_one,Matrix.cons_val_fin_one]
    all_goals
      have h : ∀ y : ℝ, exp y+p 1≠0 := fun y ↦ (add_pos (exp_pos _) hp.2).ne'
      fun_prop
  · exact fun y ↦ hb y p (mem_singleton p)

theorem cross_mean {p : V} (hp : p∈domain) (i : Fin 2) :
    (∫ y,-obsScore y p i*exp (-y) ∂law p)=
      -(∫ y,thresholdScore y p*score y p i ∂law p) := by
  let G (y : ℝ) := score y p i*weightedDensity p (-1) y
  have hs : MemLp (fun y ↦ score y p i) 2 (law p) := by
    have h := (shapeMoments hp).square_integrable (EuclideanSpace.single i 1)
    simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using h
  have hm := (memLp_two_iff_integrable_sq (thresholdScore_continuous hp).aestronglyMeasurable).mpr
    (thresholdScore_sq_integrable hp)
  have hj : Integrable (fun y ↦ thresholdScore y p*score y p i) (law p) := hm.integrable_mul hs
  have hi := cross_integrable hp i
  have hd (y : ℝ) : HasDerivAt G
      (-(exp (logDensity y p)*(-obsScore y p i*exp (-y)+thresholdScore y p*score y p i))) y := by
    have H := (obsScore_deriv hp y i).mul (weightedDensity_deriv hp (-1) y)
    convert H using 1
    unfold weightedDensity thresholdScore
    rw [exp_add]
    ring
  have hInt := ((integrable_density_mul hp _).mp (hi.add hj)).neg
  obtain ⟨C,hC,N,hb⟩ := score_hessian_growth (K:={p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  obtain ⟨ht,hbot⟩ := weighted_mul_tail hp (-1) hC (N:=N)
    (fun y ↦ (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le (score y p) i :
      |score y p i|≤‖score y p‖).trans (hb y p (mem_singleton p)).1)
  have he := integral_of_hasDerivAt_of_tendsto hd hInt hbot ht
  rw [sub_self,integral_neg,neg_eq_zero,← integral_density_mul hp] at he
  have H := integral_add hi hj
  change (∫ y,-obsScore y p i*exp (-y)+thresholdScore y p*score y p i ∂law p)=_ at H
  rw [H] at he
  linarith

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

noncomputable abbrev gap := ParetoClanThreshold.gap

noncomputable def tailCLM : W→L[ℝ] V :=
  (Held.includeCoordinates (Fin.succEmb 2)).adjoint

theorem tailCLM_eq (z : W) : tailCLM z=tail z := by
  ext i
  exact Held.includeCoordinates_adjoint_apply (Fin.succEmb 2) z i

theorem tail_continuous : Continuous tail := by
  have h : (fun z ↦ tailCLM z)=tail := funext tailCLM_eq
  rw [← h]
  exact tailCLM.continuous

def jointDomain : Set W := tail ⁻¹' domain

theorem isOpen_jointDomain : IsOpen jointDomain :=
  isOpen_domain.preimage tail_continuous

/-- The cutoff is half the true gap. On a sufficiently small fixed
parameter ball, if clipping occurs its cutoff is uniformly small. -/
noncomputable def G0 (t y m : ℝ) :=
  Frechet.smoothGap (exp y/2) (gap t y m)

noncomputable def G1 (t y m : ℝ) :=
  deriv (Frechet.smoothGap (exp y/2)) (gap t y m)

noncomputable def G2 (t y m : ℝ) :=
  deriv (deriv (Frechet.smoothGap (exp y/2))) (gap t y m)

theorem G0_pos (t y m : ℝ) : 0<G0 t y m :=
  Frechet.smoothGap_pos (half_pos (exp_pos y)) _

theorem G0_deriv (t y m : ℝ) : HasDerivAt (G0 t y) (-G1 t y m) m := by
  have h := Frechet.smoothGap_hasDerivAt (half_pos (exp_pos y)) (gap t y m)
  have H := (h.congr_deriv h.deriv.symm).comp m ((hasDerivAt_id m).const_sub (t+exp y))
  convert H using 1
  · rfl
  · simp [G1,gap]

theorem G1_deriv (t y m : ℝ) : HasDerivAt (G1 t y) (-G2 t y m) m := by
  have h := Frechet.smoothGap_deriv_hasDerivAt (half_pos (exp_pos y)) (gap t y m)
  have H := (h.congr_deriv h.deriv.symm).comp m ((hasDerivAt_id m).const_sub (t+exp y))
  convert H using 1
  · rfl
  · simp [G2,gap]

noncomputable def obs (t y : ℝ) (z : W) : ℝ := log (G0 t y (z 0))

noncomputable def ratio (t y : ℝ) (z : W) : ℝ := G1 t y (z 0)/G0 t y (z 0)

noncomputable def ratio2 (t y : ℝ) (z : W) : ℝ := G2 t y (z 0)/G0 t y (z 0)

noncomputable def upper (t y : ℝ) (z : W) : ℝ :=
  FatigueFixedThresholdLocal.logDensity (obs t y z) (tail z)-obs t y z

noncomputable def upperScore (t y : ℝ) (z : W) : W :=
  WithLp.toLp 2 (Fin.cases
    ((1-FatigueFixedThresholdLocal.obsDerivative (obs t y z) (tail z))*ratio t y z)
    (fun i ↦ FatigueFixedThresholdLocal.score (obs t y z) (tail z) i))

noncomputable def upperHessianMatrix (t y : ℝ) (z : W) : Matrix (Fin 3) (Fin 3) ℝ :=
  let w := obs t y z
  let p := tail z
  let r := ratio t y z
  let h := (1-FatigueFixedThresholdLocal.obsDerivative w p+obsSecond w p)*r^2+
    (FatigueFixedThresholdLocal.obsDerivative w p-1)*ratio2 t y z
  let cross (i : Fin 2) := -r*obsScore w p i
  Fin.cases (Fin.cases h cross) (fun i ↦ Fin.cases (cross i) (FatigueFixedThresholdLocal.hessianMatrix w p i))

noncomputable def upperHessian (t y : ℝ) (z : W) : W→L[ℝ] W :=
  op (upperHessianMatrix t y z)

theorem obs_deriv (t y : ℝ) (z : W) :
    HasFDerivAt (obs t y) (-(ratio t y z) • pr 0) z := by
  have h := (G0_deriv t y (z 0)).log (G0_pos t y (z 0)).ne'
  have H := h.comp_hasFDerivAt z ((pr 0).hasFDerivAt (x:=z))
  apply H.congr_fderiv
  ext v
  simp [ratio,div_eq_mul_inv]

theorem ratio_deriv (t y : ℝ) (z : W) :
    HasFDerivAt (ratio t y) ((ratio t y z^2-ratio2 t y z) • pr 0) z := by
  have h := (G1_deriv t y (z 0)).div (G0_deriv t y (z 0)) (G0_pos t y (z 0)).ne'
  have H := h.comp_hasFDerivAt z ((pr 0).hasFDerivAt (x:=z))
  apply H.congr_fderiv
  ext v
  simp [ratio,ratio2]
  field_simp [(G0_pos t y (z 0)).ne']
  ring_nf
  simp

theorem upperScore_zero (t y : ℝ) (z : W) :
    upperScore t y z 0=(1-FatigueFixedThresholdLocal.obsDerivative (obs t y z) (tail z))*ratio t y z := rfl

theorem upperScore_succ (t y : ℝ) (z : W) (i : Fin 2) :
    upperScore t y z i.succ=FatigueFixedThresholdLocal.score (obs t y z) (tail z) i := rfl


theorem upper_deriv {z : W} (hz : z∈jointDomain) (t y : ℝ) :
    HasFDerivAt (upper t y) (innerSL ℝ (upperScore t y z)) z := by
  have hp : tail z∈domain := hz
  have ha0 : z 1≠0 := hp.1.ne'
  have hb0 : z 2≠0 := hp.2.ne'
  have hs0 : exp (obs t y z)+z 2≠0 := (add_pos (exp_pos _) hp.2).ne'
  have ha := (pr 1).hasFDerivAt (x:=z)
  have hb := (pr 2).hasFDerivAt (x:=z)
  have ho := obs_deriv t y z
  have he := ho.exp
  have hi := ho.neg.exp
  have hIa := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt z ha
  have hIb := (hasDerivAt_inv hp.2.ne').comp_hasFDerivAt z hb
  have hQ := ((he.mul hIb).add (hi.mul hb)).sub_const 2
  have hT := hQ.mul ((hIa.pow 2).const_mul (1/2:ℝ))
  have hL := ((he.add hb).log (add_pos (exp_pos _) hp.2).ne').sub (ho.const_mul (3/2:ℝ))
  have H := (((hL.sub ((hb.log hp.2.ne').const_mul (1/2:ℝ))).sub
    ((ha.const_mul 2).log (mul_pos (by norm_num) hp.1).ne')).sub_const (log (2*π)/2)).sub hT
  have heq : upper t y =ᶠ[𝓝 z] (fun q : W ↦ log (exp (obs t y q)+q 2)-
    (3/2)*obs t y q-(1/2)*log (q 2)-log (2*q 1)-log (2*π)/2-
    (exp (obs t y q)*(q 2)⁻¹+exp (-(obs t y q))*q 2-2)*((1/2)*((q 1)⁻¹)^2)) := by
    filter_upwards [isOpen_jointDomain.mem_nhds hz] with q hq
    rw [upper,logDensity_eq,exp_neg]
    simp [tail]
    ring
  refine (H.congr_of_eventuallyEq heq).congr_fderiv ?_
  ext v
  rw [innerSL_apply_apply,PiLp.inner_apply,Fin.sum_univ_succ]
  simp [upperScore_zero,upperScore_succ,score,obsDerivative,rateA,rateD,tail,
    Fin.sum_univ_two,sub_apply,smul_apply,exp_neg]
  field_simp [ha0,hb0,hs0,(exp_pos (obs t y z)).ne']
  ring

theorem hessian_row_zero (t y : ℝ) (z v : W) :
    (upperHessian t y z v) 0=
      ((1-FatigueFixedThresholdLocal.obsDerivative (obs t y z) (tail z)+obsSecond (obs t y z) (tail z))*
        (ratio t y z)^2+(FatigueFixedThresholdLocal.obsDerivative (obs t y z) (tail z)-1)*ratio2 t y z)*v 0+
      ∑ j : Fin 2, (-ratio t y z*obsScore (obs t y z) (tail z) j)*v j.succ := by
  rw [show (upperHessian t y z v) 0=(upperHessianMatrix t y z *ᵥ v.ofLp) 0 from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rw [Matrix.mulVec,dotProduct,Fin.sum_univ_succ]
  rfl

theorem hessian_row_succ (t y : ℝ) (z v : W) (i : Fin 2) :
    (upperHessian t y z v) i.succ=
      (-ratio t y z*obsScore (obs t y z) (tail z) i)*v 0+
      ∑ j : Fin 2, FatigueFixedThresholdLocal.hessianMatrix (obs t y z) (tail z) i j*v j.succ := by
  rw [show (upperHessian t y z v) i.succ=(upperHessianMatrix t y z *ᵥ v.ofLp) i.succ from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rw [Matrix.mulVec,dotProduct,Fin.sum_univ_succ]
  rfl


theorem upperScore_deriv {z : W} (hz : z∈jointDomain) (t y : ℝ) :
    HasFDerivAt (upperScore t y) (upperHessian t y z) z := by
  have hp : tail z∈domain := hz
  have ha0 : z 1≠0 := hp.1.ne'
  have hb0 : z 2≠0 := hp.2.ne'
  have hs0 : exp (obs t y z)+z 2≠0 := (add_pos (exp_pos _) hp.2).ne'
  have ha := (pr 1).hasFDerivAt (x:=z)
  have hb := (pr 2).hasFDerivAt (x:=z)
  have ho := obs_deriv t y z
  have he := ho.exp
  have hi := ho.neg.exp
  have hr := ratio_deriv t y z
  have hIa := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt z ha
  have hIb := (hasDerivAt_inv hp.2.ne').comp_hasFDerivAt z hb
  have hInv := (hasDerivAt_inv hs0).comp_hasFDerivAt z (he.add hb)
  have hQ := ((he.mul hIb).add (hi.mul hb)).sub_const 2
  have hM := (he.mul (hIb.pow 2)).sub hi
  have hA := ((he.mul hInv).sub_const (1/2:ℝ)).sub
    (((hIa.pow 2).mul hIb).const_mul (1/2:ℝ) |>.mul he) |>.add
    ((((hIa.pow 2).mul hb).const_mul (1/2:ℝ)).mul hi)
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · apply HasFDerivAt.hasFDerivWithinAt
    have H := ((hA.const_sub 1).mul hr)
    refine (H.congr_of_eventuallyEq ?_).congr_fderiv ?_
    · filter_upwards [isOpen_jointDomain.mem_nhds hz] with q hq
      have ha : q 1≠0 := (show tail q∈domain from hq).1.ne'
      have hb : q 2≠0 := (show tail q∈domain from hq).2.ne'
      have hs : exp (obs t y q)+q 2≠0 := (add_pos (exp_pos _) (show tail q∈domain from hq).2).ne'
      simp [upperScore_zero,obsDerivative,rateA,rateD,tail,exp_neg]
      field_simp [ha,hb,hs,(exp_pos (obs t y q)).ne']
      ring <;> simp
    · ext v
      change _=(upperHessian t y z v) 0
      rw [hessian_row_zero]
      simp [Fin.sum_univ_two,obsScore,obsDerivative,obsSecond,rateA,rateD,tail,sub_apply,smul_apply,exp_neg]
      field_simp [ha0,hb0,hs0,(exp_pos (obs t y z)).ne']
      ring
  · fin_cases j
    · apply HasFDerivAt.hasFDerivWithinAt
      have H := hIa.neg.add (hQ.mul (hIa.pow 3))
      refine (H.congr_of_eventuallyEq ?_).congr_fderiv ?_
      · filter_upwards [isOpen_jointDomain.mem_nhds hz] with q hq
        change upperScore t y q ((0:Fin 2).succ)=_
        rw [upperScore_succ]
        simp [score,tail,exp_neg] <;> ring
      · ext v
        change _=(upperHessian t y z v) ((0:Fin 2).succ)
        rw [hessian_row_succ]
        simp [hessianMatrix,Fin.sum_univ_two,obsScore,tail,sub_apply,smul_apply,exp_neg]
        field_simp [ha0,hb0,hs0,(exp_pos (obs t y z)).ne']
        ring

    · apply HasFDerivAt.hasFDerivWithinAt
      have H := (hInv.sub (hIb.const_mul (1/2:ℝ))).add (hM.mul ((hIa.pow 2).mul_const (1/2:ℝ)))
      refine (H.congr_of_eventuallyEq ?_).congr_fderiv ?_
      · filter_upwards [isOpen_jointDomain.mem_nhds hz] with q hq
        change upperScore t y q ((1:Fin 2).succ)=_
        rw [upperScore_succ]
        simp [score,tail,exp_neg] <;> ring
      · ext v
        change _=(upperHessian t y z v) ((1:Fin 2).succ)
        rw [hessian_row_succ]
        simp [hessianMatrix,Fin.sum_univ_two,obsScore,tail,sub_apply,smul_apply,exp_neg]
        field_simp [ha0,hb0,hs0,(exp_pos (obs t y z)).ne']
        ring

end Asymptotics.FatigueMoving
end
