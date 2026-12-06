module

public import Asymptotics.Families.GenBetaPowerLocal
public import Asymptotics.Families.LocalRootExtended
public import Asymptotics.Families.LocalRootClip
public import Asymptotics.Families.ParetoClanJointMajorant
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.GenBetaMoving

open GenBetaPowerLocal
open Kumar (base r h base_pos base_lt_one base_ne_zero)
local notation "V" => GenBetaPowerLocal.V
local notation "W" => EuclideanSpace ℝ (Fin 4)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

-- Data coordinate -log x, endpoint coordinate -log scale. Positive
-- log-gap is the fixed-threshold observation of GenBetaPowerLocal.
noncomputable def density (t : ℝ) (p : V) (x : ℝ) : ℝ :=
  if t<x then exp (logDensity (log (x-t)) p-log (x-t)) else 0

theorem density_nonneg (t : ℝ) (p : V) (x : ℝ) : 0≤density t p x := by
  unfold density
  split_ifs <;> positivity

theorem density_pos {t x : ℝ} (p : V) (h : t<x) : 0<density t p x := by
  rw [density,ite_eq_left h]
  positivity

theorem density_measurable {p : V} (hp : p∈positiveDomain) (t : ℝ) : Measurable (density t p) := by
  unfold density
  apply Measurable.ite (measurableSet_lt measurable_const measurable_id)
  · exact (((continuous_logDensity p).measurable.comp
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

theorem physicalLaw_probability {p : V} (hp : p∈positiveDomain) (t : ℝ) :
    IsProbabilityMeasure (physicalLaw t p) := by
  rw [physicalLaw_map]
  let := law_isProbabilityMeasure hp
  exact (Measure.isProbabilityMeasure_map_iff
    (measurable_const.add measurable_exp).aemeasurable).mpr inferInstance


theorem density_edge_bound {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    {t x : ℝ} (hx : t<x) (hd : x-t≤1) :
    density t p x≤exp (leftConstant p+leftError p)*(x-t)^(p 2-1) := by
  have hg := sub_pos.mpr hx
  unfold density
  rw [ite_eq_left hx,Real.rpow_def_of_pos hg,← exp_add]
  apply exp_le_exp.mpr
  have hh := (left_density_bounds hp (log_nonpos hg.le hd)).2
  linarith

theorem lower_edge_bound {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    (t : ℝ) {a : ℝ} (ha : 0<a) :
    physicalLaw t p (Iic (t+a))≤ENNReal.ofReal (max 1 (exp (leftConstant p+leftError p))*a^(p 2)) := by
  let C := exp (leftConstant p+leftError p)
  by_cases ha1 : a≤1
  · rw [physicalLaw,withDensity_apply _ measurableSet_Iic,← lintegral_indicator measurableSet_Iic]
    have he : (Iic (t+a)).indicator (fun x ↦ ENNReal.ofReal (density t p x)) =
        (Ioc t (t+a)).indicator (fun x ↦ ENNReal.ofReal (density t p x)) := by
      funext x
      by_cases hx : t<x
      · by_cases ht : x≤t+a <;> simp [Set.mem_Ioc,Set.mem_Iic,hx,ht]
      · simp [Set.mem_Ioc,hx,density]
    rw [he,lintegral_indicator measurableSet_Ioc]
    calc
      _ ≤ ∫⁻ _ : ℝ in Ioc t (t+a), ENNReal.ofReal (C*a^(p 2-1)) := by
        apply lintegral_mono_ae
        filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
        apply ENNReal.ofReal_le_ofReal
        have hgap : x-t≤a := by linarith [hx.2]
        exact (density_edge_bound hp hreg hx.1 (hgap.trans ha1)).trans
          (mul_le_mul_of_nonneg_left (Real.rpow_le_rpow (sub_pos.mpr hx.1).le hgap (by linarith)) (exp_pos _).le)
      _ = ENNReal.ofReal (C*a^(p 2)) := by
        rw [lintegral_const,Measure.restrict_apply_univ,Real.volume_Ioc,add_sub_cancel_left,
          ← ENNReal.ofReal_mul (by positivity)]
        apply congrArg ENNReal.ofReal
        rw [mul_assoc,← Real.rpow_add_one ha.ne']
        congr 2
        ring
      _ ≤ _ := ENNReal.ofReal_le_ofReal (mul_le_mul_of_nonneg_right (le_max_right _ _) (Real.rpow_nonneg ha.le _))
  · let := physicalLaw_probability hp t
    calc
      _ ≤ physicalLaw t p univ := measure_mono (subset_univ _)
      _ = 1 := measure_univ
      _ ≤ _ := by
        rw [← ENNReal.ofReal_one]
        apply ENNReal.ofReal_le_ofReal
        have h1 : 1≤a^(p 2) := Real.one_le_rpow (le_of_not_ge ha1) (by linarith)
        nlinarith [mul_le_mul (le_max_left (1:ℝ) C) h1 zero_le_one (by positivity : 0≤max 1 C)]

theorem clearance {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ)
    (s : IIDSample P (physicalLaw t p)) :
    ∃ a : ℕ → ℝ, (∀ n,0<a n) ∧ Tendsto a atTop (𝓝 0) ∧
      Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*a n) atTop atTop ∧
      Tendsto (fun n ↦ P {w | ∃ i : Fin n,s.obs i w≤t+a n}) atTop (𝓝 0) := by
  have h := (div_lt_iff₀ hp.2.2).mpr (show 1<(1/2:ℝ)*p 2 by linarith)
  obtain ⟨β,hβ,hβ'⟩ := exists_between h
  apply LocalRootExtended.polynomial_clearance s
    (C:=max 1 (exp (leftConstant p+leftError p))) (α:=p 2) (β:=β)
    (by positivity) ((div_pos one_pos hp.2.2).trans hβ)
    ((div_lt_iff₀ hp.2.2).mp hβ) hβ'
  exact fun a ha ↦ lower_edge_bound hp hreg t ha

noncomputable def obsDerivative (z : ℝ) (p : V) :=
  1-p 0*p 1*exp z+(p 2-1)*p 0*r (p 0) z

noncomputable def thresholdScore (z : ℝ) (p : V) :=
  (1-obsDerivative z p)*exp (-z)

theorem thresholdScore_eq (z : ℝ) (p : V) :
    thresholdScore z p=p 0*p 1-(p 2-1)*p 0*r (p 0) z*exp (-z) := by
  unfold thresholdScore obsDerivative
  rw [exp_neg]
  field_simp [(exp_pos z).ne']
  ring

theorem r_atBot {a : ℝ} (ha : 0<a) :
    Tendsto (r a) atBot (𝓝 a⁻¹) := by
  have hL : Tendsto (fun z ↦ exp (-(a*exp z))*a⁻¹) atBot (𝓝 a⁻¹) := by
    have h := (Real.continuous_exp.continuousAt.tendsto.comp ((tendsto_exp_atBot.const_mul a).neg)).mul_const a⁻¹
    simpa using h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hL tendsto_const_nhds
  · refine Eventually.of_forall fun z ↦ ?_
    unfold r
    apply (le_div_iff₀ (base_pos ha z)).mpr
    have hb := (Kumar.base_comparison ha z).2
    calc
      _ ≤ (exp (-(a*exp z))*a⁻¹)*(a*exp z) :=
        mul_le_mul_of_nonneg_left hb (by positivity)
      _ = _ := by field_simp [ha.ne'] <;> ring
  · exact Eventually.of_forall (Kumar.r_le ha)

theorem obsDerivative_atBot {p : V} (hp : p∈positiveDomain) :
    Tendsto (fun z ↦ obsDerivative z p) atBot (𝓝 (p 2)) := by
  have H := ((tendsto_exp_atBot.const_mul (p 0*p 1)).const_sub 1).add
    ((r_atBot hp.1).const_mul ((p 2-1)*p 0))
  unfold obsDerivative
  convert H using 1
  rw [mul_zero,sub_zero,mul_assoc,mul_inv_cancel₀ hp.1.ne',mul_one]
  ring

theorem thresholdScore_continuous {p : V} (hp : p∈positiveDomain) :
    Continuous (fun z ↦ thresholdScore z p) := by
  unfold thresholdScore obsDerivative r
  have hb : ∀ z, base (p 0) z≠0 := fun z ↦ (base_pos hp.1 z).ne'
  unfold base at hb ⊢
  have hb2 : ∀ z, (1-exp (-(p 0*exp z)))^2≠0 := fun z ↦ pow_ne_zero _ (hb z)
  fun_prop

theorem thresholdScore_bound {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (z : ℝ) :
    |thresholdScore z p|≤p 0*p 1+(p 2-1)*exp (-z) := by
  rw [thresholdScore_eq]
  have h : p 0*r (p 0) z≤1 := by
    have h := mul_le_mul_of_nonneg_left (Kumar.r_le hp.1 z) hp.1.le
    rwa [mul_inv_cancel₀ hp.1.ne'] at h
  have hq : 0≤p 2-1 := by linarith
  have hh : 0≤p 0*r (p 0) z := mul_nonneg hp.1.le (Kumar.r_nonneg hp.1 z)
  calc
    _ ≤ |p 0*p 1|+|(p 2-1)*p 0*r (p 0) z*exp (-z)| := abs_sub _ _
    _ ≤ _ := by
      rw [abs_of_nonneg (mul_nonneg hp.1.le hp.2.1.le),abs_of_nonneg (by positivity [hp.1.le,Kumar.r_nonneg hp.1 z,show 0≤p 2-1 by linarith])]
      nlinarith [mul_le_mul_of_nonneg_right h (mul_nonneg hq (exp_pos (-z)).le)]

theorem thresholdScore_sq_integrable {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) :
    Integrable (fun z ↦ (thresholdScore z p)^2) (law p) := by
  let := law_isProbabilityMeasure hp
  have he := integrable_exp hp (t:= -2) (by linarith)
  have hE : Integrable (fun z ↦ exp (-z)^2) (law p) := by
    convert he using 1
    ext z
    rw [← exp_nat_mul]
    norm_num
  apply ((integrable_const (2*(p 0*p 1)^2)).add (hE.const_mul (2*(p 2-1)^2))).mono'
    ((thresholdScore_continuous hp).pow 2).aestronglyMeasurable
  exact ae_of_all _ fun z ↦ by
    change ‖thresholdScore z p^2‖≤2*(p 0*p 1)^2+2*(p 2-1)^2*exp (-z)^2
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    have hh := pow_le_pow_left₀ (abs_nonneg _) (thresholdScore_bound hp hreg z) 2
    rw [sq_abs] at hh
    nlinarith [sq_nonneg (p 0*p 1-(p 2-1)*exp (-z))]

theorem thresholdScore_integrable {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) :
    Integrable (fun z ↦ thresholdScore z p) (law p) := by
  let := law_isProbabilityMeasure hp
  exact ((memLp_two_iff_integrable_sq (thresholdScore_continuous hp).aestronglyMeasurable).mpr
    (thresholdScore_sq_integrable hp hreg)).integrable (by norm_num)

theorem law_volume_ac (p : V) : (volume : Measure ℝ)≪law p := by
  apply withDensity_absolutelyContinuous' ((continuous_logDensity p).measurable.exp.ennreal_ofReal.aemeasurable)
  exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'


noncomputable def weightedDensity (p : V) (k z : ℝ) :=
  exp (logDensity z p+k*z)

theorem weightedDensity_bot {p : V} (hp : p∈positiveDomain) {k : ℝ}
    (hk : 0<p 2+k) : Tendsto (weightedDensity p k) atBot (𝓝 0) := by
  let C := leftConstant p+leftError p
  have H : Tendsto (fun z ↦ exp (C+(p 2+k)*z)) atBot (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_atBot_add_const_left _ C (tendsto_id.const_mul_atBot hk))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ (exp_pos _).le)
  filter_upwards [eventually_le_atBot (0:ℝ)] with z hz
  apply exp_le_exp.mpr
  dsimp [C]
  linarith [(left_density_bounds hp hz).2]

theorem weightedDensity_top {p : V} (hp : p∈positiveDomain) (k : ℝ) :
    Tendsto (weightedDensity p k) atTop (𝓝 0) := by
  let a := tailRate p
  have ha : 0<a := mul_pos hp.1 hp.2.1
  let C := rightConstant p+rightError p+(k+2)^2/(2*a)
  have H : Tendsto (fun z : ℝ ↦ exp (C-z)) atTop (𝓝 0) := by
    have h : Tendsto (fun z : ℝ ↦ C-z) atTop atBot := by
      simpa only [sub_eq_add_neg] using (tendsto_atBot_add_const_left _ C tendsto_neg_atTop_atBot)
    exact tendsto_exp_atBot.comp h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ (exp_pos _).le)
  filter_upwards [eventually_ge_atTop (0:ℝ)] with z hz
  apply exp_le_exp.mpr
  have hE : z^2/2≤exp z := by linarith [Real.quadratic_le_exp_of_nonneg hz]
  have H : (k+2)*z-a*exp z≤(k+2)^2/(2*a) := by
    apply (le_div_iff₀ (by positivity : 0<2*a)).mpr
    nlinarith [sq_nonneg (a*z-(k+2)),mul_nonneg ha.le (show 0≤a*exp z-a*z^2/2 by nlinarith)]
  dsimp [C]
  linarith [(right_density_bounds hp hz).2]

theorem obsDerivative_deriv_log {p : V} (hp : p∈positiveDomain) (z : ℝ) :
    HasDerivAt (fun y ↦ logDensity y p) (obsDerivative z p) z := by
  have he := hasDerivAt_exp z
  have hb := ((he.const_mul (p 0)).neg.exp).const_sub 1
  have hl := hb.log (base_pos hp.1 z).ne'
  have H := (((he.const_mul (p 0*p 1)).neg.add (hl.const_mul (p 2-1))).add
    (hasDerivAt_id z)).const_add (log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2))
  convert H using 1
  · funext y; simp [logDensity,base]; ring
  · simp [obsDerivative,r,base]; ring

theorem weightedDensity_deriv {p : V} (hp : p∈positiveDomain) (k z : ℝ) :
    HasDerivAt (weightedDensity p k) ((obsDerivative z p+k)*weightedDensity p k z) z := by
  have H := ((obsDerivative_deriv_log hp z).add ((hasDerivAt_id z).const_mul k)).exp
  convert H using 1
  · rfl
  · simp [weightedDensity,mul_comm]

theorem integral_density_mul {p : V} (hp : p∈positiveDomain) (f : ℝ → ℝ) :
    (∫ y,f y ∂law p)=∫ y,exp (logDensity y p)*f y := by
  change (∫ y,f y ∂(volume.withDensity (fun z ↦ ENNReal.ofReal (exp (logDensity z p))))) = _
  rw [integral_withDensity_eq_integral_toReal_smul
    (continuous_logDensity p).measurable.exp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]

theorem integrable_density_mul {p : V} (hp : p∈positiveDomain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun y ↦ exp (logDensity y p)*f y) := by
  change Integrable f (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (logDensity z p)))) ↔ _
  rw [integrable_withDensity_iff_integrable_smul'
    (continuous_logDensity p).measurable.exp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]

theorem thresholdScore_centered {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) :
    (∫ y,thresholdScore y p ∂law p)=0 := by
  have hder (y : ℝ) : HasDerivAt (weightedDensity p (-1))
      (-(exp (logDensity y p)*thresholdScore y p)) y := by
    convert weightedDensity_deriv hp (-1) y using 1
    unfold weightedDensity thresholdScore
    rw [exp_add]
    ring_nf
  have hi := ((integrable_density_mul hp _).mp (thresholdScore_integrable hp hreg)).neg
  have he := integral_of_hasDerivAt_of_tendsto hder hi (weightedDensity_bot hp (by linarith : 0<p 2+(-1))) (weightedDensity_top hp (-1))
  rw [integral_neg,sub_self,neg_eq_zero] at he
  rw [integral_density_mul hp]
  exact he

theorem reg_domain {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) : p∈domain :=
  ⟨hp,show p 2≠1 by linarith⟩

def tail (v : W) : V := WithLp.toLp 2 (fun i ↦ v i.succ)

noncomputable def jointScore (y : ℝ) (p : V) : W :=
  WithLp.toLp 2 (Fin.cases (thresholdScore y p) (fun i ↦ GenBetaPowerLocal.score y p i))

theorem score_zero (y : ℝ) (p : V) : jointScore y p 0=thresholdScore y p := rfl

theorem score_succ (y : ℝ) (p : V) (i : Fin 3) : jointScore y p i.succ=GenBetaPowerLocal.score y p i := rfl

theorem projected_score (y : ℝ) (p : V) (v : W) :
    ⟪jointScore y p,v⟫_ℝ=thresholdScore y p*v 0+⟪GenBetaPowerLocal.score y p,tail v⟫_ℝ := by
  rw [PiLp.inner_apply,Fin.sum_univ_succ,PiLp.inner_apply]
  simp [score_zero,score_succ,tail,mul_comm]

theorem continuous_jointScore {p : V} (hp : p∈positiveDomain) : Continuous (fun y ↦ jointScore y p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · exact thresholdScore_continuous hp
  · exact (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) j).comp (GenBetaPowerLocal.continuous_score p)

theorem projection_memLp {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (v : W) :
    MemLp (fun y ↦ ⟪jointScore y p,v⟫_ℝ) 2 (GenBetaPowerLocal.law p) := by
  have hs := (memLp_two_iff_integrable_sq
    (thresholdScore_continuous hp).aestronglyMeasurable).mpr
    (thresholdScore_sq_integrable hp hreg)
  have h := (hs.mul_const (v 0)).add ((GenBetaPowerLocal.scoreMoments (reg_domain hp hreg)).square_integrable (tail v))
  change MemLp (fun y ↦ thresholdScore y p*v 0+⟪GenBetaPowerLocal.score y p,tail v⟫_ℝ) 2
    (GenBetaPowerLocal.law p) at h
  simpa only [projected_score] using h

theorem projection_mean {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (v : W) :
    (∫ y,⟪jointScore y p,v⟫_ℝ ∂GenBetaPowerLocal.law p)=0 := by
  let := GenBetaPowerLocal.law_isProbabilityMeasure hp
  simp_rw [projected_score]
  rw [integral_add ((thresholdScore_integrable hp hreg).mul_const _)
    (((GenBetaPowerLocal.scoreMoments (reg_domain hp hreg)).square_integrable (tail v)).integrable (by norm_num)),
    integral_mul_const,thresholdScore_centered hp hreg,
    (GenBetaPowerLocal.scoreMoments (reg_domain hp hreg)).centered,zero_mul,add_zero]

theorem coordinate_memLp {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (i : Fin 4) :
    MemLp (fun y ↦ jointScore y p i) 2 (GenBetaPowerLocal.law p) := by
  have h := projection_memLp hp hreg (EuclideanSpace.single i 1)
  simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Finset.sum_mul,Pi.single_apply] using h

theorem coordinate_mean {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (i : Fin 4) :
    (∫ y,jointScore y p i ∂GenBetaPowerLocal.law p)=0 := by
  have h := projection_mean hp hreg (EuclideanSpace.single i 1)
  simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Finset.sum_mul,Pi.single_apply] using h

theorem nuisance_negligible {p : V} (hp : p∈positiveDomain) (v : V) :
    Tendsto (fun y ↦ exp y*⟪GenBetaPowerLocal.score y p,v⟫_ℝ) atBot (𝓝 0) := by
  obtain ⟨C,hC,N,hbound⟩ := GenBetaPowerLocal.score_hessian_growth (K:={p})
    isCompact_singleton (singleton_subset_iff.mpr hp)
  have hlin : Tendsto (fun y : ℝ ↦ 2-y) atBot atTop :=
    tendsto_atTop_add_const_left _ 2 tendsto_neg_atBot_atTop
  have H := ((tendsto_pow_mul_exp_neg_atTop_nhds_zero N).comp hlin).const_mul (C*‖v‖*exp 2)
  have H' : Tendsto (fun y : ℝ ↦ C*‖v‖*(2-y)^N*exp y) atBot (𝓝 0) := by
    simp only [mul_zero] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    change C*‖v‖*exp 2*((2-y)^N*exp (-(2-y)))=_
    rw [show -(2-y)=y-2 by ring,exp_sub]
    field_simp
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H'
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [eventually_le_atBot (0:ℝ)] with y hy
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos (exp_pos _)]
  have hb := (hbound y p (mem_singleton p)).1
  have hprof : TrGamma.growthProfile 1 y≤2-y := by
    unfold TrGamma.growthProfile
    simp [abs_of_nonpos hy]
    linarith [exp_le_one_iff.mpr hy]
  have hb := hb.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (le_trans zero_le_one (TrGamma.growthProfile_one_le _ _)) hprof N) hC)
  calc
    _ ≤ exp y*(‖GenBetaPowerLocal.score y p‖*‖v‖) :=
      mul_le_mul_of_nonneg_left (abs_real_inner_le_norm _ _) (exp_pos _).le
    _ ≤ exp y*(C*(2-y)^N*‖v‖) :=
      mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right hb (norm_nonneg _)) (exp_pos _).le
    _ = _ := by ring

/-- Full score rank including the moving threshold. Its inverse-gap
pole cannot be cancelled by any fixed-support nuisance score. -/
theorem jointScore_independent {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    (v : W) (h : ∃ c : ℝ, ∀ y, ⟪jointScore y p,v⟫_ℝ=c) : v=0 := by
  obtain ⟨c,hc⟩ := h
  have he (y : ℝ) : (1-obsDerivative y p)*v 0+
      exp y*⟪GenBetaPowerLocal.score y p,tail v⟫_ℝ=exp y*c := by
    have hh := hc y
    rw [projected_score,thresholdScore] at hh
    have he := congrArg (fun x : ℝ ↦ exp y*x) hh
    dsimp at he
    rw [mul_add,show exp y*((1-obsDerivative y p)*exp (-y)*v 0)=
      (1-obsDerivative y p)*v 0 by
        rw [exp_neg]; field_simp] at he
    exact he
  have hL := (((obsDerivative_atBot hp).const_sub 1).mul_const (v 0)).add
    (nuisance_negligible hp (tail v))
  have hR := tendsto_exp_atBot.mul_const c
  have hL' : Tendsto (fun y ↦ exp y*c) atBot (𝓝 ((1-p 2)*v 0)) := by
    simp only [add_zero] at hL
    exact hL.congr' (Eventually.of_forall he)
  have hz : (1-p 2)*v 0=0 := by
    have hh := tendsto_nhds_unique hL' hR
    simpa using hh
  have hv0 : v 0=0 := (mul_eq_zero.mp hz).resolve_left (by linarith)
  have ht : tail v=0 := by
    apply GenBetaPowerLocal.score_independent (reg_domain hp hreg)
    refine ⟨c,fun y ↦ ?_⟩
    have hh := hc y
    rw [projected_score,hv0,mul_zero,zero_add] at hh
    exact hh
  ext i
  refine Fin.cases hv0 (fun j ↦ ?_) i
  exact congrArg (fun z : V ↦ z j) ht

noncomputable def jointInformation (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ cov[fun y ↦ jointScore y p i,fun y ↦ jointScore y p j;GenBetaPowerLocal.law p]

theorem projection_variance {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (v : W) :
    Var[fun y ↦ ⟪jointScore y p,v⟫_ℝ;GenBetaPowerLocal.law p]=⟪op (jointInformation p) v,v⟫_ℝ := by
  let := GenBetaPowerLocal.law_isProbabilityMeasure hp
  have h := coordinate_memLp hp hreg
  rw [← covariance_self (projection_memLp hp hreg v).aemeasurable,
    real_inner_comm v (op (jointInformation p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,jointInformation]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) :
    (jointInformation p).PosDef := by
  let := GenBetaPowerLocal.law_isProbabilityMeasure hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,jointInformation,covariance_comm]
  intro x hx
  let v : W := WithLp.toLp 2 x
  suffices hv : 0<Var[fun y ↦ ⟪jointScore y p,v⟫_ℝ;GenBetaPowerLocal.law p] by
    rw [projection_variance hp hreg,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (projection_memLp hp hreg v) hzero
  have hac : (volume : Measure ℝ)≪GenBetaPowerLocal.law p := law_volume_ac p
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((continuous_jointScore hp).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (jointScore_independent hp hreg v ⟨_,congrFun he⟩))

theorem jointScoreMoments {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) :
    ScoreMoments (GenBetaPowerLocal.law p) (fun y ↦ jointScore y p) (jointInformation p) :=
  ⟨information_posDef hp hreg,(continuous_jointScore hp).measurable,
    projection_memLp hp hreg,projection_mean hp hreg,projection_variance hp hreg⟩


theorem r_obs_deriv {a : ℝ} (ha : 0<a) (z : ℝ) :
    HasDerivAt (r a) (r a z-a*h a z) z := by
  have he := hasDerivAt_exp z
  have hn := ((he.const_mul a).neg.exp)
  have hb := hn.const_sub 1
  have H := (he.mul hn).div hb (base_pos ha z).ne'
  convert H using 1
  · rfl
  · unfold r h base
    simp
    field_simp [(base_pos ha z).ne']
    ring

noncomputable def obsSecond (z : ℝ) (p : V) :=
  -p 0*p 1*exp z+(p 2-1)*p 0*(r (p 0) z-p 0*h (p 0) z)

theorem obsDerivative_deriv {p : V} (hp : p∈positiveDomain) (z : ℝ) :
    HasDerivAt (fun y ↦ obsDerivative y p) (obsSecond z p) z := by
  have H := (((hasDerivAt_exp z).const_mul (p 0*p 1)).const_sub 1).add
    ((r_obs_deriv hp.1 z).const_mul ((p 2-1)*p 0))
  convert H using 1
  · rfl
  · simp [obsSecond]

noncomputable def thresholdHessian (z : ℝ) (p : V) :=
  (1-obsDerivative z p+obsSecond z p)*exp (-2*z)

theorem thresholdHessian_eq (z : ℝ) (p : V) :
    thresholdHessian z p= -(p 2-1)*p 0^2*h (p 0) z*exp (-2*z) := by
  unfold thresholdHessian obsDerivative obsSecond
  ring

theorem thresholdHessian_continuous {p : V} (hp : p∈positiveDomain) :
    Continuous (fun z ↦ thresholdHessian z p) := by
  simp_rw [thresholdHessian_eq]
  unfold h
  have hb : ∀ z, base (p 0) z≠0 := fun z ↦ (base_pos hp.1 z).ne'
  unfold base at hb ⊢
  have hb2 : ∀ z, (1-exp (-(p 0*exp z)))^2≠0 := fun z ↦ pow_ne_zero _ (hb z)
  fun_prop

theorem thresholdHessian_integrable {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) :
    Integrable (fun z ↦ thresholdHessian z p) (law p) := by
  apply ((integrable_exp hp (t:= -2) (by linarith)).const_mul
    (|p 2-1| *(p 0)^2*(2*(p 0)⁻¹^2))).mono'
      (thresholdHessian_continuous hp).aestronglyMeasurable
  exact ae_of_all _ fun z ↦ by
    rw [Real.norm_eq_abs,thresholdHessian_eq]
    simp only [abs_mul,abs_neg,abs_pow,sq_abs,abs_of_nonneg (Kumar.h_nonneg hp.1 z),abs_of_pos (exp_pos _)]
    exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left (Kumar.h_le hp.1 z) (by positivity)) (exp_pos _).le

theorem obsDerivative_bound {p : V} (hp : p∈positiveDomain) (z : ℝ) :
    |obsDerivative z p-1|≤p 0*p 1*exp z+|p 2-1| := by
  have h1 := mul_le_mul_of_nonneg_left (Kumar.r_le hp.1 z) hp.1.le
  rw [mul_inv_cancel₀ hp.1.ne'] at h1
  have h0 := mul_nonneg hp.1.le (Kumar.r_nonneg hp.1 z)
  unfold obsDerivative
  rw [show 1-p 0*p 1*exp z+(p 2-1)*p 0*r (p 0) z-1=
    -(p 0*p 1*exp z)+(p 2-1)*(p 0*r (p 0) z) by ring]
  calc
    _ ≤ |-(p 0*p 1*exp z)|+|(p 2-1)*(p 0*r (p 0) z)| := abs_add_le _ _
    _ ≤ _ := by
      rw [abs_neg,abs_of_nonneg (by positivity [hp.1.le,hp.2.1.le]),abs_mul,abs_of_nonneg h0]
      nlinarith [mul_le_mul_of_nonneg_left h1 (abs_nonneg (p 2-1))]

theorem threshold_mean_hessian {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) :
    (∫ z,thresholdHessian z p ∂law p)= -(∫ z,(thresholdScore z p)^2 ∂law p) := by
  let G (z : ℝ) := (obsDerivative z p-1)*weightedDensity p (-2) z
  have hder (z : ℝ) : HasDerivAt G
      (exp (logDensity z p)*(thresholdHessian z p+(thresholdScore z p)^2)) z := by
    have H := ((obsDerivative_deriv hp z).sub_const 1).mul (weightedDensity_deriv hp (-2) z)
    convert H using 1
    unfold weightedDensity thresholdScore thresholdHessian
    rw [exp_add,mul_pow,← exp_nat_mul]
    norm_num
    ring
  have hi := (integrable_density_mul hp _).mp ((thresholdHessian_integrable hp hreg).add
    (thresholdScore_sq_integrable hp hreg))
  have hbot : Tendsto G atBot (𝓝 0) := by
    have H := ((obsDerivative_atBot hp).sub_const 1).mul
      (weightedDensity_bot hp (k:= -2) (by linarith))
    simpa [G] using H
  have htop : Tendsto G atTop (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    have H := ((weightedDensity_top hp (-1)).const_mul (p 0*p 1)).add
      ((weightedDensity_top hp (-2)).const_mul |p 2-1|)
    simp only [mul_zero,add_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
      (Eventually.of_forall fun _ ↦ norm_nonneg _)
    refine Eventually.of_forall fun z ↦ ?_
    unfold G
    rw [norm_mul,Real.norm_eq_abs,Real.norm_of_nonneg (show 0≤weightedDensity p (-2) z from (exp_pos _).le)]
    calc
      _ ≤ (p 0*p 1*exp z+|p 2-1|)*weightedDensity p (-2) z :=
        mul_le_mul_of_nonneg_right (obsDerivative_bound hp z) (exp_pos _).le
      _ = _ := by unfold weightedDensity; rw [add_mul,mul_assoc,← exp_add]; ring_nf
  have he := integral_of_hasDerivAt_of_tendsto hder hi hbot htop
  rw [sub_self,← integral_density_mul hp] at he
  have H := integral_add (thresholdHessian_integrable hp hreg) (thresholdScore_sq_integrable hp hreg)
  change (∫ z,thresholdHessian z p+(thresholdScore z p)^2 ∂law p)=_ at H
  rw [H] at he
  linarith

noncomputable def obsScore (z : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![-p 1*exp z+(p 2-1)*(r (p 0) z-p 0*h (p 0) z),
    -p 0*exp z,p 0*r (p 0) z]

theorem obsScore_deriv {p : V} (hp : p∈positiveDomain) (z : ℝ) (i : Fin 3) :
    HasDerivAt (fun y ↦ score y p i) (obsScore z p i) z := by
  have he := hasDerivAt_exp z
  fin_cases i
  · have H := (((he.const_mul (p 1)).const_sub (p 0)⁻¹).add
      ((r_obs_deriv hp.1 z).const_mul (p 2-1)))
    convert H using 1
    · rfl
    · simp [obsScore] <;> ring
  · have H := (he.const_mul (p 0)).const_sub (TrGamma.psi (p 1+p 2)-TrGamma.psi (p 1))
    convert H using 1
    · rfl
    · simp [obsScore] <;> ring
  · have hb := (((he.const_mul (p 0)).neg.exp).const_sub 1).log (base_pos hp.1 z).ne'
    have H := hb.const_add (TrGamma.psi (p 1+p 2)-TrGamma.psi (p 2))
    convert H using 1
    · funext y; simp [score,base] <;> ring
    · simp [obsScore,r,base]; ring

theorem obsScore_continuous {p : V} (hp : p∈positiveDomain) :
    Continuous (fun z ↦ obsScore z p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  all_goals
    simp only [obsScore,r,h]
    have hb : ∀ z, base (p 0) z≠0 := fun z ↦ (base_pos hp.1 z).ne'
    unfold base at hb ⊢
    have hb2 : ∀ z, (1-exp (-(p 0*exp z)))^2≠0 := fun z ↦ pow_ne_zero _ (hb z)
    fun_prop

theorem obsScore_bound {p : V} (hp : p∈positiveDomain) (z : ℝ) (i : Fin 3) :
    |obsScore z p i|≤ (p 0+p 1)*exp z+3*|p 2-1| *(p 0)⁻¹+1 := by
  have hr0 := Kumar.r_nonneg hp.1 z
  have hr := Kumar.r_le hp.1 z
  have hh0 := Kumar.h_nonneg hp.1 z
  have hh := Kumar.h_le hp.1 z
  have ha := hp.1
  have hb := hp.2.1
  have hI : 0≤(p 0)⁻¹ := (inv_pos.mpr ha).le
  have hA : p 0*h (p 0) z≤2*(p 0)⁻¹ := by
    have h := mul_le_mul_of_nonneg_left hh ha.le
    rw [show p 0*(2*(p 0)⁻¹^2)=2*(p 0)⁻¹ by field_simp] at h
    exact h
  have hB : p 0*r (p 0) z≤1 := by
    have h := mul_le_mul_of_nonneg_left hr ha.le
    rwa [mul_inv_cancel₀ ha.ne'] at h
  fin_cases i
  · change |-p 1*exp z+(p 2-1)*(r (p 0) z-p 0*h (p 0) z)|≤_
    calc
      _ ≤ |-p 1*exp z|+|(p 2-1)*(r (p 0) z-p 0*h (p 0) z)| := abs_add_le _ _
      _ ≤ _ := by
        rw [abs_mul,abs_neg,abs_of_nonneg hb.le,abs_of_pos (exp_pos _),abs_mul]
        have hdiff : |r (p 0) z-p 0*h (p 0) z|≤3*(p 0)⁻¹ := by
          apply (abs_sub _ _).trans
          rw [abs_of_nonneg hr0,abs_of_nonneg (mul_nonneg ha.le hh0)]
          linarith
        nlinarith [mul_le_mul_of_nonneg_left hdiff (abs_nonneg (p 2-1)),mul_pos ha (exp_pos z)]
  · change |-p 0*exp z|≤_
    rw [abs_mul,abs_neg,abs_of_pos ha,abs_of_pos (exp_pos _)]
    nlinarith [mul_pos hb (exp_pos z),mul_nonneg (abs_nonneg (p 2-1)) hI]
  · change |p 0*r (p 0) z|≤_
    rw [abs_of_nonneg (mul_nonneg ha.le hr0)]
    nlinarith [mul_pos (add_pos ha hb) (exp_pos z),mul_nonneg (abs_nonneg (p 2-1)) hI]

theorem cross_integrable {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (i : Fin 3) :
    Integrable (fun z ↦ -obsScore z p i*exp (-z)) (law p) := by
  let := law_isProbabilityMeasure hp
  have he := integrable_exp hp (t:= -1) (by linarith)
  have hi := (he.const_mul (3*|p 2-1| *(p 0)⁻¹+1)).add (integrable_const (p 0+p 1))
  apply hi.mono' (((PiLp.continuous_apply 2 _ i).comp (obsScore_continuous hp)).neg.mul
    (continuous_exp.comp continuous_neg)).aestronglyMeasurable
  exact ae_of_all _ fun z ↦ by
    change ‖-obsScore z p i*exp (-z)‖≤(3*|p 2-1| *(p 0)⁻¹+1)*exp (-1*z)+(p 0+p 1)
    rw [Real.norm_eq_abs,abs_mul,abs_neg,abs_of_pos (exp_pos _)]
    calc
      _ ≤ ((p 0+p 1)*exp z+3*|p 2-1| *(p 0)⁻¹+1)*exp (-z) :=
        mul_le_mul_of_nonneg_right (obsScore_bound hp z i) (exp_pos _).le
      _ = _ := by rw [exp_neg,neg_one_mul,exp_neg]; field_simp; ring

theorem nuisance_weighted_top {p : V} (hp : p∈positiveDomain) (i : Fin 3) :
    Tendsto (fun z ↦ score z p i*weightedDensity p (-1) z) atTop (𝓝 0) := by
  obtain ⟨C,hC,N,hb⟩ := score_hessian_growth (K:={p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  have H := (weightedDensity_top hp ((N:ℝ)-1)).const_mul (C*3^N)
  simp only [mul_zero] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [eventually_ge_atTop (0:ℝ)] with z hz
  have hg : TrGamma.growthProfile 1 z≤3*exp z := by
    unfold TrGamma.growthProfile
    simp [abs_of_nonneg hz]
    linarith [add_one_le_exp z,one_le_exp_iff.mpr hz]
  have h := (hb z p (mem_singleton p)).1.trans
    (mul_le_mul_of_nonneg_left (pow_le_pow_left₀
      (le_trans zero_le_one (TrGamma.growthProfile_one_le _ _)) hg N) hC)
  rw [norm_mul,Real.norm_of_nonneg (show 0≤weightedDensity p (-1) z from (exp_pos _).le)]
  calc
    _ ≤ C*(3*exp z)^N*weightedDensity p (-1) z :=
      mul_le_mul_of_nonneg_right ((PiLp.norm_apply_le (score z p) i).trans h) (exp_pos _).le
    _ = C*3^N*(exp ((N:ℝ)*z)*weightedDensity p (-1) z) := by rw [mul_pow,← exp_nat_mul]; ring
    _ = _ := by unfold weightedDensity; rw [← exp_add]; congr 2; ring

theorem cross_mean {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (i : Fin 3) :
    (∫ y,-obsScore y p i*exp (-y) ∂law p)=
      -(∫ y,thresholdScore y p*score y p i ∂law p) := by
  let G (y : ℝ) := score y p i*weightedDensity p (-1) y
  have hs : MemLp (fun y ↦ score y p i) 2 (law p) := by
    have h := (GenBetaPowerLocal.scoreMoments (reg_domain hp hreg)).square_integrable
      (EuclideanSpace.single i 1)
    simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using h
  have hm := (memLp_two_iff_integrable_sq (thresholdScore_continuous hp).aestronglyMeasurable).mpr
    (thresholdScore_sq_integrable hp hreg)
  have hj : Integrable (fun y ↦ thresholdScore y p*score y p i) (law p) := hm.integrable_mul hs
  have hi := cross_integrable hp hreg i
  have hd (y : ℝ) : HasDerivAt G
      (-(exp (logDensity y p)*(-obsScore y p i*exp (-y)+thresholdScore y p*score y p i))) y := by
    have H := (obsScore_deriv hp y i).mul (weightedDensity_deriv hp (-1) y)
    convert H using 1
    unfold weightedDensity thresholdScore
    rw [exp_add]
    ring
  have hInt := ((integrable_density_mul hp _).mp (hi.add hj)).neg
  have hb := nuisance_negligible hp (EuclideanSpace.single i 1)
  have hb' : Tendsto (fun y ↦ exp y*score y p i) atBot (𝓝 0) := by
    simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using hb
  have hbot : Tendsto G atBot (𝓝 0) := by
    have H := hb'.mul (weightedDensity_bot hp (k:= -2) (by linarith))
    simp only [zero_mul] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    unfold G weightedDensity
    rw [mul_comm (exp y),mul_assoc,← exp_add]
    congr 2
    ring
  have he := integral_of_hasDerivAt_of_tendsto hd hInt hbot (nuisance_weighted_top hp i)
  rw [sub_self,integral_neg,neg_eq_zero,← integral_density_mul hp] at he
  have H := integral_add hi hj
  change (∫ y,-obsScore y p i*exp (-y)+thresholdScore y p*score y p i ∂law p)=_ at H
  rw [H] at he
  linarith

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

noncomputable abbrev gap := ParetoClanThreshold.gap

noncomputable def tailCLM : W→L[ℝ] V :=
  (Held.includeCoordinates (Fin.succEmb 3)).adjoint

theorem tailCLM_eq (z : W) : tailCLM z=tail z := by
  ext i
  exact Held.includeCoordinates_adjoint_apply (Fin.succEmb 3) z i

theorem tail_continuous : Continuous tail := by
  have h : (fun z ↦ tailCLM z)=tail := funext tailCLM_eq
  rw [← h]
  exact tailCLM.continuous

def jointDomain : Set W := {z | tail z∈positiveDomain ∧ 2<(tail z) 2}

theorem isOpen_jointDomain : IsOpen jointDomain := by
  change IsOpen (tail ⁻¹' positiveDomain ∩ {z : W | 2<(tail z) 2})
  apply (isOpen_positiveDomain.preimage tail_continuous).inter
  exact isOpen_lt continuous_const ((PiLp.continuous_apply 2 _ 2).comp tail_continuous)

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
  GenBetaPowerLocal.logDensity (obs t y z) (tail z)-obs t y z

noncomputable def upperScore (t y : ℝ) (z : W) : W :=
  WithLp.toLp 2 (Fin.cases
    ((1-obsDerivative (obs t y z) (tail z))*ratio t y z)
    (fun i ↦ GenBetaPowerLocal.score (obs t y z) (tail z) i))

noncomputable def upperHessianMatrix (t y : ℝ) (z : W) : Matrix (Fin 4) (Fin 4) ℝ :=
  let w := obs t y z
  let p := tail z
  let r := ratio t y z
  let h := (1-obsDerivative w p+obsSecond w p)*r^2+
    (obsDerivative w p-1)*ratio2 t y z
  let cross (i : Fin 3) := -r*obsScore w p i
  Fin.cases (Fin.cases h cross) (fun i ↦ Fin.cases (cross i) (GenBetaPowerLocal.hessianMatrix w p i))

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
    upperScore t y z 0=(1-obsDerivative (obs t y z) (tail z))*ratio t y z := rfl

theorem upperScore_succ (t y : ℝ) (z : W) (i : Fin 3) :
    upperScore t y z i.succ=GenBetaPowerLocal.score (obs t y z) (tail z) i := rfl



private theorem logGamma_deriv {a : ℝ} (ha : 0<a) :
    HasDerivAt (log ∘ Real.Gamma) (TrGamma.psi a) a := by
  have h := Real.hasDerivAt_Gamma_of_pos ha
  rw [TrGamma.psi,h.deriv]
  exact h.log (Gamma_pos_of_pos ha).ne'

theorem upper_deriv {z : W} (hz : z∈jointDomain) (t y : ℝ) :
    HasFDerivAt (upper t y) (innerSL ℝ (upperScore t y z)) z := by
  have hp := hz.1
  have ha := (pr 1).hasFDerivAt (x:=z)
  have hb := (pr 2).hasFDerivAt (x:=z)
  have hc := (pr 3).hasFDerivAt (x:=z)
  have ho := obs_deriv t y z
  have he := ho.exp
  have hn := (ha.mul he).neg.exp
  have hbase := hn.const_sub 1
  have hlog := hbase.log (base_pos hp.1 _).ne'
  have hG1 := (logGamma_deriv hp.2.1).comp_hasFDerivAt z hb
  have hG2 := (logGamma_deriv hp.2.2).comp_hasFDerivAt z hc
  have hGs := (logGamma_deriv (add_pos hp.2.1 hp.2.2)).comp_hasFDerivAt z (hb.add hc)
  have H := (((ha.log hp.1.ne').sub ((hG1.add hG2).sub hGs)).sub
    ((ha.mul hb).mul he)).add ((hc.sub_const 1).mul hlog)
  have heq : upper t y =ᶠ[𝓝 z] (fun q : W ↦ log (q 1)-
    (log (Gamma (q 2))+log (Gamma (q 3))-log (Gamma (q 2+q 3)))-
    q 1*q 2*exp (obs t y q)+(q 3-1)*log (base (q 1) (obs t y q))) := by
    filter_upwards [isOpen_jointDomain.mem_nhds hz] with q hq
    unfold upper GenBetaPowerLocal.logDensity
    rw [BetaPrime.logBeta_eq hq.1.2.1 hq.1.2.2]
    simp [tail]
  refine (H.congr_of_eventuallyEq heq).congr_fderiv ?_
  ext v
  rw [innerSL_apply_apply,PiLp.inner_apply,Fin.sum_univ_succ]
  simp [upperScore_zero,upperScore_succ,GenBetaPowerLocal.score,obsDerivative,r,base,tail,
    Fin.sum_univ_three,sub_apply,smul_apply]
  have ha0 : z 1≠0 := hp.1.ne'
  have hb0 : 1-exp (-(z 1*exp (obs t y z)))≠0 := (base_pos hp.1 _).ne'
  field_simp [ha0,hb0]
  ring

theorem hessian_row_zero (t y : ℝ) (z v : W) :
    (upperHessian t y z v) 0=
      ((1-obsDerivative (obs t y z) (tail z)+obsSecond (obs t y z) (tail z))*
        (ratio t y z)^2+(obsDerivative (obs t y z) (tail z)-1)*ratio2 t y z)*v 0+
      ∑ j : Fin 3, (-ratio t y z*obsScore (obs t y z) (tail z) j)*v j.succ := by
  rw [show (upperHessian t y z v) 0=(upperHessianMatrix t y z *ᵥ v.ofLp) 0 from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rw [Matrix.mulVec,dotProduct,Fin.sum_univ_succ]
  rfl

theorem hessian_row_succ (t y : ℝ) (z v : W) (i : Fin 3) :
    (upperHessian t y z v) i.succ=
      (-ratio t y z*obsScore (obs t y z) (tail z) i)*v 0+
      ∑ j : Fin 3, GenBetaPowerLocal.hessianMatrix (obs t y z) (tail z) i j*v j.succ := by
  rw [show (upperHessian t y z v) i.succ=(upperHessianMatrix t y z *ᵥ v.ofLp) i.succ from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rw [Matrix.mulVec,dotProduct,Fin.sum_univ_succ]
  rfl



theorem upperScore_deriv {z : W} (hz : z∈jointDomain) (t y : ℝ) :
    HasFDerivAt (upperScore t y) (upperHessian t y z) z := by
  have hp := hz.1
  have ha0 : z 1≠0 := hp.1.ne'
  have hb0 : 1-exp (-(z 1*exp (obs t y z)))≠0 := (base_pos hp.1 _).ne'
  have ha := (pr 1).hasFDerivAt (x:=z)
  have hb := (pr 2).hasFDerivAt (x:=z)
  have hc := (pr 3).hasFDerivAt (x:=z)
  have ho := obs_deriv t y z
  have he := ho.exp
  have hr := ratio_deriv t y z
  have hn := (ha.mul he).neg.exp
  have hbase := hn.const_sub 1
  have hlog := hbase.log hb0
  have hR := (he.mul hn).mul ((hasDerivAt_inv hb0).comp_hasFDerivAt z hbase)
  have hIa := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt z ha
  have g1 := ((TrGamma.analyticAt_psi hp.2.1).differentiableAt.hasDerivAt).comp_hasFDerivAt z hb
  have g2 := ((TrGamma.analyticAt_psi hp.2.2).differentiableAt.hasDerivAt).comp_hasFDerivAt z hc
  have gs := ((TrGamma.analyticAt_psi (add_pos hp.2.1 hp.2.2)).differentiableAt.hasDerivAt).comp_hasFDerivAt z (hb.add hc)
  have hA := (((ha.mul hb).mul he).const_sub 1).add (((hc.sub_const 1).mul ha).mul hR)
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((hA.const_sub 1).mul hr).congr_fderiv ?_
    ext v
    change _=(upperHessian t y z v) 0
    rw [hessian_row_zero]
    simp [Fin.sum_univ_three,obsScore,obsDerivative,obsSecond,r,h,base,tail,sub_apply,smul_apply]
    field_simp [ha0,hb0]
    ring
  · fin_cases j
    · apply HasFDerivAt.hasFDerivWithinAt
      refine ((hIa.sub (hb.mul he)).add ((hc.sub_const 1).mul hR)).congr_fderiv ?_
      ext v
      change _=(upperHessian t y z v) ((0:Fin 3).succ)
      rw [hessian_row_succ]
      simp [GenBetaPowerLocal.hessianMatrix,Fin.sum_univ_three,obsScore,r,h,base,tail,sub_apply,smul_apply]
      field_simp [ha0,hb0]
      ring
    · apply HasFDerivAt.hasFDerivWithinAt
      refine ((gs.sub g1).sub (ha.mul he)).congr_fderiv ?_
      ext v
      change _=(upperHessian t y z v) ((1:Fin 3).succ)
      rw [hessian_row_succ]
      simp [GenBetaPowerLocal.hessianMatrix,Fin.sum_univ_three,obsScore,tail,sub_apply,smul_apply]
      ring
    · apply HasFDerivAt.hasFDerivWithinAt
      refine ((gs.sub g2).add hlog).congr_fderiv ?_
      ext v
      change _=(upperHessian t y z v) ((2:Fin 3).succ)
      rw [hessian_row_succ]
      simp [GenBetaPowerLocal.hessianMatrix,Fin.sum_univ_three,obsScore,r,h,base,tail,sub_apply,smul_apply]
      field_simp [hb0]
      ring

end Asymptotics.GenBetaMoving
end
