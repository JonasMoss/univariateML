module

public import Asymptotics.Families.GenBetaConditionalAllFreeShape
public import Asymptotics.Families.SupportLogConvexSeparation
public import Asymptotics.Families.SupportLogConcavePeak

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaSuperunitShape
open GenBetaPowerLocal GenBetaMoving GenBetaConditionalAllFreeShape

noncomputable def physicalLog (p : V) (x : ℝ) := logDensity (log x) p-log x

theorem physicalLog_eq (p : V) {x : ℝ} (hx : 0<x) :
    physicalLog p x=log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 0*p 1*x+(p 2-1)*gapLog (p 0) x := by
  unfold physicalLog logDensity Kumar.base gapLog
  rw [exp_log hx]
  ring

theorem physicalLog_continuousOn (p : V) : ContinuousOn (physicalLog p) (Ioi 0) :=
  by
    have hl : ContinuousOn log (Ioi (0:ℝ)) := continuousOn_log.mono (fun x hx ↦ (show 0<x from hx).ne')
    exact ((continuous_logDensity p).continuousOn.comp hl (fun _ _ ↦ mem_univ _)).sub hl

theorem physicalLog_measurable (p : V) : Measurable (physicalLog p) :=
  ((continuous_logDensity p).measurable.comp measurable_log).sub measurable_log

theorem concave_superunit {p : V} (hp : p∈positiveDomain) (hc : 1≤p 2) :
    ConcaveOn ℝ (Ioi 0) (physicalLog p) := by
  refine ⟨convex_Ioi 0,?_⟩
  intro x hx y hy a b ha hb hab
  have hxy := (convex_Ioi (0:ℝ)) hx hy ha hb hab
  have H := (gapLog_strictConcave hp.1).concaveOn.2 hx hy ha hb hab
  simp only [smul_eq_mul] at H hxy ⊢
  rw [physicalLog_eq p hx,physicalLog_eq p hy,physicalLog_eq p hxy]
  have HH := mul_le_mul_of_nonneg_left H (sub_nonneg.mpr hc)
  nlinarith only [HH, congrArg (fun t : ℝ ↦ t*(log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2))) hab]

theorem strictConvex_subunit {p : V} (hp : p∈positiveDomain) (hc : p 2<1) :
    StrictConvexOn ℝ (Ioi 0) (physicalLog p) := by
  refine ⟨convex_Ioi 0,?_⟩
  intro x hx y hy hne a b ha hb hab
  have hxy := (convex_Ioi (0:ℝ)) hx hy ha.le hb.le hab
  have H := (gapLog_strictConcave hp.1).2 hx hy hne ha hb hab
  simp only [smul_eq_mul] at H hxy ⊢
  rw [physicalLog_eq p hx,physicalLog_eq p hy,physicalLog_eq p hxy]
  have HH := mul_lt_mul_of_neg_left H (sub_neg.mpr hc)
  nlinarith only [HH, congrArg (fun t : ℝ ↦ t*(log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2))) hab]

theorem density_eq (p : V) {x : ℝ} (hx : 0<x) : density 0 p x=exp (physicalLog p x) := by
  simp [density,hx,physicalLog]

theorem physical_integrable {p : V} (hp : p∈positiveDomain) :
    IntegrableOn (fun x ↦ exp (physicalLog p x)) (Ioi 0) volume ∧
    (∫ x in Ioi 0,exp (physicalLog p x))=1 := by
  let := physicalLaw_probability hp 0
  have hm : AEStronglyMeasurable (density 0 p) volume := (density_measurable hp 0).aestronglyMeasurable
  have hmass : ∫⁻ x,ENNReal.ofReal (density 0 p x)=1 := by
    have H : physicalLaw 0 p univ=1 := measure_univ
    rw [physicalLaw,withDensity_apply _ MeasurableSet.univ,setLIntegral_univ] at H
    exact H
  have hi : Integrable (density 0 p) := by
    refine ⟨hm,?_⟩
    rw [hasFiniteIntegral_iff_norm]
    simp_rw [Real.norm_eq_abs,abs_of_nonneg (density_nonneg 0 p _)]
    rw [hmass]
    exact ENNReal.one_lt_top
  have hI : (Ioi 0).indicator (fun x ↦ exp (physicalLog p x))=density 0 p := by
    ext x
    by_cases hx : 0<x
    · rw [indicator_of_mem hx,density_eq p hx]
    · simp [indicator_of_notMem (show x∉Ioi 0 from hx),density,hx]
  constructor
  · rw [← integrable_indicator_iff measurableSet_Ioi,hI]
    exact hi
  · rw [← integral_indicator measurableSet_Ioi,hI,integral_eq_lintegral_of_nonneg_ae
      (ae_of_all _ fun x ↦ density_nonneg 0 p x) hm,hmass,ENNReal.toReal_one]

theorem physicalLog_integrable {p q : V} (hp : p∈positiveDomain) (hq : q∈positiveDomain) :
    Integrable (physicalLog q) (physicalLaw 0 p) := by
  rw [physicalLaw_map]
  apply (integrable_map_measure (physicalLog_measurable q).aestronglyMeasurable
    ((measurable_const.add measurable_exp).aemeasurable)).2
  have h := (integrable_logDensity_positive hp hq).sub (integrable_obs hp)
  change Integrable (fun y ↦ logDensity y q-y) (law p) at h
  simpa [Function.comp_def,physicalLog,log_exp] using h

theorem physical_ae_positive {p : V} (hp : p∈positiveDomain) :
    ∀ᵐ x ∂physicalLaw 0 p,0<x := by
  rw [physicalLaw_map]
  rw [ae_map_iff (by fun_prop : Measurable (fun y : ℝ ↦ 0+exp y)).aemeasurable (measurableSet_Ioi : MeasurableSet (Ioi (0:ℝ)))]
  exact ae_of_all _ fun x ↦ by simp [exp_pos]

theorem physical_windows {p : V} (hp : p∈positiveDomain) {a b : ℝ} (ha : 0<a) (hab : a<b) :
    0<physicalLaw 0 p (Ioo a b) := by
  by_contra! h
  have hz : physicalLaw 0 p (Ioo a b)=0 := le_antisymm h bot_le
  rw [physicalLaw,withDensity_apply _ measurableSet_Ioo] at hz
  have H := (lintegral_eq_zero_iff' ((density_measurable hp 0).ennreal_ofReal.aemeasurable)).mp hz
  have HH : ∀ᵐ x ∂volume.restrict (Ioo a b),False := by
    filter_upwards [H,ae_restrict_mem (μ:=volume) measurableSet_Ioo] with x hx hx'
    exact (ENNReal.ofReal_pos.mpr (density_pos p (ha.trans hx'.1))).ne' hx
  have hz' : volume (Ioo a b)=0 := by
    have H0 := ae_iff.mp HH
    simpa [Measure.restrict_apply_univ] using H0
  rw [Real.volume_Ioo] at hz'
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne' hz'

noncomputable def ratio (p q : V) (x : ℝ) := exp ((physicalLog q x-physicalLog p x)/2)

theorem ratio_measurable (p q : V) : Measurable (ratio p q) :=
  (((physicalLog_measurable q).sub (physicalLog_measurable p)).div_const _).exp

theorem ratio_integrals {p q : V} (hp : p∈positiveDomain) (hq : q∈positiveDomain) :
    Integrable (ratio p q) (physicalLaw 0 p) ∧
    Integrable (fun x ↦ ratio p q x^2) (physicalLaw 0 p) ∧
    (∫ x,ratio p q x^2 ∂physicalLaw 0 p)=1 := by
  let := physicalLaw_probability hp 0
  let := law_isProbabilityMeasure hp
  let R := BetaPrimeCommon.rootRatio logDensity p q
  have he : (fun y : ℝ ↦ ratio p q (0+exp y))=R := by
    ext y
    unfold ratio physicalLog R BetaPrimeCommon.rootRatio
    simp only [zero_add,log_exp]
    congr 1
    ring
  have hsq (x : ℝ) : (R x)^2=LocalDensity.ratio logDensity p q x := by
    unfold R BetaPrimeCommon.rootRatio LocalDensity.ratio
    rw [← Real.exp_nat_mul]
    congr 1
    push_cast
    ring
  have hmul (x : ℝ) : exp (logDensity x p)*R x^2=exp (logDensity x q) := by
    rw [hsq,LocalDensity.ratio,← exp_add]
    congr 1
    ring
  let := law_isProbabilityMeasure hq
  have hNorm : ∫⁻ x,ENNReal.ofReal (exp (logDensity x q))=1 := by
    have H : law q univ=1 := measure_univ
    rw [law,LocalDensity.law,withDensity_apply _ MeasurableSet.univ,setLIntegral_univ] at H
    exact H
  have hIn : Integrable (fun x ↦ exp (logDensity x q)) := by
    refine ⟨(continuous_exp.comp (continuous_logDensity q)).measurable.aestronglyMeasurable,?_⟩
    rw [hasFiniteIntegral_iff_norm]
    simp_rw [Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    rw [hNorm]
    exact ENNReal.one_lt_top
  have hi2 : Integrable (fun x ↦ R x^2) (law p) := by
    apply (integrable_density_mul hp _).2
    simpa only [hmul] using hIn
  have hn : (∫ x,R x^2 ∂law p)=1 := by
    rw [integral_density_mul hp]
    simp_rw [hmul]
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le) hIn.aestronglyMeasurable,hNorm,ENNReal.toReal_one]
  have hiR : Integrable (fun x ↦ ratio p q x^2) (physicalLaw 0 p) := by
    rw [physicalLaw_map]
    apply (integrable_map_measure ((ratio_measurable p q).pow_const 2).aestronglyMeasurable
      (measurable_const.add measurable_exp).aemeasurable).2
    change Integrable (fun x ↦ ratio p q (0+exp x)^2) (law p)
    have he' (x : ℝ) : ratio p q (0+exp x)=R x := congrFun he x
    simpa only [he'] using hi2
  refine ⟨(hiR.add (integrable_const 1)).mono' (ratio_measurable p q).aestronglyMeasurable
    (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs,abs_of_pos (show 0<ratio p q x from exp_pos _)]; change ratio p q x≤ratio p q x^2+1; nlinarith [sq_nonneg (ratio p q x-1)]),hiR,?_⟩
  rw [physicalLaw_map]
  have H := integral_map (μ:=law p) (φ:=fun y : ℝ ↦ 0+exp y)
    (by fun_prop : Measurable (fun y : ℝ ↦ 0+exp y)).aemeasurable
    ((ratio_measurable p q).pow_const 2).aestronglyMeasurable
  rw [H]
  have he' (x : ℝ) : ratio p q (0+exp x)=R x := congrFun he x
  simpa only [he'] using hn

theorem affinity_gap {p : V} (hp : p∈positiveDomain) (ha : p 2<1) :
    ∃ η>0,∀ q∈positiveDomain,1≤q 2→
      (∫ x,ratio p q x ∂physicalLaw 0 p)≤1-η := by
  let := physicalLaw_probability hp 0
  obtain ⟨η,hη,H⟩ := SupportLogConvexSeparation.uniform_affinity_gap
    (physicalLog_continuousOn p) (strictConvex_subunit hp ha) (physicalLaw 0 p)
    (fun a b ha hab ↦ physical_windows hp ha hab)
  refine ⟨η,hη,fun q hq hc ↦ ?_⟩
  obtain ⟨h1,h2,h3⟩ := ratio_integrals hp hq
  exact H _ (concave_superunit hq hc) _ (fun _ _ ↦ rfl) h1 h2 h3.le

end Asymptotics.GenBetaSuperunitShape
