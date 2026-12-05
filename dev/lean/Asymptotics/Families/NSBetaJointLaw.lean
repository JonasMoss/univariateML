module

public import Asymptotics.Families.NSBetaJointLocal
public import Asymptotics.Families.LocalRootDensityRatio
import all Asymptotics.Families.LocalRootDensityRatio
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.NSBetaJoint

local notation "W" => EuclideanSpace ℝ (Fin 4)

noncomputable def kernel (x : ℝ) (z : W) :=
  -UnivariateML.Beta.logBeta (z 2,z 3)-(z 2+z 3-1)*log (z 1-z 0)+
    (z 2-1)*log (x-z 0)+(z 3-1)*log (z 1-x)

noncomputable def density (x : ℝ) (z : W) : ℝ :=
  if z 0<x ∧ x<z 1 then exp (kernel x z) else 0

theorem density_nonneg (x : ℝ) (z : W) : 0≤density x z := by
  unfold density
  split_ifs <;> positivity

theorem density_pos {x : ℝ} (z : W) (hx : z 0<x ∧ x<z 1) :
    0<density x z := by rw [density,ite_eq_left hx]; positivity

theorem density_clamp {z : W} (hz : z∈domain) (x : ℝ) :
    density x z=
      exp (-UnivariateML.Beta.logBeta (z 2,z 3)-(z 2+z 3-1)*log (z 1-z 0))*
      (max 0 (x-z 0))^(z 2-1)*(max 0 (z 1-x))^(z 3-1) := by
  by_cases hx : z 0<x ∧ x<z 1
  · rw [density,ite_eq_left hx,max_eq_right (sub_pos.mpr hx.1).le,max_eq_right (sub_pos.mpr hx.2).le,
      Real.rpow_def_of_pos (sub_pos.mpr hx.1),Real.rpow_def_of_pos (sub_pos.mpr hx.2),← exp_add,← exp_add]
    unfold kernel
    congr 1
    ring
  · rw [density,ite_eq_right hx]
    by_cases hL : x≤z 0
    · rw [max_eq_left (sub_nonpos.mpr hL),Real.zero_rpow (by linarith [hz.2.1] : z 2-1≠0),mul_zero,zero_mul]
    · have hU : z 1≤x := le_of_not_gt fun h ↦ hx ⟨lt_of_not_ge hL,h⟩
      rw [max_eq_left (sub_nonpos.mpr hU),Real.zero_rpow (by linarith [hz.2.2] : z 3-1≠0),mul_zero]

theorem continuous_density {z : W} (hz : z∈domain) : Continuous (fun x ↦ density x z) := by
  simp_rw [density_clamp hz]
  apply Continuous.mul
  · apply Continuous.mul continuous_const
    exact (continuous_const.max (continuous_id.sub continuous_const)).rpow_const
      (fun _ ↦ Or.inr (by linarith [hz.2.1]))
  · exact (continuous_const.max (continuous_const.sub continuous_id)).rpow_const
      (fun _ ↦ Or.inr (by linarith [hz.2.2]))

theorem continuousOn_density : ContinuousOn (fun w : ℝ×W ↦ density w.1 w.2) (univ ×ˢ domain) := by
  have hc (i : Fin 4) : Continuous (fun w : ℝ×W ↦ w.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  have hd : ContinuousOn (fun w : ℝ×W ↦ w.2 1-w.2 0) (univ ×ˢ domain) :=
    ((hc 1).sub (hc 0)).continuousOn
  have hB : ContinuousOn (fun w : ℝ×W ↦ UnivariateML.Beta.logBeta (w.2 2,w.2 3)) (univ ×ˢ domain) := by
    let f (w : ℝ×W) : GenBetaPowerLocal.V := WithLp.toLp 2 ![1,w.2 2,w.2 3]
    have hf : Continuous f := by
      apply (PiLp.continuous_toLp 2 _).comp
      apply continuous_pi
      intro i
      fin_cases i
      · exact continuous_const
      · exact hc 2
      · exact hc 3
    exact GenBetaPowerLocal.continuousOn_logBeta.comp hf.continuousOn
      (fun w hw ↦ by
        change 0<(1:ℝ) ∧ 0<w.2 2 ∧ 0<w.2 3
        exact ⟨one_pos,by linarith [hw.2.2.1],by linarith [hw.2.2.2]⟩)
  have hC : ContinuousOn (fun w : ℝ×W ↦ exp (-UnivariateML.Beta.logBeta (w.2 2,w.2 3)-
      (w.2 2+w.2 3-1)*log (w.2 1-w.2 0))) (univ ×ˢ domain) :=
    Real.continuous_exp.comp_continuousOn (hB.neg.sub ((((hc 2).add (hc 3)).sub continuous_const).continuousOn.mul
      (hd.log (fun w hw ↦ (sub_pos.mpr hw.2.1).ne'))))
  have hL : ContinuousOn (fun w : ℝ×W ↦ (max 0 (w.1-w.2 0))^(w.2 2-1)) (univ ×ˢ domain) :=
    (continuous_const.max (continuous_fst.sub (hc 0))).continuousOn.rpow
      ((hc 2).sub continuous_const).continuousOn (fun w hw ↦ Or.inr (by linarith [hw.2.2.1]))
  have hU : ContinuousOn (fun w : ℝ×W ↦ (max 0 (w.2 1-w.1))^(w.2 3-1)) (univ ×ˢ domain) :=
    (continuous_const.max ((hc 1).sub continuous_fst)).continuousOn.rpow
      ((hc 3).sub continuous_const).continuousOn (fun w hw ↦ Or.inr (by linarith [hw.2.2.2]))
  refine (hC.mul hL |>.mul hU).congr ?_
  intro w hw
  exact density_clamp hw.2 w.1

theorem continuousOn_parameter (x : ℝ) : ContinuousOn (density x) domain :=
  continuousOn_density.comp (continuous_const.prodMk continuous_id).continuousOn
    (fun z hz ↦ ⟨mem_univ _,hz⟩)

theorem density_eq_betaPDF {z : W} (hz : z∈domain) (x : ℝ) :
    density x z=betaPDFReal (z 2) (z 3) ((x-z 0)/(z 1-z 0))/(z 1-z 0) := by
  have hw := sub_pos.mpr hz.1
  have ha : 0<z 2 := by linarith [hz.2.1]
  have hb : 0<z 3 := by linarith [hz.2.2]
  have hB := beta_pos ha hb
  have he : 1-(x-z 0)/(z 1-z 0)=(z 1-x)/(z 1-z 0) := by field_simp [hw.ne']; ring
  by_cases hx : z 0<x ∧ x<z 1
  · have hmem : 0<(x-z 0)/(z 1-z 0) ∧ (x-z 0)/(z 1-z 0)<1 :=
      ⟨div_pos (sub_pos.mpr hx.1) hw,(div_lt_one hw).mpr (by linarith [hx.2])⟩
    rw [density,ite_eq_left hx,betaPDFReal,ite_eq_left hmem,
      Real.rpow_def_of_pos hmem.1,Real.rpow_def_of_pos (sub_pos.mpr hmem.2),
      he,log_div (sub_pos.mpr hx.1).ne' hw.ne',log_div (sub_pos.mpr hx.2).ne' hw.ne']
    unfold kernel UnivariateML.Beta.logBeta
    rw [GB2LogLaw.beta_normalizer,← exp_log hB,← exp_log hw]
    simp only [log_exp]
    rw [div_eq_mul_inv,one_div,← exp_neg,← exp_neg,← exp_add,← exp_add,← exp_add]
    congr 1
    ring
  · rw [density,ite_eq_right hx,betaPDFReal]
    have hnot : ¬(0<(x-z 0)/(z 1-z 0) ∧ (x-z 0)/(z 1-z 0)<1) := by
      intro h
      apply hx
      exact ⟨sub_pos.mp ((div_pos_iff_of_pos_right hw).mp h.1),by
        have h' := (div_lt_one hw).mp h.2
        linarith⟩
    rw [ite_eq_right hnot,zero_div]

noncomputable def physicalLaw (z : W) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density x z))

theorem physicalLaw_map {z : W} (hz : z∈domain) :
    physicalLaw z=(betaMeasure (z 2) (z 3)).map (fun u ↦ z 0+(z 1-z 0)*u) := by
  let e (u : ℝ) := z 0+(z 1-z 0)*u
  have hw := sub_pos.mpr hz.1
  have hm : Measurable e := by unfold e; fun_prop
  have hi : Function.Injective e := fun x y h ↦ mul_left_cancel₀ hw.ne' (add_left_cancel h)
  have hr : range e=univ := by
    ext x
    constructor
    · intro; trivial
    · intro; refine ⟨(x-z 0)/(z 1-z 0),?_⟩
      unfold e
      field_simp [hw.ne']
      ring
  ext A hA
  rw [physicalLaw,withDensity_apply _ hA,Measure.map_apply hm hA,betaMeasure,withDensity_apply _ (hm hA)]
  have he : e '' (e ⁻¹' A)=A := by rw [image_preimage_eq_inter_range,hr,inter_univ]
  have h := lintegral_image_eq_lintegral_abs_deriv_mul (hm hA)
    (fun u _ ↦ (((hasDerivAt_id u).const_mul (z 1-z 0)).const_add (z 0)).hasDerivWithinAt)
    hi.injOn (fun x ↦ ENNReal.ofReal (density x z))
  change (∫⁻ x in e '' (e ⁻¹' A),ENNReal.ofReal (density x z))=
    ∫⁻ u in e ⁻¹' A,ENNReal.ofReal |(z 1-z 0)*1| *ENNReal.ofReal (density (e u) z) at h
  rw [he] at h
  rw [h]
  apply lintegral_congr
  intro u
  rw [mul_one,← ENNReal.ofReal_mul (abs_nonneg _),abs_of_pos hw,density_eq_betaPDF hz]
  have he' : (e u-z 0)/(z 1-z 0)=u := by unfold e; rw [add_sub_cancel_left,mul_div_cancel_left₀ _ hw.ne']
  rw [he']
  change ENNReal.ofReal ((z 1-z 0)*(betaPDFReal (z 2) (z 3) u/(z 1-z 0)))=_
  rw [mul_div_cancel₀ _ hw.ne']
  rfl

theorem physicalLaw_probability {z : W} (hz : z∈domain) :
    IsProbabilityMeasure (physicalLaw z) := by
  rw [physicalLaw_map hz]
  let := isProbabilityMeasureBeta (by linarith [hz.2.1] : 0<z 2) (by linarith [hz.2.2] : 0<z 3)
  exact (Measure.isProbabilityMeasure_map_iff (by fun_prop : Measurable (fun u : ℝ ↦ z 0+(z 1-z 0)*u)).aemeasurable).mpr inferInstance

theorem sigmoid_pushforward (a b : ℝ) (ha : 0<a) (hb : 0<b) :
    (law a b).map sigmoid=betaMeasure a b := by
  let v : ℝ := 0
  let γ : ℝ := 1
  have hγ : 0<γ := one_pos
  have he : law a b=GB2LogLaw.law v γ a b := by
    unfold law GB2.law
    simp [betaParam,v,γ]
  rw [he]
  let f (y : ℝ) := sigmoid (γ*(y-v))
  have hf : f=sigmoid := by funext y; simp [f,v,γ]
  rw [← hf]
  -- GB2 beta pushforward is the Jacobian identity on arbitrary measurable sets.
  let u (y : ℝ) := sigmoid (γ*(y-v))
  let d (y : ℝ) := u y*(1-u y)*γ
  have hder (y : ℝ) : HasDerivWithinAt u (d y) univ y := by
    apply HasDerivAt.hasDerivWithinAt
    exact (hasDerivAt_sigmoid _).comp y (((hasDerivAt_id y).sub_const v).const_mul γ)
      |>.congr_deriv (by dsimp [d]; ring)
  have hu : InjOn u univ := fun x _ y _ h ↦ by
    have he := mul_left_cancel₀ hγ.ne' (sigmoid_injective h)
    linarith only [he]
  have hr : u '' univ = Ioo 0 1 := by
    rw [← range_sigmoid]
    ext z
    constructor
    · rintro ⟨y,_,hy⟩
      exact ⟨γ*(y-v),hy⟩
    · rintro ⟨t,rfl⟩
      refine ⟨v+t/γ,mem_univ _,congrArg sigmoid ?_⟩
      field_simp
      ring
  have hd (y : ℝ) : exp (GB2LogLaw.logDensity v γ a b y) =
      |d y| * betaPDFReal a b (u y) := by
    have h₁ : 0 < u y := sigmoid_pos _
    have h₂ : 0 < 1-u y := sub_pos.mpr (sigmoid_lt_one _)
    have hd' : 0 < d y := mul_pos (mul_pos h₁ h₂) hγ
    have hB : 0 < ProbabilityTheory.beta a b := beta_pos ha hb
    rw [abs_of_pos hd',betaPDFReal,ite_eq_left ⟨h₁,sigmoid_lt_one _⟩]
    change exp (log γ-UnivariateML.Beta.logBeta (a,b)+a*log (u y)+b*log (1-u y)) = _
    unfold UnivariateML.Beta.logBeta
    rw [GB2LogLaw.beta_normalizer,Real.rpow_def_of_pos h₁,Real.rpow_def_of_pos h₂]
    rw [show log γ-log (ProbabilityTheory.beta a b)+a*log (u y)+b*log (1-u y) =
      (log (u y)+log (1-u y)+log γ-log (ProbabilityTheory.beta a b)) +
        (log (u y)*(a-1)+log (1-u y)*(b-1)) by ring]
    rw [exp_add,exp_sub,exp_add,exp_add,exp_log h₁,exp_log h₂,exp_log hγ,exp_log hB,exp_add]
    dsimp [d]
    ring
  have hm : Measurable u := by unfold u; fun_prop
  change (GB2LogLaw.law v γ a b).map u=betaMeasure a b
  ext A hA
  rw [Measure.map_apply hm hA,GB2LogLaw.law,withDensity_apply _ (hm hA),
    betaMeasure,withDensity_apply _ hA]
  have hset : u '' (u ⁻¹' A)=A∩Ioo 0 1 := by
    rw [image_preimage_eq_inter_range,← image_univ,hr]
  have h := lintegral_image_eq_lintegral_abs_deriv_mul (hm hA)
    (fun y _ ↦ (hder y).mono (subset_univ _)) (hu.mono (subset_univ _)) (betaPDF a b)
  rw [hset] at h
  simp_rw [hd,ENNReal.ofReal_mul (abs_nonneg _)]
  change (∫⁻ y in u ⁻¹' A,ENNReal.ofReal |d y| *betaPDF a b (u y))=_
  rw [← h,← lintegral_indicator (hA.inter measurableSet_Ioo),← lintegral_indicator hA]
  apply lintegral_congr
  intro x
  by_cases hx : x∈Ioo (0:ℝ) 1
  · by_cases hA' : x∈A <;> simp [Set.indicator_of_mem,Set.indicator_of_notMem,Set.mem_inter_iff,hx,hA']
  · have hzero : betaPDF a b x=0 := by
      by_cases hz : x≤0
      · exact betaPDF_eq_zero_of_nonpos hz
      · exact betaPDF_eq_zero_of_one_le (le_of_not_gt fun hlt ↦ hx ⟨lt_of_not_ge hz,hlt⟩)
    by_cases hA' : x∈A <;> simp [Set.indicator_of_mem,Set.indicator_of_notMem,Set.mem_inter_iff,hx,hA',hzero]

theorem truthLaw_map {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    physicalLaw (truth a b)=(law a b).map sigmoid := by
  rw [physicalLaw_map (truth_mem ha hb),sigmoid_pushforward a b (by linarith) (by linarith)]
  simp [truth,Measure.map_id]

theorem kernel_logit {z : W} (hz : z∈domain) (y : ℝ) :
    kernel (z 0+(z 1-z 0)*sigmoid y) z=
      GB2.logDensity y (betaParam (z 2) (z 3))-log (z 1-z 0)-
        log (sigmoid y)-log (1-sigmoid y) := by
  have hw := sub_pos.mpr hz.1
  have hL : z 0+(z 1-z 0)*sigmoid y-z 0=(z 1-z 0)*sigmoid y := by ring
  have hU : z 1-(z 0+(z 1-z 0)*sigmoid y)=(z 1-z 0)*(1-sigmoid y) := by ring
  rw [kernel,hL,hU,log_mul hw.ne' (sigmoid_pos _).ne',
    log_mul hw.ne' (sub_pos.mpr (sigmoid_lt_one _)).ne']
  unfold GB2.logDensity GB2LogLaw.logDensity UnivariateML.GBTGB2.logDensity
  simp [betaParam]
  ring

theorem density_integrable {z : W} (hz : z∈domain) :
    Integrable (fun x ↦ density x z) ∧ ∫ x,density x z=1 := by
  have h := physicalLaw_probability hz
  have hm := (continuous_density hz).measurable.aestronglyMeasurable (μ:=volume)
  have hn := ae_of_all (volume : Measure ℝ) (fun x ↦ density_nonneg x z)
  have hi : (∫⁻ x,ENNReal.ofReal (density x z))=1 := by
    have hu := h.measure_univ
    rwa [physicalLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at hu
  refine ⟨(lintegral_ofReal_ne_top_iff_integrable hm hn).mp (by rw [hi]; simp),?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae hn hm,hi]
  simp

theorem truthLog_integrable {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    Integrable (fun x ↦ log (density x (truth a b))) (physicalLaw (truth a b)) := by
  rw [truthLaw_map ha hb,integrable_map_measure
    (show AEStronglyMeasurable (fun x ↦ log (density x (truth a b))) _ from
      (measurable_log.comp (continuous_density (truth_mem ha hb)).measurable).aestronglyMeasurable)
      continuous_sigmoid.measurable.aemeasurable]
  have hp := betaParam_domain (by linarith : 0<a) (by linarith : 0<b)
  have hi := GB2.integrable_logDensity hp hp
  have hL : Integrable (fun y ↦ log (sigmoid y)) (law a b) := by
    have hs := (GB2.scoreMoments hp).square_integrable (EuclideanSpace.single (1:Fin 4) 1)
    let := GB2.law_isProbabilityMeasure hp
    have hI : Integrable (fun y ↦ shapeScore a b y 0) (law a b) := by
      apply (hs.integrable (by norm_num)).congr
      exact ae_of_all _ fun y ↦ by simp [shapeScore,PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply]
    refine (hI.sub (integrable_const (TrGamma.psi (a+b)-TrGamma.psi a))).congr ?_
    exact ae_of_all _ fun y ↦ by
      change shapeScore a b y 0-(TrGamma.psi (a+b)-TrGamma.psi a)=_
      rw [shapeScore_zero]; ring
  have hU : Integrable (fun y ↦ log (1-sigmoid y)) (law a b) := by
    have hs := (GB2.scoreMoments hp).square_integrable (EuclideanSpace.single (2:Fin 4) 1)
    let := GB2.law_isProbabilityMeasure hp
    have hI : Integrable (fun y ↦ shapeScore a b y 1) (law a b) := by
      apply (hs.integrable (by norm_num)).congr
      exact ae_of_all _ fun y ↦ by simp [shapeScore,PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply]
    refine (hI.sub (integrable_const (TrGamma.psi (a+b)-TrGamma.psi b))).congr ?_
    exact ae_of_all _ fun y ↦ by
      change shapeScore a b y 1-(TrGamma.psi (a+b)-TrGamma.psi b)=_
      rw [shapeScore_one]; ring
  refine ((hi.sub hL).sub hU).congr ?_
  exact ae_of_all _ fun y ↦ by
    change GB2.logDensity y (betaParam a b)-log (sigmoid y)-log (1-sigmoid y)=log (density (sigmoid y) (truth a b))
    have h := kernel_logit (truth_mem ha hb) y
    simp [truth] at h
    rw [density,ite_eq_left ⟨sigmoid_pos _,sigmoid_lt_one _⟩,log_exp]
    exact h.symm

theorem identifiable {v w : W} (hv : v∈domain) (hw : w∈domain)
    (h : (fun x ↦ density x v)=ᵐ[volume] (fun x ↦ density x w)) : v=w := by
  have he := Measure.eq_of_ae_eq h (continuous_density hv) (continuous_density hw)
  have hs (x : ℝ) : (v 0<x ∧ x<v 1) ↔ (w 0<x ∧ x<w 1) := by
    constructor
    · intro hx
      have hpos := density_pos v hx
      have e := congrFun he x
      by_contra hnot
      have hz : density x w=0 := by simp [density,hnot]
      rw [hz] at e
      linarith
    · intro hx
      have hpos := density_pos w hx
      have e := (congrFun he x).symm
      by_contra hnot
      have hz : density x v=0 := by simp [density,hnot]
      rw [hz] at e
      linarith
  have hL (q r : W) (hq : q∈domain) (hr : r∈domain)
      (h : ∀ x, (q 0<x ∧ x<q 1) → (r 0<x ∧ x<r 1)) : r 0≤q 0 := by
    by_contra hn
    have hlt : q 0<min (q 1) (r 0) := lt_min hq.1 (lt_of_not_ge hn)
    obtain ⟨x,hx,hy⟩ := exists_between hlt
    have hh := h x ⟨hx,hy.trans_le (min_le_left _ _)⟩
    exact (not_lt_of_ge (hy.le.trans (min_le_right _ _))) hh.1
  have hU (q r : W) (hq : q∈domain) (hr : r∈domain)
      (h : ∀ x, (q 0<x ∧ x<q 1) → (r 0<x ∧ x<r 1)) : q 1≤r 1 := by
    by_contra hn
    have hlt : max (q 0) (r 1)<q 1 := max_lt hq.1 (lt_of_not_ge hn)
    obtain ⟨x,hx,hy⟩ := exists_between hlt
    have hh := h x ⟨(le_max_left _ _).trans_lt hx,hy⟩
    exact (not_lt_of_ge ((le_max_right _ _).trans hx.le)) hh.2
  have h0 : v 0=w 0 := le_antisymm (hL w v hw hv (fun x ↦ (hs x).mpr))
    (hL v w hv hw (fun x ↦ (hs x).mp))
  have h1 : v 1=w 1 := le_antisymm (hU v w hv hw (fun x ↦ (hs x).mp))
    (hU w v hw hv (fun x ↦ (hs x).mpr))
  have hp := betaParam_domain (by linarith [hv.2.1] : 0<v 2) (by linarith [hv.2.2] : 0<v 3)
  have hq := betaParam_domain (by linarith [hw.2.1] : 0<w 2) (by linarith [hw.2.2] : 0<w 3)
  have hB : betaParam (v 2) (v 3)=betaParam (w 2) (w 3) := by
    apply GB2.identifiable hp hq
    funext y
    let x := v 0+(v 1-v 0)*sigmoid y
    have hx : v 0<x ∧ x<v 1 := by
      have h := mul_pos (sub_pos.mpr hv.1) (sigmoid_pos y)
      have h' := mul_pos (sub_pos.mpr hv.1) (sub_pos.mpr (sigmoid_lt_one y))
      dsimp [x]
      constructor <;> linarith
    have hh := congrFun he x
    rw [density,ite_eq_left hx,density,ite_eq_left ((hs x).mp hx)] at hh
    have hh := exp_injective hh
    have hV := kernel_logit hv y
    have hW := kernel_logit hw y
    change kernel x v=_ at hV
    rw [← h0,← h1] at hW
    change kernel x w=_ at hW
    rw [hV,hW] at hh
    linarith
  ext i
  fin_cases i
  · exact h0
  · exact h1
  · exact congrArg (fun p : GB2.Parameter ↦ p 1) hB
  · exact congrArg (fun p : GB2.Parameter ↦ p 2) hB

theorem density_envelope {K : Set W} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ G : ℝ→ℝ, Measurable G ∧ (∀ x,0≤G x) ∧ Integrable G ∧
      ∀ x z, z∈K → density x z≤G x := by
  obtain ⟨A,hA⟩ := hK.bddAbove_image
    ((PiLp.continuous_apply 2 _ 0).abs.add (PiLp.continuous_apply 2 _ 1).abs).continuousOn
  let M := max A 1
  let B := Icc (-M) M ×ˢ K
  have hB : IsCompact B := isCompact_Icc.prod hK
  have hBD : B⊆univ ×ˢ domain := fun w hw ↦ ⟨mem_univ _,hKD hw.2⟩
  obtain ⟨C,hC⟩ := hB.bddAbove_image (continuousOn_density.mono hBD)
  let G : ℝ→ℝ := (Icc (-M) M).indicator (fun _ ↦ max C 0)
  refine ⟨G,measurable_const.indicator measurableSet_Icc,fun x ↦ indicator_nonneg
    (fun _ _ ↦ le_max_right C 0) _,?_ ,?_⟩
  · rw [integrable_indicator_iff measurableSet_Icc]
    exact integrableOn_const measure_Icc_lt_top.ne
  · intro x z hz
    by_cases hx : z 0<x ∧ x<z 1
    · have hh := (hA (mem_image_of_mem _ hz)).trans (le_max_left A 1)
      change |z 0| + |z 1|≤M at hh
      have h0 : |z 0| ≤M := by linarith [abs_nonneg (z 1)]
      have h1 : |z 1| ≤M := by linarith [abs_nonneg (z 0)]
      have hmem : x∈Icc (-M) M :=
        ⟨(abs_le.mp h0).1.trans hx.1.le,hx.2.le.trans (abs_le.mp h1).2⟩
      unfold G
      rw [Set.indicator_of_mem hmem]
      exact (hC (mem_image_of_mem _ (show (x,z)∈B from ⟨hmem,hz⟩))).trans (le_max_left C 0)
    · rw [density,ite_eq_right hx]
      exact indicator_nonneg (fun _ _ ↦ le_max_right C 0) x

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [SecondCountableTopology E]

noncomputable def sliceLaw (chart : E→W) (p : E) := physicalLaw (chart p)

noncomputable def sliceLog (chart : E→W) (x : ℝ) (q : E) := LocalRootExtended.densityLog (density x (chart q))

theorem compact_consistent_slice (chart : E→W) (hc : Continuous chart)
    (hinj : Function.Injective chart) {K : Set E} (hK : IsCompact K)
    (hKD : ∀ q∈K, chart q∈domain) {p : E} (hp : p∈K)
    {a b : ℝ} (ha : 2<a) (hb : 2<b) (ht : chart p=truth a b)
    (s : IIDSample P (sliceLaw chart p)) (m : EstimatorSequence Ω E)
    (slack : ℕ→Ω→ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (sliceLog chart) K m slack) :
    Consistent P m.estimate p := by
  have hpd := hKD p hp
  let : IsProbabilityMeasure (sliceLaw chart p) := physicalLaw_probability hpd
  have hm' (q : E) (hq : q∈K) : Measurable (fun x ↦ density x (chart q)) :=
    (continuous_density (hKD q hq)).measurable
  have hGKD : chart '' K⊆domain := by rintro _ ⟨q,hq,rfl⟩; exact hKD q hq
  obtain ⟨G,hGm,hGn,hGi,hG⟩ := density_envelope (hK.image hc) hGKD
  have hpos : ∀ᵐ x ∂(sliceLaw chart p), 0<density x (chart p) := by
    apply (ae_withDensity_iff (hm' p hp).ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have htruth : ∀ᵐ x ∂(sliceLaw chart p), sliceLog chart x p=(log (density x (chart p)):EReal) := by
    filter_upwards [hpos] with x hx
    simp [sliceLog,LocalRootExtended.densityLog,hx]
  apply LocalRootExtended.consistent_of_exclusion s hp htruth ?_ m slack hs0 hs hm
  intro ε hε
  have hA : IsCompact (K∩{q | ε≤dist q p}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hnot : p∉K∩{q | ε≤dist q p} := by simp [hε]
  let : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (density x (chart p)))) :=
    physicalLaw_probability hpd
  have hti : Integrable (fun x ↦ log (density x (chart p))) (physicalLaw (chart p)) := by
    rw [ht]
    exact truthLog_integrable ha hb
  exact LocalRootExtended.compact_excludes_of_density
    (f:=fun x q ↦ density x (chart q)) s hA inter_subset_left hp hnot hm'
    (fun q hq x ↦ density_nonneg x (chart q))
    (fun q hq ↦ density_integrable (hKD q hq))
    (fun x ↦ (continuousOn_parameter x).comp hc.continuousOn hKD)
    hti hGm hGn hGi (fun x q hq ↦ hG x (chart q) ⟨q,hq,rfl⟩)
    (fun q hq hne hEq ↦ hne (hinj (identifiable hpd (hKD q hq) hEq).symm))

/-- Any exact extended-log maximum over a compact neighbourhood with a
positive-likelihood comparator is strictly feasible. Its real-log
restriction is a local maximum in the open feasible region. -/
theorem real_localMax_of_compact {K : Set E} {q p : E} (hq : q∈interior K)
    (hp : p∈K) (chart : E → W) (hc : Continuous chart)
    (hKD : ∀ z∈K, chart z∈domain) {n : ℕ} (x : ℕ → ℝ)
    (hpos : ∀ i∈Finset.range n, 0<density (x i) (chart p))
    (hm : IsMaxOn (fun z ↦ ∑ i∈Finset.range n,sliceLog chart (x i) z) K q) :
    (∀ i∈Finset.range n, 0<density (x i) (chart q)) ∧
      IsLocalMax (fun z ↦ ∑ i∈Finset.range n, Real.log (density (x i) (chart z))) q := by
  have hsum : (∑ i∈Finset.range n,sliceLog chart (x i) p) =
      ((∑ i∈Finset.range n, Real.log (density (x i) (chart p))):ℝ) := by
    rw [Frechet.coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    simp [sliceLog,LocalRootExtended.densityLog,hpos i hi]
  have hqpos (i : ℕ) (hi : i∈Finset.range n) : 0<density (x i) (chart q) := by
    by_contra h
    have hz : sliceLog chart (x i) q=⊥ := by
      simp [sliceLog,LocalRootExtended.densityLog,h]
    have hbot : (∑ j∈Finset.range n,sliceLog chart (x j) q)=⊥ := by
      rw [← Finset.sum_erase_add _ _ hi,hz,EReal.add_bot]
    have hb : (∑ i∈Finset.range n,sliceLog chart (x i) p) ≤
        (∑ i∈Finset.range n,sliceLog chart (x i) q) := hm hp
    rw [hsum,hbot] at hb
    exact EReal.coe_ne_bot _ (le_bot_iff.mp hb)
  refine ⟨hqpos,?_⟩
  have hKn : K∈𝓝 q := mem_interior_iff_mem_nhds.mp hq
  have hG (i : ℕ) (hi : i∈Finset.range n) : ∀ᶠ z in 𝓝 q, 0<density (x i) (chart z) := by
    have hcont : ContinuousOn (fun z ↦ density (x i) (chart z)) K :=
      (continuousOn_parameter (x i)).comp hc.continuousOn hKD
    exact ((hcont q (interior_subset hq)).continuousAt hKn).eventually (Ioi_mem_nhds (hqpos i hi))
  have hall : ∀ᶠ z in 𝓝 q, ∀ i∈Finset.range n, 0<density (x i) (chart z) :=
    (Finset.eventually_all _).mpr hG
  filter_upwards [hKn,hall] with z hz hzpos
  have hs (v : E) (hv : ∀ i∈Finset.range n,0<density (x i) (chart v)) :
      (∑ i∈Finset.range n,sliceLog chart (x i) v) =
        ((∑ i∈Finset.range n,Real.log (density (x i) (chart v))):ℝ) := by
    rw [Frechet.coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    simp [sliceLog,LocalRootExtended.densityLog,hv i hi]
  have hb : (∑ i∈Finset.range n,sliceLog chart (x i) z) ≤
      (∑ i∈Finset.range n,sliceLog chart (x i) q) := hm hz
  rw [hs z hzpos,hs q hqpos] at hb
  exact EReal.coe_le_coe_iff.mp hb

/-- Exact compact fits in the two-moving-endpoint beta family are strictly feasible
local maxima with probability tending to one. This applies to arbitrary
continuous injective held-coordinate charts, and does not assert a
Gaussian limit. -/
theorem exact_localMax_event (chart : E → W) (hc : Continuous chart)
    (hinj : Function.Injective chart) {K : Set E} (hK : IsCompact K)
    (hKD : ∀ q∈K, chart q∈domain) {p : E} (hp : p∈interior K)
    {a b : ℝ} (ha : 2<a) (hb : 2<b) (ht : chart p=truth a b)
    (s : IIDSample P (sliceLaw chart p)) (m : EstimatorSequence Ω E)
    (hm : Frechet.ExtendedMaximizes s (sliceLog chart) K m) :
    Tendsto (fun n ↦ P {w | ¬ ((∀ i∈Finset.range n, 0<density (s.obs i w) (chart (m.estimate n w))) ∧
      IsLocalMax (fun z ↦ ∑ i∈Finset.range n,Real.log (density (s.obs i w) (chart z))) (m.estimate n w))})
      atTop (𝓝 0) := by
  have hs : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have hn : ¬ ε ≤ 0 := not_le.mpr hε
    simpa [hn] using (tendsto_const_nhds : Tendsto (fun _ : ℕ ↦ (0:ℝ≥0∞)) atTop (𝓝 0))
  have hcons := compact_consistent_slice chart hc hinj hK hKD (interior_subset hp) ha hb ht s m
    (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl) hs hm.near_zero
  have hI : Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0) := by
    obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_interior.mem_nhds hp)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_dist.mp hcons) r hr) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun w hw ↦ by
      change r≤dist (m.estimate n w) p
      exact le_of_not_gt (fun h ↦ hw (hsub h))
  let T : Set Ω := {w | ∀ i : ℕ, 0<density (s.obs i w) (chart p)}
  have ht : ∀ᵐ x ∂(sliceLaw chart p), 0<density x (chart p) := by
    change ∀ᵐ x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (density x (chart p)))), _
    apply (ae_withDensity_iff (continuous_density (hKD p (interior_subset hp))).measurable.ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have hT : P Tᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := ht
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈K ∧
    IsMaxOn (fun q ↦ ∑ i∈Finset.range n,sliceLog chart (s.obs i w) q) K (m.estimate n w)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hI.add hF) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ ?_
  calc
    _ ≤ P (({w | m.estimate n w∉interior K} ∪ (F n)ᶜ) ∪ Tᶜ) := by
      apply measure_mono
      intro w hw
      by_contra h
      have hi : m.estimate n w∈interior K := by
        by_contra h'; exact h (Or.inl (Or.inl h'))
      have hf : w∈F n := by
        by_contra h'; exact h (Or.inl (Or.inr h'))
      have ht' : w∈T := by
        by_contra h'; exact h (Or.inr h')
      exact hw (real_localMax_of_compact hi (interior_subset hp) chart hc hKD
        (fun i ↦ s.obs i w) (fun i _ ↦ ht' i) hf.2)
    _ ≤ P {w | m.estimate n w∉interior K}+P (F n)ᶜ+P Tᶜ :=
      (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ = _ := by rw [hT,add_zero]

end Asymptotics.NSBetaJoint
end
