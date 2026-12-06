module
public import Asymptotics.Families.HalfFaceGedBulk
public import Asymptotics.Families.HalfFaceHeldGeometry
public import Asymptotics.Confine.Basic
public import Asymptotics.Wald.BlocksEnvelope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfHeldGlobalConfine
open SgedRegular (halfMoment secondMoment varianceFactor sdFactor)
open SgedHalfHeldChart (gap total leftWidth rightWidth)
open SgedHalfFaceExperiment

/-- Normalize the surviving physical width to b and the true join to zero.
The reported fixed mean and SD are the actual half-family moments. -/
noncomputable def μ (v b : ℝ) := b*halfMoment v
noncomputable def σ (v b : ℝ) := b*sqrt (gap v)
noncomputable def chart (v b w : ℝ) : SgedKernel.Parameter :=
  (v,SgedHalfHeldChart.join (μ v b) v (σ v b) w,
    leftWidth v (σ v b) w,rightWidth v (σ v b) w)

theorem variance_positive {v w : ℝ} (hv : 0<v) (hw : w∈Icc (0:ℝ) 1) :
    0<varianceFactor v w := by
  rcases hw.1.eq_or_lt with h|h
  · rw [← h,SgedHalfHeldChart.variance_zero]
    exact SgedHalfHeldChart.gap_pos hv
  rcases hw.2.eq_or_lt with h'|h'
  · rw [h',show (1:ℝ)=1-0 by norm_num,SgedHalfHeldChart.variance_reflect,
      SgedHalfHeldChart.variance_zero]
    exact SgedHalfHeldChart.gap_pos hv
  exact SgedRegular.varianceFactor_pos hv ⟨h,h'⟩

theorem total_pos {v b w : ℝ} (hv : 0<v) (hb : 0<b) (hw : w∈Icc (0:ℝ) 1) :
    0<total v (σ v b) w := by
  unfold total σ sdFactor
  positivity [SgedHalfHeldChart.gap_pos hv,variance_positive hv hw]

theorem total_cont {v b : ℝ} (hv : 0<v) :
    ContinuousOn (total v (σ v b)) (Icc (0:ℝ) 1) := by
  unfold total sdFactor
  have h : Continuous (varianceFactor v) := by unfold varianceFactor; fun_prop
  exact continuousOn_const.div h.continuousOn.sqrt
    (fun w hw ↦ (sqrt_pos.mpr (variance_positive hv hw)).ne')

theorem chart_cont {v b : ℝ} (hv : 0<v) :
    ContinuousOn (chart v b) (Icc (0:ℝ) 1) := by
  have ht := total_cont (v:=v) (b:=b) hv
  have ha : ContinuousOn (leftWidth v (σ v b)) (Icc (0:ℝ) 1) := continuousOn_id.mul ht
  have hr : ContinuousOn (rightWidth v (σ v b)) (Icc (0:ℝ) 1) :=
    (continuousOn_const.sub continuousOn_id).mul ht
  have hj : ContinuousOn (SgedHalfHeldChart.join (μ v b) v (σ v b)) (Icc (0:ℝ) 1) :=
    continuousOn_const.sub ((hr.sub ha).const_mul _)
  exact continuousOn_const.prodMk (hj.prodMk (ha.prodMk hr))

theorem chart_mem {v b w : ℝ} (hv : 0<v) (hb : 0<b) (hw : w∈Ioo (0:ℝ) 1) :
    chart v b w∈SgedSubunit.domain :=
  ⟨hv,mul_pos hw.1 (total_pos hv hb ⟨hw.1.le,hw.2.le⟩),
    mul_pos (sub_pos.mpr hw.2) (total_pos hv hb ⟨hw.1.le,hw.2.le⟩)⟩

theorem width_eq (v b w : ℝ) : SgedKernel.width (chart v b w)=total v (σ v b) w := by
  unfold SgedKernel.width chart leftWidth rightWidth
  ring

theorem chart_zero {v b : ℝ} (hv : 0<v) (hb : 0<b) : chart v b 0=(v,0,0,b) := by
  have ht : total v (σ v b) 0=b := by
    rw [SgedHalfHeldChart.total_zero,σ,mul_div_cancel_right₀ _ (sqrt_pos.mpr (SgedHalfHeldChart.gap_pos hv)).ne']
  simp [chart,leftWidth,rightWidth,SgedHalfHeldChart.join,ht,μ,mul_comm]

theorem chart_one {v b : ℝ} (hv : 0<v) (hb : 0<b) : chart v b 1=(v,2*μ v b,b,0) := by
  have ht : total v (σ v b) 1=b := by
    rw [show (1:ℝ)=1-0 by norm_num,SgedHalfHeldChart.total_reflect,
      SgedHalfHeldChart.total_zero,σ,mul_div_cancel_right₀ _ (sqrt_pos.mpr (SgedHalfHeldChart.gap_pos hv)).ne']
  simp [chart,leftWidth,rightWidth,SgedHalfHeldChart.join,ht,μ]
  ring

/-- The actual normalized likelihood ratio; use the finite-density trace
at the opposite face, not the kernel with a literal zero denominator. -/
noncomputable def faceDensity (v b x : ℝ) :=
  if x≤2*μ v b then halfDensity v b (2*μ v b-x) else 0

noncomputable def ratio (v b x w : ℝ) :=
  if w=0 then 1 else if w=1 then faceDensity v b x/halfDensity v b x
  else SgedKernel.density (chart v b w) x/halfDensity v b x

theorem half_pos {v b : ℝ} (hv : 0<v) (hb : 0<b) (x : ℝ) :
    0<halfDensity v b x := mul_pos (peak_pos hv hb) (exp_pos _)

theorem ratio_measurable (v b w : ℝ) : Measurable (fun x ↦ ratio v b x w) := by
  unfold ratio
  split
  · exact measurable_const
  split
  · exact (Measurable.ite (measurableSet_le measurable_id measurable_const)
      ((halfDensity_measurable v b).comp (by fun_prop)) measurable_const).div (halfDensity_measurable v b)
  · exact (SgedKernel.density_measurable _).div (halfDensity_measurable v b)

theorem ratio_nonneg {v b w : ℝ} (hv : 0<v) (hb : 0<b) (x : ℝ) :
    0≤ratio v b x w := by
  unfold ratio faceDensity
  split
  · norm_num
  split
  · split <;> positivity [half_pos hv hb x,half_pos hv hb (2*μ v b-x)]
  · exact div_nonneg (SgedKernel.density_pos _ _).le (half_pos hv hb x).le

/-- Half-support truth: the interior expected density ratio is strictly
below one, because a positive amount of fitted mass lies on the opposite
side of the true endpoint. -/
theorem interior_ratio_gap {v b w : ℝ} (hv : 0<v) (hb : 0<b) (hw : w∈Ioo (0:ℝ) 1) :
    (∫ x,ratio v b x w ∂halfLaw v b)<1 := by
  rw [integral_half hv hb]
  have he (x : ℝ) : halfDensity v b x*ratio v b x w=SgedKernel.density (chart v b w) x := by
    simp only [ratio,hw.1.ne',hw.2.ne,ite_false]
    field_simp [(half_pos hv hb x).ne']
  simp_rw [he]
  have hI := Integrable.of_integral_ne_zero ((SgedSubunit.integral_density (chart_mem hv hb hw)).trans_ne one_ne_zero)
  have hneg : 0<(∫ x in Iic (0:ℝ),SgedKernel.density (chart v b w) x) := by
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ (SgedKernel.density_pos _ x).le) hI.integrableOn).mpr
    have hs : Function.support (SgedKernel.density (chart v b w))=univ := by
      ext x; simp [(SgedKernel.density_pos _ x).ne']
    rw [hs,Measure.restrict_apply_univ]
    exact measure_pos_of_superset (show (Ioo (-1:ℝ) 0)⊆Iic 0 from fun x hx ↦ hx.2.le) (by simp)
  have h := setIntegral_union (μ:=volume) (s:=Iic (0:ℝ)) (t:=Ioi (0:ℝ))
      (disjoint_left.mpr (fun x hx hy ↦ (not_lt_of_ge hx) hy)) measurableSet_Ioi hI.integrableOn hI.integrableOn
  rw [Iic_union_Ioi,Measure.restrict_univ,SgedSubunit.integral_density (chart_mem hv hb hw)] at h
  linarith

theorem face_measurable (v b : ℝ) : Measurable (faceDensity v b) :=
  Measurable.ite (measurableSet_le measurable_id measurable_const)
    ((halfDensity_measurable v b).comp (by fun_prop)) measurable_const

theorem face_integral {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,faceDensity v b x)=1 := by
  let f (x : ℝ) := (Ici (0:ℝ)).indicator (halfDensity v b) x
  have he : (fun x ↦ faceDensity v b x)=(fun x ↦ f (-(x-2*μ v b))) := by
    funext x
    unfold faceDensity f
    by_cases hx : x≤2*μ v b
    · rw [if_pos hx,indicator_of_mem (show 0≤-(x-2*μ v b) by linarith)]
      congr 1
      ring
    · rw [if_neg hx,indicator_of_notMem (show ¬0≤-(x-2*μ v b) by linarith)]
  rw [he,integral_sub_right_eq_self (f:=fun x ↦ f (-x))]
  have hn : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
    ⟨measurable_neg,Measure.map_neg_eq_self volume⟩
  rw [hn.integral_comp (Homeomorph.neg ℝ).measurableEmbedding f]
  unfold f
  rw [integral_indicator measurableSet_Ici,integral_Ici_eq_integral_Ioi,half_integral hv hb]

theorem face_nonneg {v b : ℝ} (hv : 0<v) (hb : 0<b) (x : ℝ) :
    0≤faceDensity v b x := by
  unfold faceDensity
  split <;> positivity [half_pos hv hb (2*μ v b-x)]

theorem face_ratio_gap {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,ratio v b x 1 ∂halfLaw v b)<1 := by
  rw [integral_half hv hb]
  have he (x : ℝ) : halfDensity v b x*ratio v b x 1=faceDensity v b x := by
    simp only [ratio,one_ne_zero,if_false,if_true]
    field_simp [(half_pos hv hb x).ne']
  simp_rw [he]
  have hI := Integrable.of_integral_ne_zero ((face_integral hv hb).trans_ne one_ne_zero)
  have hμ : 0<μ v b := mul_pos hb (SgedRegular.moment_pos hv).1
  have hneg : 0<(∫ x in Iic (0:ℝ),faceDensity v b x) := by
    apply (integral_pos_iff_support_of_nonneg (face_nonneg hv hb) hI.integrableOn).mpr
    have hs : Ioo (-1:ℝ) 0⊆Function.support (faceDensity v b) := by
      intro x hx
      change faceDensity v b x≠0
      rw [faceDensity,if_pos (by linarith [hx.2])]
      exact (half_pos hv hb _).ne'
    exact measure_pos_of_superset hs (by
      rw [Measure.restrict_apply measurableSet_Ioo]
      rw [show Ioo (-1:ℝ) 0∩Iic 0=Ioo (-1:ℝ) 0 from inter_eq_left.mpr (fun x hx ↦ hx.2.le)]
      simp)
  have h := setIntegral_union (μ:=volume) (s:=Iic (0:ℝ)) (t:=Ioi (0:ℝ))
      (disjoint_left.mpr (fun x hx hy ↦ (not_lt_of_ge hx) hy)) measurableSet_Ioi hI.integrableOn hI.integrableOn
  rw [Iic_union_Ioi,Measure.restrict_univ,face_integral hv hb] at h
  linarith

theorem ratio_integrable {v b w : ℝ} (hv : 0<v) (hb : 0<b) (hw : w∈Icc (0:ℝ) 1) :
    Integrable (fun x ↦ ratio v b x w) (halfLaw v b) := by
  let _ := half_probability hv hb
  rcases hw.1.eq_or_lt with h|h
  · rw [← h]
    simpa [ratio] using (integrable_const (1:ℝ) : Integrable _ (halfLaw v b))
  rcases hw.2.eq_or_lt with ht|ht
  · rw [ht]
    have h := Integrable.of_integral_ne_zero ((face_integral hv hb).trans_ne one_ne_zero)
    -- weighted-density integrability can be obtained by positive integral;
    -- the ratio integrates a strictly positive mass on a nonempty interval.
    apply Integrable.of_integral_ne_zero
    rw [integral_half hv hb]
    have he (x : ℝ) : halfDensity v b x*ratio v b x 1=faceDensity v b x := by
      simp only [ratio,one_ne_zero,if_false,if_true]
      field_simp [(half_pos hv hb x).ne']
    simp_rw [he]
    apply ne_of_gt
    apply (integral_pos_iff_support_of_nonneg (face_nonneg hv hb) h.integrableOn).mpr
    have hμ : 0<μ v b := mul_pos hb (SgedRegular.moment_pos hv).1
    have hs : Ioo 0 (μ v b)⊆Function.support (faceDensity v b) := by
      intro x hx
      change faceDensity v b x≠0
      rw [faceDensity,if_pos (by linarith [hx.2])]
      exact (half_pos hv hb _).ne'
    exact measure_pos_of_superset hs (by
      rw [Measure.restrict_apply measurableSet_Ioo]
      rw [show Ioo 0 (μ v b)∩Ioi 0=Ioo 0 (μ v b) from inter_eq_left.mpr (fun x hx ↦ hx.1)]
      simp [hμ])
  · have hw' : w∈Ioo (0:ℝ) 1 := ⟨h,ht⟩
    have hi := Integrable.of_integral_ne_zero ((SgedSubunit.integral_density (chart_mem hv hb hw')).trans_ne one_ne_zero)
    apply Integrable.of_integral_ne_zero
    rw [integral_half hv hb]
    have he (x : ℝ) : halfDensity v b x*ratio v b x w=SgedKernel.density (chart v b w) x := by
      simp only [ratio,h.ne',ht.ne,ite_false]
      field_simp [(half_pos hv hb x).ne']
    simp_rw [he]
    apply ne_of_gt
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ (SgedKernel.density_pos _ x).le) hi.integrableOn).mpr
    have hs : Function.support (SgedKernel.density (chart v b w))=univ := by
      ext x; simp [(SgedKernel.density_pos _ x).ne']
    rw [hs,Measure.restrict_apply_univ]
    simp

noncomputable def rootRatio (v b x w : ℝ) := sqrt (ratio v b x w)

theorem root_integrable {v b w : ℝ} (hv : 0<v) (hb : 0<b) (hw : w∈Icc (0:ℝ) 1) :
    Integrable (fun x ↦ rootRatio v b x w) (halfLaw v b) := by
  let _ := half_probability hv hb
  apply ((integrable_const (1:ℝ)).add (ratio_integrable hv hb hw)).mono'
    ((ratio_measurable v b w).sqrt).aestronglyMeasurable
  exact ae_of_all _ fun x ↦ by
    change ‖sqrt (ratio v b x w)‖≤1+ratio v b x w
    rw [Real.norm_of_nonneg (sqrt_nonneg _)]
    nlinarith [sq_sqrt (ratio_nonneg (w:=w) hv hb x),sq_nonneg (sqrt (ratio v b x w)-1)]

theorem root_gap {v b w : ℝ} (hv : 0<v) (hb : 0<b) (hw : w∈Ioc (0:ℝ) 1) :
    (∫ x,rootRatio v b x w ∂halfLaw v b)<1 := by
  let _ := half_probability hv hb
  have hr := ratio_integrable hv hb ⟨hw.1.le,hw.2⟩
  have hi := root_integrable hv hb ⟨hw.1.le,hw.2⟩
  have hg : (∫ x,ratio v b x w ∂halfLaw v b)<1 := by
    rcases hw.2.eq_or_lt with h|h
    · rw [h]; exact face_ratio_gap hv hb
    · exact interior_ratio_gap hv hb ⟨hw.1,h⟩
  have h := integral_mono hi ((hr.add (integrable_const (1:ℝ))).const_mul (1/2)) (fun x ↦ by
    change sqrt (ratio v b x w)≤(1/2)*(ratio v b x w+1)
    nlinarith [sq_sqrt (ratio_nonneg (w:=w) hv hb x),sq_nonneg (sqrt (ratio v b x w)-1)])
  rw [integral_const_mul,integral_add' hr (integrable_const _),integral_const] at h
  simp only [probReal_univ,one_smul] at h
  linarith

theorem root_upper_integrable {v b C : ℝ} (hv : 0<v) (hb : 0<b) (hC : 0<C) :
    Integrable (fun x ↦ sqrt (C/halfDensity v b x)) (halfLaw v b) := by
  let a := b*2^(1/v)
  have ha : 0<a := mul_pos hb (rpow_pos_of_pos (by norm_num) _)
  have he (x : ℝ) (hx : 0<x) :
      halfDensity v b x*sqrt (C/halfDensity v b x)=
      sqrt (C*peak v b)*exp (-(x/a)^v) := by
    have hp := half_pos hv hb x
    rw [sqrt_div hC.le,show halfDensity v b x* (sqrt C/sqrt (halfDensity v b x)) =
      sqrt C*sqrt (halfDensity v b x) by
        field_simp [(sqrt_pos.mpr hp).ne']
        rw [sq_sqrt hp.le]]
    rw [halfDensity,sqrt_mul (peak_pos hv hb).le,← mul_assoc,← sqrt_mul hC.le,
      show sqrt (exp (-(x/b)^v))=exp (-(x/b)^v/2) by rw [sqrt_eq_rpow,rpow_def_of_pos (exp_pos _),log_exp]; congr 1; ring]
    have hpow : (x/a)^v=(x/b)^v/2 := by
      dsimp [a]
      rw [← div_div,div_rpow (div_nonneg hx.le hb.le) (rpow_nonneg (by norm_num) _),
        ← rpow_mul (by norm_num : (0:ℝ)≤2)]
      rw [show 1/v*v=1 by field_simp [hv.ne'],rpow_one]
    rw [hpow]
    ring
  apply Integrable.of_integral_ne_zero
  rw [integral_half hv hb]
  rw [setIntegral_congr_fun measurableSet_Ioi (fun x hx ↦ he x hx)]
  rw [integral_const_mul,SgedKernel.right_kernel_integral hv ha]
  exact (mul_pos (sqrt_pos.mpr (mul_pos hC (peak_pos hv hb))) (mul_pos ha (Gamma_pos_of_pos (by positivity)))).ne'

theorem peak_uniform {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    ∃ C>0, ∀ x>0, ∀ w, w∈Icc (0:ℝ) 1 →
      ratio v b x w≤C/halfDensity v b x := by
  obtain ⟨w,hw,hm⟩ := isCompact_Icc.exists_isMinOn (nonempty_Icc.mpr (by norm_num : (0:ℝ)≤1))
    (total_cont (v:=v) (b:=b) hv)
  let a := total v (σ v b) w
  have ha : 0<a := total_pos hv hb hw
  let C := max (peak v b) ((a*Gamma (1+1/v))⁻¹)
  have hC : 0<C := (peak_pos hv hb).trans_le (le_max_left _ _)
  refine ⟨C,hC,?_⟩
  intro x hx t ht
  rcases ht.1.eq_or_lt with hz|hz
  · rw [← hz,ratio,ite_eq_left rfl]
    apply (le_div_iff₀ (half_pos hv hb x)).mpr
    simp only [one_mul]
    unfold halfDensity
    exact (mul_le_of_le_one_right (peak_pos hv hb).le (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (div_nonneg hx.le hb.le) _)))).trans (le_max_left _ _)
  rcases ht.2.eq_or_lt with h1|h1
  · rw [h1,ratio,ite_eq_right one_ne_zero,ite_eq_left rfl]
    apply div_le_div_of_nonneg_right _ (half_pos hv hb x).le
    unfold faceDensity halfDensity
    split
    · exact (mul_le_of_le_one_right (peak_pos hv hb).le (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (div_nonneg (sub_nonneg.mpr ‹x≤2*μ v b›) hb.le) _)))).trans (le_max_left _ _)
    · exact hC.le
  · rw [ratio,ite_eq_right hz.ne',ite_eq_right h1.ne]
    apply div_le_div_of_nonneg_right _ (half_pos hv hb x).le
    have hu := SgedSubunit.density_upper (chart_mem hv hb ⟨hz,h1⟩) x
    rw [width_eq] at hu
    have hG : 0<Gamma (1+1/v) := Gamma_pos_of_pos (by positivity)
    change SgedKernel.density (chart v b t) x≤C
    apply hu.trans
    change (total v (σ v b) t * Gamma (1+1/v))⁻¹≤C
    apply le_trans _ (le_max_right _ _)
    exact (inv_le_inv₀ (mul_pos (total_pos hv hb ht) hG) (mul_pos ha hG)).mpr
      (mul_le_mul_of_nonneg_right (show a≤total v (σ v b) t from hm ht) hG.le)


theorem root_cont_interior {v b : ℝ} (hv : 0<v) (hb : 0<b) (x : ℝ) :
    ContinuousOn (rootRatio v b x) (Ioo (0:ℝ) 1) := by
  have hc := (chart_cont (v:=v) (b:=b) hv).mono (show Ioo (0:ℝ) 1⊆Icc 0 1 from Ioo_subset_Icc_self)
  have hW := hc.snd.snd.fst.add hc.snd.snd.snd
  have hL : ContinuousOn (fun w ↦ (max ((chart v b w).2.1-x) 0/(chart v b w).2.2.1)^v) (Ioo (0:ℝ) 1) :=
    ((continuous_max.comp_continuousOn ((hc.snd.fst.sub (continuousOn_const (c:=x))).prodMk (continuousOn_const (c:=(0:ℝ))))).div hc.snd.snd.fst
      (fun w hw ↦ (chart_mem hv hb hw).2.1.ne')).rpow_const (fun _ _ ↦ Or.inr hv.le)
  have hR : ContinuousOn (fun w ↦ (max (x-(chart v b w).2.1) 0/(chart v b w).2.2.2)^v) (Ioo (0:ℝ) 1) :=
    ((continuous_max.comp_continuousOn (((continuousOn_const (c:=x)).sub hc.snd.fst).prodMk (continuousOn_const (c:=(0:ℝ))))).div hc.snd.snd.snd
      (fun w hw ↦ (chart_mem hv hb hw).2.2.ne')).rpow_const (fun _ _ ↦ Or.inr hv.le)
  have hd : ContinuousOn (fun w ↦ SgedKernel.density (chart v b w) x) (Ioo (0:ℝ) 1) := by
    change ContinuousOn (fun w ↦ exp (-log (SgedKernel.width (chart v b w))-log (Gamma (1+1/v))-
      ((max ((chart v b w).2.1-x) 0/(chart v b w).2.2.1)^v+
       (max (x-(chart v b w).2.1) 0/(chart v b w).2.2.2)^v))) _
    exact (((hW.log (fun w hw ↦ (SgedSubunit.width_pos (chart_mem hv hb hw)).ne')).neg.sub continuousOn_const).sub (hL.add hR)).rexp
  apply (hd.div_const (halfDensity v b x)).sqrt.congr
  intro w hw
  simp [rootRatio,ratio,hw.1.ne',hw.2.ne]

theorem root_face_limit {v b : ℝ} (hv : 0<v) (hb : 0<b) {x : ℝ} (hx : x≠2*μ v b) :
    Tendsto (rootRatio v b x) (𝓝[Ioo (0:ℝ) 1] 1) (𝓝 (rootRatio v b x 1)) := by
  let l := 𝓝[Ioo (0:ℝ) 1] 1
  have hmem : ∀ᶠ w in l,w∈Ioo (0:ℝ) 1 := self_mem_nhdsWithin
  have hc : Tendsto (chart v b) l (𝓝 (chart v b 1)) :=
    ((chart_cont (v:=v) (b:=b) hv) 1 (by norm_num)).mono_left (nhdsWithin_mono _ Ioo_subset_Icc_self)
  rw [chart_one hv hb] at hc
  have hJ : Tendsto (fun w ↦ (chart v b w).2.1) l (𝓝 (2*μ v b)) := (continuous_fst.comp continuous_snd).continuousAt.tendsto.comp hc
  have hL : Tendsto (fun w ↦ (chart v b w).2.2.1) l (𝓝 b) := (continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousAt.tendsto.comp hc
  have hR : Tendsto (fun w ↦ (chart v b w).2.2.2) l (𝓝 0) := (continuous_snd.comp (continuous_snd.comp continuous_snd)).continuousAt.tendsto.comp hc
  have hW : Tendsto (fun w ↦ SgedKernel.width (chart v b w)) l (𝓝 b) := by simpa [SgedKernel.width] using hL.add hR
  have hpk : Tendsto (fun w ↦ (SgedKernel.width (chart v b w)*Gamma (1+1/v))⁻¹) l (𝓝 (peak v b)) :=
    (hW.mul_const _).inv₀ (mul_pos hb (Gamma_pos_of_pos (by positivity))).ne'
  have hD : Tendsto (fun w ↦ SgedKernel.density (chart v b w) x) l (𝓝 (faceDensity v b x)) := by
    rcases lt_or_gt_of_ne hx with hx|hx
    · have h := ((hJ.sub_const x).div hL hb.ne')
      have hh := (continuousAt_rpow_const _ _ (Or.inr hv.le)).tendsto.comp h
      have hlim := hpk.mul (continuous_exp.continuousAt.tendsto.comp hh.neg)
      rw [faceDensity,ite_eq_left hx.le]
      apply hlim.congr'
      filter_upwards [hmem,hJ.eventually (Ioi_mem_nhds hx)] with w hw hj
      rw [SgedSubunit.density_eq (chart_mem hv hb hw),SgedSubunit.loss_left (chart_mem hv hb hw) hj.le]
      rfl
    · have ht : Tendsto (fun w ↦ (x-(chart v b w).2.1)/(chart v b w).2.2.2) l atTop := by
        apply tendsto_atTop.2
        intro A
        let B := max 1 A
        have hB : 0<B := zero_lt_one.trans_le (le_max_left _ _)
        filter_upwards [hmem,hJ.eventually (Iio_mem_nhds (show 2*μ v b<(x+2*μ v b)/2 by linarith)),
          hR.eventually (Iio_mem_nhds (show 0<(x-2*μ v b)/(2*B) by positivity [sub_pos.mpr hx]))] with w hw hj hr
        have hrp := (chart_mem hv hb hw).2.2
        apply (le_max_right 1 A).trans
        apply (le_div_iff₀ hrp).mpr
        have hh := (lt_div_iff₀ (show 0<2*B by positivity)).mp hr
        linarith
      have hlim := hpk.mul (tendsto_exp_neg_atTop_nhds_zero.comp ((tendsto_rpow_atTop hv).comp ht))
      rw [mul_zero] at hlim
      rw [faceDensity,ite_eq_right (not_le.mpr hx)]
      apply hlim.congr'
      filter_upwards [hmem,hJ.eventually (Iio_mem_nhds hx)] with w hw hj
      rw [SgedSubunit.density_eq (chart_mem hv hb hw),SgedSubunit.loss_right (chart_mem hv hb hw) hj.le]
      rfl
  have h := (hD.div_const (halfDensity v b x)).sqrt
  have he : rootRatio v b x 1=sqrt (faceDensity v b x/halfDensity v b x) := by simp [rootRatio,ratio]
  rw [he]
  apply h.congr'
  filter_upwards [hmem] with w hw
  simp [rootRatio,ratio,hw.1.ne',hw.2.ne]

/-- Derivatives of the three physical coordinates from the reported held chart. -/
noncomputable def rPrime (v b : ℝ) := b*(1-secondMoment v/(2*gap v))
noncomputable def jPrime (v b : ℝ) := b*HalfFaceHeldGeometry.slope v

theorem total_zero' {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    total v (σ v b) 0=b := by
  rw [SgedHalfHeldChart.total_zero,σ,mul_div_cancel_right₀ _ (sqrt_pos.mpr (SgedHalfHeldChart.gap_pos hv)).ne']

theorem left_derivative {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    HasDerivAt (leftWidth v (σ v b)) b 0 := by
  simpa only [total_zero' hv hb] using SgedHalfHeldChart.leftWidth_derivative (σ:=σ v b) hv

theorem right_derivative {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    HasDerivAt (rightWidth v (σ v b)) (rPrime v b) 0 := by
  simpa only [total_zero' hv hb,rPrime] using SgedHalfHeldChart.rightWidth_derivative (σ:=σ v b) hv

theorem join_derivative {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    HasDerivAt (SgedHalfHeldChart.join (μ v b) v (σ v b)) (jPrime v b) 0 := by
  convert SgedHalfHeldChart.join_derivative (μ:=μ v b) (σ:=σ v b) hv using 1
  rw [total_zero' hv hb,jPrime,HalfFaceHeldGeometry.slope]
  ring

noncomputable def survivor (v b x w : ℝ) :=
  HalfFaceHeldGeometry.survivorContrast v b (leftWidth v (σ v b) w)
    (SgedHalfHeldChart.join (μ v b) v (σ v b) w) (rightWidth v (σ v b) w) x

noncomputable def survivorTangent (v b x : ℝ) :=
  -1+rPrime v b*HalfFaceGedBulk.score v b x+bulkLimit v b (jPrime v b) x

theorem survivor_derivative {v b x : ℝ} (hv : 0<v) (hb : 0<b) (hx : 0<x) :
    HasDerivAt (survivor v b x) (survivorTangent v b x) 0 := by
  let J := SgedHalfHeldChart.join (μ v b) v (σ v b)
  let A := leftWidth v (σ v b)
  let R := rightWidth v (σ v b)
  have hJ0 : J 0=0 := congrArg (fun q : SgedKernel.Parameter ↦ q.2.1) (chart_zero hv hb)
  have hA0 : A 0=0 := congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.1) (chart_zero hv hb)
  have hR0 : R 0=b := congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.2) (chart_zero hv hb)
  have hJ : HasDerivAt J (jPrime v b) 0 := join_derivative hv hb
  have hA : HasDerivAt A b 0 := left_derivative hv hb
  have hR : HasDerivAt R (rPrime v b) 0 := right_derivative hv hb
  have hT := (hA.add hR).log (by simp [hA0,hR0,hb.ne'])
  have harg := (hJ.const_sub x).div hR (by rw [hR0]; exact hb.ne')
  have hpow : HasDerivAt (fun w ↦ ((x-J w)/R w)^v)
      (v*((x-J 0)/R 0)^(v-1) * ((-jPrime v b*R 0-(x-J 0)*rPrime v b)/(R 0)^2)) 0 := by
    exact (hasDerivAt_rpow_const (p:=v) (Or.inl (by rw [hJ0,hR0,sub_zero]; exact (div_pos hx hb).ne'))).comp 0 harg
  have hd := ((hT.const_sub (log b)).add_const ((x/b)^v)).sub hpow
  have he : survivor v b x =ᶠ[𝓝 (0:ℝ)] fun w ↦
      log b-log (A w+R w)+(x/b)^v-((x-J w)/R w)^v := by
    have hj := hJ.continuousAt.tendsto
    rw [hJ0] at hj
    filter_upwards [hj.eventually (Iio_mem_nhds hx)] with w hw
    simp [survivor,HalfFaceHeldGeometry.survivorContrast,J,A,R,max_eq_left (sub_nonneg.mpr hw.le)]
  convert hd.congr_of_eventuallyEq he using 1
  simp only [Pi.add_apply,hJ0,hR0,hA0,zero_add,sub_zero]
  unfold survivorTangent HalfFaceGedBulk.score bulkLimit
  have hp : (x/b)^v=(x/b)^(v-1)*(x/b) := by
    rw [← rpow_add_one (div_pos hx hb).ne']
    congr 1
    ring
  rw [hp]
  field_simp [hb.ne']
  <;> ring

theorem survivorTangent_integrable {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    Integrable (survivorTangent v b) (halfLaw v b) := by
  let _ := half_probability hv hb
  exact ((integrable_const (-1:ℝ)).add (((HalfFaceGedBulk.score_memLp hv hb).integrable (by norm_num)).const_mul _)).add
    (bulkLimit_integrable hv hb)

theorem survivorTangent_mean {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,survivorTangent v b x ∂halfLaw v b)=jPrime v b*peak v b-1 := by
  let _ := half_probability hv hb
  have hi := (HalfFaceGedBulk.score_memLp hv hb).integrable (by norm_num : (1:ℝ≥0∞)≤2)
  change (∫ x, ((fun x : ℝ ↦ -1+(rPrime v b*HalfFaceGedBulk.score v b x)) x)+bulkLimit v b (jPrime v b) x ∂halfLaw v b)=_
  have hi' : Integrable (fun x : ℝ ↦ -1+rPrime v b*HalfFaceGedBulk.score v b x) (halfLaw v b) := (integrable_const _).add (hi.const_mul _)
  rw [integral_add hi' (bulkLimit_integrable hv hb),
    integral_add (integrable_const _) (hi.const_mul _),integral_const,integral_const_mul,
    HalfFaceGedBulk.score_mean hv hb,bulkLimit_mean hv hb]
  simp
  <;> ring

theorem survivor_zero {v b x : ℝ} (hv : 0<v) (hb : 0<b) (hx : 0≤x) :
    survivor v b x 0=0 := by
  have he := chart_zero hv hb
  have hj := congrArg (fun q : SgedKernel.Parameter ↦ q.2.1) he
  have ha := congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.1) he
  have hr := congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.2) he
  change SgedHalfHeldChart.join (μ v b) v (σ v b) 0=0 at hj
  change leftWidth v (σ v b) 0=0 at ha
  change rightWidth v (σ v b) 0=b at hr
  simp [survivor,HalfFaceHeldGeometry.survivorContrast,hj,ha,hr,max_eq_left hx]

theorem survivor_quotient_tendsto {v b x : ℝ} (hv : 0<v) (hb : 0<b) (hx : 0<x) :
    Tendsto (fun w ↦ survivor v b x w/w) (𝓝[>] (0:ℝ)) (𝓝 (survivorTangent v b x)) := by
  simpa [survivor_zero hv hb hx.le,smul_eq_mul,div_eq_mul_inv,mul_comm] using
    (survivor_derivative hv hb hx).tendsto_slope_zero_right

/-- An integrable upper bound for the normalized survivor contrast valid
uniformly in a deterministic neighborhood of either compactified cusp. -/
theorem survivor_quotient_bound {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    ∃ δ>0, δ≤1 ∧ ∃ C>0, ∀ᵐ x ∂halfLaw v b, ∀ w∈Ioo (0:ℝ) δ,
      survivor v b x w/w ≤ C + C*(x/b)^v + C*(x/b)^(v-1) := by
  let T := total v (σ v b)
  let J := SgedHalfHeldChart.join (μ v b) v (σ v b)
  let R := rightWidth v (σ v b)
  have he := chart_zero hv hb
  have hJ0 : J 0=0 := congrArg (fun q : SgedKernel.Parameter ↦ q.2.1) he
  have hR0 : R 0=b := congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.2) he
  have hT0 : T 0=b := total_zero' hv hb
  have hJ := join_derivative hv hb
  have hR := right_derivative hv hb
  have hT := SgedHalfHeldChart.total_derivative (v:=v) (σ:=σ v b) hv
  have hj : Tendsto (fun w ↦ J w/w) (𝓝[>] (0:ℝ)) (𝓝 (jPrime v b)) := by
    simpa [J,hJ0,smul_eq_mul,div_eq_mul_inv,mul_comm] using hJ.tendsto_slope_zero_right
  have hn : Tendsto (fun w ↦ (log b-log (T w))/w) (𝓝[>] (0:ℝ))
      (𝓝 (- (-(T 0)*(secondMoment v-4*gap v)/(2*gap v))/T 0)) := by
    have hd := (hT.log (by change T 0≠0; rw [hT0]; exact hb.ne')).const_sub (log b)
    simpa [T,hT0,smul_eq_mul,div_eq_mul_inv,mul_comm] using hd.tendsto_slope_zero_right
  have hp : HasDerivAt (fun w ↦ (b/R w)^v)
      (v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2)) 0 := by
    have hd := (hasDerivAt_const (0:ℝ) b).div hR (by change R 0≠0; rw [hR0]; exact hb.ne')
    have hd' : HasDerivAt (fun w ↦ b/R w) (-b*rPrime v b/(R 0)^2) 0 := by
      convert hd using 1 <;> ring
    exact (hasDerivAt_rpow_const (p:=v) (Or.inl (by rw [hR0]; exact (div_pos hb hb).ne'))).comp 0 hd'
  have hk : Tendsto (fun w ↦ (1-(b/R w)^v)/w) (𝓝[>] (0:ℝ))
      (𝓝 (-(v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2)))) := by
    simpa [hR0,hb.ne',smul_eq_mul,div_eq_mul_inv,mul_comm] using (hp.const_sub 1).tendsto_slope_zero_right
  have hpc : Tendsto (fun w ↦ (b/R w)^v) (𝓝[>] (0:ℝ)) (𝓝 1) := by
    have hh : ContinuousWithinAt (fun w ↦ (b/R w)^v) (Ioi (0:ℝ)) 0 := hp.continuousAt.continuousWithinAt
    simpa [ContinuousWithinAt,hR0,hb.ne'] using hh
  let N := |-( -(T 0)*(secondMoment v-4*gap v)/(2*gap v))/T 0|+1
  let K := |-(v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2))|+1
  let D := jPrime v b+1
  have hjp : 0<jPrime v b := mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)
  have hnear : ∀ᶠ w in 𝓝[>] (0:ℝ), 0<J w/w ∧ J w/w<D ∧
      (log b-log (T w))/w<N ∧ (1-(b/R w)^v)/w<K ∧ (b/R w)^v<2 := by
    filter_upwards [hj.eventually (Ioo_mem_nhds hjp (show jPrime v b<D by dsimp [D]; linarith)),
      hn.eventually (Iio_mem_nhds (show -(-(T 0)*(secondMoment v-4*gap v)/(2*gap v))/T 0<N by
        dsimp [N]; linarith [le_abs_self (-( -(T 0)*(secondMoment v-4*gap v)/(2*gap v))/T 0)])),
      hk.eventually (Iio_mem_nhds (show -(v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2))<K by
        dsimp [K]; linarith [le_abs_self (-(v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2)))])),
      hpc.eventually (Iio_mem_nhds (by norm_num : (1:ℝ)<2))] with w hw hn hk hp
    exact ⟨hw.1,hw.2,hn,hk,hp⟩
  obtain ⟨ε,hε,hε'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  let δ := min ε 1
  let C := N+K+2*D/b*max v 1
  have hN : 0<N := by dsimp [N]; positivity
  have hK : 0<K := by dsimp [K]; positivity
  have hD : 0<D := by dsimp [D]; positivity
  have hmax : 0≤max v 1 := le_trans zero_le_one (le_max_right _ _)
  have hterm : 0≤2*D/b*max v 1 := by positivity
  have hC : 0<C := by dsimp [C]; linarith
  refine ⟨δ,lt_min hε zero_lt_one,min_le_right _ _,C,hC,?_⟩
  filter_upwards [half_support (v:=v) (b:=b)] with x hx w hw
  have hw' : w∈Ioo (0:ℝ) 1 := ⟨hw.1,hw.2.trans_le (min_le_right _ _)⟩
  have hr : 0<R w := (chart_mem hv hb hw').2.2
  have hn := hε' ⟨hw.1,hw.2.trans_le (min_le_left _ _)⟩
  have hj0 : 0≤J w := (div_pos_iff.mp hn.1).elim (fun h ↦ h.1.le) (fun h ↦ by linarith [hw.1,h.2])
  have hTsum : T w=leftWidth v (σ v b) w+R w := by dsimp [T,R,leftWidth,rightWidth]; ring
  have hbulk := bulkGain_bound hv hb hj0 hx (n:=1) (by norm_num)
  simp only [bulkGain,Nat.cast_one,div_one,one_mul] at hbulk
  let Δ := (x/b)^v-(max (x-J w) 0/b)^v
  have hΔ : 0≤Δ/w := div_nonneg hbulk.1 hw.1.le
  have hΔ' : Δ/w≤D/b*max v 1*(x/b)^(v-1) := by
    calc
      _ ≤ (J w/b*max v 1*(x/b)^(v-1))/w := div_le_div_of_nonneg_right hbulk.2 hw.1.le
      _ = (J w/w)/b*max v 1*(x/b)^(v-1) := by ring
      _ ≤ _ := by gcongr; exact hn.2.1.le
  have hcoef : 0≤(b/R w)^v := rpow_nonneg (div_nonneg hb.le hr.le) _
  have hex : survivor v b x w/w=(log b-log (T w))/w+
      ((1-(b/R w)^v)/w)*(x/b)^v+(b/R w)^v*(Δ/w) := by
    unfold survivor HalfFaceHeldGeometry.survivorContrast
    change (log b-log (leftWidth v (σ v b) w+R w)+(x/b)^v-(max (x-J w) 0/R w)^v)/w=_
    rw [← hTsum,show max (x-J w) 0/R w=(b/R w)*(max (x-J w) 0/b) by field_simp [hb.ne',hr.ne']<;> ring,
      mul_rpow (div_nonneg hb.le hr.le) (div_nonneg (le_max_right _ _) hb.le)]
    unfold Δ
    ring
  rw [hex]
  have h1 := mul_le_mul_of_nonneg_right hn.2.2.2.1.le (rpow_nonneg (div_nonneg hx.le hb.le) v)
  have h2 : (b/R w)^v*(Δ/w)≤2*(D/b*max v 1*(x/b)^(v-1)) :=
    (mul_le_mul_of_nonneg_right hn.2.2.2.2.le hΔ).trans (mul_le_mul_of_nonneg_left hΔ' (by norm_num))
  have h3 := mul_le_mul_of_nonneg_right (show K≤C by dsimp [C]; linarith) (rpow_nonneg (div_nonneg hx.le hb.le) v)
  have h4 := mul_le_mul_of_nonneg_right (show 2*D/b*max v 1≤C by dsimp [C]; linarith) (rpow_nonneg (div_nonneg hx.le hb.le) (v-1))
  have hNC : N≤C := by dsimp [C]; linarith
  have hh2 : (b/R w)^v*(Δ/w)≤C*(x/b)^(v-1) := h2.trans (by convert h4 using 1 <;> ring)
  exact add_le_add (add_le_add (hn.2.2.1.le.trans hNC) (h1.trans h3)) hh2

theorem survivor_upper {v b : ℝ} (hv : 0<v) (hb : 0<b) {M : ℝ}
    (hM : jPrime v b*peak v b-1<M) :
    ∃ δ>0, δ≤1 ∧ ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g (halfLaw v b) ∧
      (∀ᵐ x ∂halfLaw v b,∀ w∈Ioo (0:ℝ) δ,survivor v b x w/w≤g x) ∧
      (∫ x,g x ∂halfLaw v b)<M := by
  let _ := half_probability hv hb
  obtain ⟨δ,hδ,hδ1,C,hC,hbound⟩ := survivor_quotient_bound hv hb
  let upper (x : ℝ) := C+C*(x/b)^v+C*(x/b)^(v-1)
  have hi : Integrable upper (halfLaw v b) :=
    ((integrable_const C).add ((HalfFaceGedBulk.power_integrable hv hb (k:=v) (by linarith)).const_mul C)).add
      ((HalfFaceGedBulk.power_integrable hv hb (k:=v-1) (by linarith)).const_mul C)
  have hm (w : ℝ) : Measurable (fun x ↦ survivor v b x w/w) := by unfold survivor HalfFaceHeldGeometry.survivorContrast; fun_prop
  have hc (x : ℝ) : ContinuousOn (fun w ↦ survivor v b x w/w) (Ioo (0:ℝ) δ) := by
    have hsub : Ioo (0:ℝ) δ⊆Ioo 0 1 := fun w hw ↦ ⟨hw.1,hw.2.trans_le hδ1⟩
    have hc := (chart_cont (v:=v) (b:=b) hv).mono (hsub.trans Ioo_subset_Icc_self)
    have hW := hc.snd.snd.fst.add hc.snd.snd.snd
    have hR : ContinuousOn (fun w ↦ (max (x-(chart v b w).2.1) 0/(chart v b w).2.2.2)^v) (Ioo (0:ℝ) δ) :=
      ((continuous_max.comp_continuousOn (((continuousOn_const (c:=x)).sub hc.snd.fst).prodMk (continuousOn_const (c:=(0:ℝ))))).div hc.snd.snd.snd
      (fun w hw ↦ (chart_mem hv hb (hsub hw)).2.2.ne')).rpow_const (fun _ _ ↦ Or.inr hv.le)
    exact (((continuousOn_const.sub (hW.log (fun w hw ↦ (SgedSubunit.width_pos (chart_mem hv hb (hsub hw))).ne'))).add continuousOn_const).sub hR).div continuousOn_id
      (fun w hw ↦ hw.1.ne')
  have hf : Measurable (survivorTangent v b) := by unfold survivorTangent bulkLimit HalfFaceGedBulk.score; fun_prop
  obtain ⟨V,g,hV,h0,hgm,hgi,hgb,hgg⟩ := exists_integrable_neighborhood_envelope
    (z:=(0:ℝ)) (domain:=Ioo (0:ℝ) δ) (embed:=id)
    (L:=fun x w ↦ survivor v b x w/w) (floor:=survivorTangent v b) (upper:=upper)
    (fun w _ ↦ hm w) hc hf (survivorTangent_integrable hv hb) hi hbound (by
      filter_upwards [half_support (v:=v) (b:=b)] with x hx ε hε
      have hnear := (survivor_quotient_tendsto hv hb hx).eventually (Iio_mem_nhds (lt_add_of_pos_right _ hε))
      obtain ⟨W,hW,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hnear
      exact ⟨W,hW,fun t ht ↦ (hsub ⟨ht.2,ht.1.1⟩).le⟩)
    (by rwa [survivorTangent_mean hv hb])
  obtain ⟨e,he,hsub⟩ := Metric.mem_nhds_iff.mp (hV.mem_nhds h0)
  refine ⟨min e δ,lt_min he hδ,(min_le_right _ _).trans hδ1,g,hgm,hgi,?_,hgg⟩
  filter_upwards [hgb] with x hx w hw
  apply hx w
  refine ⟨⟨hw.1,hw.2.trans_le (min_le_right _ _)⟩,hsub ?_⟩
  simpa [Metric.mem_ball,Real.dist_eq,abs_of_pos hw.1] using hw.2.trans_le (min_le_left e δ)

theorem log_ratio_le_survivor {v b x w : ℝ} (hv : 0<v) (hb : 0<b)
    (hw : w∈Ioo (0:ℝ) 1) : log (ratio v b x w)≤survivor v b x w := by
  have he : log (halfDensity v b x)=halfLogDensity v b x := by
    unfold halfDensity halfLogDensity peak
    rw [log_mul (inv_ne_zero (mul_ne_zero hb.ne' (Gamma_pos_of_pos (by positivity : 0<1+1/v)).ne')) (exp_pos _).ne',
      log_exp,log_inv,log_mul hb.ne' (Gamma_pos_of_pos (by positivity : 0<1+1/v)).ne']
    ring
  rw [ratio,ite_eq_right hw.1.ne',ite_eq_right hw.2.ne,
    log_div (SgedKernel.density_pos _ _).ne' (half_pos hv hb x).ne',he]
  change log (exp (SgedKernel.logDensity x (chart v b w)))-halfLogDensity v b x≤_
  rw [log_exp]
  unfold chart halfLogDensity
  rw [HalfFaceHeldGeometry.logDensity_split hb]
  exact sub_le_self _ (rpow_nonneg (div_nonneg (le_max_right _ _) (chart_mem hv hb hw).2.1.le) _)


section Fit
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Every positive width fraction away from the right half trace is
uniformly separated in probability, including the opposite escape. -/
theorem excludes_away {v b : ℝ} (hv : 0<v) (hb : 0<b) (s : IIDSample P (halfLaw v b))
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s (rootRatio v b) 0) (Icc ε 1) δ := by
  let _ := half_probability hv hb
  have hzero (x : ℝ) : rootRatio v b x 0=1 := by simp [rootRatio,ratio]
  have hm (w : ℝ) : Measurable (fun x ↦ rootRatio v b x w) := (ratio_measurable v b w).sqrt
  have ht : Integrable (fun x ↦ rootRatio v b x 0) (halfLaw v b) := root_integrable hv hb (by norm_num)
  obtain ⟨C,hC,hbound⟩ := peak_uniform hv hb
  let upper (x : ℝ) := sqrt (C/halfDensity v b x)
  have hu : Integrable upper (halfLaw v b) := root_upper_integrable hv hb hC
  have hU : ∀ᵐ x ∂halfLaw v b,∀ w∈Ioo (0:ℝ) 1,rootRatio v b x w≤upper x := by
    filter_upwards [HalfFaceGedBulk.ae_pos hv hb] with x hx w hw
    exact sqrt_le_sqrt (hbound x hx w ⟨hw.1.le,hw.2.le⟩)
  have hnull : ∀ᵐ x ∂halfLaw v b,x≠2*μ v b := by
    rw [ae_iff]
    have hh : {x : ℝ | ¬x≠2*μ v b}={2*μ v b} := by ext x; simp
    rw [hh,halfLaw,withDensity_apply _ (measurableSet_singleton _)]
    simp
  have hsep (w : Icc ε 1) : ∃ U : Set ℝ,IsOpen U ∧ (w:ℝ)∈U ∧ ∃ g : ℝ→ℝ,
      Measurable g ∧ Integrable g (halfLaw v b) ∧
      (∀ᵐ x ∂halfLaw v b,∀ t∈Ioo (0:ℝ) 1∩U,rootRatio v b x t≤g x) ∧
      (∫ x,g x ∂halfLaw v b)<(∫ x,rootRatio v b x 0 ∂halfLaw v b) := by
    have hw : (w:ℝ)∈Ioc 0 1 := ⟨hε.trans_le w.prop.1,w.prop.2⟩
    have hg : (∫ x,rootRatio v b x w ∂halfLaw v b)<(∫ x,rootRatio v b x 0 ∂halfLaw v b) := by
      simp_rw [hzero]
      simpa using root_gap hv hb hw
    obtain ⟨U,g,hU',hwU,hmg,hig,hbg,hgg⟩ :=
      exists_integrable_neighborhood_envelope (z:=(w:ℝ)) (domain:=Ioo (0:ℝ) 1) (embed:=id)
        (L:=rootRatio v b) (floor:=fun x ↦ rootRatio v b x w) (upper:=upper)
        (fun t _ ↦ hm t) (root_cont_interior hv hb) (hm w) (root_integrable hv hb ⟨hw.1.le,hw.2⟩)
        hu hU (by
          filter_upwards [hnull] with x hx e he
          have hl : Tendsto (rootRatio v b x) (𝓝[Ioo (0:ℝ) 1] (w:ℝ))
              (𝓝 (rootRatio v b x w)) := by
            rcases hw.2.eq_or_lt with hs|hs
            · rw [hs]; exact root_face_limit hv hb hx
            · exact root_cont_interior hv hb x w ⟨hw.1,hs⟩
          have hnear := hl.eventually (Iio_mem_nhds (lt_add_of_pos_right _ he))
          obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hnear
          exact ⟨V,hV,fun t ht ↦ (hsub ⟨ht.2,ht.1⟩).le⟩) hg
    exact ⟨U,hU',hwU,g,hmg,hig,hbg,hgg⟩
  choose U ho hmem g hgm hgi hgb hgg using hsep
  obtain ⟨F,hF⟩ := isCompact_Icc.elim_finite_subcover U ho
    (fun w hw ↦ mem_iUnion.mpr ⟨⟨w,hw⟩,hmem _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P:=P) F
    (fun i ↦ Ioo (0:ℝ) 1∩U i)
    (fun i _ ↦ excludes_of_envelope s (hm 0) ht (hgm i) (hgi i) (hgb i) (hgg i))
  have hi : Excludes P (meanGap s (rootRatio v b) 0) (Icc ε 1∩Ioo 0 1) δ := by
    apply hE.mono _ le_rfl
    intro w hw
    obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hw.1)
    obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
    exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hit,⟨hw.2,hiU⟩⟩⟩
  have hg : (∫ x,rootRatio v b x 1 ∂halfLaw v b)<∫ x,rootRatio v b x 0 ∂halfLaw v b := by
    simp_rw [hzero]
    simpa using root_gap hv hb (w:=1) (by norm_num)
  obtain ⟨d,hd,hD⟩ := excludes_of_envelope s (hm 0) ht (hm 1)
    (root_integrable hv hb (w:=1) (by norm_num)) (S:=({1}:Set ℝ))
    (ae_of_all _ fun x t ht ↦ by rw [mem_singleton_iff.mp ht]) hg
  refine ⟨min δ d,lt_min hδ hd,(hi.union hD).mono ?_ le_rfl⟩
  intro w hw
  rcases hw.2.eq_or_lt with h|h
  · exact Or.inr (by simpa using h)
  · exact Or.inl ⟨hw,⟨hε.trans_le hw.1,h⟩⟩

/-- A closed-parameter estimator competitive against the true half
likelihood in root-ratio mean is consistent globally. -/
theorem competitive_consistent {v b : ℝ} (hv : 0<v) (hb : 0<b)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      meanGap s (rootRatio v b) 0 n ω (m.estimate n ω)≤0)}) atTop (𝓝 0)) :
    Consistent P m.estimate 0 := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,hE⟩ := excludes_away hv hb s hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using hG.add hfit) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ (measure_mono (t:=(G n)ᶜ∪
    {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      meanGap s (rootRatio v b) 0 n ω (m.estimate n ω)≤0)}) (by
      intro ω hw
      by_contra h
      simp only [mem_union,mem_compl_iff,mem_setOf_eq,not_or,not_not] at h
      have hdist : ε≤m.estimate n ω := by
        simpa [Real.dist_eq,abs_of_nonneg h.2.1.1] using hw
      exact (not_lt_of_ge h.2.2) (hδ.trans (hE n ω h.1 _ ⟨hdist,h.2.1.2⟩)))) |>.trans (measure_union_le _ _)
/-- Product likelihood competition implies root-mean competition exactly,
including the opposite face with possible zero density. -/
theorem product_competitive {v b : ℝ} (hv : 0<v) (hb : 0<b)
    (s : IIDSample P (halfLaw v b)) (n : ℕ) (ω : Ω) (w : ℝ)
    (h : 1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) w) :
    meanGap s (rootRatio v b) 0 n ω w≤0 := by
  let r (i : ℕ) := rootRatio v b (s.obs i ω) w
  have hr (i : ℕ) : 0≤r i := sqrt_nonneg _
  have hs (i : ℕ) : (r i)^2=ratio v b (s.obs i ω) w :=
    sq_sqrt (ratio_nonneg hv hb _)
  have hp : 1≤∏ i ∈ Finset.range n, r i := by
    have hn : 0≤∏ i ∈ Finset.range n, r i := Finset.prod_nonneg fun i _ ↦ hr i
    have he : (∏ i ∈ Finset.range n, r i)^2=∏ i ∈ Finset.range n, ratio v b (s.obs i ω) w := by
      rw [← Finset.prod_pow]
      exact Finset.prod_congr rfl fun i _ ↦ hs i
    nlinarith
  have hne : ∀ i ∈ Finset.range n, r i ≠0 := by
    intro i hi he
    have hz := Finset.prod_eq_zero hi he
    linarith
  have hl : 0≤∑ i ∈ Finset.range n, log (r i) := by
    rw [← log_prod hne]
    exact log_nonneg hp
  have hsum : (n:ℝ)≤∑ i ∈ Finset.range n, r i := by
    have hh := Finset.sum_le_sum (s:=Finset.range n) fun i hi ↦
      log_le_sub_one_of_pos (lt_of_le_of_ne (hr i) (hne i hi).symm)
    rw [Finset.sum_sub_distrib] at hh
    simp at hh
    linarith
  unfold meanGap empiricalMean
  simp only [rootRatio,ratio,if_true,sqrt_one,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul, mul_one,smul_eq_mul]
  change (n:ℝ)⁻¹*(n:ℝ)-(n:ℝ)⁻¹*(∑ i ∈ Finset.range n,r i)≤0
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hsum (by positivity))

theorem likelihood_consistent {v b : ℝ} (hv : 0<v) (hb : 0<b)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate 0 := by
  apply competitive_consistent hv hb s m
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun ω h hc ↦ h
    ⟨hc.1,product_competitive hv hb s n ω _ hc.2⟩)

/-- In the strictly negative survivor-drift stratum the closed global
likelihood estimator is exactly the half trace with probability tending
to one (not merely convergent at a deterministic rate). -/
theorem negative_drift_exact {v b : ℝ} (hv : 0<v) (hb : 0<b)
    (hneg : jPrime v b*peak v b<1)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) (m.estimate n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω≠0}) atTop (𝓝 0) := by
  let _ := half_probability hv hb
  obtain ⟨δ,hδ,hδ1,g,hgm,hgi,hgb,hgg⟩ := survivor_upper hv hb (M:=0) (by linarith)
  obtain ⟨d,hd,G,hG,hE⟩ := excludes_away hv hb s hδ
  let H (n : ℕ) : Set Ω := {ω | empiricalMean s g n ω<0}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      apply nullMeasurableSet_lt _ aemeasurable_const
      unfold empiricalMean
      exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hgm.comp_aemeasurable (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
    · filter_upwards [s.empiricalMean_tendsto_ae hgm hgi] with ω hω
      exact hω.eventually (Iio_mem_nhds hgg)
  let E : Set Ω := {ω | ∀ i,∀ w∈Ioo (0:ℝ) δ,survivor v b (s.obs i ω) w/w≤g (s.obs i ω)}
  have hE0 : P Eᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    rw [← (s.law i).map_eq] at hgb
    exact ae_of_ae_map (s.law i).aemeasurable hgb
  let F (n : ℕ) : Set Ω := {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) (m.estimate n ω))}
  have ht : Tendsto (fun n ↦ P (G n)ᶜ+P (H n)ᶜ+P (F n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (hG.add hH).add hfit
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hsub : {ω | m.estimate n ω≠0}⊆((G n)ᶜ∪(H n)ᶜ)∪F n∪Eᶜ := by
    intro ω hw
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    have hfit' : m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) (m.estimate n ω) := by simpa only [F,mem_setOf_eq,not_not] using hbad.1.2
    let w := m.estimate n ω
    have hw0 : 0<w := lt_of_le_of_ne hfit'.1.1 (Ne.symm hw)
    have hwδ : w<δ := by
      by_contra! h
      exact (not_lt_of_ge (product_competitive hv hb s n ω w hfit'.2))
        (hd.trans (hE n ω hbad.1.1.1 w ⟨h,hfit'.1.2⟩))
    have hwi : w∈Ioo (0:ℝ) 1 := ⟨hw0,hwδ.trans_le hδ1⟩
    have hsum : ∑ i ∈ Finset.range n,survivor v b (s.obs i ω) w <0 := by
      have hh : empiricalMean s g n ω<0 := hbad.1.1.2
      unfold empiricalMean at hh
      rw [smul_eq_mul] at hh
      have hg : ∑ i ∈ Finset.range n,g (s.obs i ω)<0 := by
        by_contra! h; exact (not_lt_of_ge (mul_nonneg (by positivity) h)) hh
      have hbound : ∑ i ∈ Finset.range n,survivor v b (s.obs i ω) w/w ≤
          ∑ i ∈ Finset.range n,g (s.obs i ω) :=
        Finset.sum_le_sum fun i _ ↦ hbad.2 i w ⟨hw0,hwδ⟩
      rw [← Finset.sum_div] at hbound
      by_contra! h; exact (not_lt_of_ge (div_nonneg h hw0.le)) (hbound.trans_lt hg)
    have hlog : 0≤∑ i ∈ Finset.range n,log (ratio v b (s.obs i ω) w) := by
      rw [← log_prod (fun i _ ↦ by
        rw [ratio,ite_eq_right hwi.1.ne',ite_eq_right hwi.2.ne]
        exact div_ne_zero (SgedKernel.density_pos _ _).ne' (half_pos hv hb _).ne')]
      exact log_nonneg hfit'.2
    exact (not_lt_of_ge hlog) ((Finset.sum_le_sum fun i _ ↦ log_ratio_le_survivor hv hb hwi).trans_lt hsum)
  apply (measure_mono hsub).trans
  calc
    _ ≤ P ((G n)ᶜ∪(H n)ᶜ∪F n)+P Eᶜ := measure_union_le _ _
    _ ≤ P ((G n)ᶜ∪(H n)ᶜ)+P (F n)+P Eᶜ := add_le_add_left (measure_union_le _ _) _
    _ ≤ _ := by rw [hE0,add_zero]; exact add_le_add_left (measure_union_le _ _) _

end Fit

#print axioms negative_drift_exact
#print axioms survivor_upper
#print axioms survivorTangent_mean
#print axioms survivor_derivative
#print axioms likelihood_consistent
#print axioms competitive_consistent
#print axioms root_face_limit
#print axioms peak_uniform
#print axioms root_gap
#print axioms interior_ratio_gap
end Asymptotics.HalfHeldGlobalConfine
end
