module
public import Asymptotics.Families.HalfSgedFixedExtent

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfSgedClosedDensity
open HalfSgedAffine HalfSgedFixedExtent
open SgedKernel (Parameter width loss)
open SgedHalfFaceExperiment (halfLaw halfDensity peak halfDensity_measurable halfDensity_nonneg half_integral peak_pos)

theorem measurable_density (q : Parameter) : Measurable (density q) := by
  unfold density
  apply Measurable.ite (by
    change MeasurableSet ({x : ℝ | x<q.2.1}∩{x | q.2.2.1=0} ∪
      ({x | q.2.1<x}∩{x | q.2.2.2=0}))
    exact (measurableSet_Iio.inter (MeasurableSet.const _)).union
      (measurableSet_Ioi.inter (MeasurableSet.const _))) measurable_const
  unfold loss
  fun_prop

noncomputable def side (v a y : ℝ) : ℝ :=
  if a=0 then 0 else exp (-(y/a)^v)

theorem right_value {q : Parameter} (hq : q∈domain) {x : ℝ} (hx : q.2.1<x) :
    density q x=side q.1 q.2.2.2 (x-q.2.1)/(width q*Gamma (1+1/q.1)) := by
  by_cases hz : q.2.2.2=0
  · simp [density,side,hx,hz]
  · unfold density side loss
    simp [not_lt_of_ge hx.le,hx,hz,max_eq_right (sub_nonpos.mpr hx.le),
      max_eq_left (sub_nonneg.mpr hx.le),zero_rpow hq.1.ne',width]

theorem left_value {q : Parameter} (hq : q∈domain) {x : ℝ} (hx : x<q.2.1) :
    density q x=side q.1 q.2.2.1 (q.2.1-x)/(width q*Gamma (1+1/q.1)) := by
  by_cases hz : q.2.2.1=0
  · simp [density,side,hx,hz]
  · unfold density side loss
    simp [not_lt_of_ge hx.le,hx,hz,max_eq_right (sub_nonpos.mpr hx.le),
      max_eq_left (sub_nonneg.mpr hx.le),zero_rpow hq.1.ne',width]

theorem side_integral {v a : ℝ} (hv : 0<v) (ha : 0≤a) :
    (∫ y in Ioi (0:ℝ),side v a y)=a*Gamma (1+1/v) := by
  by_cases hz : a=0
  · simp [side,hz]
  · simpa [side,hz] using SgedKernel.right_kernel_integral hv (lt_of_le_of_ne ha (Ne.symm hz))

theorem side_integrable {v a : ℝ} (hv : 0<v) (ha : 0≤a) :
    IntegrableOn (side v a) (Ioi 0) := by
  by_cases hz : a=0
  · rw [show side v a = (fun _ : ℝ ↦ 0) by funext x; simp [side,hz]]; exact integrable_zero _ _ _
  · apply Integrable.of_integral_ne_zero
    rw [side_integral hv ha]
    exact mul_ne_zero hz (Gamma_pos_of_pos (by positivity)).ne'

/-- Exact normalization also when one half width vanishes. -/
theorem integral_density {q : Parameter} (hq : q∈domain) : (∫ x,density q x)=1 := by
  let f (x : ℝ) := if x<0 then side q.1 q.2.2.1 (-x) else side q.1 q.2.2.2 x
  let G := width q*Gamma (1+1/q.1)
  have hG : 0<G := mul_pos (width_pos hq) (Gamma_pos_of_pos (by positivity [hq.1]))
  have he : density q=ᵐ[volume] fun x ↦ G⁻¹*f (x-q.2.1) := by
    filter_upwards [show ∀ᵐ x ∂(volume : Measure ℝ),x≠q.2.1 by rw [ae_iff]; simp] with x hx
    rcases lt_or_gt_of_ne hx with h|h
    · rw [left_value hq h]
      simp [f,sub_neg.mpr h,G,div_eq_mul_inv,neg_sub,mul_comm]
    · rw [right_value hq h]
      simp [f,not_lt_of_ge (sub_nonneg.mpr h.le),G,div_eq_mul_inv,mul_comm]
  rw [integral_congr_ae he,integral_const_mul,integral_sub_right_eq_self f q.2.1]
  have hL : (∫ x in Iio (0:ℝ), f x)=q.2.2.1*Gamma (1+1/q.1) := by
    rw [setIntegral_congr_fun measurableSet_Iio (fun x hx ↦ by unfold f; rw [if_pos (show x<0 from hx)])]
    have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ side q.1 q.2.2.1 (-x))
    simpa [neg_neg,side_integral hq.1 hq.2.1,← integral_Iic_eq_integral_Iio] using h.symm
  have hR : (∫ x in Ioi (0:ℝ), f x)=q.2.2.2*Gamma (1+1/q.1) := by
    rw [setIntegral_congr_fun measurableSet_Ioi (fun x hx ↦ by unfold f; rw [if_neg (not_lt_of_ge hx.le)])]
    exact side_integral hq.1 hq.2.2.1
  have hiL : IntegrableOn f (Iio 0) := by
    by_cases hz : q.2.2.1=0
    · apply (integrable_zero _ _ _).congr
      filter_upwards [ae_restrict_mem measurableSet_Iio] with x hx
      simp [f,show x<0 from hx,side,hz]
    · exact Integrable.of_integral_ne_zero (by rw [hL]; exact mul_ne_zero hz (Gamma_pos_of_pos (by positivity [hq.1])).ne')
  have hiR : IntegrableOn f (Ioi 0) := by
    apply (side_integrable hq.1 hq.2.2.1).congr
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    simp [f,not_lt_of_ge hx.le]
  have hiR' : IntegrableOn f (Ici 0) := (integrableOn_Ici_iff_integrableOn_Ioi).2 hiR
  have hi : Integrable f := by
    rw [← integrableOn_univ,← union_compl_self (Iio (0:ℝ)),integrableOn_union,compl_Iio]
    exact ⟨hiL,hiR'⟩
  rw [← integral_add_compl measurableSet_Iio hi,compl_Iio,integral_Ici_eq_integral_Ioi,hL,hR]
  rw [← add_mul]
  exact inv_mul_cancel₀ hG.ne'

theorem density_integrable {q : Parameter} (hq : q∈domain) : Integrable (density q) :=
  Integrable.of_integral_ne_zero ((integral_density hq).trans_ne one_ne_zero)


theorem side_pos {v a y : ℝ} (ha : 0<a) : 0<side v a y := by
  simp [side,ha.ne',exp_pos]

theorem right_pos {q : Parameter} (hq : q∈domain) (hr : 0<q.2.2.2)
    {x : ℝ} (hx : q.2.1<x) : 0<density q x := by
  rw [right_value hq hx]
  exact div_pos (side_pos hr) (mul_pos (width_pos hq) (Gamma_pos_of_pos (by positivity [hq.1])))

theorem left_pos {q : Parameter} (hq : q∈domain) (ha : 0<q.2.2.1)
    {x : ℝ} (hx : x<q.2.1) : 0<density q x := by
  rw [left_value hq hx]
  exact div_pos (side_pos ha) (mul_pos (width_pos hq) (Gamma_pos_of_pos (by positivity [hq.1])))

theorem restrict_ac {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    volume.restrict (Ioi (0:ℝ)) ≪ halfLaw v b :=
  withDensity_absolutelyContinuous' (halfDensity_measurable v b).ennreal_ofReal.aemeasurable
    (ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr
      (mul_pos (peak_pos hv hb) (exp_pos (-(x/b)^v)))).ne')

theorem no_positive_interval_of_ae_zero {f : ℝ→ℝ} {A B : ℝ} (hAB : A<B)
    (h : ∀ᵐ x ∂(volume.restrict (Ioo A B)), f x=0)
    (hp : ∀ x∈Ioo A B,0<f x) : False := by
  have hfalse : ∀ᵐ x ∂(volume.restrict (Ioo A B)),False := by
    filter_upwards [h,ae_restrict_mem measurableSet_Ioo] with x hx hx'
    exact (hp x hx').ne' hx
  have hzero := ae_iff.mp hfalse
  simp only [not_false_eq_true,Set.setOf_true,Measure.restrict_apply_univ,Real.volume_Ioo] at hzero
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hAB)).ne' hzero

/-- Exact identification from the surviving positive half and its total
mass. In particular the Laplace shape does not need a separate
tail-derivative argument. -/
theorem identifiable {v b : ℝ} (hv : 0<v) (hb : 0<b) {q : Parameter}
    (hq : q∈domain) (hshape : q.1=v)
    (he : density q=ᵐ[halfLaw v b] halfDensity v b)
    (hmass : (∫ x in Ioi (0:ℝ),density q x)=1) : q=truth v b := by
  have hn : (∫ x in Iic (0:ℝ),density q x)=0 := by
    have h := integral_add_compl (measurableSet_Ioi (a:=(0:ℝ))) (density_integrable hq)
    rw [compl_Ioi,hmass,integral_density hq] at h
    linarith
  have hz := (integral_eq_zero_iff_of_nonneg (density_nonneg hq)
    (density_integrable hq).integrableOn).mp hn
  have ha : q.2.2.1=0 := by
    by_contra h
    let A := min q.2.1 (0:ℝ)-1
    let B := min q.2.1 (0:ℝ)
    have hAB : A<B := by dsimp [A,B]; linarith
    apply no_positive_interval_of_ae_zero hAB
      ((Measure.restrict_mono (show Ioo A B ⊆ Iic 0 from fun x hx ↦ (hx.2.le.trans (min_le_right _ _))) le_rfl).absolutelyContinuous.ae_eq hz)
    intro x hx
    exact left_pos hq (lt_of_le_of_ne hq.2.1 (Ne.symm h)) (hx.2.trans_le (min_le_left _ _))
  have hr : 0<q.2.2.2 := by have h := width_pos hq; unfold width at h; rw [ha,zero_add] at h; exact h
  have hd0 : 0≤q.2.1 := by
    by_contra! h
    apply no_positive_interval_of_ae_zero h
      ((Measure.restrict_mono (show Ioo q.2.1 (0:ℝ) ⊆ Iic 0 from fun x hx ↦ hx.2.le) le_rfl).absolutelyContinuous.ae_eq hz)
    intro x hx
    exact right_pos hq hr hx.1
  have hd1 : q.2.1≤0 := by
    by_contra! h
    have hAC : volume.restrict (Ioo (0:ℝ) q.2.1) ≪ halfLaw v b :=
      (Measure.restrict_mono (show Ioo (0:ℝ) q.2.1 ⊆ Ioi 0 from fun x hx ↦ hx.1) le_rfl).absolutelyContinuous.trans (restrict_ac hv hb)
    have H := hAC.ae_eq he
    have hh : ∀ᵐ x ∂volume.restrict (Ioo (0:ℝ) q.2.1),halfDensity v b x=0 := by
      filter_upwards [H,ae_restrict_mem measurableSet_Ioo] with x hx hx'
      rw [← hx,left_value hq hx'.2,ha]
      simp [side]
    exact no_positive_interval_of_ae_zero h hh (fun x _ ↦ mul_pos (peak_pos hv hb) (exp_pos _))
  have hd : q.2.1=0 := le_antisymm hd1 hd0
  have hAC := restrict_ac hv hb
  have H := hAC.ae_eq he
  have hc : ContinuousOn (density q) (Ioi (0:ℝ)) := by
    apply ContinuousOn.congr (f:=fun x ↦ exp (-(x/q.2.2.2)^v)/(width q*Gamma (1+1/v)))
    · apply Continuous.continuousOn
      fun_prop (disch := exact hv.le)
    · intro x hx
      rw [right_value hq (hd.symm ▸ hx),side,if_neg hr.ne',hd,sub_zero,hshape]
  have hc' : ContinuousOn (halfDensity v b) (Ioi (0:ℝ)) := by
    unfold halfDensity
    apply Continuous.continuousOn
    fun_prop (disch := exact hv.le)
  have hall := Measure.eqOn_open_of_ae_eq H isOpen_Ioi hc hc'
  have h1 : Tendsto (density q) (𝓝[>] (0:ℝ)) (𝓝 ((width q*Gamma (1+1/v))⁻¹)) := by
    have h : Tendsto (fun x : ℝ ↦ exp (-(x/q.2.2.2)^v)/(width q*Gamma (1+1/v)))
      (𝓝[>] (0:ℝ)) (𝓝 ((width q*Gamma (1+1/v))⁻¹)) := by
      have hc0 : ContinuousAt (fun x : ℝ ↦ exp (-(x/q.2.2.2)^v)/(width q*Gamma (1+1/v))) 0 := by
        fun_prop (disch := exact hv.le)
      simpa [zero_rpow hv.ne',one_div] using (hc0.continuousWithinAt (s:=Ioi (0:ℝ))).tendsto
    exact h.congr' (by filter_upwards [self_mem_nhdsWithin] with x hx; rw [right_value hq (hd.symm ▸ hx),side,if_neg hr.ne',hd,sub_zero,hshape])
  have h2 : Tendsto (halfDensity v b) (𝓝[>] (0:ℝ)) (𝓝 (peak v b)) := by
    have hc0 : ContinuousAt (halfDensity v b) 0 := by unfold halfDensity; fun_prop (disch := exact hv.le)
    have hh := hc0.continuousWithinAt (s:=Ioi (0:ℝ))
    simpa [halfDensity,zero_rpow hv.ne'] using hh.tendsto
  have hh := tendsto_nhds_unique h1 (h2.congr' (by filter_upwards [self_mem_nhdsWithin] with x hx; exact (hall hx).symm))
  unfold peak at hh
  have hw := inv_injective hh
  have hrb : q.2.2.2=b := by
    apply mul_right_cancel₀ (Gamma_pos_of_pos (by positivity : 0<1+1/v)).ne'
    simpa [width,ha] using hw
  rcases q with ⟨v',d,a,r⟩
  simp_all [truth]

open SgedHalfFaceExperiment (half_probability)
open HalfHeldGlobalConfine (half_pos)
noncomputable def rootRatio (v b x : ℝ) (q : Parameter) :=
  sqrt (density q x/halfDensity v b x)

theorem ratio_measurable (v b : ℝ) (q : Parameter) : Measurable (fun x ↦ rootRatio v b x q) :=
  ((measurable_density q).div (halfDensity_measurable _ _)).sqrt

theorem ratio_sq_integrable {v b : ℝ} (hv : 0<v) (hb : 0<b) {q : Parameter} (hq : q∈domain) :
    Integrable (fun x ↦ (rootRatio v b x q)^2) (halfLaw v b) := by
  unfold halfLaw
  rw [integrable_withDensity_iff_integrable_smul' (halfDensity_measurable _ _).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply (density_integrable hq).integrableOn.congr
  exact ae_of_all _ fun x ↦ by
    change density q x=(ENNReal.ofReal (halfDensity v b x)).toReal • (rootRatio v b x q)^2
    rw [ENNReal.toReal_ofReal (half_pos hv hb x).le,smul_eq_mul,rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (half_pos hv hb x).le)]
    change density q x=halfDensity v b x*(density q x/halfDensity v b x)
    field_simp [(half_pos hv hb x).ne']

theorem ratio_sq_mean {v b : ℝ} (hv : 0<v) (hb : 0<b) {q : Parameter} (hq : q∈domain) :
    (∫ x,(rootRatio v b x q)^2 ∂halfLaw v b)≤1 := by
  rw [SgedHalfFaceExperiment.integral_half hv hb]
  have he (x : ℝ) : halfDensity v b x*(rootRatio v b x q)^2=density q x := by
    rw [rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (half_pos hv hb x).le)]
    change halfDensity v b x*(density q x/halfDensity v b x)=density q x
    field_simp [(half_pos hv hb x).ne']
  simp_rw [he]
  rw [← integral_density hq]
  exact setIntegral_le_integral (density_integrable hq) (ae_of_all _ (density_nonneg hq))

theorem ratio_integrable {v b : ℝ} (hv : 0<v) (hb : 0<b) {q : Parameter} (hq : q∈domain) :
    Integrable (fun x ↦ rootRatio v b x q) (halfLaw v b) := by
  let _ : IsProbabilityMeasure (halfLaw v b) := half_probability hv hb
  apply ((integrable_const (1:ℝ)).add (ratio_sq_integrable hv hb hq)).mono' (ratio_measurable v b q).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (show 0≤rootRatio v b x q from sqrt_nonneg _)]
  change rootRatio v b x q≤1+(rootRatio v b x q)^2
  nlinarith [sq_nonneg (rootRatio v b x q-1)]

theorem ratio_strict {v b : ℝ} (hv : 0<v) (hb : 0<b) {q : Parameter} (hq : q∈domain) (hshape : q.1=v) (hne : q≠truth v b) :
    (∫ x,rootRatio v b x q ∂halfLaw v b)<1 := by
  let _ : IsProbabilityMeasure (halfLaw v b) := half_probability hv hb
  let r := fun x ↦ rootRatio v b x q
  have hi := ratio_integrable hv hb hq
  have hi2 := ratio_sq_integrable hv hb hq
  have hs : Integrable (fun x ↦ (r x-1)^2) (halfLaw v b) := by
    apply ((hi2.sub (hi.const_mul 2)).add (integrable_const (1:ℝ))).congr
    exact ae_of_all _ fun x ↦ by change r x^2-2*r x+1=(r x-1)^2; ring
  have he : (∫ x,(r x-1)^2 ∂halfLaw v b)=(∫ x,r x^2 ∂halfLaw v b)-2*(∫ x,r x ∂halfLaw v b)+1 := by
    have hh (x : ℝ) : (r x-1)^2=r x^2-2*r x+1 := by ring
    simp_rw [hh]
    have h := integral_add (hi2.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x,r x^2-2*r x+1 ∂halfLaw v b)=(∫ x,r x^2-2*r x ∂halfLaw v b)+∫ x, (1:ℝ) ∂halfLaw v b at h
    rw [h]
    have h' := integral_sub hi2 (hi.const_mul 2)
    change (∫ x,r x^2-2*r x ∂halfLaw v b)=(∫ x,r x^2 ∂halfLaw v b)-∫ x,2*r x ∂halfLaw v b at h'
    rw [h',integral_const_mul,integral_const]
    simp
  by_contra! h
  have hp : 0≤∫ x,(r x-1)^2 ∂halfLaw v b := integral_nonneg fun x ↦ sq_nonneg _
  have hh : (∫ x,(r x-1)^2 ∂halfLaw v b)=0 := by
    have h2 := ratio_sq_mean hv hb hq
    change 1≤∫ x,r x ∂halfLaw v b at h
    change (∫ x,r x^2 ∂halfLaw v b)≤1 at h2
    linarith
  have hae := (integral_eq_zero_iff_of_nonneg (fun x ↦ sq_nonneg (r x-1)) hs).mp hh
  have hmass : (∫ x in Ioi (0:ℝ),density q x)=1 := by
    have h2 := ratio_sq_mean hv hb hq
    have hEq : (∫ x,r x^2 ∂halfLaw v b) = ∫ x in Ioi (0:ℝ),density q x := by
      rw [SgedHalfFaceExperiment.integral_half hv hb]
      apply setIntegral_congr_fun measurableSet_Ioi
      intro x _
      change halfDensity v b x*r x^2=density q x
      rw [show r x^2=density q x/halfDensity v b x from sq_sqrt (div_nonneg (density_nonneg hq x) (half_pos hv hb x).le)]
      field_simp [(half_pos hv hb x).ne']
    rw [← hEq]
    have hh' : (∫ x,r x^2 ∂halfLaw v b)≤1 := h2
    linarith
  apply hne (identifiable hv hb hq hshape ?_ hmass)
  filter_upwards [hae] with x hx
  have h0 : r x=1 := by have := sq_eq_zero_iff.mp hx; linarith
  have hsq : r x^2=density q x/halfDensity v b x := sq_sqrt (div_nonneg (density_nonneg hq x) (half_pos hv hb x).le)
  rw [h0,one_pow] at hsq
  exact (div_eq_iff (half_pos hv hb x).ne').mp hsq.symm |>.trans (one_mul _)


/-- On either open half, the zero-width value is the continuous trace. -/
theorem side_tendsto {ι : Type*} {l : Filter ι} {a y : ι→ℝ} {A Y v : ℝ}
    (hv : 0<v) (hY : 0<Y) (ha : Tendsto a l (𝓝 A))
    (hy : Tendsto y l (𝓝 Y)) (hn : ∀ᶠ i in l,0≤a i) :
    Tendsto (fun i ↦ side v (a i) (y i)) l (𝓝 (side v A Y)) := by
  by_cases hA : A=0
  · rw [hA,side,if_pos rfl]
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hlim := tendsto_exp_neg_atTop_nhds_zero.comp (tendsto_rpow_atTop hv)
    obtain ⟨M,hM⟩ := eventually_atTop.mp ((Metric.tendsto_nhds.mp hlim) ε hε)
    let B := max 1 M
    have hB : 0<B := zero_lt_one.trans_le (le_max_left _ _)
    filter_upwards [hn,hy.eventually (Ioi_mem_nhds (show Y/2<Y by linarith)),
      ha.eventually (Iio_mem_nhds (show A<Y/(2*B) by rw [hA]; positivity))] with i hi hiy hia
    by_cases hz : a i=0
    · simp [side,hz,hε]
    · have hp := lt_of_le_of_ne hi (Ne.symm hz)
      have hbound : M≤y i/a i := by
        apply (le_max_right 1 M).trans
        apply (le_div_iff₀ hp).mpr
        have hh := (lt_div_iff₀ (show 0<2*B by positivity)).mp hia
        linarith
      simpa [side,hz,Function.comp_def] using hM _ hbound
  · have hlim := continuous_exp.continuousAt.tendsto.comp
        ((continuousAt_rpow_const _ _ (Or.inr hv.le)).tendsto.comp (hy.div ha hA)).neg
    rw [side,if_neg hA]
    apply hlim.congr'
    filter_upwards [ha.eventually_ne hA] with i hi
    simp [side,hi,Function.comp_def]

def fixedDomain (v : ℝ) : Set Parameter := domain∩{q | q.1=v}
def interior (v : ℝ) : Set Parameter :=
  fixedDomain v∩{q | 0<q.2.2.1 ∧ 0<q.2.2.2}

theorem dens_cont {v : ℝ} (hv : 0<v) {q : Parameter} (hq : q∈fixedDomain v)
    {x : ℝ} (hx : x≠q.2.1) : ContinuousWithinAt (fun p ↦ density p x) (fixedDomain v) q := by
  have hd : Continuous (fun p : Parameter ↦ p.2.1) := by fun_prop
  have ha : Continuous (fun p : Parameter ↦ p.2.2.1) := by fun_prop
  have hr : Continuous (fun p : Parameter ↦ p.2.2.2) := by fun_prop
  have hw : Continuous (fun p : Parameter ↦ width p*Gamma (1+1/v)) := by unfold width; fun_prop
  have hden : width q*Gamma (1+1/v)≠0 := (mul_pos (width_pos hq.1) (Gamma_pos_of_pos (by positivity))).ne'
  rcases lt_or_gt_of_ne hx with h|h
  · have hs := side_tendsto hv (sub_pos.mpr h) ha.continuousAt.continuousWithinAt.tendsto
      (hd.continuousAt.continuousWithinAt.tendsto.sub_const x)
      (show ∀ᶠ p in 𝓝[fixedDomain v] q,0≤p.2.2.1 from (show ∀ᶠ p in 𝓝[fixedDomain v] q,p∈fixedDomain v from self_mem_nhdsWithin).mono fun p hp ↦ hp.1.2.1)
    have hl := hs.div hw.continuousAt.continuousWithinAt.tendsto hden
    rw [ContinuousWithinAt,left_value hq.1 h,hq.2]
    apply hl.congr'
    filter_upwards [self_mem_nhdsWithin, hd.continuousAt.continuousWithinAt.tendsto.eventually (Ioi_mem_nhds h)] with p hp hdp
    rw [left_value hp.1 hdp,hp.2]
    rfl
  · have hs := side_tendsto hv (sub_pos.mpr h) hr.continuousAt.continuousWithinAt.tendsto
      (hd.continuousAt.continuousWithinAt.tendsto.const_sub x)
      (show ∀ᶠ p in 𝓝[fixedDomain v] q,0≤p.2.2.2 from (show ∀ᶠ p in 𝓝[fixedDomain v] q,p∈fixedDomain v from self_mem_nhdsWithin).mono fun p hp ↦ hp.1.2.2.1)
    have hl := hs.div hw.continuousAt.continuousWithinAt.tendsto hden
    rw [ContinuousWithinAt,right_value hq.1 h,hq.2]
    apply hl.congr'
    filter_upwards [self_mem_nhdsWithin,hd.continuousAt.continuousWithinAt.tendsto.eventually (Iio_mem_nhds h)] with p hp hdp
    rw [right_value hp.1 hdp,hp.2]
    rfl

theorem root_cont_interior {v b : ℝ} (hv : 0<v) (x : ℝ) :
    ContinuousOn (rootRatio v b x) (interior v) := by
  intro p hp
  have h : ContinuousWithinAt (fun q : Parameter ↦ exp (-loss x q)/(width q*Gamma (1+1/v))) (interior v) p := by
    unfold loss width
    have h1 : ContinuousAt (fun q : Parameter ↦ max (q.2.1-x) 0/q.2.2.1) p := by fun_prop (disch := exact hp.2.1.ne')
    have h2 : ContinuousAt (fun q : Parameter ↦ max (x-q.2.1) 0/q.2.2.2) p := by fun_prop (disch := exact hp.2.2.ne')
    have he : ContinuousWithinAt (fun q : Parameter ↦ exp (-((max (q.2.1-x) 0/q.2.2.1)^v+
        (max (x-q.2.1) 0/q.2.2.2)^v))/((q.2.2.1+q.2.2.2)*Gamma (1+1/v))) (interior v) p := by
      apply ContinuousAt.continuousWithinAt
      exact (continuous_exp.continuousAt.comp (((continuousAt_rpow_const _ _ (Or.inr hv.le)).comp h1).add
        ((continuousAt_rpow_const _ _ (Or.inr hv.le)).comp h2)).neg).div
        (by fun_prop) (mul_pos (width_pos hp.1.1) (Gamma_pos_of_pos (by positivity))).ne'
    -- fixed shape permits replacing powers
    apply he.congr
    · intro q hq
      rw [hq.1.2]
    · rw [hp.1.2]
  have he (q : Parameter) (hq : q∈interior v) :
      exp (-loss x q)/(width q*Gamma (1+1/v))=density q x := by
    have hshape : q.1=v := hq.1.2
    simp [density,hq.2.1.ne',hq.2.2.ne',hshape,width]
  exact ((h.congr (fun q hq ↦ (he q hq).symm) (he p hp).symm).div_const (halfDensity v b x)).sqrt


theorem density_upper {v L : ℝ} (hv : 0<v) (hL : 0<L) {q : Parameter}
    (hq : q∈fixedDomain v) (hw : L≤width q) (x : ℝ) :
    density q x≤(L*Gamma (1+1/v))⁻¹ := by
  unfold density
  split
  · positivity
  · have hg := Gamma_pos_of_pos (by positivity : 0<1+1/v)
    rw [show q.1=v from hq.2]
    calc
      _ ≤ 1/(width q*Gamma (1+1/v)) :=
        div_le_div_of_nonneg_right (exp_le_one_iff.mpr (neg_nonpos.mpr (loss_nonneg hq.1 x))) (by positivity [width_pos hq.1])
      _ ≤ _ := by
        rw [← one_div]
        exact div_le_div_of_nonneg_left zero_le_one (mul_pos hL hg) (mul_le_mul_of_nonneg_right hw hg.le)

noncomputable def inflate (q : Parameter) (e : ℝ) : Parameter :=
  (q.1,q.2.1,q.2.2.1+e,q.2.2.2+e)

theorem inflate_mem {v : ℝ} {q : Parameter} (hq : q∈fixedDomain v)
    {e : ℝ} (he : 0<e) : inflate q e∈interior v := by
  exact ⟨⟨⟨hq.1.1,by dsimp [inflate]; linarith [hq.1.2.1],
    by dsimp [inflate]; linarith [hq.1.2.2.1],
    by dsimp [inflate]; linarith [hq.1.2.2.2]⟩,hq.2⟩,
    by dsimp [inflate]; linarith [hq.1.2.1],by dsimp [inflate]; linarith [hq.1.2.2.1]⟩

theorem inflate_limit {v : ℝ} (hv : 0<v) {q : Parameter} (hq : q∈fixedDomain v) (x : ℝ) :
    Tendsto (fun e ↦ density (inflate q e) x) (𝓝[>] (0:ℝ)) (𝓝 (density q x)) := by
  have hc : Continuous (inflate q) := by unfold inflate; fun_prop
  have he : inflate q 0=q := by simp [inflate]
  have ht : Tendsto (inflate q) (𝓝[>] (0:ℝ)) (𝓝 q) := by
    simpa [he] using (hc.continuousAt (x:=0)).continuousWithinAt.tendsto
  by_cases hx : x=q.2.1
  · subst x
    have h : Tendsto (fun e ↦ ((width q+2*e)*Gamma (1+1/v))⁻¹) (𝓝[>] (0:ℝ))
        (𝓝 ((width q*Gamma (1+1/v))⁻¹)) := by
      have hc' : ContinuousAt (fun e : ℝ ↦ ((width q+2*e)*Gamma (1+1/v))⁻¹) 0 := by
        fun_prop (disch := simpa using (mul_pos (width_pos hq.1) (Gamma_pos_of_pos (by positivity : 0<1+1/v))).ne')
      simpa using hc'.continuousWithinAt.tendsto
    have ht' : density q q.2.1=(width q*Gamma (1+1/v))⁻¹ := by
      unfold density loss
      simp [zero_rpow hv.ne',show q.1=v from hq.2,width]
    rw [ht']
    apply h.congr'
    filter_upwards [] with e
    unfold density loss inflate width
    simp [zero_rpow hv.ne',show q.1=v from hq.2]
    ring <;> simp
  · have hwt : Tendsto (inflate q) (𝓝[>] (0:ℝ)) (𝓝[fixedDomain v] q) :=
      tendsto_nhdsWithin_iff.mpr ⟨ht,by
        filter_upwards [self_mem_nhdsWithin] with e he
        exact (inflate_mem hq he).1⟩
    exact (dens_cont hv hq hx).tendsto.comp hwt

theorem local_envelope {v b L : ℝ} (hv : 0<v) (hb : 0<b) (hL : 0<L)
    {q : Parameter} (hq : q∈fixedDomain v) (hw : L≤width q) (hne : q≠truth v b) :
    ∃ U : Set Parameter,IsOpen U ∧ q∈U ∧ ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g (halfLaw v b) ∧
      (∀ᵐ x ∂halfLaw v b,∀ p∈fixedDomain v∩U, L≤width p → rootRatio v b x p≤g x) ∧
      (∫ x,g x ∂halfLaw v b)<1 := by
  let E : Set Parameter := interior v∩{p | L≤width p}
  let C := (L*Gamma (1+1/v))⁻¹
  let upper (x : ℝ) := sqrt (C/halfDensity v b x)
  have hu : Integrable upper (halfLaw v b) :=
    HalfHeldGlobalConfine.root_upper_integrable hv hb (inv_pos.mpr (mul_pos hL (Gamma_pos_of_pos (by positivity))))
  have hbound : ∀ᵐ x ∂halfLaw v b,∀ p∈E,rootRatio v b x p≤upper x :=
    ae_of_all _ fun x p hp ↦ sqrt_le_sqrt (div_le_div_of_nonneg_right
      (density_upper hv hL hp.1.1 hp.2 x) (half_pos hv hb x).le)
  have hnull : ∀ᵐ x ∂halfLaw v b,x≠q.2.1 := by
    rw [ae_iff]
    have he : {x : ℝ | ¬x≠q.2.1}={q.2.1} := by ext x; simp
    rw [he,halfLaw,withDensity_apply _ (measurableSet_singleton _)]
    simp
  obtain ⟨U,g,hU,hqU,hgm,hgi,hgb,hgg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=halfLaw v b) (z:=q) (domain:=E) (embed:=id)
      (L:=rootRatio v b) (floor:=fun x ↦ rootRatio v b x q) (upper:=upper)
      (fun p _ ↦ ratio_measurable v b p) (fun x ↦ (root_cont_interior hv x).mono inter_subset_left)
      (ratio_measurable v b q) (ratio_integrable hv hb hq.1) hu hbound (by
        filter_upwards [hnull] with x hx e he
        have h := ((dens_cont hv hq hx).div_const (halfDensity v b x)).sqrt
        have hh := h.tendsto.eventually (Iio_mem_nhds (show rootRatio v b x q<rootRatio v b x q+e by linarith))
        obtain ⟨W,hW,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
        exact ⟨W,hW,fun p hp ↦ (hsub ⟨hp.2,hp.1.1.1⟩).le⟩)
      (ratio_strict hv hb hq.1 hq.2 hne)
  refine ⟨U,hU,hqU,g,hgm,hgi,?_,hgg⟩
  filter_upwards [hgb] with x hx p hp hpt
  have hlim := ((inflate_limit hv hp.1 x).div_const (halfDensity v b x)).sqrt
  apply le_of_tendsto hlim
  have hin : Tendsto (inflate p) (𝓝[>] (0:ℝ)) (𝓝 p) := by
    have hc : Continuous (inflate p) := by unfold inflate; fun_prop
    simpa [inflate] using (hc.continuousAt (x:=0)).continuousWithinAt.tendsto
  filter_upwards [self_mem_nhdsWithin,hin.eventually (hU.mem_nhds hp.2)] with e he heU
  apply hx (inflate p e)
  refine ⟨⟨inflate_mem hp.1 he,?_⟩,heU⟩
  change L≤p.2.2.1+e+(p.2.2.2+e)
  change L≤p.2.2.1+p.2.2.2 at hpt
  linarith [show 0<e from he]


def box (v L U M : ℝ) : Set Parameter :=
  {q | q.1=v ∧ |q.2.1|≤M ∧ 0≤q.2.2.1 ∧ 0≤q.2.2.2 ∧ L≤width q ∧ width q≤U}

theorem box_compact (v L U M : ℝ) : IsCompact (box v L U M) := by
  let K : Set Parameter := {v} ×ˢ (Icc (-M) M ×ˢ (Icc 0 U ×ˢ Icc 0 U))
  have hK : IsCompact K := isCompact_singleton.prod (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))
  have hc : Continuous (fun q : Parameter ↦ width q) := by unfold width; fun_prop
  have he : box v L U M=K∩{q | L≤width q ∧ width q≤U} := by
    ext q
    constructor
    · intro h
      obtain ⟨hv,hd,ha,hr,hl,hu⟩ := h
      change q.2.2.1+q.2.2.2≤U at hu
      exact ⟨⟨hv,abs_le.mp hd,⟨ha,by linarith⟩,⟨hr,by linarith⟩⟩,hl,hu⟩
    · rintro ⟨⟨hv,hd,ha,hr⟩,hl,hu⟩
      exact ⟨hv,abs_le.mpr hd,ha.1,hr.1,hl,hu⟩
  rw [he]
  exact hK.inter_right ((isClosed_le continuous_const hc).inter (isClosed_le hc continuous_const))

theorem box_domain {v L U M : ℝ} (hv : 0<v) (hL : 0<L) :
    box v L U M⊆fixedDomain v := by
  intro q h
  exact ⟨⟨h.1.symm ▸ hv,h.2.2.1,h.2.2.2.1,hL.trans_le h.2.2.2.2.1⟩,h.1⟩

theorem root_truth_ae {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    ∀ᵐ x ∂halfLaw v b,rootRatio v b x (truth v b)=1 := by
  filter_upwards [SgedHalfFaceExperiment.half_support (v:=v) (b:=b)] with x hx
  rw [rootRatio,truth_density hv hb hx,div_self (half_pos hv hb x).ne',sqrt_one]

theorem root_truth_mean {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,rootRatio v b x (truth v b) ∂halfLaw v b)=1 := by
  let _ := half_probability hv hb
  rw [integral_congr_ae (root_truth_ae hv hb)]
  simp

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem excludes_box {v b L U M ε : ℝ} (hv : 0<v) (hb : 0<b) (hL : 0<L) (hε : 0<ε)
    (s : IIDSample P (halfLaw v b)) :
    ∃ δ>0, Excludes P (meanGap s (rootRatio v b) (truth v b))
      (box v L U M∩{q | ε≤dist q (truth v b)}) δ := by
  let K := box v L U M
  let A := K∩{q | ε≤dist q (truth v b)}
  have hA : IsCompact A := (box_compact v L U M).inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  apply compact_excludes s hA (show A⊆K from inter_subset_left) (ratio_measurable v b _) (ratio_integrable hv hb (truth_mem hv hb))
  intro q hq
  have hne : q≠truth v b := by
    intro h
    have hh := hq.2
    change ε≤dist q (truth v b) at hh
    rw [h,dist_self] at hh
    linarith
  obtain ⟨W,hW,hqW,g,hgm,hgi,hgb,hgg⟩ := local_envelope hv hb hL (box_domain hv hL hq.1) hq.1.2.2.2.2.1 hne
  refine ⟨W,g,hW,hqW,hgm,hgi,?_,?_⟩
  · filter_upwards [hgb] with x hx p hp
    exact hx p ⟨box_domain hv hL hp.1,hp.2⟩ hp.1.2.2.2.2.1
  · rwa [root_truth_mean hv hb]

theorem positive_sample {v b : ℝ} (s : IIDSample P (halfLaw v b)) :
    ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
  apply ae_all_iff.mpr
  intro i
  have h := SgedHalfFaceExperiment.half_support (v:=v) (b:=b)
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

theorem competition {v b : ℝ} (hv : 0<v) (hb : 0<b) (hm hs : Bool)
    (s : IIDSample P (halfLaw v b)) (n : ℕ) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : Parameter} (hf : globalFit hm true hs (truth v b) s n ω q) :
    meanGap s (rootRatio v b) (truth v b) n ω q≤0 := by
  let z (i : ℕ) := density q (s.obs i ω)/halfDensity v b (s.obs i ω)
  have hz (i : ℕ) : 0≤z i := div_nonneg (density_nonneg hf.1 _) (half_pos hv hb _).le
  have hprod : 1≤∏ i ∈ Finset.range n,z i := by
    have h := hf.2.2 (truth v b) (truth_mem hv hb) (by simp [held])
    have he (i : ℕ) : density (truth v b) (s.obs i ω)=halfDensity v b (s.obs i ω) := truth_density hv hb (hobs i)
    simp_rw [he] at h
    unfold z
    rw [Finset.prod_div_distrib]
    exact (one_le_div (Finset.prod_pos fun i _ ↦ half_pos hv hb _)).mpr h
  have hne : ∀ i∈Finset.range n,z i≠0 := by
    intro i hi he
    rw [Finset.prod_eq_zero hi he] at hprod
    norm_num at hprod
  have hlog : 0≤∑ i ∈ Finset.range n,log (z i) := by
    rw [← log_prod hne]
    exact log_nonneg hprod
  have hsum : (n:ℝ)≤∑ i ∈ Finset.range n,rootRatio v b (s.obs i ω) q := by
    have hl := Finset.sum_le_sum (s:=Finset.range n) fun i hi ↦
      log_le_sub_one_of_pos (sqrt_pos.mpr (lt_of_le_of_ne (hz i) (Ne.symm (hne i hi))))
    simp_rw [log_sqrt (hz _),Finset.sum_sub_distrib] at hl
    rw [← Finset.sum_div] at hl
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one] at hl
    change (∑ i∈Finset.range n,log (z i))/2≤(∑ i∈Finset.range n,rootRatio v b (s.obs i ω) q)-(n:ℝ) at hl
    linarith
  have htruth (i : ℕ) : rootRatio v b (s.obs i ω) (truth v b)=1 := by
    rw [rootRatio,truth_density hv hb (hobs i),div_self (half_pos hv hb _).ne',sqrt_one]
  unfold meanGap empiricalMean
  simp_rw [htruth]
  simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one,smul_eq_mul]
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hsum (by positivity))

/-- Actual uniform global consistency for all fixed-shape masks, including
the two zero-width seams. This theorem does not assume a local estimator. -/
theorem global_consistent {v b : ℝ} (hv : 0<v) (hb : 0<b) (hm hs : Bool)
    (s : IIDSample P (halfLaw v b)) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ q : Parameter,
        globalFit hm true hs (truth v b) s n ω q ∧ ε≤dist q (truth v b)}) atTop (𝓝 0) := by
  obtain ⟨L,hL,U,hU,M,hM,hconf⟩ := competitive_confines hv hb hm hs s
  obtain ⟨δ,hδ,G,hG,hgap⟩ := excludes_box hv hb hL hε (U:=U) (M:=M) s
  have hz : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp (positive_sample s)
  have hlim := (hconf.add hG).add (tendsto_const_nhds (x:=(0:ENNReal)))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hlim) (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  calc
    _ ≤ P (({ω | ∃ q : Parameter,globalFit hm true hs (truth v b) s n ω q ∧
        ¬(L≤width q ∧ width q≤U ∧ |q.2.1|≤M)}∪(G n)ᶜ)∪{ω | ¬∀ i,0<s.obs i ω}) := by
      apply measure_mono
      rintro ω ⟨q,hfit,hfar⟩
      by_contra hbad
      simp only [mem_union,mem_compl_iff,mem_setOf_eq,not_or,not_not,not_exists] at hbad
      obtain ⟨⟨hbound,hgood⟩,hobs⟩ := hbad
      have hh := hbound q
      have hW : L≤width q ∧ width q≤U ∧ |q.2.1|≤M := by
        by_contra hn
        exact hh ⟨hfit,hn⟩
      have hbox : q∈box v L U M := ⟨hfit.2.1.2.1 rfl,hW.2.2,hfit.1.2.1,hfit.1.2.2.1,hW.1,hW.2.1⟩
      have H := hgap n ω hgood q ⟨hbox,hfar⟩
      have H' := competition hv hb hm hs s n ω hobs hfit
      linarith
    _ ≤ _ := by
      have hh := (measure_union_le (μ:=P) ({ω | ∃ q : Parameter,globalFit hm true hs (truth v b) s n ω q ∧
        ¬(L≤width q ∧ width q≤U ∧ |q.2.1|≤M)}∪(G n)ᶜ) {ω | ¬∀ i,0<s.obs i ω}).trans
        (add_le_add_left (measure_union_le _ _) _)
      rw [hz,add_zero] at hh
      simpa using hh
end Sample

#print axioms global_consistent
#print axioms local_envelope
#print axioms ratio_strict
#print axioms dens_cont
#print axioms root_cont_interior
#print axioms integral_density
#print axioms identifiable
end Asymptotics.HalfSgedClosedDensity
end
