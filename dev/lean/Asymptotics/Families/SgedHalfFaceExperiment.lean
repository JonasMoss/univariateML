module

public import Asymptotics.Families.GedUniformExperiment
public import Asymptotics.Families.SgedHalfFaceMass
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedHalfFaceExperiment

/-- The surviving right half-GED in centred coordinates. Reflection
gives the left half, so the signed inward coordinate is always positive. -/
noncomputable def peak (v b : ℝ) := (b*Gamma (1+1/v))⁻¹

noncomputable def halfDensity (v b x : ℝ) := peak v b*exp (-(x/b)^v)

noncomputable def halfLaw (v b : ℝ) :=
  (volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (halfDensity v b x))

theorem peak_pos {v b : ℝ} (hv : 0<v) (hb : 0<b) : 0<peak v b :=
  inv_pos.mpr (mul_pos hb (Gamma_pos_of_pos (by positivity)))

theorem halfDensity_nonneg {v b : ℝ} (hv : 0<v) (hb : 0<b) (x : ℝ) :
    0≤halfDensity v b x := mul_nonneg (peak_pos hv hb).le (exp_pos _).le

theorem halfDensity_measurable (v b : ℝ) : Measurable (halfDensity v b) := by
  unfold halfDensity
  fun_prop

theorem half_integral {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x in Ioi (0:ℝ),halfDensity v b x)=1 := by
  unfold halfDensity peak
  rw [integral_const_mul,SgedKernel.right_kernel_integral hv hb,
    inv_mul_cancel₀ (mul_pos hb (Gamma_pos_of_pos (by positivity))).ne']

theorem half_probability {v b : ℝ} (hv : 0<v) (hb : 0<b) : IsProbabilityMeasure (halfLaw v b) := by
  have hi := Integrable.of_integral_ne_zero ((half_integral hv hb).trans_ne one_ne_zero)
  constructor
  rw [halfLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ (halfDensity_nonneg hv hb)),
    half_integral hv hb,ENNReal.ofReal_one]

theorem integral_half {v b : ℝ} (hv : 0<v) (hb : 0<b) (f : ℝ→ℝ) :
    (∫ x,f x ∂halfLaw v b)=∫ x in Ioi (0:ℝ),halfDensity v b x*f x := by
  rw [halfLaw,integral_withDensity_eq_integral_toReal_smul
    (halfDensity_measurable v b).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (halfDensity_nonneg hv hb _),smul_eq_mul]

/-- Loss from observations crossed by a join moving into the surviving
half-line by d/n, when the new opposite side has width a/n. -/
noncomputable def crossCost (v a d : ℝ) (n : ℕ) (x : ℝ) :=
  (max (d-(n:ℝ)*x) 0/a)^v

noncomputable def crossingExponent (v b a d l : ℝ) :=
  peak v b*(∫ u in Ioo (0:ℝ) d,1-exp (-l*((d-u)/a)^v))

theorem crossCost_measurable (v a d : ℝ) (n : ℕ) : Measurable (crossCost v a d n) := by
  unfold crossCost
  fun_prop

theorem halfDensity_tendsto {v b : ℝ} (hv : 0<v) (u : ℝ) :
    Tendsto (fun n : ℕ ↦ halfDensity v b (u/n)) atTop (𝓝 (peak v b)) := by
  have hh : Tendsto (fun n : ℕ ↦ u/(n:ℝ)/b) atTop (𝓝 0) := by
    have h := ((tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul u).div_const b
    simpa [div_eq_mul_inv] using h
  have he := ((continuousAt_rpow_const _ _ (Or.inr hv.le)).tendsto.comp hh).neg
  rw [zero_rpow hv.ne',neg_zero] at he
  simpa [halfDensity,Function.comp_def] using (continuous_exp.continuousAt.tendsto.comp he).const_mul (peak v b)

/-- The one-observation exponent, before taking the iid product. -/
theorem crossing_exponent_limit {v b a d l : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a)
    (hd : 0<d) (hl : 0≤l) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,1-exp (-l*crossCost v a d n x) ∂halfLaw v b))
      atTop (𝓝 (crossingExponent v b a d l)) := by
  let g (n : ℕ) (u : ℝ) := halfDensity v b (u/n)*(1-exp (-l*((d-u)/a)^v))
  have hlim : Tendsto (fun n : ℕ ↦ ∫ u in Ioo (0:ℝ) d,g n u) atTop
      (𝓝 (crossingExponent v b a d l)) := by
    unfold crossingExponent
    rw [← integral_const_mul]
    apply tendsto_integral_filter_of_dominated_convergence (fun _ ↦ peak v b)
    · exact Eventually.of_forall fun n ↦ (show Measurable (g n) by
        unfold g
        exact ((halfDensity_measurable v b).comp (by fun_prop)).mul (by fun_prop)).aestronglyMeasurable
    · exact Eventually.of_forall fun n ↦ by
        filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
        have hp : 0≤peak v b := (peak_pos hv hb).le
        have h1 : 0≤1-exp (-l*((d-u)/a)^v) :=
          sub_nonneg.mpr (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hl)
            (rpow_nonneg (div_nonneg (sub_nonneg.mpr hu.2.le) ha.le) _)))
        have h2 : 1-exp (-l*((d-u)/a)^v)≤1 := by linarith [exp_pos (-l*((d-u)/a)^v)]
        have hD : halfDensity v b (u/n)≤peak v b := by
          unfold halfDensity
          exact mul_le_of_le_one_right hp (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (by positivity [hu.1]) _)))
        rw [Real.norm_of_nonneg (mul_nonneg (halfDensity_nonneg hv hb _) h1)]
        exact (mul_le_mul hD h2 h1 hp).trans_eq (mul_one _)
    · exact integrable_const _
    · filter_upwards [] with u
      exact (halfDensity_tendsto hv u).mul tendsto_const_nhds
  apply hlim.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [integral_half hv hb]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hEq : (fun x : ℝ ↦ halfDensity v b x*(1-exp (-l*crossCost v a d n x))) =
      (Iio (d/n)).indicator (fun x ↦ halfDensity v b x*(1-exp (-l*((d-(n:ℝ)*x)/a)^v))) := by
    funext x
    by_cases hx : x<d/n
    · have hx' : 0<d-(n:ℝ)*x := by
        have h := (lt_div_iff₀ hn').mp hx
        linarith
      simp [crossCost,indicator_of_mem (show x∈Iio (d/n) from hx),max_eq_left hx'.le]
    · have hx' : d-(n:ℝ)*x≤0 := by
        have h := (div_le_iff₀ hn').mp (le_of_not_gt hx)
        linarith
      simp [crossCost,indicator_of_notMem (show x∉Iio (d/n) from hx),max_eq_right hx',zero_rpow hv.ne']
  rw [hEq,integral_indicator measurableSet_Iio,Measure.restrict_restrict measurableSet_Iio]
  have hset : Iio (d/n)∩Ioi (0:ℝ)=Ioo 0 (d/n) := by ext x; simp [and_comm]
  rw [hset]
  let f (u : ℝ) := u/(n:ℝ)
  have him : f '' Ioo (0:ℝ) d=Ioo 0 (d/n) := by
    ext x
    constructor
    · rintro ⟨u,hu,rfl⟩
      exact ⟨div_pos hu.1 hn',div_lt_div_of_pos_right hu.2 hn'⟩
    · intro hx
      refine ⟨(n:ℝ)*x,⟨mul_pos hn' hx.1,?_⟩,?_⟩
      · have hm := (lt_div_iff₀ hn').mp hx.2
        linarith
      · dsimp [f]; field_simp [hn'.ne']
  have hder (u : ℝ) : HasDerivAt f (n:ℝ)⁻¹ u := by
    simpa [f,one_div] using (hasDerivAt_id u).div_const (n:ℝ)
  have hinj : InjOn f (Ioo 0 d) := by
    intro x hx y hy h
    exact (div_left_inj' hn'.ne').mp h
  have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo
    (fun u _ ↦ (hder u).hasDerivWithinAt) hinj
    (fun x ↦ halfDensity v b x*(1-exp (-l*((d-(n:ℝ)*x)/a)^v)))
  rw [him] at h
  simp only [abs_of_pos (inv_pos.mpr hn'),smul_eq_mul,integral_const_mul] at h
  rw [h,← mul_assoc,mul_inv_cancel₀ hn'.ne',one_mul]
  apply setIntegral_congr_fun measurableSet_Ioo
  intro u hu
  have he : (n:ℝ)*f u=u := by dsimp [f]; field_simp [hn'.ne']
  simp [g,he,f]


theorem crossing_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {v b a d l : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a)
    (hd : 0<d) (hl : 0≤l) (sample : IIDSample P (halfLaw v b)) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-l*∑ i : Fin n,
      crossCost v a d n (sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-crossingExponent v b a d l))) := by
  letI := half_probability hv hb
  let A (n : ℕ) := (n:ℝ)*(∫ x,1-exp (-l*crossCost v a d n x) ∂halfLaw v b)
  have h := GedUniformExperiment.binomial_limit (a:=A) (crossing_exponent_limit hv hb ha hd hl)
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-l*crossCost v a d n x)
  have hf : Measurable f := continuous_exp.measurable.comp ((crossCost_measurable v a d n).const_mul (-l))
  have hi (i : Fin n) : AEStronglyMeasurable f (P.map (sample.obs i)) := hf.aestronglyMeasurable
  have hprod := (sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable) (f:=fun _ : Fin n ↦ f) hi
  have he (i : Fin n) : (∫ w,f (sample.obs i w) ∂P)=∫ x,f x ∂halfLaw v b := by
    calc
      _ = ∫ x,f x ∂P.map (sample.obs i) := (integral_map (sample.law i).aemeasurable hf.aestronglyMeasurable).symm
      _ = _ := by rw [(sample.law i).map_eq]
  simp_rw [he] at hprod
  have hp : (∫ x,f x ∂halfLaw v b)=1-A n/(n:ℝ) := by
    have hI : Integrable f (halfLaw v b) := by
      apply (integrable_const (1:ℝ)).mono' hf.aestronglyMeasurable
      apply ae_of_all
      intro x
      rw [Real.norm_of_nonneg (exp_pos _).le]
      exact exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hl)
        (rpow_nonneg (div_nonneg (le_max_right _ _) ha.le) _))
    dsimp [A]
    rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne'),integral_sub (integrable_const _) hI]
    simp
  simp_rw [hp] at hprod
  simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  rw [← hprod]
  congr 1
  funext w
  simp only [f,← exp_sum,Finset.mul_sum]

/-- On the centred surviving half the actual two-piece likelihood
decomposes into a normalization loss, a bulk translation gain, and
the crossing penalty. -/
noncomputable def bulkGain (v b d : ℝ) (n : ℕ) (x : ℝ) :=
  (x/b)^v-(max (x-d/(n:ℝ)) 0/b)^v

noncomputable def halfLogDensity (v b x : ℝ) :=
  -log b-log (Gamma (1+1/v))-(x/b)^v

theorem path_contrast {v b a d : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a)
    {n : ℕ} (hn : 0<n) (x : ℝ) :
    SgedKernel.logDensity x (v,d/(n:ℝ),a/(n:ℝ),b)-halfLogDensity v b x =
      -log (1+a/((n:ℝ)*b))+bulkGain v b d n x-crossCost v a d n x := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hwidth : a/(n:ℝ)+b=b*(1+a/((n:ℝ)*b)) := by field_simp [hn'.ne',hb.ne']; ring
  have hpos : 0<1+a/((n:ℝ)*b) := by positivity
  have he : max (d/(n:ℝ)-x) 0/(a/(n:ℝ))=max (d-(n:ℝ)*x) 0/a := by
    have h := mul_max_of_nonneg (d/(n:ℝ)-x) 0 hn'.le
    rw [mul_zero,show (n:ℝ)*(d/(n:ℝ)-x)=d-(n:ℝ)*x by field_simp [hn'.ne']] at h
    rw [← h]
    field_simp [hn'.ne',ha.ne']
  unfold SgedKernel.logDensity SgedKernel.width SgedKernel.loss halfLogDensity bulkGain crossCost
  change -log (a/(n:ℝ)+b)-log (Gamma (1+1/v))-
    ((max (d/(n:ℝ)-x) 0/(a/(n:ℝ)))^v+(max (x-d/(n:ℝ)) 0/b)^v)-
      (-log b-log (Gamma (1+1/v))-(x/b)^v)=_
  rw [hwidth,log_mul hb.ne' hpos.ne',he]
  ring

theorem reflected_path_contrast {v b a d : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a)
    {n : ℕ} (hn : 0<n) (x : ℝ) :
    SgedKernel.logDensity (-x) (v,-d/(n:ℝ),b,a/(n:ℝ))-halfLogDensity v b x =
      -log (1+a/((n:ℝ)*b))+bulkGain v b d n x-crossCost v a d n x := by
  have he : SgedKernel.logDensity (-x) (v,-d/(n:ℝ),b,a/(n:ℝ))=
      SgedKernel.logDensity x (v,d/(n:ℝ),a/(n:ℝ),b) := by
    unfold SgedKernel.logDensity SgedKernel.width SgedKernel.loss
    simp only [Prod.fst,Prod.snd]
    rw [show -d/(n:ℝ)- -x=x-d/(n:ℝ) by ring,show -x- -d/(n:ℝ)=d/(n:ℝ)-x by ring]
    rw [add_comm b (a/(n:ℝ))]
    ring
  rw [he,path_contrast hv hb ha hn]


theorem half_support {v b : ℝ} : ∀ᵐ x ∂halfLaw v b, 0<x := by
  rw [ae_iff]
  have h : {x : ℝ | ¬0<x}=(Ioi 0)ᶜ := rfl
  rw [h,halfLaw,withDensity_apply _ measurableSet_Ioi.compl]
  rw [Measure.restrict_restrict measurableSet_Ioi.compl,compl_inter_self,Measure.restrict_empty,lintegral_zero_measure]

theorem unit_power_loss_bound {v y : ℝ} (hv : 0<v) (hy : 0≤y) (hy' : y≤1) :
    1-(1-y)^v≤max v 1*y := by
  by_cases h : 1≤v
  · have he := one_add_mul_self_le_rpow_one_add (s:= -y) (by linarith) h
    rw [max_eq_left h]
    rw [← sub_eq_add_neg] at he
    linarith
  · have he : 1-y≤(1-y)^v := by
      calc
        1-y = (1-y)^(1:ℝ) := by rw [rpow_one]
        _ ≤ _ := rpow_le_rpow_of_exponent_ge' (by linarith) (by linarith) hv.le (le_of_not_ge h)
    rw [max_eq_right (le_of_not_ge h)]
    linarith

theorem bulkGain_bound {v b d x : ℝ} (hv : 0<v) (hb : 0<b) (hd : 0≤d) (hx : 0<x)
    {n : ℕ} (hn : 0<n) :
    0≤(n:ℝ)*bulkGain v b d n x ∧
    (n:ℝ)*bulkGain v b d n x≤d/b*max v 1*(x/b)^(v-1) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hx' := div_pos hx hb
  have hpow : (x/b)^v=(x/b)*(x/b)^(v-1) := by
    calc
      _ = (x/b)^(v-1+1) := by rw [show v-1+1=v by ring]
      _ = _ := by rw [rpow_add_one hx'.ne',mul_comm]
  have hnon : 0≤bulkGain v b d n x := by
    unfold bulkGain
    apply sub_nonneg.mpr
    apply rpow_le_rpow (div_nonneg (le_max_right _ _) hb.le) _ hv.le
    exact div_le_div_of_nonneg_right (max_le (sub_le_self _ (div_nonneg hd hn'.le)) hx.le) hb.le
  refine ⟨mul_nonneg hn'.le hnon,?_⟩
  by_cases h : x≤d/(n:ℝ)
  · rw [bulkGain,max_eq_right (sub_nonpos.mpr h),zero_div,zero_rpow hv.ne',sub_zero,hpow]
    have hh : (n:ℝ)*(x/b)≤d/b := by
      have hh := (le_div_iff₀ hn').mp h
      apply (le_div_iff₀ hb).2
      field_simp [hb.ne']
      linarith
    have hmax : 1≤max v 1 := le_max_right _ _
    have hmul := mul_le_mul_of_nonneg_left hmax (div_nonneg hd hb.le)
    rw [← mul_assoc]
    exact mul_le_mul_of_nonneg_right (hh.trans (by simpa using hmul)) (rpow_nonneg hx'.le _)
  · have hxg := lt_of_not_ge h
    let y := d/((n:ℝ)*x)
    have hy : 0≤y := div_nonneg hd (mul_pos hn' hx).le
    have hy' : y≤1 := (div_le_one (mul_pos hn' hx)).2 (by
      have hh := (div_lt_iff₀ hn').mp hxg
      linarith)
    have he := unit_power_loss_bound hv hy hy'
    have harg : (x-d/(n:ℝ))/b=(x/b)*(1-y) := by
      dsimp [y]; field_simp [hn'.ne',hx.ne',hb.ne'] <;> ring
    rw [bulkGain,max_eq_left (sub_nonneg.mpr hxg.le),harg,mul_rpow hx'.le (sub_nonneg.mpr hy'),
      ← mul_one_sub]
    calc
      _ ≤ (n:ℝ)*((x/b)^v*(max v 1*y)) :=
        mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left he (rpow_nonneg hx'.le _)) hn'.le
      _ = _ := by
        rw [hpow]
        dsimp [y]
        field_simp [hn'.ne',hx.ne',hb.ne'] <;> ring

noncomputable def bulkLimit (v b d x : ℝ) := d*(v/b)*(x/b)^(v-1)

theorem bulkGain_tendsto {v b d x : ℝ} (hv : 0<v) (hb : 0<b) (hd : 0<d) (hx : 0<x) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*bulkGain v b d n x) atTop (𝓝 (bulkLimit v b d x)) := by
  let f (t : ℝ) := (x/b)^v-(max (x-t) 0/b)^v
  have harg : HasDerivAt (fun t : ℝ ↦ (x-t)/b) (-1/b) 0 := by
    convert ((hasDerivAt_id (0:ℝ)).const_sub x).div_const b using 1 <;> simp
  have hpow := (hasDerivAt_rpow_const (p:=v) (Or.inl (div_pos hx hb).ne'))
  have hpow' : HasDerivAt (fun y : ℝ ↦ y^v) (v*(x/b)^(v-1)) ((x-(0:ℝ))/b) := by simpa using hpow
  have h := (hpow'.comp 0 harg).const_sub ((x/b)^v)
  have hd' : HasDerivAt f ((v/b)*(x/b)^(v-1)) 0 := by
    have he : f =ᶠ[𝓝 (0:ℝ)] fun t ↦ (x/b)^v-((x-t)/b)^v := by
      filter_upwards [Iio_mem_nhds hx] with t ht
      have ht' : t<x := ht
      simp [f,max_eq_left (sub_nonneg.mpr ht'.le)]
    convert h.congr_of_eventuallyEq he using 1 <;> ring
  let a (n : ℕ) := d/(n:ℝ)
  have ha : Tendsto a atTop (𝓝 0) := by
    simpa [a,div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul d
  have hne : ∀ᶠ n in atTop, a n≠0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact div_ne_zero hd.ne' (Nat.cast_ne_zero.mpr hn.ne')
  have hat : Tendsto a atTop (𝓝[≠] (0:ℝ)) :=
    tendsto_nhdsWithin_iff.mpr ⟨ha,hne.mono (fun n hn ↦ by simpa using hn)⟩
  have hlim := (hd'.tendsto_slope_zero.comp hat).const_mul d
  apply (show Tendsto (fun n : ℕ ↦ d*((a n)⁻¹*(f (0+a n)-f 0))) atTop
    (𝓝 (bulkLimit v b d x)) by simpa [bulkLimit,smul_eq_mul,mul_assoc] using hlim).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [zero_add,show f 0=0 by simp [f,max_eq_left hx.le],sub_zero]
  dsimp [a,f,bulkGain]
  field_simp [hd.ne',Nat.cast_ne_zero.mpr hn.ne']


theorem power_integrable {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    Integrable (fun x ↦ (x/b)^(v-1)) (halfLaw v b) := by
  unfold halfLaw
  rw [integrable_withDensity_iff_integrable_smul'
    (halfDensity_measurable v b).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (halfDensity_nonneg hv hb _),smul_eq_mul]
  have h := SgedSubunit.right_standardized_moment (v:=v) (b:=b) (k:=v-1) hv hb (by linarith)
  have hi := Integrable.of_integral_ne_zero (h.trans_ne (by positivity [Gamma_pos_of_pos (show 0<(v-1+1)/v by
    rw [sub_add_cancel]; positivity)]))
  convert hi.const_mul (peak v b) using 1
  funext x
  unfold halfDensity
  ring

theorem bulkLimit_integrable {v b d : ℝ} (hv : 0<v) (hb : 0<b) :
    Integrable (bulkLimit v b d) (halfLaw v b) := (power_integrable hv hb).const_mul _

theorem bulkLimit_mean {v b d : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,bulkLimit v b d x ∂halfLaw v b)=d*peak v b := by
  rw [integral_half hv hb]
  have he : (fun x ↦ halfDensity v b x*bulkLimit v b d x)=
      fun x ↦ (d*(v/b)*peak v b)*((x/b)^(v-1)*exp (-(x/b)^v)) := by
    funext x
    unfold halfDensity bulkLimit
    ring
  rw [he,integral_const_mul,SgedSubunit.right_standardized_moment hv hb (by linarith),
    sub_add_cancel,div_self hv.ne',Gamma_one]
  field_simp [hv.ne',hb.ne']

theorem bulk_l1 {v b d : ℝ} (hv : 0<v) (hb : 0<b) (hd : 0<d) :
    Tendsto (fun n : ℕ ↦ ∫ x,|(n:ℝ)*bulkGain v b d n x-bulkLimit v b d x| ∂halfLaw v b)
      atTop (𝓝 0) := by
  have h := tendsto_integral_filter_of_dominated_convergence
    (μ:=halfLaw v b) (l:=atTop) (fun x ↦ (d/b*max v 1+d*(v/b))*(x/b)^(v-1))
    (F:=fun (n : ℕ) x ↦ |(n:ℝ)*bulkGain v b d n x-bulkLimit v b d x|)
    (f:=fun _ ↦ (0:ℝ))
    (Eventually.of_forall fun (n : ℕ) ↦ (show Measurable (fun x ↦ |(n:ℝ)*bulkGain v b d n x-bulkLimit v b d x|) by
      unfold bulkGain bulkLimit; fun_prop).aestronglyMeasurable)
    ?_ ((power_integrable hv hb).const_mul _) ?_
  · simpa using h
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    filter_upwards [half_support (v:=v) (b:=b)] with x hx
    have hh := bulkGain_bound hv hb hd.le hx hn
    have hL : 0≤bulkLimit v b d x := by unfold bulkLimit; positivity
    rw [Real.norm_of_nonneg (abs_nonneg _)]
    refine (abs_sub _ _).trans ?_
    rw [abs_of_nonneg hh.1,abs_of_nonneg hL]
    unfold bulkLimit
    nlinarith only [hh.2]
  · filter_upwards [half_support (v:=v) (b:=b)] with x hx
    have hh := ((bulkGain_tendsto hv hb hd hx).sub_const (bulkLimit v b d x)).abs
    simpa using hh


theorem bulk_measurable (v b d : ℝ) (n : ℕ) : Measurable (bulkGain v b d n) := by
  unfold bulkGain
  fun_prop

theorem bulk_sample_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {v b d : ℝ} (hv : 0<v) (hb : 0<b) (hd : 0<d)
    (sample : IIDSample P (halfLaw v b)) :
    TendstoInMeasure P (fun n w ↦ ∑ i : Fin n,bulkGain v b d n (sample.obs i w))
      atTop (fun _ ↦ d*peak v b) := by
  letI := half_probability hv hb
  let f := bulkLimit v b d
  have hf : Measurable f := by unfold f bulkLimit; fun_prop
  have hi := bulkLimit_integrable (d:=d) hv hb
  have hLLN : TendstoInMeasure P (fun n w ↦ empiricalMean sample f n w)
      atTop (fun _ ↦ d*peak v b) := by
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      exact ((Finset.aemeasurable_fun_sum _ (fun i _ ↦ hf.comp_aemeasurable
        (sample.law i).aemeasurable)).const_smul (n:ℝ)⁻¹).aestronglyMeasurable
    · simpa only [f,bulkLimit_mean hv hb] using sample.empiricalMean_tendsto_ae hf hi
  let E (n : ℕ) (w : Ω) := ∑ i : Fin n,bulkGain v b d n (sample.obs i w)-empiricalMean sample f n w
  have hE : TendstoInMeasure P E atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have hL := (bulk_l1 hv hb hd).const_mul ε⁻¹
    simp only [mul_zero] at hL
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hL
      (Eventually.of_forall fun _ ↦ measureReal_nonneg)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    let e (x : ℝ) := |(n:ℝ)*bulkGain v b d n x-f x|
    have he : Measurable e := (((bulk_measurable v b d n).const_mul (n:ℝ)).sub hf).norm
    have hie : Integrable e (halfLaw v b) := by
      apply ((power_integrable hv hb).const_mul (d/b*max v 1+d*(v/b))).mono' he.aestronglyMeasurable
      filter_upwards [half_support (v:=v) (b:=b)] with x hx
      have hh := bulkGain_bound hv hb hd.le hx hn
      have hL : 0≤f x := by dsimp [f,bulkLimit]; positivity
      rw [Real.norm_of_nonneg (abs_nonneg _)]
      refine (abs_sub _ _).trans ?_
      rw [abs_of_nonneg hh.1,abs_of_nonneg hL]
      dsimp [f,bulkLimit]
      nlinarith only [hh.2]
    let T (w : Ω) := (n:ℝ)⁻¹*∑ i : Fin n,e (sample.obs i w)
    have hT : Integrable T P :=
      (integrable_finsetSum _ fun i _ ↦ (sample.law (i:Fin n)).integrable_comp hie).const_mul _
    have hTnon : ∀ᵐ w ∂P, 0≤T w := ae_of_all _ fun w ↦ by dsimp [T,e]; positivity
    have hEbound (w : Ω) : ‖E n w‖≤T w := by
      have heq : E n w=(n:ℝ)⁻¹*∑ i : Fin n,((n:ℝ)*bulkGain v b d n (sample.obs i w)-f (sample.obs i w)) := by
        unfold E empiricalMean
        rw [← Fin.sum_univ_eq_sum_range]
        simp only [smul_eq_mul,Finset.sum_sub_distrib,← Finset.mul_sum]
        field_simp [hn'.ne']
      rw [heq,Real.norm_eq_abs,abs_mul,abs_of_pos (inv_pos.mpr hn')]
      exact mul_le_mul_of_nonneg_left (Finset.abs_sum_le_sum_abs _ _) (inv_nonneg.mpr hn'.le)
    have hMean : (∫ w,T w ∂P)=∫ x,e x ∂halfLaw v b := by
      unfold T
      have hI (i : Fin n) : Integrable (fun w ↦ e (sample.obs i w)) P := (sample.law i).integrable_comp hie
      rw [integral_const_mul,integral_finsetSum _ (fun i _ ↦ hI i)]
      have hM (i : Fin n) : (∫ w,e (sample.obs i w) ∂P)=∫ x,e x ∂halfLaw v b :=
        (sample.law i).integral_comp hie.aestronglyMeasurable
      simp_rw [hM]
      simp [Finset.sum_const,nsmul_eq_mul,hn'.ne']
    have hM := mul_meas_ge_le_integral_of_nonneg hTnon hT ε
    have hsub : {w | ε≤‖E n w‖}⊆{w | ε≤T w} := fun w hw ↦ hw.trans (hEbound w)
    have hh := measureReal_mono (μ:=P) hsub (measure_ne_top _ _)
    rw [hMean] at hM
    have hM' : P.real {w | ε≤T w}≤ε⁻¹*(∫ x,e x ∂halfLaw v b) := by
      rw [← div_eq_inv_mul]
      exact (le_div_iff₀ hε).2 (by simpa [mul_comm] using hM)
    simpa only [sub_zero,e,f] using hh.trans hM'
  rw [tendstoInMeasure_iff_norm] at hE hLLN ⊢
  intro ε hε
  have ha := hE (ε/2) (half_pos hε)
  have hb' := hLLN (ε/2) (half_pos hε)
  have hsum := ha.add hb'
  rw [add_zero] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (show {w | ε≤‖(∑ i : Fin n,bulkGain v b d n (sample.obs i w))-d*peak v b‖}⊆
    {w | ε/2≤‖E n w-0‖}∪{w | ε/2≤‖empiricalMean sample f n w-d*peak v b‖} from ?_)).trans
      (measure_union_le _ _)
  intro w hw
  by_contra hbad
  simp only [mem_union,mem_setOf_eq,not_or,not_le] at hbad
  have he : (∑ i : Fin n,bulkGain v b d n (sample.obs i w))-d*peak v b =
      (E n w-0)+(empiricalMean sample f n w-d*peak v b) := by dsimp [E]; ring
  change ε≤‖(∑ i : Fin n,bulkGain v b d n (sample.obs i w))-d*peak v b‖ at hw
  rw [he] at hw
  linarith [hw.trans (norm_add_le _ _)]


theorem normalization_limit (a b : ℝ) :
    Tendsto (fun n : ℕ ↦ -(n:ℝ)*log (1+a/((n:ℝ)*b))) atTop (𝓝 (-a/b)) := by
  let c := a/b
  let t (n : ℕ) := c/(n:ℝ)
  have ht : Tendsto t atTop (𝓝 0) := by
    simpa [t,div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul c
  have hc := (Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto.comp ht
  rw [Binet.logQuot_zero] at hc
  apply (show Tendsto (fun n ↦ -c*Binet.logQuot (t n)) atTop (𝓝 (-a/b)) by
    simpa [c,neg_div] using hc.const_mul (-c)).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have he : (n:ℝ)*t n=c := by dsimp [t]; field_simp [hn'.ne']
  have hlog : log (1+t n)=t n*Binet.logQuot (t n) := by
    by_cases hz : t n=0
    · simp [hz]
    · rw [Binet.logQuot_formula hz]
      field_simp [hz]
  have ht' : a/((n:ℝ)*b)=t n := by dsimp [t,c]; simp [div_eq_mul_inv,mul_inv,mul_assoc,mul_comm,mul_left_comm]
  rw [ht',hlog,← mul_assoc]
  have hh : -(n:ℝ)*t n= -c := by linarith [he]
  rw [hh]

/-- The full likelihood along the specified moving-join/collapsing-width
path, after adding back the crossing penalty, converges to the drift.
Together with crossing_laplace this identifies the local non-Gaussian
experiment at fixed surviving width and shape. -/
theorem path_drift {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {v b a d : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a)
    (hd : 0<d) (sample : IIDSample P (halfLaw v b)) :
    TendstoInMeasure P (fun n w ↦
      (∑ i : Fin n,(SgedKernel.logDensity (sample.obs i w) (v,d/(n:ℝ),a/(n:ℝ),b)-
        halfLogDensity v b (sample.obs i w)))+
      ∑ i : Fin n,crossCost v a d n (sample.obs i w))
      atTop (fun _ ↦ d*peak v b-a/b) := by
  have h := bulk_sample_limit hv hb hd sample
  rw [tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  have ht := (normalization_limit a b).sub_const (-a/b)
  rw [sub_self] at ht
  have ht' := ht.norm.eventually (Iio_mem_nhds (show ‖(0:ℝ)‖<ε/2 by simp; positivity))
  have hlim := h (ε/2) (half_pos hε)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ),ht'] with n hn htn
  apply measure_mono
  intro w hw
  change ε≤‖(∑ i : Fin n,(SgedKernel.logDensity (sample.obs i w) (v,d/(n:ℝ),a/(n:ℝ),b)-
        halfLogDensity v b (sample.obs i w)))+
      (∑ i : Fin n,crossCost v a d n (sample.obs i w))-(d*peak v b-a/b)‖ at hw
  simp_rw [path_contrast hv hb ha hn] at hw
  rw [Finset.sum_sub_distrib,sub_add_cancel,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hw
  have he : (n:ℝ)*(-log (1+a/((n:ℝ)*b)))+
      (∑ i : Fin n,bulkGain v b d n (sample.obs i w))-(d*peak v b-a/b) =
      (-(n:ℝ)*log (1+a/((n:ℝ)*b))-(-a/b))+
      ((∑ i : Fin n,bulkGain v b d n (sample.obs i w))-d*peak v b) := by ring
  rw [he] at hw
  change ε/2≤‖(∑ i : Fin n,bulkGain v b d n (sample.obs i w))-d*peak v b‖
  have hh := norm_add_le (-(n:ℝ)*log (1+a/((n:ℝ)*b))-(-a/b))
    ((∑ i : Fin n,bulkGain v b d n (sample.obs i w))-d*peak v b)
  linarith [hw.trans hh]

end Asymptotics.SgedHalfFaceExperiment
