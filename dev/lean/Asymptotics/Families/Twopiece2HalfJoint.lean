module
public import Asymptotics.Families.SgedHalfFaceExperiment
public import Asymptotics.Families.SkewNormalInteriorMoments
public import Asymptotics.Families.TwoPieceStudentBase
public import Asymptotics.Families.SkewStudentNormalCDF
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2HalfJoint

/-- A joint test of the same rescaled sample points at finitely many
positive widths and displaced joins. -/
noncomputable def cost {k : ℕ} (v : ℝ) (a d l : Fin k → ℝ) (u : ℝ) :=
  ∑ j, l j * (max (d j-u) 0/a j)^v

theorem cost_measurable {k : ℕ} (v : ℝ) (a d l : Fin k → ℝ) :
    Measurable (cost v a d l) := by
  unfold cost
  exact Finset.measurable_sum _ (fun j _ ↦ by fun_prop)

theorem cost_nonneg {k : ℕ} {v : ℝ} {a d l : Fin k → ℝ} (ha : ∀ j, 0<a j)
    (hl : ∀ j, 0≤l j) (u : ℝ) : 0≤cost v a d l u :=
  Finset.sum_nonneg (fun j _ ↦ mul_nonneg (hl j)
    (rpow_nonneg (div_nonneg (le_max_right _ _) (ha j).le) _))

theorem cost_zero {k : ℕ} {v D : ℝ} {a d l : Fin k → ℝ} (hv : 0<v)
    (hd : ∀ j, d j≤D) {u : ℝ} (hu : D≤u) : cost v a d l u=0 := by
  unfold cost
  apply Finset.sum_eq_zero
  intro j hj
  rw [max_eq_right (sub_nonpos.mpr ((hd j).trans hu)),zero_div,zero_rpow hv.ne',mul_zero]

/-- The joint transform is valid for any positive half-line density which
is bounded and continuous at its endpoint; no special tail formula is
needed for this compactly supported crossing penalty. -/
theorem compact_test_transform {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : ℝ→ℝ} {c : ℝ}
    (hp : Measurable p) (hnon : ∀ x, 0≤p x) (hc : 0≤c)
    (hbound : ∀ x>0, p x≤c) (hlim : ContinuousAt p 0) (hzero : p 0=c)
    (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (sample : IIDSample P ν) {D : ℝ} {F : ℝ → ℝ}
    (hF : Measurable F) (hFnon : ∀ u, 0≤F u) (hFzero : ∀ u, D≤u → F u=0) :
    Tendsto (fun n : ℕ ↦ ∫ w, exp (-∑ i : Fin n,F ((n:ℝ)*sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(c*(∫ u in Ioo (0:ℝ) D,1-exp (-F u)))))) := by
  let A (n : ℕ) := (n:ℝ)*(∫ x,1-exp (-F ((n:ℝ)*x)) ∂ν)
  let g (n : ℕ) (u : ℝ) := p (u/n)*(1-exp (-F u))
  have hI : Tendsto (fun n : ℕ ↦ ∫ u in Ioo (0:ℝ) D,g n u) atTop
      (𝓝 (c*(∫ u in Ioo (0:ℝ) D,1-exp (-F u)))) := by
    rw [← integral_const_mul]
    apply tendsto_integral_filter_of_dominated_convergence (fun _ ↦ c)
    · exact Eventually.of_forall fun n ↦
        ((hp.comp (by fun_prop)).mul (measurable_const.sub
          (Real.measurable_exp.comp hF.neg))).aestronglyMeasurable
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
      have h1 : 0≤1-exp (-F u) :=
        sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr (hFnon u)))
      have h2 : 1-exp (-F u)≤1 := by linarith [exp_pos (-F u)]
      rw [show g n u=p (u/n)*(1-exp (-F u)) from rfl,
        Real.norm_of_nonneg (mul_nonneg (hnon _) h1)]
      exact (mul_le_mul (hbound _ (div_pos hu.1 (Nat.cast_pos.mpr hn))) h2 h1 hc).trans_eq (mul_one _)
    · exact integrable_const _
    · filter_upwards [] with u
      have hu : Tendsto (fun n : ℕ ↦ u/(n:ℝ)) atTop (𝓝 0) := by
        simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp
          (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul u
      simpa [g,Function.comp_def,hzero] using (hlim.tendsto.comp hu).mul
        (tendsto_const_nhds (x:=1-exp (-F u)))
  have hA : Tendsto A atTop (𝓝 (c*(∫ u in Ioo (0:ℝ) D,1-exp (-F u)))) := by
    apply hI.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    dsimp [A]
    rw [hν,integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp_rw [ENNReal.toReal_ofReal (hnon _),smul_eq_mul]
    have he : (fun x : ℝ ↦ p x*(1-exp (-F ((n:ℝ)*x)))) =
        (Iio (D/n)).indicator (fun x ↦ p x*(1-exp (-F ((n:ℝ)*x)))) := by
      funext x
      by_cases hx : x<D/n
      · rw [indicator_of_mem hx]
      · rw [indicator_of_notMem hx,hFzero _ (by
          have h := (div_le_iff₀ hn').mp (le_of_not_gt hx)
          linarith)]
        simp
    rw [he,integral_indicator measurableSet_Iio,Measure.restrict_restrict measurableSet_Iio]
    rw [show Iio (D/n)∩Ioi (0:ℝ)=Ioo 0 (D/n) by ext x; simp [and_comm]]
    let f (u : ℝ) := u/(n:ℝ)
    have him : f '' Ioo (0:ℝ) D=Ioo 0 (D/n) := by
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
    have hinj : InjOn f (Ioo 0 D) := by
      intro u hx y hy h
      exact (div_left_inj₀ hn'.ne').mp h
    have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo
      (fun u _ ↦ (hder u).hasDerivWithinAt) hinj
      (fun x ↦ p x*(1-exp (-F ((n:ℝ)*x))))
    rw [him] at h
    simp only [abs_of_pos (inv_pos.mpr hn'),smul_eq_mul,integral_const_mul] at h
    rw [h,← mul_assoc,mul_inv_cancel₀ hn'.ne',one_mul]
    apply setIntegral_congr_fun measurableSet_Ioo
    intro u hu
    have he : (n:ℝ)*f u=u := by dsimp [f]; field_simp [hn'.ne']
    simp [g,he,f]
  apply (GedUniformExperiment.binomial_limit hA).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-F ((n:ℝ)*x))
  have hf : Measurable f := Real.measurable_exp.comp (hF.comp (by fun_prop)).neg
  have hi : Integrable f ν := by
    apply (integrable_const (1:ℝ)).mono' hf.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      change ‖exp (-F ((n:ℝ)*x))‖≤1
      rw [Real.norm_of_nonneg (exp_pos _).le]
      exact exp_le_one_iff.mpr (neg_nonpos.mpr (hFnon _))
  have hprod := (sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable) (f:=fun _ : Fin n ↦ f)
    (fun _ ↦ hf.aestronglyMeasurable)
  have he (i : Fin n) : (∫ w,f (sample.obs i w) ∂P)=∫ x,f x ∂ν := by
    calc
      _ = ∫ x,f x ∂P.map (sample.obs i) := (integral_map (sample.law i).aemeasurable hf.aestronglyMeasurable).symm
      _ = _ := by rw [(sample.law i).map_eq]
  simp_rw [he] at hprod
  have hEq : (∫ x,f x ∂ν)=1-A n/n := by
    dsimp [A]
    rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne'),integral_sub (integrable_const _) hi]
    simp [f]
  simp_rw [hEq] at hprod
  simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  rw [← hprod]
  congr 1
  funext w
  simp only [f,← exp_sum,Finset.sum_neg_distrib]

theorem integrable_test_transform {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : ℝ→ℝ} {c : ℝ}
    (hp : Measurable p) (hnon : ∀ x, 0≤p x) (hc : 0≤c)
    (hbound : ∀ x>0, p x≤c) (hlim : ContinuousAt p 0) (hzero : p 0=c)
    (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (sample : IIDSample P ν) {F : ℝ → ℝ}
    (hF : Measurable F) (hFnon : ∀ u, 0≤F u) (hFI : IntegrableOn (fun u ↦ 1-exp (-F u)) (Ioi 0)) :
    Tendsto (fun n : ℕ ↦ ∫ w, exp (-∑ i : Fin n,F ((n:ℝ)*sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(c*(∫ u in Ioi (0:ℝ),1-exp (-F u)))))) := by
  let A (n : ℕ) := (n:ℝ)*(∫ x,1-exp (-F ((n:ℝ)*x)) ∂ν)
  let g (n : ℕ) (u : ℝ) := p (u/n)*(1-exp (-F u))
  have hI : Tendsto (fun n : ℕ ↦ ∫ u in Ioi (0:ℝ),g n u) atTop
      (𝓝 (c*(∫ u in Ioi (0:ℝ),1-exp (-F u)))) := by
    rw [← integral_const_mul]
    apply tendsto_integral_filter_of_dominated_convergence (fun u ↦ c*(1-exp (-F u)))
    · exact Eventually.of_forall fun n ↦
        ((hp.comp (by fun_prop)).mul (measurable_const.sub
          (Real.measurable_exp.comp hF.neg))).aestronglyMeasurable
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
      have h1 : 0≤1-exp (-F u) :=
        sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr (hFnon u)))
      rw [show g n u=p (u/n)*(1-exp (-F u)) from rfl,
        Real.norm_of_nonneg (mul_nonneg (hnon _) h1)]
      exact mul_le_mul_of_nonneg_right (hbound _ (div_pos hu (Nat.cast_pos.mpr hn))) h1
    · exact hFI.const_mul c
    · filter_upwards [] with u
      have hu : Tendsto (fun n : ℕ ↦ u/(n:ℝ)) atTop (𝓝 0) := by
        simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp
          (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul u
      simpa [g,Function.comp_def,hzero] using (hlim.tendsto.comp hu).mul
        (tendsto_const_nhds (x:=1-exp (-F u)))
  have hA : Tendsto A atTop (𝓝 (c*(∫ u in Ioi (0:ℝ),1-exp (-F u)))) := by
    apply hI.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    dsimp [A]
    rw [hν,integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp_rw [ENNReal.toReal_ofReal (hnon _),smul_eq_mul]
    let f (u : ℝ) := u/(n:ℝ)
    have him : f '' Ioi (0:ℝ)=Ioi 0 := by
      ext x
      constructor
      · rintro ⟨u,hu,rfl⟩
        exact div_pos hu hn'
      · intro hx
        refine ⟨(n:ℝ)*x,mul_pos hn' hx,?_⟩
        dsimp [f]; field_simp [hn'.ne']
    have hder (u : ℝ) : HasDerivAt f (n:ℝ)⁻¹ u := by
      simpa [f,one_div] using (hasDerivAt_id u).div_const (n:ℝ)
    have hinj : InjOn f (Ioi 0) := by
      intro u hx y hy h
      exact (div_left_inj₀ hn'.ne').mp h
    have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioi
      (fun u _ ↦ (hder u).hasDerivWithinAt) hinj
      (fun x ↦ p x*(1-exp (-F ((n:ℝ)*x))))
    rw [him] at h
    simp only [abs_of_pos (inv_pos.mpr hn'),smul_eq_mul,integral_const_mul] at h
    rw [h,← mul_assoc,mul_inv_cancel₀ hn'.ne',one_mul]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro u hu
    have he : (n:ℝ)*f u=u := by dsimp [f]; field_simp [hn'.ne']
    simp [g,he,f]
  apply (GedUniformExperiment.binomial_limit hA).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-F ((n:ℝ)*x))
  have hf : Measurable f := Real.measurable_exp.comp (hF.comp (by fun_prop)).neg
  have hi : Integrable f ν := by
    apply (integrable_const (1:ℝ)).mono' hf.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      change ‖exp (-F ((n:ℝ)*x))‖≤1
      rw [Real.norm_of_nonneg (exp_pos _).le]
      exact exp_le_one_iff.mpr (neg_nonpos.mpr (hFnon _))
  have hprod := (sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable) (f:=fun _ : Fin n ↦ f)
    (fun _ ↦ hf.aestronglyMeasurable)
  have he (i : Fin n) : (∫ w,f (sample.obs i w) ∂P)=∫ x,f x ∂ν := by
    calc
      _ = ∫ x,f x ∂P.map (sample.obs i) := (integral_map (sample.law i).aemeasurable hf.aestronglyMeasurable).symm
      _ = _ := by rw [(sample.law i).map_eq]
  simp_rw [he] at hprod
  have hEq : (∫ x,f x ∂ν)=1-A n/n := by
    dsimp [A]
    rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne'),integral_sub (integrable_const _) hi]
    simp [f]
  simp_rw [hEq] at hprod
  simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  rw [← hprod]
  congr 1
  funext w
  simp only [f,← exp_sum,Finset.sum_neg_distrib]

theorem joint_transform {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : ℝ→ℝ} {c : ℝ}
    (hp : Measurable p) (hnon : ∀ x, 0≤p x) (hc : 0≤c)
    (hbound : ∀ x>0, p x≤c) (hlim : ContinuousAt p 0) (hzero : p 0=c)
    (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (sample : IIDSample P ν) {k : ℕ} {v D : ℝ} {a d l : Fin k → ℝ}
    (hv : 0<v) (_hD : 0<D) (ha : ∀ j, 0<a j) (hd : ∀ j, d j≤D) (hl : ∀ j, 0≤l j) :
    Tendsto (fun n : ℕ ↦ ∫ w, exp (-∑ i : Fin n,cost v a d l ((n:ℝ)*sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(c*(∫ u in Ioo (0:ℝ) D,1-exp (-cost v a d l u)))))) := by
  exact compact_test_transform hp hnon hc hbound hlim hzero ν hν sample
    (cost_measurable v a d l) (cost_nonneg ha hl) (fun u hu ↦ cost_zero hv hd hu)


open UnivariateML.SkewLSGaussian
open Singular.SkewNormal (phi_continuous)

theorem gaussian_selection_defect {a : ℝ} (ha : 0<a) (d : ℝ) :
    IntegrableOn (fun u : ℝ ↦ 1-Φ ((u-d)/a)) (Ioi 0) := by
  let D := max 1 (d+a)
  have hD : 0<D := zero_lt_one.trans_le (le_max_left _ _)
  let f (u : ℝ) := 1-Φ ((u-d)/a)
  have hf : Continuous f := continuous_const.sub (cdf_continuous.comp (by fun_prop))
  have hn (u : ℝ) : 0≤f u := sub_nonneg.mpr (cdf_lt_one _).le
  have hleft : IntegrableOn f (Ioc 0 D) := (hf.integrableOn_Icc.mono_set Ioc_subset_Icc_self)
  have hphi : Integrable (fun u : ℝ ↦ φ ((u-d)/a)) := by
    have h := phi_integrable.comp_div ha.ne'
    exact h.comp_sub_right d
  have hright : IntegrableOn f (Ioi D) := by
    apply hphi.integrableOn.mono' hf.aestronglyMeasurable
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
    have hu' : 1≤(u-d)/a := (le_div_iff₀ ha).2 (by
      have hh := (le_max_right 1 (d+a)).trans hu.le
      linarith)
    have h := phi_add_mul_cdf_pos (-((u-d)/a))
    rw [phi_formula,neg_sq,← phi_formula] at h
    rw [Real.norm_of_nonneg (hn u)]
    unfold f
    rw [← cdf_reflect]
    have hh := mul_le_mul_of_nonneg_right hu' (cdf_pos (-((u-d)/a))).le
    nlinarith
  have hset : Ioc (0:ℝ) D ∪ Ioi D=Ioi 0 := by
    ext x
    simp only [mem_union,mem_Ioc,mem_Ioi]
    constructor
    · rintro (h|h)
      · exact h.1
      · exact hD.trans h
    · intro h
      by_cases hx : x≤D
      · exact Or.inl ⟨h,hx⟩
      · exact Or.inr (lt_of_not_ge hx)
  rw [← hset]
  exact hleft.union hright

/-- The smoothed-selection half-normal edge, with physical transition
width a/n and join displacement d/n. Unlike a hard crossing cost, its
integrable defect extends over the entire positive half-line. -/
theorem normal_selection_transform {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : ℝ→ℝ} {c : ℝ}
    (hp : Measurable p) (hnon : ∀ x, 0≤p x) (hc : 0≤c)
    (hbound : ∀ x>0, p x≤c) (hlim : ContinuousAt p 0) (hzero : p 0=c)
    (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (sample : IIDSample P ν) {a : ℝ} (ha : 0<a) (d : ℝ) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (∑ i : Fin n,log (Φ (((n:ℝ)*sample.obs i w-d)/a))) ∂P)
      atTop (𝓝 (exp (-(c*(∫ u in Ioi (0:ℝ),1-Φ ((u-d)/a)))))) := by
  let F (u : ℝ) := -log (Φ ((u-d)/a))
  have hF : Measurable F := (Real.measurable_log.comp (cdf_continuous.measurable.comp (by fun_prop))).neg
  have hFn (u : ℝ) : 0≤F u :=
    neg_nonneg.mpr (log_nonpos (cdf_pos _).le (cdf_lt_one _).le)
  have hFe (u : ℝ) : exp (-F u)=Φ ((u-d)/a) := by
    simp [F,exp_log (cdf_pos _)]
  have hFi : IntegrableOn (fun u ↦ 1-exp (-F u)) (Ioi 0) := by
    simpa only [hFe] using gaussian_selection_defect ha d
  have h := integrable_test_transform hp hnon hc hbound hlim hzero ν hν sample hF hFn hFi
  simp_rw [hFe] at h
  simpa only [F,Finset.sum_neg_distrib,neg_neg] using h


/-- Ordinary-scale half-t, with t=0 interpreted as the half-normal. -/
noncomputable def halfStudentDensity (t b x : ℝ) :=
  (2/b)*TwoPieceStudentRegular.kernel t (x/b)

noncomputable def halfStudentLaw (t b : ℝ) :=
  (volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (halfStudentDensity t b x))

theorem halfStudentDensity_eq {t b : ℝ} (ht : t∈Icc (0:ℝ) 1) (x : ℝ) :
    halfStudentDensity t b x=(2/b)*SkewStudentNormalCDF.kernelExt t (x/b) := by
  unfold halfStudentDensity TwoPieceStudentRegular.kernel StudentCommon.density
  let q : StudentCommon.V := WithLp.toLp 2 ![0,0,t]
  have hq : q∈Face.StudentT.domain := ht
  change (2/b)*exp (Face.StudentT.logDensity (x/b) q)=_
  rw [← Face.StudentT.logDensityExt_eq _ hq]
  simp [Face.StudentT.logDensityExt,SkewStudentNormalCDF.kernelExt,q]

theorem halfStudentDensity_cont {t b : ℝ} (ht : t∈Icc (0:ℝ) 1) :
    Continuous (halfStudentDensity t b) := by
  have hc : Continuous (fun x : ℝ ↦ SkewStudentNormalCDF.kernelExt t (x/b)) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    have hmem (y : ℝ) : (t,y/b)∈SkewStudentNormalCDF.kernelDomain := by
      exact ⟨by linarith [ht.1],by nlinarith [mul_nonneg ht.1 (sq_nonneg (y/b))]⟩
    exact ((SkewStudentNormalCDF.kernel_continuousOn.continuousAt
      (SkewStudentNormalCDF.kernelDomain_open.mem_nhds (hmem x))).comp
      (f:=fun y : ℝ ↦ (t,y/b)) (by fun_prop))
  rw [show halfStudentDensity t b = (fun x ↦ (2/b)*SkewStudentNormalCDF.kernelExt t (x/b)) from funext (halfStudentDensity_eq ht)]
  exact hc.const_mul (2/b)

theorem halfStudentDensity_nonneg {t b : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b) (x : ℝ) :
    0≤halfStudentDensity t b x := by
  rw [halfStudentDensity_eq ht]
  exact mul_nonneg (by positivity) (exp_pos _).le

theorem halfStudent_probability {t b : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b) :
    IsProbabilityMeasure (halfStudentLaw t b) := by
  have hI : (∫ x in Ioi (0:ℝ),halfStudentDensity t b x)=1 := by
    unfold halfStudentDensity
    rw [integral_const_mul]
    simp_rw [div_eq_mul_inv _ b]
    rw [integral_comp_mul_right_Ioi (TwoPieceStudentRegular.kernel t) 0 (inv_pos.mpr hb),
      zero_mul,inv_inv,smul_eq_mul,TwoPieceStudentRegular.kernel_half ht.1]
    field_simp [hb.ne']
  have hi := Integrable.of_integral_ne_zero (hI.trans_ne one_ne_zero)
  constructor
  rw [halfStudentLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ (halfStudentDensity_nonneg ht hb)),hI,
    ENNReal.ofReal_one]

theorem halfStudentDensity_peak {t b : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b) (x : ℝ) :
    halfStudentDensity t b x≤halfStudentDensity t b 0 := by
  simp_rw [halfStudentDensity_eq ht]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  unfold SkewStudentNormalCDF.kernelExt
  apply exp_le_exp.mpr
  have hq : 0≤Binet.logQuot (t*(x/b)^2) := by
    by_cases hz : t*(x/b)^2=0
    · rw [hz,Binet.logQuot_zero]; norm_num
    · rw [Binet.logQuot_formula hz]
      have hh : 0≤t*(x/b)^2 := mul_nonneg ht.1 (sq_nonneg _)
      exact div_nonneg (log_nonneg (by linarith)) hh
  simp only [zero_div,zero_pow (by norm_num : (2:ℕ)≠0),mul_zero,zero_mul,zero_div,sub_zero]
  nlinarith [mul_nonneg (mul_nonneg (show 0≤1+t by linarith [ht.1]) (sq_nonneg (x/b))) hq]

/-- Actual half-normal selection layer, without abstract density
hypotheses. The scale b is the surviving ordinary Gaussian scale. -/
theorem half_normal_selection {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {b a : ℝ} (hb : 0<b) (ha : 0<a) (d : ℝ)
    (sample : IIDSample P (halfStudentLaw 0 b)) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (∑ i : Fin n,log (Φ (((n:ℝ)*sample.obs i w-d)/a))) ∂P)
      atTop (𝓝 (exp (-(halfStudentDensity 0 b 0*(∫ u in Ioi (0:ℝ),1-Φ ((u-d)/a)))))) := by
  have ht : (0:ℝ)∈Icc 0 1 := by norm_num
  let _ : IsProbabilityMeasure (halfStudentLaw 0 b) := halfStudent_probability ht hb
  exact normal_selection_transform (halfStudentDensity_cont ht).measurable
    (halfStudentDensity_nonneg ht hb) (halfStudentDensity_nonneg ht hb 0)
    (fun x _ ↦ halfStudentDensity_peak ht hb x) (halfStudentDensity_cont ht).continuousAt
    rfl (halfStudentLaw 0 b) rfl sample ha d


/-- Joint crossing contrast of the half-GED, at a finite grid of
scaled join displacements and vanishing widths. -/
theorem ged_crossing_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {v b D : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D)
    (sample : IIDSample P (SgedHalfFaceExperiment.halfLaw v b))
    {k : ℕ} {a d l : Fin k → ℝ} (ha : ∀ j, 0<a j) (hd : ∀ j, d j≤D) (hl : ∀ j, 0≤l j) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,cost v a d l ((n:ℝ)*sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(SgedHalfFaceExperiment.peak v b*(∫ u in Ioo (0:ℝ) D,
        1-exp (-cost v a d l u)))))) := by
  open SgedHalfFaceExperiment in
  let _ : IsProbabilityMeasure (halfLaw v b) := half_probability hv hb
  have hcont : Continuous (halfDensity v b) := by
    unfold halfDensity
    exact continuous_const.mul (((Real.continuous_rpow_const hv.le).comp
      (continuous_id.div_const b)).neg.rexp)
  open SgedHalfFaceExperiment in
  apply joint_transform (halfDensity_measurable v b) (halfDensity_nonneg hv hb)
    (peak_pos hv hb).le _ hcont.continuousAt _ (halfLaw v b) rfl sample hv hD ha hd hl
  · intro x hx
    unfold SgedHalfFaceExperiment.halfDensity
    exact mul_le_of_le_one_right (SgedHalfFaceExperiment.peak_pos hv hb).le
      (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (div_nonneg hx.le hb.le) _)))
  · simp [SgedHalfFaceExperiment.halfDensity,zero_rpow hv.ne']

/-- The Student crossing penalty in the inverse-df chart, extended
at the normal face by its quadratic limit. -/
noncomputable def studentLoss (t z : ℝ) :=
  if t=0 then z^2/2 else (1+t)/(2*t)*log (1+t*z^2)

noncomputable def studentCost {k : ℕ} (t : ℝ) (a d l : Fin k → ℝ) (u : ℝ) :=
  ∑ j, l j * studentLoss t (max (d j-u) 0/a j)

theorem studentLoss_nonneg {t : ℝ} (ht : 0≤t) (z : ℝ) : 0≤studentLoss t z := by
  unfold studentLoss
  split
  · positivity
  · exact mul_nonneg (by positivity) (log_nonneg (by nlinarith [mul_nonneg ht (sq_nonneg z)]))

theorem studentLoss_zero (t : ℝ) : studentLoss t 0=0 := by
  simp [studentLoss]

/-- The finite-df and normal two-piece crossing kernels share the
same marked point-process transform, with the actual Student penalty. -/
theorem student_crossing_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {t b D : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b)
    (sample : IIDSample P (halfStudentLaw t b))
    {k : ℕ} {a d l : Fin k → ℝ} (hd : ∀ j, d j≤D) (hl : ∀ j, 0≤l j) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,studentCost t a d l ((n:ℝ)*sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(halfStudentDensity t b 0*(∫ u in Ioo (0:ℝ) D,
        1-exp (-studentCost t a d l u)))))) := by
  let _ : IsProbabilityMeasure (halfStudentLaw t b) := halfStudent_probability ht hb
  apply compact_test_transform (halfStudentDensity_cont ht).measurable
    (halfStudentDensity_nonneg ht hb) (halfStudentDensity_nonneg ht hb 0)
    (fun x _ ↦ halfStudentDensity_peak ht hb x) (halfStudentDensity_cont ht).continuousAt
    rfl (halfStudentLaw t b) rfl sample
  · unfold studentCost
    apply Finset.measurable_sum
    intro j hj
    by_cases h : t=0 <;> simp only [studentLoss,h,ite_true,ite_false] <;> fun_prop
  · intro u
    exact Finset.sum_nonneg fun j _ ↦ mul_nonneg (hl j) (studentLoss_nonneg ht.1 _)
  · intro u hu
    unfold studentCost
    apply Finset.sum_eq_zero
    intro j hj
    rw [max_eq_right (sub_nonpos.mpr ((hd j).trans hu)),zero_div,studentLoss_zero,mul_zero]

end Asymptotics.Twopiece2HalfJoint
