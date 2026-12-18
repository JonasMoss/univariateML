module

public import Asymptotics.Endpoint.Triang
public import Asymptotics.Endpoint.TriangBounds
public import Asymptotics.Endpoint.TriangCharacteristic
import all Asymptotics.Endpoint.TriangCharacteristic
public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

/-- The CDF coefficient is half the density slope. -/
theorem zero_left_edge {w t : ℝ} (ht : 0 < t) (hw : t < w) :
    Edge.EdgeLaw (law (0,w,t)) (1/(w*t)) 2 := by
  have hw0 : 0 < w := ht.trans hw
  refine ⟨by norm_num, by positivity, ?_, ?_⟩
  · filter_upwards [law_support (p := (0,w,t)) ht hw] with d hd
    exact hd.1
  · apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ)),
      mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds ht)] with d hd hdt
    have h := cdf_eq_formula (p := (0,w,t)) ht hw hd.le (hdt.trans hw).le
    rw [h]
    unfold cdfFormula
    simp only [sub_zero, ite_eq_left hdt.le, Real.rpow_two]
    field_simp [ne_of_gt hd]

theorem zero_left_density {w t : ℝ} (ht : 0 < t) (hw : t < w) :
    Edge.EdgeDensity (law (0,w,t)) (1/(w*t)) 2 (density (0,w,t)) := by
  refine ⟨density_measurable _, fun x ↦ (density_bounds (p := (0,w,t)) ⟨ht.trans hw,ht.le,hw.le⟩ x).1,
    ⟨t,ht,?_⟩,?_⟩
  · rw [law,restrict_withDensity measurableSet_Ioc]
  · apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ)),
      mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds ht)] with d hd hdt
    rw [density_left (p := (0,w,t)) ht hw hd.le hdt.le]
    unfold leftSlope
    simp only [sub_zero,show (2:ℝ)-1=1 by norm_num,Real.rpow_one]
    field_simp [ne_of_gt hd,ne_of_gt ht,ne_of_gt (ht.trans hw)]

theorem density_translate (a b c x : ℝ) :
    density (0,b-a,c-a) (x-a) = density (a,b,c) x := by
  unfold density
  simp only [sub_zero]
  have h1 : x-a < 0 ↔ x < a := by constructor <;> intro h <;> linarith
  have h2 : b-a < x-a ↔ b < x := by constructor <;> intro h <;> linarith
  have h3 : x-a = c-a ↔ x=c := by constructor <;> intro h <;> linarith
  have h4 : x-a < c-a ↔ x<c := by constructor <;> intro h <;> linarith
  simp only [h1,h2,h3,h4]
  have h5 : b-a-(x-a)=b-x := by ring
  have h6 : b-a-(c-a)=b-c := by ring
  rw [h5,h6]

theorem density_reflect (a b c x : ℝ) :
    density (0,b-a,b-c) (b-x) = density (a,b,c) x := by
  unfold density
  simp only [sub_zero]
  have h1 : b-x < 0 ↔ b < x := by constructor <;> intro h <;> linarith
  have h2 : b-a < b-x ↔ x < a := by constructor <;> intro h <;> linarith
  have h3 : b-x = b-c ↔ x=c := by constructor <;> intro h <;> linarith
  have h4 : b-x < b-c ↔ c<x := by constructor <;> intro h <;> linarith
  simp only [h1,h2,or_comm,h3,h4]
  have h5 : b-a-(b-x)=x-a := by ring
  have h6 : b-a-(b-c)=c-a := by ring
  rw [h5,h6]
  split
  · rfl
  split
  · rfl
  rename_i h hc
  rcases lt_or_gt_of_ne hc with hlt | hgt
  · simp [hlt,not_lt.mpr hlt.le]
  · simp [hgt,not_lt.mpr hgt.le]

private theorem map_law_of_preserving {p q : Param} {f : ℝ → ℝ}
    (hf : MeasurePreserving f volume volume) (he : ∀ x, density q (f x) = density p x) :
    (law p).map f = law q := by
  ext A hA
  rw [Measure.map_apply hf.measurable hA,law,law,withDensity_apply _ (hf.measurable hA),
    withDensity_apply _ hA, ← lintegral_indicator (hf.measurable hA),
    ← lintegral_indicator hA]
  rw [← hf.lintegral_comp ((density_measurable q).ennreal_ofReal.indicator hA)]
  apply lintegral_congr
  intro x
  by_cases hx : f x ∈ A
  · rw [indicator_of_mem hx, indicator_of_mem (show x ∈ f ⁻¹' A from hx),he]
  · rw [indicator_of_notMem hx,indicator_of_notMem (show x ∉ f ⁻¹' A from hx)]

theorem law_translate (a b c : ℝ) :
    (law (a,b,c)).map (fun x ↦ x-a) = law (0,b-a,c-a) := by
  apply map_law_of_preserving
  · have h := ((volume : Measure ℝ).measurePreserving_sub_left (-a)).comp
      ((volume : Measure ℝ).measurePreserving_sub_left 0)
    convert h using 1
    funext x
    simp
    ring
  · exact density_translate a b c

theorem law_reflect (a b c : ℝ) :
    (law (a,b,c)).map (fun x ↦ b-x) = law (0,b-a,b-c) := by
  apply map_law_of_preserving
  · exact (volume : Measure ℝ).measurePreserving_sub_left b
  · exact density_reflect a b c

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Param}

noncomputable def leftSample {a b c : ℝ} (s : IIDSample P (law (a,b,c))) :
    IIDSample P (law (0,b-a,c-a)) where
  obs i ω := s.obs i ω-a
  independent := s.independent.comp (fun _ x ↦ x-a) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x ↦ x-a) (law (0,b-a,c-a)) (law (a,b,c)) from
    ⟨by fun_prop,law_translate a b c⟩).comp (s.law i)

noncomputable def rightSample {a b c : ℝ} (s : IIDSample P (law (a,b,c))) :
    IIDSample P (law (0,b-a,b-c)) where
  obs i ω := b-s.obs i ω
  independent := s.independent.comp (fun _ x ↦ b-x) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x ↦ b-x) (law (0,b-a,b-c)) (law (a,b,c)) from
    ⟨by fun_prop,law_reflect a b c⟩).comp (s.law i)

/-- The actual lower-distance centered inverse score, including fixed local shifts. -/
theorem left_critical_score {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Edge.score (law (0,b-a,c-a)) 2
      (Real.sqrt ((n:ℝ)*Real.log n)) n (fun i ↦ s.obs i ω-a) v)
      atTop id (fun _ ↦ P)
      (gaussianReal (-(1/((b-a)*(c-a)))*v) (1/((b-a)*(c-a))).toNNReal) := by
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  exact Edge.critical_score (zero_left_edge (sub_pos.mpr ha) (by linarith))
    (zero_left_density (sub_pos.mpr ha) (by linarith)) (leftSample s) v

/-- The actual upper-distance centered inverse score, including fixed local shifts. -/
theorem right_critical_score {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Edge.score (law (0,b-a,b-c)) 2
      (Real.sqrt ((n:ℝ)*Real.log n)) n (fun i ↦ b-s.obs i ω) v)
      atTop id (fun _ ↦ P)
      (gaussianReal (-(1/((b-a)*(b-c)))*v) (1/((b-a)*(b-c))).toNNReal) := by
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  exact Edge.critical_score (zero_left_edge (sub_pos.mpr hb) (by linarith))
    (zero_left_density (sub_pos.mpr hb) (by linarith)) (rightSample s) v

theorem left_square_lln {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(Real.sqrt ((n:ℝ)*Real.log n))^2)
      atTop (fun _ ↦ 1/((b-a)*(c-a))) := by
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  exact Edge.Gaussian.critical_square_lln (zero_left_edge (sub_pos.mpr ha) (by linarith))
    (zero_left_density (sub_pos.mpr ha) (by linarith)) (leftSample s)

theorem right_square_lln {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(Real.sqrt ((n:ℝ)*Real.log n))^2)
      atTop (fun _ ↦ 1/((b-a)*(b-c))) := by
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  exact Edge.Gaussian.critical_square_lln (zero_left_edge (sub_pos.mpr hb) (by linarith))
    (zero_left_density (sub_pos.mpr hb) (by linarith)) (rightSample s)

theorem left_inverse_integrable {a b c : ℝ} (ha : a<c) (hb : c<b) :
    Integrable (fun x ↦ (x-a)⁻¹) (law (a,b,c)) := by
  let ν := law (0,b-a,c-a)
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have h := Edge.inverse_moment_integrable (zero_left_edge (w := b-a) (sub_pos.mpr ha) (by linarith))
    (zero_left_density (sub_pos.mpr ha) (by linarith)) 1 (by norm_num)
  have h' : HasLaw (fun x ↦ x-a) ν (law (a,b,c)) := ⟨by fun_prop,law_translate a b c⟩
  simpa only [pow_one,Function.comp_def] using h'.integrable_comp h

theorem right_inverse_integrable {a b c : ℝ} (ha : a<c) (hb : c<b) :
    Integrable (fun x ↦ (b-x)⁻¹) (law (a,b,c)) := by
  let ν := law (0,b-a,b-c)
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  have h := Edge.inverse_moment_integrable (zero_left_edge (w := b-a) (sub_pos.mpr hb) (by linarith))
    (zero_left_density (sub_pos.mpr hb) (by linarith)) 1 (by norm_num)
  have h' : HasLaw (fun x ↦ b-x) ν (law (a,b,c)) := ⟨by fun_prop,law_reflect a b c⟩
  simpa only [pow_one,Function.comp_def] using h'.integrable_comp h

/-- The endpoint cross-product is integrable, despite both squared
inverse distances having infinite expectation. -/
theorem inverse_cross_integrable {a b c : ℝ} (ha : a<c) (hb : c<b) :
    Integrable (fun x ↦ (x-a)⁻¹*(b-x)⁻¹) (law (a,b,c)) := by
  have hi := ((left_inverse_integrable ha hb).add (right_inverse_integrable ha hb)).div_const (b-a)
  apply hi.congr
  filter_upwards [law_support (p := (a,b,c)) ha hb] with x hx
  change ((x-a)⁻¹+(b-x)⁻¹)/(b-a) = (x-a)⁻¹*(b-x)⁻¹
  have h1 : x-a ≠ 0 := sub_ne_zero.mpr hx.1.ne'
  have h2 : b-x ≠ 0 := sub_ne_zero.mpr hx.2.ne'
  have h3 : b-a ≠ 0 := sub_ne_zero.mpr (ha.trans hb).ne'
  field_simp
  <;> ring

@[expose] noncomputable def modeScore (p : Param) (x : ℝ) :=
  if x ≤ p.2.2 then -1/(p.2.2-p.1) else 1/(p.2.1-p.2.2)

theorem modeScore_measurable (p : Param) : Measurable (modeScore p) := by
  unfold modeScore
  exact Measurable.ite measurableSet_Iic measurable_const measurable_const

private theorem mode_integral {a b c : ℝ} (ha : a<c) (hb : c<b) (u v : ℝ) :
    (∫ x, (if x ≤ c then u else v) ∂law (a,b,c)) =
      ((c-a)/(b-a))*u+((b-c)/(b-a))*v := by
  let := law_probability (p := (a,b,c)) ha hb
  have he : (fun x : ℝ ↦ if x ≤ c then u else v) =
      (Iic c).indicator (fun _ ↦ u) + (Ioi c).indicator (fun _ ↦ v) := by
    funext x
    by_cases hx : x ≤ c
    · simp [hx,not_lt.mpr hx]
    · simp [hx,lt_of_not_ge hx]
  rw [he]
  change (∫ x, (Iic c).indicator (fun _ ↦ u) x + (Ioi c).indicator (fun _ ↦ v) x ∂law (a,b,c)) = _
  rw [integral_add ((integrable_const _).indicator measurableSet_Iic)
    ((integrable_const _).indicator measurableSet_Ioi)]
  rw [integral_indicator measurableSet_Iic,integral_indicator measurableSet_Ioi,
    integral_const,integral_const]
  simp only [smul_eq_mul,measureReal_def,Measure.restrict_apply_univ]
  have hL : law (a,b,c) (Iic c) = ENNReal.ofReal ((c-a)/(b-a)) := by
    rw [← left_probability (p := (a,b,c)) ha hb]
    apply measure_congr
    filter_upwards [law_support (p := (a,b,c)) ha hb] with x hx
    exact ⟨fun h ↦ ⟨hx.1,h⟩,fun h ↦ h.2⟩
  have hR : law (a,b,c) (Ioi c) = ENNReal.ofReal ((b-c)/(b-a)) := by
    rw [← right_probability (p := (a,b,c)) ha hb]
    apply measure_congr
    filter_upwards [law_support (p := (a,b,c)) ha hb] with x hx
    exact ⟨fun h ↦ ⟨h,hx.2.le⟩,fun h ↦ h.1⟩
  rw [hL,hR,ENNReal.toReal_ofReal (div_nonneg (by linarith) (by linarith)),
    ENNReal.toReal_ofReal (div_nonneg (by linarith) (by linarith))]

theorem mode_score_moments {a b c : ℝ} (ha : a<c) (hb : c<b) :
    let ν := law (a,b,c)
    MemLp (modeScore (a,b,c)) 2 ν ∧
    (∫ x, modeScore (a,b,c) x ∂ν) = 0 ∧
    Var[modeScore (a,b,c); ν] = 1/((c-a)*(b-c)) := by
  let := law_probability (p := (a,b,c)) ha hb
  have hLp : MemLp (modeScore (a,b,c)) 2 (law (a,b,c)) := by
    have he : modeScore (a,b,c) =
        (Iic c).indicator (fun _ ↦ -1/(c-a))+(Ioi c).indicator (fun _ ↦ 1/(b-c)) := by
      funext x
      by_cases hx : x ≤ c
      · simp [modeScore,hx,not_lt.mpr hx]
      · simp [modeScore,hx,lt_of_not_ge hx]
    rw [he]
    exact ((memLp_const _).indicator measurableSet_Iic.nullMeasurableSet).add
      ((memLp_const _).indicator measurableSet_Ioi.nullMeasurableSet)
  have hm : (∫ x, modeScore (a,b,c) x ∂law (a,b,c)) = 0 := by
    unfold modeScore
    rw [mode_integral ha hb]
    exact (mode_moments ha hb).1
  refine ⟨hLp,hm,?_⟩
  rw [variance_of_integral_eq_zero (modeScore_measurable _).aemeasurable hm]
  have he : (fun x ↦ (modeScore (a,b,c) x)^2) =
      (fun x ↦ if x ≤ c then (-1/(c-a))^2 else (1/(b-c))^2) := by
    funext x
    by_cases hx : x ≤ c <;> simp [modeScore,hx]
  rw [he,mode_integral ha hb]
  exact (mode_moments ha hb).2

theorem mode_score_limit {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) :
    TendstoInDistribution (normalizedScore s (modeScore (a,b,c)))
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/((c-a)*(b-c))).toNNReal) := by
  let := law_probability (p := (a,b,c)) ha hb
  let f := modeScore (a,b,c)
  let X := fun i ω ↦ f (s.obs i ω)
  have H := mode_score_moments ha hb
  have hf := modeScore_measurable (a,b,c)
  have hm : (∫ ω, X 0 ω ∂P) = 0 :=
    ((s.law 0).integral_comp H.1.aestronglyMeasurable).trans H.2.1
  have hv : Var[X 0; P] = 1/((c-a)*(b-c)) := by
    change Var[modeScore (a,b,c) ∘ s.obs 0; P] = _
    rw [← covariance_self (hf.comp_aemeasurable (s.law 0).aemeasurable)]
    change cov[fun ω ↦ modeScore (a,b,c) (s.obs 0 ω), fun ω ↦ modeScore (a,b,c) (s.obs 0 ω); P] = _
    rw [(s.law 0).covariance_fun_comp hf.aemeasurable hf.aemeasurable,
      covariance_self hf.aemeasurable]
    exact H.2.2
  have hg : HasLaw id (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 (1/((c-a)*(b-c))).toNNReal) := by
    rw [hv]
    exact ⟨aemeasurable_id,Measure.map_id⟩
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub hg ((s.law 0).memLp_comp H.1)
    (s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)) (fun i ↦ (s.identDistrib i 0).comp hf)
  rw [hm] at h
  refine h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  change (Real.sqrt (n:ℝ))⁻¹ * (∑ i ∈ Finset.range n, X i ω - (n:ℝ)*0) = _
  simp [normalizedScore,X,f,smul_eq_mul]

@[expose] def GlobalFits (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, m.estimate n ω ∈ domain ∧
    IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain (m.estimate n ω)

@[expose] noncomputable def rate (n : ℕ) := Real.sqrt ((n:ℝ)*Real.log n)

@[expose] noncomputable def scaledError (m : EstimatorSequence Ω Param) (p : Param)
    (n : ℕ) (ω : Ω) : Param :=
  (rate n*((m.estimate n ω).1-p.1),
   rate n*((m.estimate n ω).2.1-p.2.1),
   Real.sqrt (n:ℝ)*((m.estimate n ω).2.2-p.2.2))

@[expose] noncomputable def limitLaw (p : Param) : Measure Param :=
  (gaussianReal 0 (2/leftSlope p).toNNReal).prod
    ((gaussianReal 0 (2/rightSlope p).toNNReal).prod
      (gaussianReal 0 ((p.2.2-p.1)*(p.2.1-p.2.2)).toNNReal))

instance limitLaw_probability (p : Param) : IsProbabilityMeasure (limitLaw p) := by
  unfold limitLaw
  infer_instance

theorem interior_density_positive {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {x : ℝ} (hx : p.1 < x) (hy : x < p.2.1) : 0 < density p x := by
  by_cases hc : x ≤ p.2.2
  · rw [density_left ha hb hx.le hc]
    unfold leftSlope
    exact mul_pos (div_pos (by norm_num) (mul_pos (by linarith) (by linarith))) (by linarith)
  · rw [density_right ha hb (le_of_not_ge hc) hy.le]
    unfold rightSlope
    exact mul_pos (div_pos (by norm_num) (mul_pos (by linarith) (by linarith))) (by linarith)

theorem reciprocal_integrable {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    Integrable (fun x ↦ (density p x)⁻¹) (law p) := by
  have hp : p ∈ domain := ⟨ha.trans hb,ha.le,hb.le⟩
  rw [law,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he : (fun x ↦ (ENNReal.ofReal (density p x)).toReal • (density p x)⁻¹) =
      (Ioo p.1 p.2.1).indicator (fun _ ↦ (1:ℝ)) := by
    funext x
    rw [ENNReal.toReal_ofReal (density_bounds hp x).1,smul_eq_mul]
    by_cases hx : x ∈ Ioo p.1 p.2.1
    · rw [indicator_of_mem hx,mul_inv_cancel₀ (interior_density_positive ha hb hx.1 hx.2).ne']
    · rw [indicator_of_notMem hx]
      have hz : density p x = 0 := by
        by_cases hout : x < p.1 ∨ p.2.1 < x
        · simp [density,hout]
        · push Not at hout
          have hh : x=p.1 ∨ x=p.2.1 := by
            by_contra hn
            push Not at hn
            exact hx ⟨lt_of_le_of_ne hout.1 (Ne.symm hn.1),lt_of_le_of_ne hout.2 hn.2⟩
          rcases hh with rfl | rfl
          · rw [density_left ha hb le_rfl ha.le,sub_self,mul_zero]
          · rw [density_right ha hb hb.le le_rfl,sub_self,mul_zero]
      rw [hz,zero_mul]
  rw [he]
  exact integrable_indicator_iff measurableSet_Ioo |>.mpr
    (integrable_const_iff.mpr (Or.inr (by infer_instance)))

theorem width_bound {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {p q : Param}
    (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (hx : ∀ i, x i ∈ Ioo p.1 p.2.1) (hq : q ∈ domain)
    (hmax : likelihood x p ≤ likelihood x q) :
    q.2.1-q.1 ≤ 2*((n:ℝ)⁻¹*∑ i, (density p (x i))⁻¹) := by
  have ht (i : Fin n) : 0 < density p (x i) :=
    interior_density_positive ha hb (hx i).1 (hx i).2
  have hpos : 0 < likelihood x q :=
    (Finset.prod_pos fun i _ ↦ ht i).trans_le hmax
  have hqpos (i : Fin n) : 0 < density q (x i) := by
    by_contra! h
    have hz := le_antisymm h (density_bounds hq (x i)).1
    have hz' : likelihood x q = 0 := Finset.prod_eq_zero (Finset.mem_univ i) hz
    linarith
  have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ ht i) hmax
  unfold likelihood at hlog
  rw [Real.log_prod (fun i _ ↦ (ht i).ne'),Real.log_prod (fun i _ ↦ (hqpos i).ne')] at hlog
  let f (i : Fin n) := density q (x i)/density p (x i)
  have hsum : 0 ≤ ∑ i, Real.log (f i) := by
    simp_rw [f,Real.log_div (hqpos _).ne' (ht _).ne',Finset.sum_sub_distrib]
    linarith
  have hsub := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦
    Real.log_le_sub_one_of_pos (div_pos (hqpos i) (ht i)))
  change (∑ i, Real.log (f i)) ≤ ∑ i, (f i-1) at hsub
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hsub
  have hf : (n:ℝ) ≤ ∑ i, f i := by linarith
  have hbound : (∑ i, f i) ≤ (2/(q.2.1-q.1))*∑ i, (density p (x i))⁻¹ := by
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    unfold f
    rw [div_eq_mul_inv]
    exact mul_le_mul_of_nonneg_right (density_bounds hq (x i)).2 (inv_nonneg.mpr (ht i).le)
  have hw : 0 < q.2.1-q.1 := sub_pos.mpr hq.1
  have hh := hf.trans hbound
  rw [div_mul_eq_mul_div,le_div_iff₀ hw] at hh
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  rw [show 2*((n:ℝ)⁻¹*∑ i, (density p (x i))⁻¹) =
    2*(∑ i, (density p (x i))⁻¹)/(n:ℝ) by ring]
  exact (le_div_iff₀ hn').mpr (by linarith [mul_comm (n:ℝ) (q.2.1-q.1)])

private theorem band_eventually_hit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {A : Set ℝ} (hA : MeasurableSet A) (hpos : 0 < ν.real A) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ i : Fin n, s.obs i ω ∈ A := by
  let f := A.indicator (fun _ : ℝ ↦ (1:ℝ))
  have hm : Measurable f := measurable_const.indicator hA
  have hi : Integrable f ν := (integrable_const _).indicator hA
  have he : (∫ x, f x ∂ν) = ν.real A := by
    unfold f
    rw [integral_indicator hA,integral_const]
    simp [measureReal_def]
  filter_upwards [s.empiricalMean_tendsto_ae hm hi] with ω hω
  rw [he] at hω
  filter_upwards [hω.eventually (Ioi_mem_nhds hpos)] with n hn
  by_contra! hbad
  have hz : empiricalMean s f n ω = 0 := by
    unfold empiricalMean
    have hzero : ∀ i ∈ Finset.range n, f (s.obs i ω) = 0 := by
      intro i hi
      exact indicator_of_notMem (hbad ⟨i,Finset.mem_range.mp hi⟩) _
    rw [Finset.sum_eq_zero hzero,smul_zero]
  exact (not_lt_of_ge hz.le) hn

/-- A deterministic compact set eventually contains every measurable global fit,
including possible endpoint-mode collisions. Truth entropy is not needed:
likelihood domination and the integrable reciprocal density suffice. -/
theorem global_compact_containment {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ domain ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ K := by
  let ν := law (a,b,c)
  let := law_probability (p := (a,b,c)) ha hb
  let f := fun x ↦ (density (a,b,c) x)⁻¹
  let H := 2*(|(∫ x, f x ∂ν)|+1)
  let l := (b-a)/2
  have hl : 0 < l := by dsimp [l]; linarith
  have hH : 0 < H := by dsimp [H]; positivity
  let K : Set Param := (Icc (a-H) (b+H) ×ˢ
    Icc (a-H) (b+H) ×ˢ Icc (a-H) (b+H)) ∩
    {q | l ≤ q.2.1-q.1 ∧ q.1 ≤ q.2.2 ∧ q.2.2 ≤ q.2.1}
  have hclosed : IsClosed {q : Param | l ≤ q.2.1-q.1 ∧ q.1 ≤ q.2.2 ∧ q.2.2 ≤ q.2.1} :=
    (isClosed_le continuous_const (continuous_snd.fst.sub continuous_fst)).inter
      ((isClosed_le continuous_fst continuous_snd.snd).inter
        (isClosed_le continuous_snd.snd continuous_snd.fst))
  refine ⟨K,(isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).inter_right hclosed,?_,?_⟩
  · intro q hq
    exact ⟨by have h := hq.2.1; linarith, hq.2.2⟩
  have hleft : 0 < ν.real (Ioc a ((a+c)/2)) := by
    change 0 < (law (a,b,c)).real (Ioc a ((a+c)/2))
    rw [Measure.real,left_mass (p := (a,b,c)) ha hb (by linarith) (by linarith)]
    apply ENNReal.toReal_pos
    · apply ENNReal.ofReal_ne_zero_iff.mpr
      unfold leftSlope
      exact div_pos (mul_pos (div_pos (by norm_num) (mul_pos (by linarith) (by linarith)))
        (sq_pos_of_ne_zero (by linarith))) (by norm_num)
    · exact ENNReal.ofReal_ne_top
  have hright : 0 < ν.real (Ioc ((b+c)/2) b) := by
    change 0 < (law (a,b,c)).real (Ioc ((b+c)/2) b)
    rw [Measure.real,right_mass (p := (a,b,c)) ha hb (by linarith) (by linarith)]
    apply ENNReal.toReal_pos
    · apply ENNReal.ofReal_ne_zero_iff.mpr
      unfold rightSlope
      exact div_pos (mul_pos (div_pos (by norm_num) (mul_pos (by linarith) (by linarith)))
        (sq_pos_of_ne_zero (by linarith))) (by norm_num)
    · exact ENNReal.ofReal_ne_top
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a < x ∧ x < b) (by fun_prop)).mpr
      (law_support (p := (a,b,c)) ha hb)
  have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 0 < n
    · exact (hm n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun _ h ↦ (hn h).elim
  have hmean := s.empiricalMean_tendsto_ae (show Measurable f from (density_measurable _).inv)
    (reciprocal_integrable (p := (a,b,c)) ha hb)
  filter_upwards [hsupp,hmax,hmean,band_eventually_hit s measurableSet_Ioc hleft,
    band_eventually_hit s measurableSet_Ioc hright] with ω hw hmax' hmean' hL hR
  have hu : (∫ x, f x ∂ν) < |(∫ x, f x ∂ν)|+1 := by linarith [le_abs_self (∫ x, f x ∂ν)]
  filter_upwards [eventually_gt_atTop (0:ℕ),hL,hR,hmean'.eventually (Iio_mem_nhds hu)] with n hn hL' hR' hmean''
  let q := m.estimate n ω
  have hq := (hmax' n hn).1
  have hqmax := (hmax' n hn).2
  have hcompare : likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,c) ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    hqmax (show (a,b,c) ∈ domain from ⟨ha.trans hb,ha.le,hb.le⟩)
  have hpos : 0 < likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    (Finset.prod_pos fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ interior_density_positive
      (p := (a,b,c)) ha hb (hw i).1 (hw i).2).trans_le hcompare
  have hfeas (i : Fin n) := feasible_of_positive hpos i
  have hwidth := width_bound hn (p := (a,b,c)) ha hb (fun i ↦ hw i) hq hcompare
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (density (a,b,c) (s.obs i ω))⁻¹)] at hwidth
  change q.2.1-q.1 ≤ 2*empiricalMean s f n ω at hwidth
  have hupper : q.2.1-q.1 ≤ H := by
    have h := hmean''
    change empiricalMean s f n ω < |(∫ x, f x ∂ν)|+1 at h
    dsimp [H]
    linarith
  obtain ⟨i,hi⟩ := hL'
  obtain ⟨j,hj⟩ := hR'
  have hfi := hfeas i
  have hfj := hfeas j
  have hlow : l ≤ q.2.1-q.1 := by
    change a < s.obs i ω ∧ s.obs i ω ≤ (a+c)/2 at hi
    change (b+c)/2 < s.obs j ω ∧ s.obs j ω ≤ b at hj
    dsimp [l]
    linarith [hfi.1,hfj.2,hi.2,hj.1]
  have hobs := hw i
  have hbox : a-H ≤ q.1 ∧ q.2.1 ≤ b+H := by
    exact ⟨by linarith [hfi.2,hobs.1],by linarith [hfi.1,hobs.2]⟩
  exact ⟨⟨⟨hbox.1, hq.1.le.trans hbox.2⟩,
    ⟨hbox.1.trans hq.1.le,hbox.2⟩,
    ⟨hbox.1.trans hq.2.1,hq.2.2.trans hbox.2⟩⟩,
    hlow,hq.2⟩

private theorem right_mode_derivative {a b c x : ℝ} (ha : a<c) (hb : c<b)
    (hx : a<x) (hy : x<b) :
    HasDerivWithinAt (fun t ↦ Real.log (density (a,b,t) x))
      (if x ≤ c then -1/(c-a) else 1/(b-c)) (Ici c) c := by
  by_cases hc : x ≤ c
  · rw [ite_eq_left hc]
    have hD : HasDerivAt (fun t : ℝ ↦ Real.log (2/(b-a)) + Real.log (x-a) -
        Real.log (t-a)) (-1/(c-a)) c := by
      have h := ((hasDerivAt_id c).sub_const a).log (sub_ne_zero.mpr ha.ne')
      convert (hasDerivAt_const c (Real.log (2/(b-a)) + Real.log (x-a))).sub h using 1
      <;> simp [div_eq_mul_inv,Pi.sub_def]
    apply hD.hasDerivWithinAt.congr_of_eventuallyEq_of_mem _ (le_refl c)
    filter_upwards [self_mem_nhdsWithin (s := Ici c),
      mem_nhdsWithin_of_mem_nhds (Ioo_mem_nhds ha hb)] with t ht htab
    have he := density_left (p := (a,b,t)) htab.1 htab.2 hx.le (hc.trans ht)
    rw [he]
    have hw : 0 < b-a := by linarith
    have ht' : 0 < t-a := by linarith [htab.1]
    have hx' : 0 < x-a := by linarith
    unfold leftSlope
    change Real.log (2/((b-a)*(t-a))*(x-a)) = _
    rw [Real.log_mul (div_ne_zero (by norm_num) (mul_ne_zero hw.ne' ht'.ne')) hx'.ne',
      Real.log_div (by norm_num : (2:ℝ) ≠ 0) (mul_ne_zero hw.ne' ht'.ne'),
      Real.log_mul hw.ne' ht'.ne',Real.log_div (by norm_num : (2:ℝ) ≠ 0) hw.ne']
    ring
  · rw [ite_eq_right hc]
    have hD : HasDerivAt (fun t : ℝ ↦ Real.log (2/(b-a)) + Real.log (b-x) -
        Real.log (b-t)) (1/(b-c)) c := by
      have h := ((hasDerivAt_const c b).sub (hasDerivAt_id c)).log (sub_ne_zero.mpr hb.ne')
      convert (hasDerivAt_const c (Real.log (2/(b-a)) + Real.log (b-x))).sub h using 1
      <;> simp [div_eq_mul_inv,Pi.sub_def]
    apply hD.hasDerivWithinAt.congr_of_eventuallyEq_of_mem _ (le_refl c)
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Ioo_mem_nhds ha hb),
      mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (lt_of_not_ge hc))] with t htab htx
    rw [density_right (p := (a,b,t)) htab.1 htab.2 htx.le hy.le]
    have hw : 0 < b-a := by linarith
    have ht' : 0 < b-t := by linarith [htab.2]
    have hx' : 0 < b-x := by linarith
    unfold rightSlope
    change Real.log (2/((b-a)*(b-t))*(b-x)) = _
    rw [Real.log_mul (div_ne_zero (by norm_num) (mul_ne_zero hw.ne' ht'.ne')) hx'.ne',
      Real.log_div (by norm_num : (2:ℝ) ≠ 0) (mul_ne_zero hw.ne' ht'.ne'),
      Real.log_mul hw.ne' ht'.ne',Real.log_div (by norm_num : (2:ℝ) ≠ 0) hw.ne']
    ring

theorem right_mode_score_nonpos {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : ∀ t ∈ Ioo a b, likelihood x (a,b,t) ≤ likelihood x (a,b,c)) :
    (∑ i, (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ)) ≤ 0 := by
  let f : ℝ → ℝ := fun t ↦ ∑ i, Real.log (density (a,b,t) (x i))
  have hD : HasDerivWithinAt f (∑ i, (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ))
      (Ici c) c := by
    have h := HasDerivWithinAt.sum (u := Finset.univ) fun i _ ↦ right_mode_derivative ha hb (hx i).1 (hx i).2
    convert h using 1
    funext t
    simp [f,Finset.sum_apply]
  have hloc : IsLocalMaxOn f (Ici c) c := by
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Ioo_mem_nhds ha hb)] with t ht
    have hcmp : likelihood x (a,b,t) ≤ likelihood x (a,b,c) :=
      hm t ht
    have hpos (i : Fin n) := interior_density_positive (p := (a,b,t)) ht.1 ht.2 (hx i).1 (hx i).2
    have hcpos (i : Fin n) := interior_density_positive (p := (a,b,c)) ha hb (hx i).1 (hx i).2
    have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ hpos i) hcmp
    unfold likelihood at hlog
    rw [Real.log_prod (fun i _ ↦ (hpos i).ne'),Real.log_prod (fun i _ ↦ (hcpos i).ne')] at hlog
    exact hlog
  have htangent : (1:ℝ) ∈ posTangentConeAt (Ici c) c := by
    apply mem_posTangentConeAt_of_segment_subset
    rw [segment_eq_Icc (by linarith : c ≤ c+1)]
    exact fun _ hx ↦ hx.1
  have h := hloc.hasFDerivWithinAt_nonpos hD.hasFDerivWithinAt htangent
  simpa using h

theorem left_mode_score_nonneg {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : ∀ t ∈ Ioo a b, likelihood x (a,b,t) ≤ likelihood x (a,b,c)) :
    0 ≤ ∑ i, (if x i < c then -1/(c-a) else 1/(b-c) : ℝ) := by
  let y := fun i : Fin n ↦ b-x i
  have hy (i : Fin n) : 0 < y i ∧ y i < b-a := by
    dsimp [y]
    constructor <;> linarith [(hx i).1,(hx i).2]
  have hmax (t : ℝ) (ht : t ∈ Ioo 0 (b-a)) :
      likelihood y (0,b-a,t) ≤ likelihood y (0,b-a,b-c) := by
    have hh : b-t ∈ Ioo a b := ⟨by linarith [ht.2],by linarith [ht.1]⟩
    have he (z : ℝ) : likelihood y (0,b-a,b-z) = likelihood x (a,b,z) := by
      unfold likelihood y
      exact Finset.prod_congr rfl (fun i _ ↦ density_reflect a b z (x i))
    rw [show t=b-(b-t) by ring, he,he]
    exact hm _ hh
  have hr := right_mode_score_nonpos (a:=0) (b:=b-a) (c:=b-c)
    (by linarith) (by linarith) y hy hmax
  have he (i : Fin n) : (if y i ≤ b-c then -1/(b-c-0) else 1/(b-a-(b-c)) : ℝ) =
      -(if x i < c then -1/(c-a) else 1/(b-c)) := by
    have h : b-a-(b-c)=c-a := by ring
    rw [sub_zero,h]
    by_cases hc : x i < c
    · have hyc : ¬y i ≤ b-c := by dsimp [y]; linarith
      simp [hc,hyc,neg_div]
    · have hyc : y i ≤ b-c := by dsimp [y]; linarith
      simp [hc,hyc,neg_div]
  simp_rw [he,Finset.sum_neg_distrib] at hr
  linarith

/-- The finite deterministic count bound, with no uniqueness assumption. -/
theorem finite_mode_bound {n : ℕ} (hn : 0 < n) {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b) (hinj : Function.Injective x)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    |(∑ i, (if x i ≤ c then (1:ℝ) else 0))/(n:ℝ)-(c-a)/(b-a)| ≤ 1/(n:ℝ) := by
  classical
  let L := ∑ i : Fin n, (if x i < c then (1:ℝ) else 0)
  let R := ∑ i : Fin n, (if x i ≤ c then (1:ℝ) else 0)
  have hmax (t : ℝ) (ht : t ∈ Ioo a b) :
      likelihood x (a,b,t) ≤ likelihood x (a,b,c) :=
    hm (show (a,b,t) ∈ domain from ⟨ht.1.trans ht.2,ht.1.le,ht.2.le⟩)
  have hl := left_mode_score_nonneg ha hb x hx hmax
  have hr := right_mode_score_nonpos ha hb x hx hmax
  have heL : (∑ i, (if x i < c then -1/(c-a) else 1/(b-c) : ℝ)) =
      -L/(c-a)+((n:ℝ)-L)/(b-c) := by
    have he (i : Fin n) : (if x i < c then -1/(c-a) else 1/(b-c) : ℝ) =
        -(if x i < c then 1 else 0)/(c-a)+(1-(if x i < c then 1 else 0))/(b-c) := by
      split <;> simp
    simp_rw [he,Finset.sum_add_distrib,← Finset.sum_div,Finset.sum_neg_distrib,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
    rfl
  have heR : (∑ i, (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ)) =
      -R/(c-a)+((n:ℝ)-R)/(b-c) := by
    have he (i : Fin n) : (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ) =
        -(if x i ≤ c then 1 else 0)/(c-a)+(1-(if x i ≤ c then 1 else 0))/(b-c) := by
      split <;> simp
    simp_rw [he,Finset.sum_add_distrib,← Finset.sum_div,Finset.sum_neg_distrib,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
    rfl
  rw [heL] at hl
  rw [heR] at hr
  apply mode_cdf_bound ha hb (Nat.cast_pos.mpr hn) hl hr
  have he : R-L = ∑ i : Fin n, (if x i = c then (1:ℝ) else 0) := by
    unfold R L
    rw [← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    rcases lt_trichotomy (x i) c with h | h | h
    · simp [h,h.le,h.ne]
    · simp [h]
    · simp [h.not_ge,h.not_gt,h.ne']
  rw [he]
  by_cases h : ∃ i, x i = c
  · obtain ⟨i,hi⟩ := h
    have hsum : (∑ j : Fin n, (if x j = c then (1:ℝ) else 0)) =
        (if x i=c then (1:ℝ) else 0) := by
      apply Finset.sum_eq_single i
      · intro j _ hj
        rw [ite_eq_right (fun h ↦ hj (hinj (h.trans hi.symm)))]
      · simp
    rw [hsum,ite_eq_left hi]
  · push Not at h
    simp [h]

theorem sample_no_ties (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) : ∀ᵐ ω ∂P, Function.Injective (fun i ↦ s.obs i ω) := by
  let := law_probability ha hb
  let ν := law p
  let : NullSingletonClass ν := by unfold ν law; infer_instance
  have hD : MeasurableSet {z : ℝ × ℝ | z.1=z.2} :=
    measurableSet_eq_fun measurable_fst measurable_snd
  have hzero : (ν.prod ν) {z : ℝ × ℝ | z.1=z.2} = 0 := by
    rw [Measure.prod_apply hD]
    have he (x : ℝ) : Prod.mk x ⁻¹' {z : ℝ × ℝ | z.1=z.2} = {x} := by
      ext y
      simp [eq_comm]
    simp_rw [he,measure_singleton,lintegral_zero]
  have he (i j : ℕ) (hij : i ≠ j) : ∀ᵐ ω ∂P, s.obs i ω ≠ s.obs j ω := by
    have hl := (s.independent.indepFun hij).map_prod_eq_prod_map_map
      (s.law i).aemeasurable (s.law j).aemeasurable
    rw [(s.law i).map_eq,(s.law j).map_eq] at hl
    rw [ae_iff]
    simp only [not_ne_iff] 
    change P ((fun ω ↦ (s.obs i ω,s.obs j ω)) ⁻¹' {z : ℝ × ℝ | z.1=z.2}) = 0
    rw [← Measure.map_apply_of_aemeasurable ((s.law i).aemeasurable.prodMk (s.law j).aemeasurable) hD,
      hl,hzero]
  have hall : ∀ᵐ ω ∂P, ∀ i j : ℕ, i ≠ j → s.obs i ω ≠ s.obs j ω := by
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro j
    by_cases h : i=j
    · exact ae_of_all _ fun _ hn ↦ (hn h).elim
    · exact (he i j h).mono fun _ h' _ ↦ h'
  filter_upwards [hall] with ω hw i j hij
  by_contra hn
  exact hw i j hn hij

/-- The endpoint-mode density on the left collision face, including
its endpoint convention. -/
theorem collision_left_density {a b x : ℝ} (hab : a<b) (hx : a ≤ x) (hy : x ≤ b) :
    density (a,b,a) x = 2/((b-a)^2)*(b-x) := by
  unfold density
  have h : ¬(x<a ∨ b<x) := by push Not; exact ⟨hx,hy⟩
  rw [ite_eq_right h]
  by_cases he : x=a
  · rw [ite_eq_left he,he]
    field_simp [sub_ne_zero.mpr hab.ne']
  · rw [ite_eq_right he,ite_eq_right (not_lt.mpr hx)]
    field_simp [sub_ne_zero.mpr hab.ne']

theorem collision_left_probability {a b : ℝ} (hab : a<b) :
    IsProbabilityMeasure (law (a,b,a)) := by
  constructor
  have hS : law (a,b,a) univ = law (a,b,a) (Icc a b) := by
    rw [law,withDensity_apply _ MeasurableSet.univ,withDensity_apply _ measurableSet_Icc,
      ← lintegral_indicator measurableSet_Icc,Measure.restrict_univ]
    apply lintegral_congr
    intro x
    by_cases hx : x ∈ Icc a b
    · rw [indicator_of_mem hx]
    · rw [indicator_of_notMem hx]
      have h : x<a ∨ b<x := by
        by_contra h
        push Not at h
        exact hx h
      simp [density,h]
  rw [hS,law,withDensity_apply _ measurableSet_Icc]
  have he : (fun x ↦ ENNReal.ofReal (density (a,b,a) x)) =ᵐ[volume.restrict (Icc a b)]
      (fun x ↦ ENNReal.ofReal (2/((b-a)^2)*(b-x))) := by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Icc : MeasurableSet (Icc a b))] with x hx
    rw [collision_left_density hab hx.1 hx.2]
  rw [lintegral_congr_ae he]
  have hI : IntervalIntegrable (fun x ↦ 2/((b-a)^2)*(b-x)) volume a b :=
    (by fun_prop : Continuous (fun x ↦ 2/((b-a)^2)*(b-x))).intervalIntegrable _ _
  have hEq : volume.restrict (Icc a b) = volume.restrict (Ioc a b) := by
    apply Measure.restrict_congr_set
    apply ae_eq_set.mpr
    have hsubset : Ioc a b ⊆ Icc a b := fun x hx ↦ ⟨hx.1.le,hx.2⟩
    have hzero : volume (Icc a b \ Ioc a b) = 0 := by
      apply measure_mono_null _ (measure_singleton a)
      intro x hx
      simp only [mem_singleton_iff]
      by_contra h
      exact hx.2 ⟨lt_of_le_of_ne hx.1.1 (Ne.symm h),hx.1.2⟩
    exact ⟨hzero,measure_mono_null (fun x hx ↦ (hx.2 (hsubset hx.1)).elim) (measure_empty : volume (∅ : Set ℝ)=0)⟩
  rw [hEq,← ofReal_integral_eq_lintegral_ofReal hI.1 (by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc a b))] with x hx
    exact mul_nonneg (div_nonneg (by norm_num) (sq_nonneg _)) (sub_nonneg.mpr hx.2))]
  rw [← intervalIntegral.integral_of_le hab.le,intervalIntegral.integral_const_mul,
    intervalIntegral.integral_sub (f := fun _ ↦ b) (g := fun x : ℝ ↦ x)
      intervalIntegrable_const (continuous_id.intervalIntegrable _ _),
    integral_id,intervalIntegral.integral_const]
  have he' : 2/(b-a)^2*((b-a)*b-(b^2-a^2)/2)=1 := by
    field_simp [sub_ne_zero.mpr hab.ne']
    <;> ring
  simp only [smul_eq_mul]
  rw [he',ENNReal.ofReal_one]

theorem law_probability_domain {p : Param} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) := by
  rcases p with ⟨a,b,c⟩
  have h := hp
  change a<b ∧ a≤c ∧ c≤b at h
  by_cases hca : c=a
  · subst c
    exact collision_left_probability h.1
  by_cases hcb : c=b
  · subst c
    have hq : IsProbabilityMeasure (law (0,b-a,0)) := collision_left_probability (sub_pos.mpr h.1)
    have he := law_reflect a b b
    rw [sub_self] at he
    let hm : IsProbabilityMeasure ((law (a,b,b)).map (fun x ↦ b-x)) := he ▸ hq
    exact Measure.isProbabilityMeasure_of_map (f := fun x : ℝ ↦ b-x) (by fun_prop)
  exact law_probability (p := (a,b,c)) (lt_of_le_of_ne h.2.1 (Ne.symm hca)) (lt_of_le_of_ne h.2.2 hcb)

theorem density_integrable_mass {q : Param} (hq : q ∈ domain) :
    Integrable (density q) volume ∧ (∫ x, density q x) = 1 := by
  let := law_probability_domain hq
  have hm : (∫⁻ x, ENNReal.ofReal (density q x)) = 1 := by
    have h : law q univ = 1 := measure_univ
    rwa [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  have hi : Integrable (density q) volume := by
    refine ⟨(density_measurable q).aestronglyMeasurable,?_⟩
    rw [hasFiniteIntegral_iff_ofReal (ae_of_all _ fun x ↦ (density_bounds hq x).1), hm]
    exact ENNReal.one_lt_top
  refine ⟨hi,?_⟩
  have he := ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun x ↦ (density_bounds hq x).1)
  rw [hm] at he
  have hh := congrArg ENNReal.toReal he
  rw [ENNReal.toReal_ofReal (integral_nonneg fun x ↦ (density_bounds hq x).1),ENNReal.toReal_one] at hh
  exact hh

theorem ratio_integrable_mean_le {p q : Param} (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (hq : q ∈ domain) :
    Integrable (fun x ↦ density q x / density p x) (law p) ∧
      (∫ x, density q x / density p x ∂law p) ≤ 1 := by
  have hp : p ∈ domain := ⟨ha.trans hb,ha.le,hb.le⟩
  have hnon (x : ℝ) := (density_bounds hq x).1
  have hqI := density_integrable_mass hq
  let f := fun x ↦ density q x / density p x
  have hi : Integrable f (law p) := by
    apply ((reciprocal_integrable ha hb).const_mul (2/(q.2.1-q.1))).mono_nonneg
      ((density_measurable q).div (density_measurable p)).aestronglyMeasurable
      (ae_of_all _ fun x ↦ div_nonneg (hnon x) (density_bounds hp x).1)
    exact ae_of_all _ fun x ↦ by
      change density q x / density p x ≤ (2/(q.2.1-q.1))*(density p x)⁻¹
      rw [div_eq_mul_inv]
      exact mul_le_mul_of_nonneg_right (density_bounds hq x).2 (inv_nonneg.mpr (density_bounds hp x).1)
  refine ⟨hi,?_⟩
  change (∫ x, f x ∂law p) ≤ 1
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hI : Integrable (fun x ↦ (ENNReal.ofReal (density p x)).toReal • f x) volume := by
    exact (integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)).mp hi
  rw [← hqI.2]
  apply integral_mono hI hqI.1
  intro x
  change (ENNReal.ofReal (density p x)).toReal • f x ≤ density q x
  rw [ENNReal.toReal_ofReal (density_bounds hp x).1,smul_eq_mul]
  unfold f
  by_cases h : density p x=0
  · simp [h,hnon x]
  · rw [show density p x*(density q x/density p x)=density q x by field_simp]

/-- Equality in the square-root contrast forces a.e. density agreement
on the truth support. Strict separation still needs identifiability. -/
theorem density_agreement_of_nonseparation {p q : Param}
    (ha : p.1<p.2.2) (hb : p.2.2<p.2.1) (hq : q ∈ domain)
    (hbad : 1 ≤ ∫ x, Real.sqrt (density q x/density p x) ∂law p) :
    density q =ᵐ[law p] density p := by
  let := law_probability ha hb
  let r := fun x ↦ density q x/density p x
  let f := fun x ↦ Real.sqrt (r x)
  have hr := ratio_integrable_mean_le ha hb hq
  have hr0 (x : ℝ) : 0 ≤ r x :=
    div_nonneg (density_bounds hq x).1 (density_bounds ⟨ha.trans hb,ha.le,hb.le⟩ x).1
  have hsq (x : ℝ) : f x^2=r x := Real.sq_sqrt (hr0 x)
  have hf0 (x : ℝ) : 0 ≤ f x := Real.sqrt_nonneg _
  have hfM : Measurable f := Real.continuous_sqrt.measurable.comp
    ((density_measurable q).div (density_measurable p))
  have hle (x : ℝ) : 2*f x ≤ r x+1 := by nlinarith [hsq x,sq_nonneg (f x-1)]
  have hfI : Integrable f (law p) := by
    apply (hr.1.add (integrable_const 1)).mono_nonneg hfM.aestronglyMeasurable (ae_of_all _ hf0)
    exact ae_of_all _ fun x ↦ by change f x ≤ r x+1; linarith [hle x,hf0 x]
  let g := fun x ↦ r x+1-2*f x
  have hg0 (x : ℝ) : 0 ≤ g x := by dsimp [g]; linarith [hle x]
  have hgI : Integrable g (law p) := (hr.1.add (integrable_const 1)).sub (hfI.const_mul 2)
  have hgZ : (∫ x, g x ∂law p)=0 := by
    apply le_antisymm _ (integral_nonneg hg0)
    change (∫ x, (r+(fun _ : ℝ ↦ (1:ℝ))) x - 2*f x ∂law p) ≤ 0
    rw [integral_sub (hr.1.add (integrable_const 1)) (hfI.const_mul 2)]
    change (∫ x, r x+1 ∂law p) - (∫ x, 2*f x ∂law p) ≤ 0
    rw [integral_add hr.1 (integrable_const 1),integral_const,integral_const_mul]
    simp only [probReal_univ,smul_eq_mul,one_mul]
    change 1 ≤ ∫ x, f x ∂law p at hbad
    have hh := hr.2
    change (∫ x, r x ∂law p) ≤ 1 at hh
    linarith
  have hzero := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hg0) hgI).mp hgZ
  filter_upwards [hzero,law_support ha hb] with x hx hx'
  have hxg : g x=0 := hx
  have hf1 : f x=1 := by
    have he : (f x-1)^2=0 := by dsimp [g] at hxg; nlinarith [hsq x]
    nlinarith
  have hr1 : r x=1 := by rw [← hsq x,hf1]; norm_num
  exact (div_eq_iff (interior_density_positive ha hb hx'.1 hx'.2).ne').mp hr1 |>.trans (one_mul _)

theorem domain_density_positive {q : Param} (hq : q ∈ domain) {x : ℝ}
    (hx : q.1<x) (hy : x<q.2.1) : 0 < density q x := by
  rcases q with ⟨a,b,c⟩
  change a<b ∧ a≤c ∧ c≤b at hq
  by_cases hca : c=a
  · subst c
    rw [collision_left_density hq.1 hx.le hy.le]
    exact mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hq.1))) (sub_pos.mpr hy)
  by_cases hcb : c=b
  · subst c
    rw [← density_reflect a b b x,sub_self]
    rw [collision_left_density (sub_pos.mpr hq.1) (sub_nonneg.mpr hy.le) (by linarith)]
    simp only [sub_zero]
    exact mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hq.1))) (by linarith)
  exact interior_density_positive (lt_of_le_of_ne hq.2.1 (Ne.symm hca))
    (lt_of_le_of_ne hq.2.2 hcb) hx hy

theorem density_agreement_volume {p q : Param} (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (hq : q ∈ domain) (he : density q =ᵐ[law p] density p) :
    density q =ᵐ[volume] density p := by
  have hp : p ∈ domain := ⟨ha.trans hb,ha.le,hb.le⟩
  have he' := he
  rw [Filter.EventuallyEq,law,ae_withDensity_iff (density_measurable p).ennreal_ofReal] at he'
  have hle : ∀ᵐ x ∂(volume : Measure ℝ), density p x ≤ density q x := by
    filter_upwards [he'] with x hx
    by_cases h : density p x=0
    · rw [h]; exact (density_bounds hq x).1
    · rw [hx (ENNReal.ofReal_ne_zero_iff.mpr (lt_of_le_of_ne (density_bounds hp x).1 (Ne.symm h)))]
  have hpI := density_integrable_mass hp
  have hqI := density_integrable_mass hq
  have hz : (∫ x, density q x-density p x)=0 := by
    rw [integral_sub hqI.1 hpI.1,hqI.2,hpI.2,sub_self]
  have hh := (integral_eq_zero_iff_of_nonneg_ae (hle.mono fun _ h ↦ sub_nonneg.mpr h)
    (hqI.1.sub hpI.1)).mp hz
  filter_upwards [hh] with x hx
  exact sub_eq_zero.mp hx

private theorem ae_exists_Ioo {f g : ℝ → ℝ} (he : f =ᵐ[volume] g)
    {l u : ℝ} (h : l<u) : ∃ x ∈ Ioo l u, f x=g x := by
  by_contra! hbad
  have hz : volume (Ioo l u) = 0 := by
    apply measure_mono_null (t := {x | f x ≠ g x}) (fun x hx ↦ hbad x hx)
    exact mem_ae_iff.mp he
  rw [Real.volume_Ioo] at hz
  exact (ENNReal.ofReal_ne_zero_iff.mpr (sub_pos.mpr h)) hz

/-- The support and the two affine branches identify the triangular law,
including competitors on either collision face. -/
theorem density_identifiable {p q : Param} (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (hq : q ∈ domain) (he : density q =ᵐ[law p] density p) : q=p := by
  have hp : p ∈ domain := ⟨ha.trans hb,ha.le,hb.le⟩
  have he' := density_agreement_volume ha hb hq he
  have hleft {r t : Param} (hr : r ∈ domain) (ht : t ∈ domain)
      (he : density r =ᵐ[volume] density t) : t.1 ≤ r.1 := by
    by_contra! hn
    obtain ⟨x,hx,hxE⟩ := ae_exists_Ioo he (lt_min hr.1 hn)
    have hpos := domain_density_positive hr hx.1 (hx.2.trans_le (min_le_left _ _))
    have hz : density t x=0 := by
      unfold density
      rw [ite_eq_left (Or.inl (hx.2.trans_le (min_le_right _ _)))]
    rw [hxE,hz] at hpos
    exact lt_irrefl _ hpos
  have hright {r t : Param} (hr : r ∈ domain) (ht : t ∈ domain)
      (he : density r =ᵐ[volume] density t) : r.2.1 ≤ t.2.1 := by
    by_contra! hn
    obtain ⟨x,hx,hxE⟩ := ae_exists_Ioo he (max_lt hr.1 hn)
    have hpos := domain_density_positive hr ((le_max_left _ _).trans_lt hx.1) hx.2
    have hz : density t x=0 := by
      unfold density
      rw [ite_eq_left (Or.inr ((le_max_right _ _).trans_lt hx.1))]
    rw [hxE,hz] at hpos
    exact lt_irrefl _ hpos
  have hA := le_antisymm (hleft hp hq he'.symm) (hleft hq hp he')
  have hB := le_antisymm (hright hq hp he') (hright hp hq he'.symm)
  rcases p with ⟨a,b,c⟩
  rcases q with ⟨A,B,C⟩
  change A=a at hA
  change B=b at hB
  subst A
  subst B
  change a<c at ha
  change c<b at hb
  change a<b ∧ a≤C ∧ C≤b at hq
  by_cases hC : C=a
  · subst C
    obtain ⟨x,hx,hex⟩ := ae_exists_Ioo he' (show a<(a+c)/2 by linarith)
    obtain ⟨y,hy,hey⟩ := ae_exists_Ioo he' (show (a+c)/2<c by linarith)
    have hxlt : x<c := by linarith [hx.2]
    have hygt : a<y := by linarith [hy.1]
    rw [collision_left_density hq.1 hx.1.le (hxlt.trans hb).le,
      density_left (p := (a,b,c)) ha hb hx.1.le hxlt.le] at hex
    rw [collision_left_density hq.1 hygt.le (hy.2.trans hb).le,
      density_left (p := (a,b,c)) ha hb hygt.le hy.2.le] at hey
    have hl : 0 < leftSlope (a,b,c) := by unfold leftSlope; exact div_pos (by norm_num) (mul_pos (by linarith) (by linarith))
    have hr : 0 < 2/(b-a)^2 := div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hq.1))
    have hxy : x<y := hx.2.trans hy.1
    have h1 := mul_pos hl (sub_pos.mpr hxy)
    have h2 := mul_pos hr (sub_pos.mpr hxy)
    exfalso
    nlinarith
  have hca : a<C := lt_of_le_of_ne hq.2.1 (Ne.symm hC)
  obtain ⟨x,hx,hxE⟩ := ae_exists_Ioo he' (lt_min ha hca)
  have hxc : x<c := hx.2.trans_le (min_le_left _ _)
  have hxC : x<C := hx.2.trans_le (min_le_right _ _)
  have hqleft : density (a,b,C) x = 2/((b-a)*(C-a))*(x-a) := by
    unfold density
    rw [ite_eq_right (by push Not; exact ⟨hx.1.le,(hxC.trans_le hq.2.2).le⟩),
      ite_eq_right hxC.ne,ite_eq_left hxC]
    field_simp
  rw [hqleft,density_left (p := (a,b,c)) ha hb hx.1.le hxc.le] at hxE
  unfold leftSlope at hxE
  change 2/((b-a)*(C-a))*(x-a)=2/((b-a)*(c-a))*(x-a) at hxE
  have h := mul_right_cancel₀ (sub_ne_zero.mpr hx.1.ne') hxE
  have h1 : (b-a)*(C-a) ≠ 0 := mul_ne_zero (sub_ne_zero.mpr hq.1.ne') (sub_ne_zero.mpr hca.ne')
  have h2 : (b-a)*(c-a) ≠ 0 := mul_ne_zero (sub_ne_zero.mpr hq.1.ne') (sub_ne_zero.mpr ha.ne')
  have hh := (div_eq_div_iff h1 h2).mp h
  have hC' : C=c := by nlinarith [mul_pos (sub_pos.mpr hq.1) (show 0 < |C-c|+1 by positivity)]
  simp [hC']

theorem sqrt_ratio_strict {p q : Param} (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (hq : q ∈ domain) (hne : q ≠ p) :
    (∫ x, Real.sqrt (density q x/density p x) ∂law p) < 1 := by
  by_contra! h
  exact hne (density_identifiable ha hb hq (density_agreement_of_nonseparation ha hb hq h))

/-- Explicit envelope on an endpoint/mode box. The cap at the peak is
essential when the central parameter is on a collision face. -/
@[expose] noncomputable def upperDensity (z : Param) (e x : ℝ) :=
  let w := z.2.1-z.1
  let H := 2/(w-2*e)
  if x < z.1-e ∨ z.2.1+e < x then 0 else
  if x < z.2.2-e ∧ 2*e < z.2.2-z.1 then
    H * min 1 (max 0 ((x-z.1+e)/(z.2.2-z.1-2*e)))
  else if z.2.2+e < x ∧ 2*e < z.2.1-z.2.2 then
    H * min 1 (max 0 ((z.2.1+e-x)/(z.2.1-z.2.2-2*e)))
  else H

theorem upperDensity_measurable (z : Param) (e : ℝ) : Measurable (upperDensity z e) := by
  unfold upperDensity
  apply Measurable.ite ((measurableSet_lt measurable_id measurable_const).union
    (measurableSet_lt measurable_const measurable_id)) measurable_const
  have hL : MeasurableSet {x : ℝ | x < z.2.2-e ∧ 2*e < z.2.2-z.1} := by
    by_cases h : 2*e < z.2.2-z.1
    · rw [show {x : ℝ | x < z.2.2-e ∧ 2*e < z.2.2-z.1} = Iio (z.2.2-e) by ext x; simp [h]]
      exact measurableSet_Iio
    · simp [h]
  have hR : MeasurableSet {x : ℝ | z.2.2+e < x ∧ 2*e < z.2.1-z.2.2} := by
    by_cases h : 2*e < z.2.1-z.2.2
    · rw [show {x : ℝ | z.2.2+e < x ∧ 2*e < z.2.1-z.2.2} = Ioi (z.2.2+e) by ext x; simp [h]]
      exact measurableSet_Ioi
    · simp [h]
  exact Measurable.ite hL (by fun_prop) (Measurable.ite hR (by fun_prop) measurable_const)

theorem upperDensity_bounds {z : Param} {e : ℝ} (hw : 4*e ≤ z.2.1-z.1)
    (he : 0 < e) (x : ℝ) : 0 ≤ upperDensity z e x ∧ upperDensity z e x ≤ 4/(z.2.1-z.1) := by
  have h : 0 < z.2.1-z.1-2*e := by linarith
  have h0 : 0 < 2/(z.2.1-z.1-2*e) := by positivity
  have hb : 2/(z.2.1-z.1-2*e) ≤ 4/(z.2.1-z.1) := by
    rw [div_le_div_iff₀ h (by linarith : 0 < z.2.1-z.1)]
    linarith
  unfold upperDensity
  split
  · exact ⟨le_rfl,by linarith⟩
  split
  · exact ⟨mul_nonneg h0.le (le_min (by norm_num) (le_max_left _ _)),
      (mul_le_of_le_one_right h0.le (min_le_left _ _)).trans hb⟩
  split
  · exact ⟨mul_nonneg h0.le (le_min (by norm_num) (le_max_left _ _)),
      (mul_le_of_le_one_right h0.le (min_le_left _ _)).trans hb⟩
  · exact ⟨h0.le,hb⟩

theorem density_le_upper {z q : Param} (hq : q ∈ domain) {e : ℝ}
    (hw : 4*e ≤ z.2.1-z.1) (he : 0 < e) (hnear : dist q z < e) (x : ℝ) :
    density q x ≤ upperDensity z e x := by
  rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
  have h1 := abs_lt.mp hnear.1
  have h2 := abs_lt.mp hnear.2.1
  have h3 := abs_lt.mp hnear.2.2
  have hW : 0 < z.2.1-z.1-2*e := by linarith
  have hwq : 0 < q.2.1-q.1 := sub_pos.mpr hq.1
  have hH : 2/(q.2.1-q.1) ≤ 2/(z.2.1-z.1-2*e) :=
    div_le_div_of_nonneg_left (by norm_num) hW (by linarith)
  have hB := (density_bounds hq x).2.trans hH
  unfold upperDensity
  split
  · rename_i ho
    unfold density
    rw [ite_eq_left (by rcases ho with ho | ho; exact Or.inl (by linarith); exact Or.inr (by linarith))]
  · rename_i ho
    split
    · rename_i hl
      have hxc : x < q.2.2 := by linarith [hl.1]
      have hL : 0 < z.2.2-z.1-2*e := by linarith [hl.2]
      have hrat0 : 0 ≤ max 0 ((x-z.1+e)/(z.2.2-z.1-2*e)) := le_max_left _ _
      by_cases hout : x<q.1 ∨ q.2.1<x
      · rw [density,ite_eq_left hout]
        exact mul_nonneg (by positivity) (le_min (by norm_num) hrat0)
      push Not at hout
      have hrat : (x-q.1)/(q.2.2-q.1) ≤ max 0 ((x-z.1+e)/(z.2.2-z.1-2*e)) := by
        apply le_trans _ (le_max_right _ _)
        calc
          _ ≤ (x-q.1)/(z.2.2-z.1-2*e) :=
            div_le_div_of_nonneg_left (sub_nonneg.mpr hout.1) hL (by linarith)
          _ ≤ _ := div_le_div_of_nonneg_right (by linarith) hL.le
      have hrat1 : (x-q.1)/(q.2.2-q.1) ≤ 1 :=
        (div_le_one₀ (by linarith [hout.1] : 0 < q.2.2-q.1)).mpr (by linarith)
      rw [density,ite_eq_right (by push Not; exact hout),ite_eq_right hxc.ne,ite_eq_left hxc]
      exact mul_le_mul hH (le_min hrat1 hrat)
        (div_nonneg (sub_nonneg.mpr hout.1) (by linarith [hout.1])) (by positivity)
    · split
      · rename_i hr
        have hxc : q.2.2 < x := by linarith [hr.1]
        have hR : 0 < z.2.1-z.2.2-2*e := by linarith [hr.2]
        have hrat0 : 0 ≤ max 0 ((z.2.1+e-x)/(z.2.1-z.2.2-2*e)) := le_max_left _ _
        by_cases hout : x<q.1 ∨ q.2.1<x
        · rw [density,ite_eq_left hout]
          exact mul_nonneg (by positivity) (le_min (by norm_num) hrat0)
        push Not at hout
        have hrat : (q.2.1-x)/(q.2.1-q.2.2) ≤ max 0 ((z.2.1+e-x)/(z.2.1-z.2.2-2*e)) := by
          apply le_trans _ (le_max_right _ _)
          calc
            _ ≤ (q.2.1-x)/(z.2.1-z.2.2-2*e) :=
              div_le_div_of_nonneg_left (sub_nonneg.mpr hout.2) hR (by linarith)
            _ ≤ _ := div_le_div_of_nonneg_right (by linarith) hR.le
        have hrat1 : (q.2.1-x)/(q.2.1-q.2.2) ≤ 1 :=
          (div_le_one₀ (by linarith [hout.2] : 0 < q.2.1-q.2.2)).mpr (by linarith)
        rw [density,ite_eq_right (by push Not; exact hout),ite_eq_right hxc.ne',ite_eq_right hxc.not_gt]
        exact mul_le_mul hH (le_min hrat1 hrat)
          (div_nonneg (sub_nonneg.mpr hout.2) (by linarith [hout.2])) (by positivity)
      · exact hB

theorem upperDensity_tendsto {z : Param} (hz : z ∈ domain) {x : ℝ}
    (ha : x ≠ z.1) (hb : x ≠ z.2.1) (hc : x ≠ z.2.2) :
    Tendsto (fun e ↦ upperDensity z e x) (𝓝 0) (𝓝 (density z x)) := by
  have hw : 0 < z.2.1-z.1 := sub_pos.mpr hz.1
  by_cases hleft : x < z.1
  · have he : ∀ᶠ e : ℝ in 𝓝 0, e < z.1-x := Iio_mem_nhds (sub_pos.mpr hleft)
    have hz0 : density z x=0 := by rw [density,ite_eq_left (Or.inl hleft)]
    rw [hz0]
    apply tendsto_const_nhds.congr'
    filter_upwards [he] with e he
    unfold upperDensity
    rw [ite_eq_left (Or.inl (by linarith))]
  by_cases hright : z.2.1 < x
  · have he : ∀ᶠ e : ℝ in 𝓝 0, e < x-z.2.1 := Iio_mem_nhds (sub_pos.mpr hright)
    have hz0 : density z x=0 := by rw [density,ite_eq_left (Or.inr hright)]
    rw [hz0]
    apply tendsto_const_nhds.congr'
    filter_upwards [he] with e he
    unfold upperDensity
    rw [ite_eq_left (Or.inr (by linarith))]
  have hx1 : z.1 < x := lt_of_le_of_ne (le_of_not_gt hleft) (Ne.symm ha)
  have hx2 : x < z.2.1 := lt_of_le_of_ne (le_of_not_gt hright) hb
  have he0 : ∀ᶠ e : ℝ in 𝓝 0, |e| < min (x-z.1) (z.2.1-x) := by
    exact (continuous_abs.continuousAt (x := (0:ℝ))).tendsto.eventually
      (Iio_mem_nhds (by rw [abs_zero]; exact lt_min (sub_pos.mpr hx1) (sub_pos.mpr hx2)))
  by_cases hxc : x < z.2.2
  · let f : ℝ → ℝ := fun e ↦ 2/(z.2.1-z.1-2*e) *
        min 1 (max 0 ((x-z.1+e)/(z.2.2-z.1-2*e)))
    have hca : 0 < z.2.2-z.1 := by linarith
    have hC : ContinuousAt f 0 := by
      unfold f
      apply ContinuousAt.mul
      · exact continuousAt_const.div (by fun_prop) (by simpa using hw.ne')
      · apply continuousAt_const.min
        apply continuousAt_const.max
        exact (by fun_prop : ContinuousAt (fun e : ℝ ↦ x-z.1+e) 0).div
          (by fun_prop) (by simpa using hca.ne')
    have hf : f 0=density z x := by
      unfold f
      simp only [mul_zero,sub_zero,add_zero]
      rw [max_eq_right (div_nonneg (sub_nonneg.mpr hx1.le) hca.le),
        min_eq_right ((div_le_one₀ hca).mpr (by linarith)),
        density,ite_eq_right (by push Not; exact ⟨hx1.le,hx2.le⟩),
        ite_eq_right hxc.ne,ite_eq_left hxc]
    rw [← hf]
    apply hC.tendsto.congr'
    filter_upwards [he0,Iio_mem_nhds (show 0<z.2.2-x by linarith),
      Iio_mem_nhds (show 0<(z.2.2-z.1)/2 by positivity)] with e he h1 h2
    change e < z.2.2-x at h1
    change e < (z.2.2-z.1)/2 at h2
    have h := abs_lt.mp he
    have hl := min_le_left (x-z.1) (z.2.1-x)
    have hr := min_le_right (x-z.1) (z.2.1-x)
    unfold upperDensity f
    rw [ite_eq_right (by push Not; constructor <;> linarith),ite_eq_left ⟨by linarith,by linarith⟩]
  · have hxc' : z.2.2 < x := lt_of_le_of_ne (le_of_not_gt hxc) (Ne.symm hc)
    let f : ℝ → ℝ := fun e ↦ 2/(z.2.1-z.1-2*e) *
        min 1 (max 0 ((z.2.1+e-x)/(z.2.1-z.2.2-2*e)))
    have hbc : 0 < z.2.1-z.2.2 := by linarith
    have hC : ContinuousAt f 0 := by
      unfold f
      apply ContinuousAt.mul
      · exact continuousAt_const.div (by fun_prop) (by simpa using hw.ne')
      · apply continuousAt_const.min
        apply continuousAt_const.max
        exact (by fun_prop : ContinuousAt (fun e : ℝ ↦ z.2.1+e-x) 0).div
          (by fun_prop) (by simpa using hbc.ne')
    have hf : f 0=density z x := by
      unfold f
      simp only [mul_zero,sub_zero,add_zero]
      rw [max_eq_right (div_nonneg (sub_nonneg.mpr hx2.le) hbc.le),
        min_eq_right ((div_le_one₀ hbc).mpr (by linarith)),
        density,ite_eq_right (by push Not; exact ⟨hx1.le,hx2.le⟩),
        ite_eq_right hc,ite_eq_right hxc]
    rw [← hf]
    apply hC.tendsto.congr'
    filter_upwards [he0,Iio_mem_nhds (show 0<x-z.2.2 by linarith),
      Iio_mem_nhds (show 0<(z.2.1-z.2.2)/2 by positivity),
      Ioi_mem_nhds (show z.2.2-x<0 by linarith)] with e he h1 h2 h3
    change e < x-z.2.2 at h1
    change e < (z.2.1-z.2.2)/2 at h2
    change z.2.2-x < e at h3
    have h := abs_lt.mp he
    have hl := min_le_left (x-z.1) (z.2.1-x)
    have hr := min_le_right (x-z.1) (z.2.1-x)
    unfold upperDensity f
    rw [ite_eq_right (by push Not; constructor <;> linarith),ite_eq_right (by
      intro h; linarith [h.1]),ite_eq_left ⟨by linarith,by linarith⟩]

/-- Strict, measurable local square-root ratio envelope, including collision faces. -/
theorem compact_sqrt_separation (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (K : Set Param) (_hK : IsCompact K) (hdom : K ⊆ domain)
    {z : Param} (hz : z ∈ K) (hne : z ≠ p) :
    ∃ (U : Set Param) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g (law p) ∧
      (∀ᵐ x ∂law p, ∀ q ∈ K ∩ U, Real.sqrt (density q x / density p x) ≤ g x) ∧
      (∫ x, g x ∂law p) < 1 := by
  let ν := law p
  let := law_probability ha hb
  let : NullSingletonClass ν := by unfold ν law; infer_instance
  have hp : p ∈ domain := ⟨ha.trans hb,ha.le,hb.le⟩
  have hzD := hdom hz
  let w := z.2.1-z.1
  have hw : 0 < w := sub_pos.mpr hzD.1
  let e : ℕ → ℝ := fun n ↦ w/(4*((n:ℝ)+1))
  have he (n : ℕ) : 0 < e n := by dsimp [e]; positivity
  have hew (n : ℕ) : 4*e n ≤ w := by
    dsimp [e]
    rw [← mul_div_assoc,div_le_iff₀ (by positivity : 0 < 4*((n:ℝ)+1))]
    nlinarith [Nat.cast_nonneg (α := ℝ) n]
  have helim : Tendsto e atTop (𝓝 0) := by
    have hnat : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
      by
        simpa [Function.comp_def,Nat.cast_add,Nat.cast_one] using (tendsto_natCast_atTop_atTop (R := ℝ)).comp (tendsto_add_atTop_nat 1)
    have h := (hnat.const_mul_atTop (by norm_num : 0 < (4:ℝ))).inv_tendsto_atTop.const_mul w
    simpa [e,div_eq_mul_inv] using h
  let f : ℕ → ℝ → ℝ := fun n x ↦ Real.sqrt (upperDensity z (e n) x/density p x)
  have hf (n : ℕ) : Measurable (f n) :=
    Real.continuous_sqrt.measurable.comp ((upperDensity_measurable z (e n)).div (density_measurable p))
  let B : ℝ → ℝ := fun x ↦ 1+4/w*(density p x)⁻¹
  have hB : Integrable B ν := (integrable_const 1).add ((reciprocal_integrable ha hb).const_mul _)
  have hfb (n : ℕ) : ∀ᵐ x ∂ν, ‖f n x‖ ≤ B x := by
    filter_upwards [law_support ha hb] with x hx
    have hd := interior_density_positive ha hb hx.1 hx.2
    have hU := upperDensity_bounds (hew n) (he n) x
    have hq := div_nonneg hU.1 hd.le
    have hle := div_le_div_of_nonneg_right hU.2 hd.le
    have hsq := Real.sq_sqrt hq
    unfold B f
    rw [Real.norm_of_nonneg (Real.sqrt_nonneg _)]
    have heq : 4/w*(density p x)⁻¹ = 4/(z.2.1-z.1)/density p x := by dsimp [w]; ring
    rw [heq]
    nlinarith [sq_nonneg (Real.sqrt (upperDensity z (e n) x/density p x)-1),
      Real.sqrt_nonneg (upperDensity z (e n) x/density p x)]
  have hnotAtom (y : ℝ) : ∀ᵐ x ∂ν, x ≠ y := by
    rw [ae_iff]
    simp
  have hflim : ∀ᵐ x ∂ν, Tendsto (fun n ↦ f n x) atTop
      (𝓝 (Real.sqrt (density z x/density p x))) := by
    filter_upwards [hnotAtom z.1,hnotAtom z.2.1,hnotAtom z.2.2] with x h1 h2 h3
    exact Real.continuous_sqrt.continuousAt.tendsto.comp
      (((upperDensity_tendsto hzD h1 h2 h3).comp helim).div_const _)
  have hint := tendsto_integral_of_dominated_convergence B (fun n ↦ (hf n).aestronglyMeasurable)
    hB hfb hflim
  have hstrict := sqrt_ratio_strict ha hb hzD hne
  obtain ⟨n,hn⟩ := (hint.eventually (Iio_mem_nhds hstrict)).exists
  refine ⟨Metric.ball z (e n), f n, Metric.isOpen_ball,Metric.mem_ball_self (he n),
    hf n,hB.mono' (hf n).aestronglyMeasurable (hfb n),?_,hn⟩
  exact ae_of_all _ fun x q hq ↦ Real.sqrt_le_sqrt
    (div_le_div_of_nonneg_right (density_le_upper (hdom hq.1) (hew n) (he n) hq.2 x)
      (density_bounds hp x).1)

theorem sqrt_ratio_competitive {n : ℕ} {x : Fin n → ℝ} {p q : Param}
    (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (hx : ∀ i, x i ∈ Ioo p.1 p.2.1) (hq : q ∈ domain)
    (hmax : likelihood x p ≤ likelihood x q) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density q (x i)/density p (x i)) := by
  have ht (i : Fin n) : 0 < density p (x i) :=
    interior_density_positive ha hb (hx i).1 (hx i).2
  have hpos : 0 < likelihood x q :=
    (Finset.prod_pos fun i _ ↦ ht i).trans_le hmax
  have hqpos (i : Fin n) : 0 < density q (x i) := by
    by_contra! h
    have hz := le_antisymm h (density_bounds hq (x i)).1
    have hz' : likelihood x q = 0 := Finset.prod_eq_zero (Finset.mem_univ i) hz
    linarith
  have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ ht i) hmax
  unfold likelihood at hlog
  rw [Real.log_prod (fun i _ ↦ (ht i).ne'),Real.log_prod (fun i _ ↦ (hqpos i).ne')] at hlog
  let f (i : Fin n) := Real.sqrt (density q (x i)/density p (x i))
  have hf (i : Fin n) : 0 < f i := Real.sqrt_pos.mpr (div_pos (hqpos i) (ht i))
  have he (i : Fin n) : Real.log (f i) =
      (Real.log (density q (x i))-Real.log (density p (x i)))/2 := by
    unfold f
    rw [Real.log_sqrt (div_nonneg (hqpos i).le (ht i).le),Real.log_div (hqpos i).ne' (ht i).ne']
  have hsum : 0 ≤ ∑ i, Real.log (f i) := by
    simp_rw [he,← Finset.sum_div,Finset.sum_sub_distrib]
    linarith
  have hsub := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ Real.log_le_sub_one_of_pos (hf i))
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hsub
  change (n:ℝ) ≤ ∑ i, f i
  linarith

/-- Compact confinement plus local strict envelopes gives consistency.
The local envelopes include both collision faces. -/
theorem global_consistency (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) : Consistent P m.estimate p := by
  let := law_probability ha hb
  obtain ⟨K,hK,hdom,hcont⟩ := global_compact_containment ha hb s m hm
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  let A := K ∩ (Metric.ball p ε)ᶜ
  have hAc : IsCompact A := hK.inter_right Metric.isOpen_ball.isClosed_compl
  have hsep (z : A) := compact_sqrt_separation ha hb K hK hdom z.prop.1
    (show z.val ≠ p from fun h ↦ z.prop.2 (h ▸ Metric.mem_ball_self hε))
  choose U g ho hz hmm hgi hbound hgap using hsep
  obtain ⟨F,hF⟩ := hAc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  have hall : ∀ᵐ ω ∂P, ∀ i : F, Tendsto (fun n ↦ empiricalMean s (g i) n ω)
      atTop (𝓝 (∫ x, g i x ∂law p)) :=
    ae_all_iff.mpr fun i ↦ s.empiricalMean_tendsto_ae (hmm i) (hgi i)
  have henv : ∀ᵐ ω ∂P, ∀ (i : F) (j : ℕ), ∀ q ∈ K ∩ U i,
      Real.sqrt (density q (s.obs j ω)/density p (s.obs j ω)) ≤ g i (s.obs j ω) := by
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro j
    have h := hbound i
    rw [← (s.law j).map_eq] at h
    exact ae_of_ae_map (s.law j).aemeasurable h
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo p.1 p.2.1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ p.1 < x ∧ x < p.2.1) (by fun_prop)).mpr
      (law_support ha hb)
  have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 0 < n
    · exact (hm n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  let G (n : ℕ) : Set Ω := {ω | m.estimate n ω ∈ Metric.ball p ε}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact ((m.measurable_estimate n) Metric.isOpen_ball.measurableSet).nullMeasurableSet
    · filter_upwards [hcont,hall,henv,hsupp,hmax] with ω hSω hω henv' hx hmax'
      have hgood : ∀ᶠ n in atTop, ∀ i : F, empiricalMean s (g i) n ω < 1 :=
        eventually_all.mpr fun i ↦ (hω i).eventually (Iio_mem_nhds (hgap i))
      filter_upwards [hSω,hgood,eventually_gt_atTop (0:ℕ)] with n hnS hng hn
      by_contra hnot
      have hA : m.estimate n ω ∈ A := ⟨hnS,hnot⟩
      obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hA)
      obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
      let q := m.estimate n ω
      have hcompare : likelihood (fun j : Fin n ↦ s.obs j ω) p ≤
          likelihood (fun j : Fin n ↦ s.obs j ω) q :=
        (hmax' n hn).2 (show p ∈ domain from ⟨ha.trans hb,ha.le,hb.le⟩)
      have hsum := sqrt_ratio_competitive ha hb (fun j ↦ hx j) (hmax' n hn).1 hcompare
      have hsum' : (n:ℝ) ≤ ∑ j : Fin n, g i (s.obs j ω) := by
        apply hsum.trans
        apply Finset.sum_le_sum
        intro j _
        exact henv' ⟨i,hit⟩ j q ⟨hnS,hiU⟩
      have hmean : 1 ≤ empiricalMean s (g i) n ω := by
        unfold empiricalMean
        rw [smul_eq_mul, ← Fin.sum_univ_eq_sum_range]
        have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
        have hh := mul_le_mul_of_nonneg_left hsum' (inv_nonneg.mpr hn'.le)
        rwa [inv_mul_cancel₀ hn'.ne'] at hh
      exact (not_lt_of_ge hmean) (hng ⟨i,hit⟩)
  simpa only [G,Metric.mem_ball,Set.compl_ofPred,not_lt] using hG

/-- The empirical mode bound for every consistent sequence of global fits.
Only consistency is needed to discard the collision faces. -/
theorem mode_count_of_consistency (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) (hm : GlobalFits s m)
    (hc : Consistent P m.estimate p) :
    Tendsto (fun (n : ℕ) ↦ P {ω | ¬ (|(n:ℝ)⁻¹ *
      (∑ i ∈ Finset.range n, (if s.obs i ω ≤ (m.estimate n ω).2.2 then 1 else 0 : ℝ)) -
      ((m.estimate n ω).2.2-(m.estimate n ω).1)/
      ((m.estimate n ω).2.1-(m.estimate n ω).1)| ≤ (n:ℝ)⁻¹)}) atTop (𝓝 0) := by
  let δ := min (p.2.2-p.1) (p.2.1-p.2.2)/3
  have hδ : 0 < δ := div_pos (lt_min (sub_pos.mpr ha) (sub_pos.mpr hb)) (by norm_num)
  have hnear (q : Param) (hq : dist q p < δ) : q.1 < q.2.2 ∧ q.2.2 < q.2.1 := by
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hq
    have h1 := abs_lt.mp hq.1
    have h2 := abs_lt.mp hq.2.1
    have h3 := abs_lt.mp hq.2.2
    have h4 : 3*δ ≤ p.2.2-p.1 := by dsimp [δ]; linarith [min_le_left (p.2.2-p.1) (p.2.1-p.2.2)]
    have h5 : 3*δ ≤ p.2.1-p.2.2 := by dsimp [δ]; linarith [min_le_right (p.2.2-p.1) (p.2.1-p.2.2)]
    constructor <;> linarith
  have hprob := (tendstoInMeasure_iff_dist.mp hc) δ hδ
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hprob
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono_ae
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo p.1 p.2.1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ p.1 < x ∧ x < p.2.1) (by fun_prop)).mpr
      (law_support ha hb)
  filter_upwards [hm n hn,hsupp,sample_no_ties ha hb s] with ω hfit hx hinj
  intro hbad
  by_contra hnot
  have hdist : dist (m.estimate n ω) p < δ := lt_of_not_ge hnot
  let q := m.estimate n ω
  have hq := hnear q hdist
  have hcompare : likelihood (fun i : Fin n ↦ s.obs i ω) p ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    hfit.2 (show p ∈ domain from ⟨ha.trans hb,ha.le,hb.le⟩)
  have hpos : 0 < likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    (Finset.prod_pos fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ interior_density_positive
      ha hb (hx i).1 (hx i).2).trans_le hcompare
  have hfeas (i : Fin n) : q.1 < s.obs i ω ∧ s.obs i ω < q.2.1 := by
    have h := feasible_of_positive hpos i
    have hne1 : s.obs i ω ≠ q.1 := by
      intro he
      have hz : density q (s.obs i ω) = 0 := by
        rw [he,density_left hq.1 hq.2 le_rfl hq.1.le,sub_self,mul_zero]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    have hne2 : s.obs i ω ≠ q.2.1 := by
      intro he
      have hz : density q (s.obs i ω) = 0 := by
        rw [he,density_right hq.1 hq.2 hq.2.le le_rfl,sub_self,mul_zero]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    exact ⟨lt_of_le_of_ne h.1 hne1.symm,lt_of_le_of_ne h.2 hne2⟩
  have hbound := finite_mode_bound hn hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas
    (fun i j hij ↦ Fin.ext (hinj hij)) hfit.2
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (if s.obs i ω ≤ q.2.2 then 1 else 0 : ℝ))] at hbound
  apply hbad
  simpa [q,div_eq_mul_inv,mul_comm] using hbound

/-- Mode count bound unconditionally for every global fit, now that
compact Wald consistency has been discharged. -/
theorem global_mode_count (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) (hm : GlobalFits s m) :
    Tendsto (fun (n : ℕ) ↦ P {ω | ¬ (|(n:ℝ)⁻¹ *
      (∑ i ∈ Finset.range n, (if s.obs i ω ≤ (m.estimate n ω).2.2 then 1 else 0 : ℝ)) -
      ((m.estimate n ω).2.2-(m.estimate n ω).1)/
      ((m.estimate n ω).2.1-(m.estimate n ω).1)| ≤ (n:ℝ)⁻¹)}) atTop (𝓝 0) :=
  mode_count_of_consistency ha hb s m hm (global_consistency ha hb s m hm)

/-- Deterministic localization bridge: the mode error is bounded by
twice the total endpoint error plus twice the truth width times the
empirical CDF and count errors. No rate for the latter is presumed. -/
theorem mode_error_bound {a b c A B C F ε η : ℝ}
    (ha : a<c) (hb : c<b) (hA : A<B) (hAC : A≤C) (hCB : C≤B)
    (hnear1 : (a+c)/2 ≤ C) (hnear2 : C ≤ (b+c)/2)
    (hCDF : |F-(law (a,b,c)).real (Iic C)| ≤ ε)
    (hcount : |F-(C-A)/(B-A)| ≤ η) :
    |C-c| ≤ 2*(|A-a|+|B-b|)+2*(b-a)*(ε+η) := by
  have hwidth : 0 < b-a := by linarith
  have h1 := population_mode_inversion ha hb hnear1 hnear2
  rw [← cdf_eq_formula (p := (a,b,c)) ha hb (by linarith) (by linarith)] at h1
  have h2 := mode_fraction_perturbation (ha.trans hb) hA hAC hCB
  have h3 : |(law (a,b,c)).real (Iic C)-(C-a)/(b-a)| ≤
      ε+η+(|A-a|+|B-b|)/(b-a) := by
    calc
      _ = |((law (a,b,c)).real (Iic C)-F)+(F-(C-A)/(B-A))+
          ((C-A)/(B-A)-(C-a)/(b-a))| := by congr 1; ring
      _ ≤ |(law (a,b,c)).real (Iic C)-F|+|F-(C-A)/(B-A)|+
          |(C-A)/(B-A)-(C-a)/(b-a)| :=
        (abs_add_le _ _).trans (add_le_add_left (abs_add_le _ _) _)
      _ ≤ _ := by rw [abs_sub_comm ((law (a,b,c)).real (Iic C)) F]; linarith
  refine h1.trans ((mul_le_mul_of_nonneg_left h3 (by positivity)).trans_eq ?_)
  field_simp
  ring

/-- Inverse-information normalized oracle score. The left coordinate
has the inward-endpoint sign, the right the outward sign.
Using the full distance instead of its own branch introduces a
bounded centered correction, which must be controlled in linearization. -/
@[expose] noncomputable def oracleVector (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) : Param :=
  (-(2/leftSlope p)*Edge.score (law (0,p.2.1-p.1,p.2.2-p.1)) 2
      (rate n) n (fun i ↦ s.obs i ω-p.1) 0,
    (2/rightSlope p)*Edge.score (law (0,p.2.1-p.1,p.2.1-p.2.2)) 2
      (rate n) n (fun i ↦ p.2.1-s.obs i ω) 0,
    ((p.2.2-p.1)*(p.2.1-p.2.2))*normalizedScore s (modeScore p) n ω)

private theorem scale_normal_inverse {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {X : ℕ → Ω → ℝ} {d : ℝ} (hd : 0 < d)
    (h : TendstoInDistribution X atTop id (fun _ ↦ P) (gaussianReal 0 (1/d).toNNReal))
    (z : ℝ) (hz : z^2 = d^2) :
    TendstoInDistribution (fun n ω ↦ z*X n ω) atTop id (fun _ ↦ P)
      (gaussianReal 0 d.toNNReal) := by
  let g := fun x : ℝ ↦ z*x
  have hg : Continuous g := by unfold g; fun_prop
  have hclt := h.continuous_comp hg
  have hmap : (gaussianReal 0 (1/d).toNNReal).map g = gaussianReal 0 d.toNNReal := by
    unfold g
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    simp only [NNReal.coe_mul,Real.coe_toNNReal _ (by positivity : 0 ≤ 1/d),
      Real.coe_toNNReal _ hd.le]
    change z^2 * (1/d) = d
    rw [hz]
    field_simp
  refine ⟨hclt.forall_aemeasurable,aemeasurable_id,?_⟩
  simpa only [Measure.map_id,hmap,Function.comp_id,Function.comp_def,id_eq] using hclt.tendsto

private theorem rate_cross_scales :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*((rate n)⁻¹ * (rate n)⁻¹)) atTop (𝓝 0) ∧
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*((rate n)⁻¹ * (Real.sqrt (n:ℝ))⁻¹)) atTop (𝓝 0) := by
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have h1 := hlog.inv_tendsto_atTop
  have h2 := (Real.tendsto_sqrt_atTop.comp hlog).inv_tendsto_atTop
  constructor
  · refine h1.congr' ?_
    filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
    have hn0 : 0 < (n:ℝ) := by positivity
    have hn1 : 1 < (n:ℝ) := by exact_mod_cast (show 1<n by omega)
    have hl := Real.log_pos hn1
    unfold rate
    change (Real.log (n:ℝ))⁻¹ = _
    rw [← mul_inv, ← pow_two, Real.sq_sqrt (mul_nonneg hn0.le hl.le)]
    field_simp
  · refine h2.congr' ?_
    filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
    have hn0 : 0 < (n:ℝ) := by positivity
    have hn1 : 1 < (n:ℝ) := by exact_mod_cast (show 1<n by omega)
    have hl := Real.log_pos hn1
    change (Real.sqrt (Real.log (n:ℝ)))⁻¹ = _
    unfold rate
    rw [Real.sqrt_mul hn0.le, mul_inv]
    field_simp [Real.sqrt_pos.mpr hn0 |>.ne',Real.sqrt_pos.mpr hl |>.ne']
    rw [Real.sq_sqrt hn0.le]

/-- Joint score limit: finite cross moments and the mixed
normalizations force asymptotic characteristic factorization. -/
theorem joint_score_limit (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) :
    TendstoInDistribution (oracleVector s) atTop id (fun _ ↦ P) (limitLaw p) := by
  rcases p with ⟨a,b,c⟩
  change a<c at ha
  change c<b at hb
  let ν := law (a,b,c)
  let := law_probability (p := (a,b,c)) ha hb
  let L := (b-a)*(c-a)
  let R := (b-a)*(b-c)
  let M := (c-a)*(b-c)
  have hL : 0 < L := mul_pos (sub_pos.mpr (ha.trans hb)) (sub_pos.mpr ha)
  have hR : 0 < R := mul_pos (sub_pos.mpr (ha.trans hb)) (sub_pos.mpr hb)
  have hM : 0 < M := mul_pos (sub_pos.mpr ha) (sub_pos.mpr hb)
  let μa := ∫ x,x⁻¹ ∂law (0,b-a,c-a)
  let μb := ∫ x,x⁻¹ ∂law (0,b-a,b-c)
  let f := fun x : ℝ ↦ (x-a)⁻¹-μa
  let g := fun x : ℝ ↦ (b-x)⁻¹-μb
  let h := modeScore (a,b,c)
  let u := fun n ↦ -L*(rate n)⁻¹
  let v := fun n ↦ R*(rate n)⁻¹
  let w := fun n : ℕ ↦ M*(Real.sqrt (n:ℝ))⁻¹
  have hf : Measurable f := by dsimp [f]; fun_prop
  have hg : Measurable g := by dsimp [g]; fun_prop
  have hh := modeScore_measurable (a,b,c)
  have hfi : Integrable f ν := (left_inverse_integrable ha hb).sub (integrable_const _)
  have hgi : Integrable g ν := (right_inverse_integrable ha hb).sub (integrable_const _)
  have hhi : Integrable h ν := (mode_score_moments ha hb).1.integrable one_le_two
  have hfg : Integrable (fun x ↦ |f x| * |g x|) ν := by
    have hi : Integrable (fun x ↦ f x*g x) ν := by
      have hi := (((inverse_cross_integrable ha hb).sub ((left_inverse_integrable ha hb).const_mul μb)).sub
        ((right_inverse_integrable ha hb).const_mul μa)).add (integrable_const (μa*μb))
      apply hi.congr
      exact ae_of_all _ fun x ↦ by dsimp [f,g]; ring
    simpa only [abs_mul] using hi.abs
  have hmode (x : ℝ) : |h x| ≤ |1/(c-a)|+|1/(b-c)| := by
    unfold h modeScore
    split
    · simp only [neg_div,abs_neg]; linarith [abs_nonneg (1/(b-c))]
    · linarith [abs_nonneg (1/(c-a))]
  have hfh : Integrable (fun x ↦ |f x| * |h x|) ν := by
    apply (hfi.abs.const_mul (|1/(c-a)|+|1/(b-c)|)).mono_nonneg
      (((continuous_abs.measurable.comp hf).mul (continuous_abs.measurable.comp hh)).aestronglyMeasurable)
      (ae_of_all _ fun _ ↦ mul_nonneg (abs_nonneg _) (abs_nonneg _))
    exact ae_of_all _ fun x ↦ by
      change |f x| * |h x| ≤ (|1/(c-a)|+|1/(b-c)|)*|f x|
      rw [mul_comm _ (|f x|)]
      exact mul_le_mul_of_nonneg_left (hmode x) (abs_nonneg _)
  have hgh : Integrable (fun x ↦ |g x| * |h x|) ν := by
    apply (hgi.abs.const_mul (|1/(c-a)|+|1/(b-c)|)).mono_nonneg
      (((continuous_abs.measurable.comp hg).mul (continuous_abs.measurable.comp hh)).aestronglyMeasurable)
      (ae_of_all _ fun _ ↦ mul_nonneg (abs_nonneg _) (abs_nonneg _))
    exact ae_of_all _ fun x ↦ by
      change |g x| * |h x| ≤ (|1/(c-a)|+|1/(b-c)|)*|g x|
      rw [mul_comm _ (|g x|)]
      exact mul_le_mul_of_nonneg_left (hmode x) (abs_nonneg _)
  have huv : Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(|u n| * |v n|)) atTop (𝓝 0) := by
    have hl := rate_cross_scales.1.const_mul (L*R)
    rw [mul_zero] at hl
    refine hl.congr fun n ↦ ?_
    dsimp only [u,v]
    simp only [abs_mul,abs_neg,abs_of_pos hL,abs_of_pos hR,
      abs_of_nonneg (inv_nonneg.mpr (show 0 ≤ rate n from Real.sqrt_nonneg _))]
    ring
  have huw : Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(|u n| * |w n|)) atTop (𝓝 0) := by
    have hl := rate_cross_scales.2.const_mul (L*M)
    rw [mul_zero] at hl
    refine hl.congr fun n ↦ ?_
    dsimp only [u,w]
    simp only [abs_mul,abs_neg,abs_of_pos hL,abs_of_pos hM,
      abs_of_nonneg (inv_nonneg.mpr (show 0 ≤ rate n from Real.sqrt_nonneg _)),
      abs_of_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _))]
    ring
  have hvw : Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(|v n| * |w n|)) atTop (𝓝 0) := by
    have hl := rate_cross_scales.2.const_mul (R*M)
    rw [mul_zero] at hl
    refine hl.congr fun n ↦ ?_
    dsimp only [v,w]
    simp only [abs_mul,abs_of_pos hR,abs_of_pos hM,
      abs_of_nonneg (inv_nonneg.mpr (show 0 ≤ rate n from Real.sqrt_nonneg _)),
      abs_of_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _))]
    ring
  have left_eq n ω : rowSum s f u n ω = -L*Edge.score (law (0,b-a,c-a)) 2
      (rate n) n (fun i ↦ s.obs i ω-a) 0 := by
    simp only [rowSum,f,u,Edge.score,zero_add,add_zero,show (2:ℝ)-1=1 by norm_num,one_mul,
      mul_inv,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
      ← Finset.mul_sum,div_eq_mul_inv,μa]
    ring
  have right_eq n ω : rowSum s g v n ω = R*Edge.score (law (0,b-a,b-c)) 2
      (rate n) n (fun i ↦ b-s.obs i ω) 0 := by
    simp only [rowSum,g,v,Edge.score,zero_add,add_zero,show (2:ℝ)-1=1 by norm_num,one_mul,
      mul_inv,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
      ← Finset.mul_sum,div_eq_mul_inv,μb]
    ring
  have mode_eq n ω : rowSum s h w n ω = M*normalizedScore s (modeScore (a,b,c)) n ω := by
    simp [rowSum,w,h,normalizedScore,smul_eq_mul,mul_assoc]
  have hF : TendstoInDistribution (rowSum s f u) atTop id (fun _ ↦ P) (gaussianReal 0 L.toNNReal) := by
    have hc := left_critical_score ha hb s 0
    simp only [mul_zero] at hc
    have hclt := scale_normal_inverse hL hc (-L) (by ring)
    exact hclt.congr (fun n ↦ ae_of_all _ fun ω ↦ (left_eq n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have hG : TendstoInDistribution (rowSum s g v) atTop id (fun _ ↦ P) (gaussianReal 0 R.toNNReal) := by
    have hc := right_critical_score ha hb s 0
    simp only [mul_zero] at hc
    have hclt := scale_normal_inverse hR hc R rfl
    exact hclt.congr (fun n ↦ ae_of_all _ fun ω ↦ (right_eq n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have hH : TendstoInDistribution (rowSum s h w) atTop id (fun _ ↦ P) (gaussianReal 0 M.toNNReal) := by
    have hclt := scale_normal_inverse hM (mode_score_limit ha hb s) M rfl
    exact hclt.congr (fun n ↦ ae_of_all _ fun ω ↦ (mode_eq n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have hJ := joint_rowSum_of_cross s hf hg hh hfi hgi hhi hfg hfh hgh u v w huv huw hvw hF hG hH
  have hv := critical_variances (p := (a,b,c)) ha hb
  have hJ' : TendstoInDistribution (fun n ω ↦
      (rowSum s f u n ω,rowSum s g v n ω,rowSum s h w n ω))
      atTop id (fun _ ↦ P) (limitLaw (a,b,c)) := by
    simpa [limitLaw,hv.1,hv.2,L,R,M] using hJ
  refine hJ'.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  unfold oracleVector
  rw [left_eq,right_eq,mode_eq,hv.1,hv.2]

end Asymptotics.Endpoint.Triang
end
