module

public import Asymptotics.Families.DoubleParetoHeld
public import Asymptotics.Families.QuantileCrossing
public import Asymptotics.Reparam.Delta
import Mathlib.Analysis.SpecialFunctions.ExpDeriv

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.DoubleParetoHeld


variable {p : Parameter}

noncomputable def knotCDF (p : Parameter) (t : ℝ) : ℝ :=
  if t≤0 then (p 1/(p 0+p 1))*exp (p 0*t)
  else 1-(p 0/(p 0+p 1))*exp (-p 1*t)

theorem law_density :
    model.law p = volume.withDensity (fun y ↦ ENNReal.ofReal (exp (logDensity y p))) := by
  unfold ExpFamily.Model.law
  simp only [model_logDensity]
  rfl

theorem cdf_left (hp : p ∈ domain) {t : ℝ} (ht : t≤0) :
    (model.law p).real (Iic t) = p 1/(p 0+p 1)*exp (p 0*t) := by
  have ha := hp.1
  have hb := hp.2
  rw [law_density, measureReal_def, withDensity_apply _ measurableSet_Iic]
  rw [lintegral_congr_ae (g := fun y ↦ ENNReal.ofReal ((p 0*p 1/(p 0+p 1))*exp (p 0*y))) (by
    filter_upwards [ae_restrict_mem measurableSet_Iic] with y hy
    rw [exp_left hp ((show y≤t from hy).trans ht)])]
  rw [← ofReal_integral_eq_lintegral_ofReal ((integrableOn_exp_mul_Iic ha t).const_mul _)
    (ae_of_all _ fun _ ↦ by positivity), ENNReal.toReal_ofReal (by
      apply integral_nonneg; intro y; positivity),integral_const_mul,integral_exp_mul_Iic ha]
  field_simp

theorem cdf_right (hp : p ∈ domain) {t : ℝ} (ht : 0≤t) :
    (model.law p).real (Iic t) = 1-p 0/(p 0+p 1)*exp (-p 1*t) := by
  let := model.isProbabilityMeasure_law hp
  have ha := hp.1
  have hb := hp.2
  have hr : (model.law p).real (Ioi t) = p 0/(p 0+p 1)*exp (-p 1*t) := by
    rw [law_density,measureReal_def,withDensity_apply _ measurableSet_Ioi]
    rw [lintegral_congr_ae (g := fun y ↦ ENNReal.ofReal ((p 0*p 1/(p 0+p 1))*exp (-p 1*y))) (by
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
      rw [exp_right hp (ht.trans (show t<y from hy).le)])]
    rw [← ofReal_integral_eq_lintegral_ofReal ((integrableOn_exp_mul_Ioi (neg_neg_of_pos hb) t).const_mul _)
      (ae_of_all _ fun _ ↦ by positivity), ENNReal.toReal_ofReal (by
        apply integral_nonneg; intro y; positivity),integral_const_mul,integral_exp_mul_Ioi (neg_neg_of_pos hb)]
    field_simp
  rw [← hr, ← compl_Ioi,measureReal_compl measurableSet_Ioi]
  simp

theorem cdf_eq (hp : p ∈ domain) (t : ℝ) : (model.law p).real (Iic t) = knotCDF p t := by
  by_cases ht : t≤0
  · rw [knotCDF,ite_eq_left ht,cdf_left hp ht]
  · rw [knotCDF,ite_eq_right ht,cdf_right hp (le_of_lt (lt_of_not_ge ht))]

theorem cdf_lipschitz (hp : p ∈ domain) (x y : ℝ) (hxy : x≤y) :
    (model.law p).real (Iic y)-(model.law p).real (Iic x) ≤ (p 0*p 1/(p 0+p 1))*(y-x) := by
  let := model.isProbabilityMeasure_law hp
  have ha := hp.1
  have hb := hp.2
  let C := p 0*p 1/(p 0+p 1)
  have hC : 0<C := by dsimp [C]; positivity
  have hbound (z : ℝ) : exp (logDensity z p) ≤ C := by
    rcases le_total z 0 with hz | hz
    · rw [exp_left hp hz]
      exact mul_le_of_le_one_right hC.le (exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos ha.le hz))
    · rw [exp_right hp hz]
      exact mul_le_of_le_one_right hC.le (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hb.le) hz))
  rw [Endpoint.Triang.cdf_diff_interval hxy,law_density,withDensity_real_apply _ measurableSet_Ioc]
  have h : ∫⁻ z in Ioc x y, ENNReal.ofReal (exp (logDensity z p))
      ≤ ∫⁻ z in Ioc x y, ENNReal.ofReal C := by
    exact lintegral_mono fun z ↦ ENNReal.ofReal_le_ofReal (hbound z)
  rw [lintegral_const,Measure.restrict_apply_univ,Real.volume_Ioc] at h
  have htop : ENNReal.ofReal C*ENNReal.ofReal (y-x) ≠ ∞ :=
    ENNReal.mul_ne_top ENNReal.ofReal_ne_top ENNReal.ofReal_ne_top
  exact (ENNReal.toReal_mono htop h).trans_eq (by
    rw [ENNReal.toReal_mul,ENNReal.toReal_ofReal hC.le,ENNReal.toReal_ofReal (sub_nonneg.mpr hxy)])


theorem cdf_cross (hp : p ∈ domain) (ε : ℝ) (hε : 0<ε) :
    (model.law p).real (Iic (-ε)) < p 1/(p 0+p 1) ∧
      p 1/(p 0+p 1) < (model.law p).real (Iic ε) := by
  have ha := hp.1
  have hb := hp.2
  rw [cdf_left hp (neg_nonpos.mpr hε.le),cdf_right hp hε.le]
  have hτ : p 1/(p 0+p 1) = 1-p 0/(p 0+p 1) := by field_simp; ring
  constructor
  · exact mul_lt_of_lt_one_right (by positivity)
      (exp_lt_one_iff.mpr (mul_neg_of_pos_of_neg ha (neg_neg_of_pos hε)))
  · rw [hτ]
    have he := mul_lt_of_lt_one_right (show 0 < p 0/(p 0+p 1) by positivity)
      (exp_lt_one_iff.mpr (mul_neg_of_neg_of_pos (neg_neg_of_pos hb) hε))
    linarith


set_option maxHeartbeats 300000 in
theorem cdf_derivative (hp : p ∈ domain) :
    HasDerivAt (fun t ↦ (model.law p).real (Iic t)) (p 0*p 1/(p 0+p 1)) 0 := by
  have ha := hp.1
  have hb := hp.2
  let L := fun t : ℝ ↦ (p 1/(p 0+p 1))*exp (p 0*t)
  let R := fun t : ℝ ↦ 1-(p 0/(p 0+p 1))*exp (-p 1*t)
  have hL : HasDerivAt L (p 0*p 1/(p 0+p 1)) 0 := by
    have h := ((((hasDerivAt_id (0:ℝ)).const_mul (p 0)).exp).const_mul (p 1/(p 0+p 1)))
    simp only [id_eq,mul_zero,exp_zero,mul_one,one_mul] at h
    have he : p 1/(p 0+p 1)*p 0 = p 0*p 1/(p 0+p 1) := by ring
    rw [he] at h
    exact h
  have hR : HasDerivAt R (p 0*p 1/(p 0+p 1)) 0 := by
    have h := (((((hasDerivAt_id (0:ℝ)).const_mul (-p 1)).exp).const_mul (p 0/(p 0+p 1))).const_sub 1)
    simp only [id_eq,mul_zero,exp_zero,mul_one,one_mul] at h
    have he : -(p 0/(p 0+p 1)*(-p 1)) = p 0*p 1/(p 0+p 1) := by ring
    rw [he] at h
    exact h
  have hL' : HasDerivWithinAt (fun t ↦ (model.law p).real (Iic t)) (p 0*p 1/(p 0+p 1)) (Iic 0) 0 :=
    hL.hasDerivWithinAt.congr (fun t ht ↦ (cdf_left hp ht)) (cdf_left hp le_rfl)
  have hR' : HasDerivWithinAt (fun t ↦ (model.law p).real (Iic t)) (p 0*p 1/(p 0+p 1)) (Ici 0) 0 :=
    hR.hasDerivWithinAt.congr (fun t ht ↦ (cdf_right hp ht)) (cdf_right hp le_rfl)
  have h := hL'.union hR'
  rw [Iic_union_Ici,hasDerivWithinAt_univ] at h
  exact h

set_option maxHeartbeats 300000 in
theorem cdf_remainder (hp : p ∈ domain) :
    ∀ ε>0, ∃ δ>0, ∀ t, |t-0|<δ →
      |(model.law p).real (Iic t)-p 1/(p 0+p 1)-(p 0*p 1/(p 0+p 1))*(t-0)|≤ε*|t-0| := by
  intro ε hε
  have h := (Asymptotics.isLittleO_iff.mp (cdf_derivative hp).isLittleO) hε
  obtain ⟨δ,hδ,hsub⟩ := Metric.mem_nhds_iff.mp h
  refine ⟨δ,hδ,fun t ht ↦ ?_⟩
  have ht' : t ∈ Metric.ball 0 δ := by simpa [Metric.mem_ball,Real.dist_eq] using ht
  have hh := hsub ht'
  rw [cdf_left hp le_rfl, mul_zero, exp_zero, mul_one] at hh
  simpa only [Set.mem_ofPred_eq,Real.norm_eq_abs,smul_eq_mul,mul_comm] using hh

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem sample_no_ties (hp : p ∈ domain) (s : IIDSample P (model.law p)) :
    ∀ᵐ ω ∂P, Function.Injective (fun i ↦ s.obs i ω) := by
  let := model.isProbabilityMeasure_law hp
  let ν := model.law p
  let : NullSingletonClass ν := by dsimp [ν]; rw [law_density]; infer_instance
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


open UnivariateML.DoublePareto (countBelow countAtOrBelow)

theorem fin_knot_likelihood {n : ℕ} (hn : 0<n) (z : Fin n → ℝ) (t : ℝ) :
    finLogLikelihood (fun x t ↦ logDensity (x-t) p) z t =
      (n:ℝ)*UnivariateML.DoublePareto.logLik z t (p 0) (p 1) := by
  unfold finLogLikelihood logDensity UnivariateML.DoublePareto.logLik
    UnivariateML.DoublePareto.objective UnivariateML.DoublePareto.left
    UnivariateML.DoublePareto.right UnivariateML.DoublePareto.mean
  simp only [neg_sub,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
    nsmul_eq_mul,← Finset.mul_sum]
  field_simp [show (n:ℝ)≠0 by exact_mod_cast hn.ne']

theorem finite_knot_count (hp : p ∈ domain) {n : ℕ} (hn : 0<n) (z : Fin n → ℝ)
    (hinj : Function.Injective z) (t : ℝ)
    (hm : IsMaxOn (finLogLikelihood (fun x t ↦ logDensity (x-t) p) z) univ t) :
    |(∑ i, (if z i ≤ t then (1:ℝ) else 0))/(n:ℝ)-p 1/(p 0+p 1)| ≤ (n:ℝ)⁻¹ := by
  classical
  have ha := hp.1
  have hb := hp.2
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hsum : 0 < p 0+p 1 := add_pos ha hb
  have hmax : IsMaxOn (fun t ↦ UnivariateML.DoublePareto.logLik z t (p 0) (p 1)) univ t := by
    intro u hu
    have h : finLogLikelihood (fun x t ↦ logDensity (x-t) p) z u ≤
        finLogLikelihood (fun x t ↦ logDensity (x-t) p) z t := hm hu
    change UnivariateML.DoublePareto.logLik z u (p 0) (p 1) ≤ UnivariateML.DoublePareto.logLik z t (p 0) (p 1)
    rw [fin_knot_likelihood hn,fin_knot_likelihood hn] at h
    exact le_of_mul_le_mul_left h hn'
  obtain ⟨hl,hr⟩ := (UnivariateML.DoublePareto.held_rates_maximizers z hn ha hb t).mp hmax
  have hcount : (countAtOrBelow z t : ℝ) ≤ (countBelow z t : ℝ)+1 := by
    have he : (Finset.univ.filter (fun i : Fin n ↦ z i ≤ t)) =
        (Finset.univ.filter (fun i : Fin n ↦ z i < t)) ∪ (Finset.univ.filter (fun i : Fin n ↦ z i = t)) := by
      ext i; simp [le_iff_lt_or_eq]
    have hcard : (Finset.univ.filter (fun i : Fin n ↦ z i = t)).card ≤ 1 := by
      apply Finset.card_le_one.mpr
      intro i hi j hj
      exact hinj ((Finset.mem_filter.mp hi).2.trans (Finset.mem_filter.mp hj).2.symm)
    have h := (Finset.card_union_le (Finset.univ.filter (fun i : Fin n ↦ z i < t))
      (Finset.univ.filter (fun i : Fin n ↦ z i = t))).trans (Nat.add_le_add_left hcard _)
    unfold countAtOrBelow countBelow
    rw [he]
    exact_mod_cast h
  have hbelow := (le_div_iff₀ hsum).mpr (by simpa only [mul_comm] using hl)
  have habove := (div_le_iff₀ hsum).mpr (by simpa only [mul_comm] using hr)
  rw [show (∑ i, (if z i ≤ t then (1:ℝ) else 0)) = (countAtOrBelow z t : ℝ) by
    simp [countAtOrBelow]]
  apply abs_le.mpr
  constructor
  · have h0 : p 1/(p 0+p 1) ≤ (countAtOrBelow z t : ℝ)/(n:ℝ) := by
      apply (le_div_iff₀ hn').mpr
      calc
        _ = p 1 * (n:ℝ)/(p 0+p 1) := by ring
        _ ≤ _ := by simpa only [mul_comm] using habove
    linarith [inv_nonneg.mpr hn'.le]
  · have h0 : (countBelow z t : ℝ)/(n:ℝ) ≤ p 1/(p 0+p 1) := by
      apply (div_le_iff₀ hn').mpr
      calc
        _ ≤ p 1 * (n:ℝ)/(p 0+p 1) := by simpa only [mul_comm] using hbelow
        _ = _ := by ring
    have h1 := div_le_div_of_nonneg_right hcount hn'.le
    rw [add_div,one_div] at h1
    linarith

theorem knot_count (hp : p ∈ domain) (s : IIDSample P (model.law p))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability s (fun x t ↦ logDensity (x-t) p) univ m) :
    QuantileCrossing.Fits s m (p 1/(p 0+p 1)) := by
  let := model.isProbabilityMeasure_law hp
  unfold QuantileCrossing.Fits MaximizesInProbability at *
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞))) hm
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [sample_no_ties hp s] with ω hinj
  intro hbad hfit
  have h : IsMaxOn (finLogLikelihood (fun x t ↦ logDensity (x-t) p) (fun i : Fin n ↦ s.obs i ω))
      univ (m.estimate n ω) := by
    intro u hu
    simpa only [← sampleLogLikelihood_eq_fin] using hfit.2 hu
  have hh := finite_knot_count hp hn (fun i : Fin n ↦ s.obs i ω)
    (fun i j hij ↦ Fin.ext (hinj hij)) _ h
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (if s.obs i ω ≤ m.estimate n ω then 1 else 0 : ℝ))] at hh
  exact hbad (by simpa only [Endpoint.Triang.ecdf,Endpoint.Triang.countSet,indicator_apply,mem_Iic,
    div_eq_mul_inv,mul_comm] using hh)

/-- Both rates fixed: the log kink has information equal to the product of
the two rates. This theorem is centered at the true log scale. -/
theorem logScale_mle_limit (hp : p ∈ domain) (s : IIDSample P (model.law p))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability s (fun x t ↦ logDensity (x-t) p) univ m) :
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop id (fun _ ↦ P)
      (gaussianReal 0 (1/(p 0*p 1)).toNNReal) := by
  let := model.isProbabilityMeasure_law hp
  have ha := hp.1
  have hb := hp.2
  have hC : 0 < p 0*p 1/(p 0+p 1) := by positivity
  have h := QuantileCrossing.mle_limit s m (knot_count hp s m hm)
    (fun ε hε ↦ by simpa using cdf_cross hp ε hε) hC hC.le (cdf_lipschitz hp)
    (by rw [cdf_left hp le_rfl]; simp) (cdf_remainder hp)
  have he : (p 1/(p 0+p 1))*(1-p 1/(p 0+p 1))/(p 0*p 1/(p 0+p 1))^2 =
      1/(p 0*p 1) := by field_simp; ring
  rwa [he] at h


/-- Held positive rates, free scale in physical observation coordinates. -/
theorem scale_mle_limit (hp : p ∈ domain) {c : ℝ} (hc : 0<c)
    (sample : IIDSample P (physicalLaw c p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ physicalLogDensity t x p) (Ioi 0) m) :
    Consistent P m.estimate c ∧
    TendstoInDistribution (rootNError m.estimate c) atTop id (fun _ ↦ P)
      (gaussianReal 0 (c^2/(p 0*p 1)).toNNReal) := by
  let s := encodeSample hc sample
  let ms : EstimatorSequence Ω ℝ := ⟨fun n ω ↦ log (m.estimate n ω/c),
    fun n ↦ ((m.measurable_estimate n).div_const c).log⟩
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < sample.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply ((sample.law i).ae_iff (p := fun x ↦ 0<x) (by fun_prop)).mpr
    unfold physicalLaw
    rw [ae_map_iff (by fun_prop : Measurable (fun y : ℝ ↦ c*exp y)).aemeasurable measurableSet_Ioi]
    exact ae_of_all _ fun y ↦ mul_pos hc (exp_pos y)
  have hobs (i : ℕ) (ω : Ω) : s.obs i ω = log (sample.obs i ω/c) := rfl
  have hEq (n : ℕ) (ω : Ω) (hx : ∀ i, 0 < sample.obs i ω) (q : ℝ) (hq : 0<q) :
      sampleLogLikelihood s (fun x t ↦ logDensity (x-t) p) n ω (log (q/c)) =
        sampleLogLikelihood sample (fun x t ↦ physicalLogDensity t x p) n ω q+
          ∑ i ∈ Finset.range n, log (sample.obs i ω) := by
    unfold sampleLogLikelihood
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    simp only [hobs,physicalLogDensity,sub_add_cancel]
    congr 1
    rw [log_div (ne_of_gt (hx i)) hc.ne',log_div hq.ne' hc.ne',log_div (ne_of_gt (hx i)) hq.ne']
    ring
  have hms : MaximizesInProbability s (fun x t ↦ logDensity (x-t) p) univ ms := by
    unfold MaximizesInProbability at hm ⊢
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞))) hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono_ae
    filter_upwards [hsupp] with ω hx
    intro hbad hfit
    have hpos : 0<m.estimate n ω := hfit.1
    apply hbad
    refine ⟨mem_univ _,?_⟩
    intro t _
    let q := c*exp t
    have hq : 0<q := mul_pos hc (exp_pos t)
    have ht : log (q/c)=t := by dsimp [q]; rw [show c*exp t/c=exp t by field_simp,log_exp]
    change sampleLogLikelihood s (fun x t ↦ logDensity (x-t) p) n ω t ≤
      sampleLogLikelihood s (fun x t ↦ logDensity (x-t) p) n ω (log (m.estimate n ω/c))
    rw [← ht,hEq n ω hx q hq,hEq n ω hx _ hpos]
    exact add_le_add_left (hfit.2 (show q∈Ioi 0 from hq)) _
  have h := (logScale_mle_limit hp s ms hms).2
  let φ := fun t : ℝ ↦ c*exp t
  have hd : HasDerivAt φ c 0 := by simpa [φ] using (hasDerivAt_exp (0:ℝ)).const_mul c
  have H := Reparam.delta_method (m := ms) hd.hasFDerivAt (by fun_prop : Measurable φ) h
  have H' : TendstoInDistribution (rootNError (fun n ↦ φ ∘ ms.estimate n) c)
      atTop id (fun _ ↦ P) (gaussianReal 0 (c^2/(p 0*p 1)).toNNReal) := by
    have he : φ 0 = c := by simp [φ]
    rw [he] at H
    refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
    have hmap : (gaussianReal 0 (1/(p 0*p 1)).toNNReal).map
        ((ContinuousLinearMap.toSpanSingleton ℝ c) ∘ id) =
        gaussianReal 0 (c^2/(p 0*p 1)).toNNReal := by
      rw [show ((ContinuousLinearMap.toSpanSingleton ℝ c) ∘ id) =
        (fun x : ℝ ↦ c*x) by ext x; simp [mul_comm]]
      rw [gaussianReal_map_const_mul,mul_zero]
      congr 1
      apply NNReal.eq
      have ha := hp.1
      have hb := hp.2
      simp only [NNReal.coe_mul,NNReal.coe_mk,Real.coe_toNNReal _ (by positivity : 0≤1/(p 0*p 1)),
        Real.coe_toNNReal _ (by positivity : 0≤c^2/(p 0*p 1))]
      ring
    simpa only [Measure.map_id,hmap] using H.tendsto
  have herr : TendstoInMeasure P (fun n ω ↦ rootNError m.estimate c n ω-
      rootNError (fun n ↦ φ ∘ ms.estimate n) c n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    unfold MaximizesInProbability at hm
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞))) hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hfit
    have hpos : 0<m.estimate n ω := hfit.1
    have he : φ (ms.estimate n ω) = m.estimate n ω := by
      dsimp [φ,ms]
      rw [exp_log (div_pos hpos hc)]; field_simp
    change ε ≤ ‖rootNError m.estimate c n ω-
      rootNError (fun n ↦ φ ∘ ms.estimate n) c n ω-0‖ at hw
    simp only [rootNError,Function.comp_apply,he,sub_self,norm_zero] at hw
    exact (not_le_of_gt hε) hw
  have hdist := limit_of_sub_tendstoInMeasure H'
    (fun n ↦ (measurable_const.mul ((m.measurable_estimate n).sub_const c)).aemeasurable) herr
  exact ⟨consistent_of_rootN_limit hdist,hdist⟩

end Asymptotics.DoubleParetoHeld
end
