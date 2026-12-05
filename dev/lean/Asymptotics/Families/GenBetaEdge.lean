module

public import Asymptotics.Families.NSBetaEdge
public import Asymptotics.Families.GenBetaMovingLaw
public import Asymptotics.Families.NSBetaJointLimit
public import Asymptotics.Families.NSBetaOneEdgeLocal
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaEdge

open GenBetaMoving GenBetaPowerLocal
local notation "V" => GenBetaPowerLocal.V

noncomputable def coefficient (p : V) :=
  exp (log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2))*(p 0)^(p 2-1)

theorem positive_gap_formula {p : V} {t x : ℝ} (ht : t<x) (hp : p∈positiveDomain) :
    density t p x = exp (log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)) *
      exp (-p 0*p 1*(x-t))*(1-exp (-(p 0*(x-t))))^(p 2-1) := by
  have hd := sub_pos.mpr ht
  have hb : 0<1-exp (-(p 0*(x-t))) := by
    rw [sub_pos,← exp_zero]
    exact exp_lt_exp.mpr (by linarith [mul_pos hp.1 hd])
  rw [density,ite_eq_left ht,GenBetaPowerLocal.logDensity,Kumar.base,exp_log hd,
    Real.rpow_def_of_pos hb,← exp_add,← exp_add]
  congr 1
  ring

theorem density_ratio {p : V} (hp : p∈positiveDomain) :
    Tendsto (fun d : ℝ ↦ density 0 p d/(coefficient p*d^(p 2-1)))
      (𝓝[>] 0) (𝓝 1) := by
  have hbase : Tendsto (fun d : ℝ ↦ (1-exp (-(p 0*d)))/d)
      (𝓝[>] 0) (𝓝 (p 0)) := by
    simpa only [Real.rpow_one] using Edge.gev_tail_ratio hp.1 (α:=1) one_pos
  have hbase' := (Real.continuousAt_rpow_const (p 0) (p 2-1)
    (Or.inl hp.1.ne')).tendsto.comp hbase
  have he : Tendsto (fun d : ℝ ↦ exp (-p 0*p 1*d)) (𝓝[>] 0) (𝓝 1) := by
    simpa [Function.comp_def, Pi.mul_apply] using ((continuous_exp.comp (continuous_const.mul continuous_id :
      Continuous (fun d : ℝ ↦ (-p 0*p 1)*d))).continuousAt (x:=0)).tendsto.mono_left
        (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
  have hl := (he.mul hbase').div_const ((p 0)^(p 2-1))
  rw [one_mul,div_self (Real.rpow_pos_of_pos hp.1 _).ne'] at hl
  apply hl.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  rw [positive_gap_formula hd hp,sub_zero,coefficient]
  have hb : 0<1-exp (-(p 0*d)) := by
    rw [sub_pos,← exp_zero]
    exact exp_lt_exp.mpr (by linarith [mul_pos hp.1 hd])
  change exp (-p 0*p 1*d)*((1-exp (-(p 0*d)))/d)^(p 2-1)/(p 0)^(p 2-1) = _
  rw [Real.div_rpow hb.le hd.le]
  field_simp [exp_ne_zero _,(Real.rpow_pos_of_pos hp.1 _).ne',
    (Real.rpow_pos_of_pos hd _).ne']

theorem edge {p : V} (hp : p∈positiveDomain) :
    Edge.EdgeLaw (physicalLaw 0 p) (coefficient p/p 2) (p 2) ∧
    Edge.EdgeDensity (physicalLaw 0 p) (coefficient p/p 2) (p 2) (density 0 p) :=
  SupportEdge.edge_of_density hp.2.2 (mul_pos (exp_pos _) (Real.rpow_pos_of_pos hp.1 _))
    (density_measurable hp 0) (density_nonneg 0 p)
    (fun x hx ↦ by simp [density,not_lt.mpr hx])
    (physicalLaw_probability hp 0) (density_ratio hp)

theorem threshold_strictMono {p : V} (hp : p∈positiveDomain) (ha : p 2≤1) (x : ℝ) :
    StrictMonoOn (fun t ↦ density t p x) (Iio x) := by
  intro t ht u hu htu
  change density t p x < density u p x
  rw [positive_gap_formula ht hp,positive_gap_formula hu hp]
  have hd : 0<x-t := sub_pos.mpr ht
  have he : 0<x-u := sub_pos.mpr hu
  have hb (d : ℝ) (h : 0<d) : 0<1-exp (-(p 0*d)) := by
    rw [sub_pos,← exp_zero]
    exact exp_lt_exp.mpr (by linarith [mul_pos hp.1 h])
  have hex : exp (-p 0*p 1*(x-t)) < exp (-p 0*p 1*(x-u)) := by
    apply exp_lt_exp.mpr
    nlinarith [mul_pos (mul_pos hp.1 hp.2.1) (sub_pos.mpr htu)]
  have hbase : 1-exp (-(p 0*(x-u))) ≤ 1-exp (-(p 0*(x-t))) := by
    apply sub_le_sub_left
    apply exp_le_exp.mpr
    nlinarith [mul_pos hp.1 (sub_pos.mpr htu)]
  apply mul_lt_mul_of_pos_of_nonneg'
  · exact mul_lt_mul_of_pos_left hex (exp_pos _)
  · exact Real.rpow_le_rpow_of_nonpos (hb _ he) hbase (by linarith)
  · exact Real.rpow_pos_of_pos (hb _ hd) _
  · positivity

theorem likelihood_strictMono {n : ℕ} (hn : 0<n) {p : V} (hp : p∈positiveDomain)
    (ha : p 2≤1) (x : Fin n → ℝ) {m : ℝ} (hm : ∀ i, m≤x i) :
    StrictMonoOn (fun t ↦ ∏ i, density t p (x i)) (Iio m) :=
  SupportEdge.product_strictMono hn
    (fun i ↦ (threshold_strictMono hp ha (x i)).mono (Iio_subset_Iio (hm i)))
    (fun i _t ht ↦ density_pos p (ht.trans_le (hm i)))

theorem likelihood_spike {n : ℕ} {p : V} (hp : p∈positiveDomain)
    (ha : p 2<1) (x : Fin n → ℝ) (j : Fin n) {m : ℝ}
    (hm : ∀ i, m≤x i) (hj : x j=m) :
    Tendsto (fun d : ℝ ↦ ∏ i, density (m-d) p (x i)) (𝓝[>] 0) atTop := by
  apply SupportEdge.product_spike j
    (fun i ↦ (threshold_strictMono hp ha.le (x i)).mono (Iio_subset_Iio (hm i)))
    (fun i _t ht ↦ density_pos p (ht.trans_le (hm i)))
  have hC : 0<coefficient p := mul_pos (exp_pos _) (Real.rpow_pos_of_pos hp.1 _)
  apply (SupportEdge.spike hC ha (density_ratio hp)).congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  rw [hj,density,ite_eq_left (show 0<d from hd),density,ite_eq_left (show m-d<m by linarith [show 0<d from hd]),
    sub_sub_cancel,sub_zero]

theorem unit_likelihood_bound {n : ℕ} {p : V} (hp : p∈positiveDomain)
    (ha : p 2=1) (x : Fin n → ℝ) (t : ℝ) :
    (∏ i, density t p (x i))≤(coefficient p)^n := by
  have he (i : Fin n) : density t p (x i)≤coefficient p := by
    by_cases hx : t<x i
    · rw [positive_gap_formula hx hp,coefficient,ha,sub_self,Real.rpow_zero,
        Real.rpow_zero,mul_one,mul_one]
      have h : exp (-p 0*p 1*(x i-t))≤1 := exp_le_one_iff.mpr
        (by linarith [mul_pos (mul_pos hp.1 hp.2.1) (sub_pos.mpr hx)])
      nth_rw 2 [← mul_one (exp (log (p 0)-UnivariateML.Beta.logBeta (p 1,1)))]
      exact mul_le_mul_of_nonneg_left h (exp_pos _).le
    · rw [density,ite_eq_right hx]
      exact (mul_pos (exp_pos _) (Real.rpow_pos_of_pos hp.1 _)).le
  calc
    _ ≤ ∏ _ : Fin n, coefficient p :=
      Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg _ _ _) (fun i _ ↦ he i)
    _ = _ := by simp

end Asymptotics.GenBetaEdge

namespace Asymptotics.GenBetaEdge

open GenBetaMoving GenBetaPowerLocal
local notation "V" => GenBetaPowerLocal.V

/-- Exact beta distance experiment when the power is held. -/
theorem powered_distance_law {p : V} (hp : p∈positiveDomain) :
    (physicalLaw 0 p).map (fun x ↦ 1-exp (-(p 0*x)))=betaMeasure (p 2) (p 1) := by
  rw [physicalLaw_map,Measure.map_map (by fun_prop) (by fun_prop)]
  simp only [Function.comp_def,zero_add]
  rw [← NSBetaJoint.betaMeasure_reflect hp.2.1 hp.2.2,
    ← NSBetaOneEdge.beta_pushforward hp,Measure.map_map (by fun_prop) (by fun_prop)]
  rfl

noncomputable def poweredSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (hp : p∈positiveDomain) (sample : IIDSample P (physicalLaw 0 p)) :
    IIDSample P (betaMeasure (p 2) (p 1)) :=
  powered_distance_law hp ▸ Threshold.mapSample sample (fun x ↦ 1-exp (-(p 0*x))) (by fun_prop)

theorem poweredSample_obs {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (hp : p∈positiveDomain) (sample : IIDSample P (physicalLaw 0 p))
    (i : ℕ) (w : Ω) :
    (poweredSample hp sample).obs i w=1-exp (-(p 0*sample.obs i w)) := by
  unfold poweredSample
  exact SupportEdge.transport_obs (powered_distance_law hp) _ i w

/-- The varying-threshold density, up to data-only constant, is the
beta width log likelihood in the powered endpoint coordinate. -/
theorem logDensity_power_width {p : V} (hp : p∈positiveDomain) {t x : ℝ} (hx : t<x) :
    log (density t p x) =
      log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 0*p 1*x
        +(p 2-1)*log (exp (-(p 0*t))-exp (-(p 0*x)))
        -(p 2+p 1-1)*log (exp (-(p 0*t))) := by
  rw [positive_gap_formula hx hp]
  have hb : 0<1-exp (-(p 0*(x-t))) := by
    rw [sub_pos,← exp_zero]
    exact exp_lt_exp.mpr (by linarith [mul_pos hp.1 (sub_pos.mpr hx)])
  rw [log_mul (mul_pos (exp_pos _) (exp_pos _)).ne' (Real.rpow_pos_of_pos hb _).ne',
    log_mul (exp_ne_zero _) (exp_ne_zero _),log_exp,log_exp,Real.log_rpow hb,log_exp]
  have hgap : exp (-(p 0*t))-exp (-(p 0*x)) =
      exp (-(p 0*t))*(1-exp (-(p 0*(x-t)))) := by
    rw [mul_sub,mul_one,← exp_add]
    congr 2
    ring
  rw [hgap,log_mul (exp_ne_zero _) hb.ne',log_exp]
  ring

theorem logLik_power_width {n : ℕ} {p : V} (hp : p∈positiveDomain)
    (x : Fin n → ℝ) {t : ℝ} (hx : ∀ i, t<x i) :
    (∑ i, log (density t p (x i))) =
      (∑ i, (log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 0*p 1*x i)) +
      NSBetaEdge.widthLogLik (p 2) (p 1) (fun i ↦ 1-exp (-(p 0*x i))) (exp (-(p 0*t))) := by
  simp_rw [logDensity_power_width hp (hx _)]
  unfold NSBetaEdge.widthLogLik
  simp only [sub_sub_cancel,Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

noncomputable def thresholdFit {n : ℕ} (p : V) (x : Fin n → ℝ) :=
  -log (NSBetaEdge.widthFit (p 2) (p 1) (fun i ↦ 1-exp (-(p 0*x i))))/p 0

theorem thresholdFit_max {n : ℕ} (hn : 0<n) {p : V} (hp : p∈positiveDomain)
    (ha : 1<p 2) (x : Fin n → ℝ) :
    (∀ i, thresholdFit p x<x i) ∧
      ∀ t, (∀ i, t<x i) → t≠thresholdFit p x →
        (∑ i, log (density t p (x i))) <
          ∑ i, log (density (thresholdFit p x) p (x i)) := by
  let d : Fin n → ℝ := fun i ↦ 1-exp (-(p 0*x i))
  let W := NSBetaEdge.widthFit (p 2) (p 1) d
  have h := NSBetaEdge.widthFit_strict_max hn ha hp.2.1 d (fun i ↦ by dsimp [d]; linarith [exp_pos (-(p 0*x i))])
  have hW : 0<W := (exp_pos (-(p 0*x ⟨0,hn⟩))).trans (by simpa [d] using h.1 ⟨0,hn⟩)
  have he : exp (-(p 0*thresholdFit p x))=W := by
    unfold thresholdFit
    change exp (-(p 0*(-log W/p 0)))=W
    rw [show -(p 0*(-log W/p 0))=log W by field_simp [hp.1.ne'],exp_log hW]
  have hf (i : Fin n) : thresholdFit p x<x i := by
    have h' : exp (-(p 0*x i))<W := by simpa [d] using h.1 i
    rw [← he,exp_lt_exp] at h'
    have h0 : (0:ℝ)<p 0 := hp.1
    by_contra! H
    linarith [mul_le_mul_of_nonneg_left H h0.le]
  refine ⟨hf,fun t ht hne ↦ ?_⟩
  rw [logLik_power_width hp x ht,logLik_power_width hp x hf,he]
  apply add_lt_add_right
  apply h.2
  · intro i
    dsimp [d]
    rw [sub_sub_cancel,exp_lt_exp]
    exact neg_lt_neg (mul_lt_mul_of_pos_left (ht i) hp.1)
  · intro H
    apply hne
    change exp (-(p 0*t))=W at H
    rw [← he] at H
    exact (mul_left_cancel₀ (show p 0≠0 from hp.1.ne')) (neg_inj.mp (exp_injective H))

/-- Fractional limit for the actual held-power endpoint in the powered
reported scale coordinate. -/
theorem held_power_fractional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈positiveDomain) (ha : 1<p 2) (hb : p 2<2)
    (sample : IIDSample P (physicalLaw 0 p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    TendstoInDistribution (NSBetaEdge.widthStatistic (poweredSample hp sample)
      (Edge.scale (NSBetaEdge.coefficient (p 2) (p 1)/p 2) (p 2)))
      atTop (Endpoint.poissonRoot (p 2)) (fun _ ↦ P) (Endpoint.poissonLaw (p 2)) :=
  NSBetaEdge.fractional_width_limit ha hb hp.2.1 (poweredSample hp sample)

theorem held_power_critical {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈positiveDomain) (ha : p 2=2)
    (sample : IIDSample P (physicalLaw 0 p)) :
    TendstoInDistribution (NSBetaEdge.widthStatistic (poweredSample hp sample) Endpoint.criticalRate)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((NSBetaEdge.coefficient 2 (p 1)/2)⁻¹).toNNReal) :=
  NSBetaEdge.critical_width_limit_of_eq ha hp.2.1 (poweredSample hp sample)

noncomputable def scaleRatio {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (hp : p∈positiveDomain) (sample : IIDSample P (physicalLaw 0 p))
    (n : ℕ) (w : Ω) :=
  (NSBetaEdge.widthFit (p 2) (p 1) (fun i : Fin n ↦ (poweredSample hp sample).obs i w))^(p 0)⁻¹

theorem reported_fractional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈positiveDomain) (ha : 1<p 2) (hb : p 2<2)
    (sample : IIDSample P (physicalLaw 0 p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    TendstoInDistribution (fun n w ↦ Edge.scale (NSBetaEdge.coefficient (p 2) (p 1)/p 2) (p 2) n *
      (scaleRatio hp sample n w-1)) atTop
      (fun w ↦ (p 0)⁻¹*Endpoint.poissonRoot (p 2) w) (fun _ ↦ P) (Endpoint.poissonLaw (p 2)) := by
  let := Endpoint.poissonLaw_probability (p 2)
  let s := poweredSample hp sample
  let r := Edge.scale (NSBetaEdge.coefficient (p 2) (p 1)/p 2) (p 2)
  have h := held_power_fractional hp ha hb sample
  have hr := Edge.scale_tendsto (NSBetaEdge.edge (show 0<p 2 from hp.2.2) hp.2.1).1
  have hm (n : ℕ) : AEMeasurable (fun w ↦ NSBetaEdge.widthFit (p 2) (p 1)
      (fun i : Fin n ↦ s.obs i w)) P :=
    (NSBetaEdge.widthFit_measurable _ _).comp_aemeasurable
      (AEMeasurable.of_eval (fun i : Fin n ↦ (s.law i).aemeasurable))
  have hder : HasDerivAt (fun z : ℝ ↦ z^(p 0)⁻¹) (p 0)⁻¹ 1 := by
    simpa using (Real.hasDerivAt_rpow_const (x:=1) (p:=(p 0)⁻¹) (Or.inl one_ne_zero))
  simpa only [scaleRatio,Real.one_rpow] using SupportEdge.scalar_delta hr hm hder
    (measurable_id.pow_const _) h

theorem reported_critical {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈positiveDomain) (ha : p 2=2)
    (sample : IIDSample P (physicalLaw 0 p)) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(scaleRatio hp sample n w-1))
      atTop (fun z ↦ (p 0)⁻¹*z) (fun _ ↦ P)
      (gaussianReal 0 ((NSBetaEdge.coefficient 2 (p 1)/2)⁻¹).toNNReal) := by
  let s := poweredSample hp sample
  have h := held_power_critical hp ha sample
  have hm (n : ℕ) : AEMeasurable (fun w ↦ NSBetaEdge.widthFit (p 2) (p 1)
      (fun i : Fin n ↦ s.obs i w)) P :=
    (NSBetaEdge.widthFit_measurable _ _).comp_aemeasurable
      (AEMeasurable.of_eval (fun i : Fin n ↦ (s.law i).aemeasurable))
  have hder : HasDerivAt (fun z : ℝ ↦ z^(p 0)⁻¹) (p 0)⁻¹ 1 := by
    simpa using (Real.hasDerivAt_rpow_const (x:=1) (p:=(p 0)⁻¹) (Or.inl one_ne_zero))
  simpa only [scaleRatio,Real.one_rpow,id_eq] using SupportEdge.scalar_delta Endpoint.criticalRate_atTop
    hm hder (measurable_id.pow_const _) h

theorem scaleRatio_eq_thresholdFit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (hp : p∈positiveDomain) (ha : 1<p 2)
    (sample : IIDSample P (physicalLaw 0 p)) {n : ℕ} (hn : 0<n) (w : Ω) :
    scaleRatio hp sample n w =
      exp (-thresholdFit p (fun i : Fin n ↦ sample.obs i w)) := by
  let d : Fin n → ℝ := fun i ↦ 1-exp (-(p 0*sample.obs i w))
  let a := NSBetaEdge.widthFit (p 2) (p 1) d
  have h := NSBetaEdge.widthFit_strict_max hn ha hp.2.1 d
    (fun i ↦ by dsimp [d]; linarith [exp_pos (-(p 0*sample.obs i w))])
  have ha' : 0<a := (exp_pos (-(p 0*sample.obs 0 w))).trans
    (by simpa [d] using h.1 ⟨0,hn⟩)
  unfold scaleRatio thresholdFit
  simp_rw [poweredSample_obs]
  change a^(p 0)⁻¹=exp (-(-log a/p 0))
  rw [Real.rpow_def_of_pos ha']
  congr 1
  ring

/-- In the log-gap experiment the reported sample maximum divided by
the true scale is exp(-sampleMin). The extreme theorem transfers to
the original scale, not just the logarithmic gap. -/
theorem reported_extreme_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈positiveDomain)
    (sample : IIDSample P (physicalLaw 0 p)) :
    let := Threshold.weibullExtremeLaw_probability (α:=p 2) (c:=coefficient p/p 2)
      (div_pos (mul_pos (exp_pos _) (Real.rpow_pos_of_pos hp.1 _)) hp.2.2)
    TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^(p 2)⁻¹*
      (1-exp (-Threshold.sampleMin sample n w))) atTop id (fun _ ↦ P)
      (Threshold.weibullExtremeLaw (coefficient p/p 2) (p 2)) := by
  let := physicalLaw_probability hp 0
  let := Threshold.weibullExtremeLaw_probability (α:=p 2) (c:=coefficient p/p 2)
    (div_pos (mul_pos (exp_pos _) (Real.rpow_pos_of_pos hp.1 _)) hp.2.2)
  have h := SupportEdge.minimum_limit (edge hp).1 sample
  have hr : Tendsto (fun (n:ℕ) ↦ (n:ℝ)^(p 2)⁻¹) atTop atTop :=
    (tendsto_rpow_atTop (inv_pos.mpr hp.2.2)).comp tendsto_natCast_atTop_atTop
  have hder : HasDerivAt (fun x : ℝ ↦ 1-exp (-x)) 1 0 := by
    simpa using (((hasDerivAt_id (0:ℝ)).neg.exp).const_sub 1)
  have h' : TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^(p 2)⁻¹*
      (Threshold.sampleMin sample n w-0)) atTop id (fun _ ↦ P)
      (Threshold.weibullExtremeLaw (coefficient p/p 2) (p 2)) := by simpa using h
  simpa only [neg_zero,exp_zero,sub_self,sub_zero,one_mul] using
    SupportEdge.scalar_delta hr (fun n ↦ Threshold.aemeasurable_sampleMin sample n) hder
      (by fun_prop : Measurable (fun x : ℝ ↦ 1-exp (-x))) h'

/-- The full sample likelihood at contact is zero for every nuisance value. -/
theorem likelihood_at_contact_zero {n : ℕ} (p : V)
    (x : Fin n → ℝ) (j : Fin n) :
    (∏ i, density (x j) p (x i)) = 0 := by
  apply Finset.prod_eq_zero (Finset.mem_univ j)
  simp [density]


end Asymptotics.GenBetaEdge
