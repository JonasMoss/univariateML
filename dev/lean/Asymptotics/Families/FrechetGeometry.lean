module

public import Asymptotics.LogLocScale.InvWeibull
public import UnivariateML.Family.AllFreeFrechet
public import Asymptotics.Confine.Basic
public import Asymptotics.Endpoint.GEVModel
import Asymptotics.Endpoint.GEVConfine

set_option linter.style.header false

/-!
# Fréchet domains and GEV coordinates

## Deviations

The density identity extends to every positive shape and scale.
The all-free fitting domain still requires shape at least one.
-/

public section

open Set MeasureTheory Filter Topology ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.Frechet

/-- The dossier's reported order: shape, threshold, physical scale. -/
abbrev Param := ℝ × ℝ × ℝ

@[expose] def fitDomain : Set Param := {p | 1 ≤ p.1 ∧ 0 < p.2.2}

/-- The physical model includes shapes below the free-shape fitting bound. -/
@[expose] def positiveDomain : Set Param := {p | 0 < p.1 ∧ 0 < p.2.2}

theorem fitDomain_positive : fitDomain ⊆ positiveDomain :=
  fun _ hp ↦ ⟨zero_lt_one.trans_le hp.1, hp.2⟩

/-- Positive-shape GEV coordinates: location, scale, shape. -/
@[expose] noncomputable def toGEV (p : Param) : Param :=
  (p.2.1 + p.2.2, p.2.2 / p.1, p.1⁻¹)

@[expose] noncomputable def fromGEV (q : Param) : Param :=
  (q.2.2⁻¹, q.1 - q.2.1 / q.2.2, q.2.1 / q.2.2)

@[expose] def gevDomain : Set Param := {q | 0 < q.2.1 ∧ 0 < q.2.2 ∧ q.2.2 ≤ 1}

theorem toGEV_mem {p : Param} (hp : p ∈ fitDomain) : toGEV p ∈ gevDomain := by
  have hk : 0 < p.1 := zero_lt_one.trans_le hp.1
  exact ⟨div_pos hp.2 hk, inv_pos.mpr hk, inv_le_one_of_one_le₀ hp.1⟩

theorem fromGEV_mem {q : Param} (hq : q ∈ gevDomain) : fromGEV q ∈ fitDomain := by
  exact ⟨(one_le_inv₀ hq.2.1).mpr hq.2.2, div_pos hq.1 hq.2.1⟩

theorem fromGEV_toGEV {p : Param} (hp : p ∈ fitDomain) : fromGEV (toGEV p) = p := by
  have hk : p.1 ≠ 0 := ne_of_gt (zero_lt_one.trans_le hp.1)
  unfold fromGEV toGEV
  simp [hk, div_eq_mul_inv]

theorem toGEV_fromGEV {q : Param} (hq : q ∈ gevDomain) : toGEV (fromGEV q) = q := by
  have hk := hq.2.1.ne'
  unfold fromGEV toGEV
  simp [hk, div_eq_mul_inv]

/-- Law obtained by shifting inverse Weibull observations by the threshold. -/
@[expose] noncomputable def law (p : Param) : Measure ℝ :=
  (LogLocScale.InvWeibull.law !₂[p.1,p.2.2]).map
    (fun y : LogLocScale.Positive ↦ p.2.1 + (y : ℝ))

theorem law_probability {p : Param} (hp : p ∈ fitDomain) :
    IsProbabilityMeasure (law p) := by
  let q : EuclideanSpace ℝ (Fin 2) := !₂[p.1,p.2.2]
  have hq : q ∈ LogLocScale.shapeScaleDomain := by
    exact ⟨zero_lt_one.trans_le hp.1,hp.2⟩
  let := Gumbel.isProbabilityMeasure_law ((LogLocScale.toLatent_mem false q).mpr hq)
  have : IsProbabilityMeasure (LogLocScale.InvWeibull.law q) :=
    (Measure.isProbabilityMeasure_map_iff
      (LogLocScale.dataEquiv false).measurable.aemeasurable).mpr inferInstance
  unfold law
  exact (Measure.isProbabilityMeasure_map_iff
    (measurable_const.add measurable_subtype_coe).aemeasurable).mpr inferInstance

theorem ae_above_threshold (p : Param) : ∀ᵐ x ∂law p, p.2.1 < x := by
  unfold law
  have hm : Measurable (fun y : LogLocScale.Positive ↦ p.2.1 + (y : ℝ)) :=
    measurable_const.add measurable_subtype_coe
  exact (ae_map_iff hm.aemeasurable measurableSet_Ioi).mpr
    (ae_of_all _ fun y ↦ lt_add_of_pos_right _ y.property)

/-- Extended logarithm is essential on the full all-free domain. -/
@[expose] noncomputable def logDensity (x : ℝ) (p : Param) : EReal :=
  if p.2.1 < x then (UnivariateML.Frechet.logDensity p.1 p.2.2 (x-p.2.1) : EReal)
  else ⊥

/-- A finite measurable version of the true log density, used only under
the truth law. Its values off the true support do not enter the contrast. -/
@[expose] noncomputable def truthLog (p : Param) (x : ℝ) : ℝ :=
  Real.log p.1 - Real.log p.2.2 - (1+p.1)*Real.log ((x-p.2.1)/p.2.2) -
    Real.exp (Real.log ((x-p.2.1)/p.2.2) * (-p.1))

theorem measurable_truthLog (p : Param) : Measurable (truthLog p) := by
  unfold truthLog
  fun_prop

theorem truthLog_eq {p : Param} (hp : p ∈ fitDomain) {x : ℝ} (hx : p.2.1 < x) :
    logDensity x p = (truthLog p x : EReal) := by
  rw [logDensity, ite_eq_left hx, truthLog, UnivariateML.Frechet.logDensity,
    Real.rpow_def_of_pos (div_pos (sub_pos.mpr hx) hp.2)]

theorem law_eq_map_latent {p : Param} (hp : p ∈ fitDomain) :
    law p =
      (LocScale.law Gumbel.loss (LogLocScale.toLatent false !₂[p.1,p.2.2])).map
        (fun z : ℝ ↦ p.2.1 + Real.exp z) := by
  unfold law LogLocScale.InvWeibull.law LogLocScale.shapeScaleLaw LogLocScale.law
  have hm : Measurable (fun y : LogLocScale.Positive ↦ p.2.1 + (y : ℝ)) :=
    measurable_const.add measurable_subtype_coe
  rw [Measure.map_map hm (LogLocScale.dataEquiv false).measurable]
  congr 1

theorem truthLog_integrable {p : Param} (hp : p ∈ fitDomain) :
    Integrable (truthLog p) (law p) := by
  let q : EuclideanSpace ℝ (Fin 2) := !₂[p.1,p.2.2]
  let l := LogLocScale.toLatent false q
  have hk : 0 < p.1 := zero_lt_one.trans_le hp.1
  have hl : l ∈ LocScale.domain :=
    (LogLocScale.toLatent_mem false q).mpr ⟨hk,hp.2⟩
  let := Gumbel.isProbabilityMeasure_law hl
  have hl0 : l 0 = Real.log p.2.2 := by
    simp [l,q,LogLocScale.toLatent,hk,hp.2,LogLocScale.sign]
  have hl1 : l 1 = p.1⁻¹ := by
    simp [l,q,LogLocScale.toLatent,hk,hp.2]
  have hz : Integrable (fun z : ℝ ↦ (z-l 0)/l 1) (LocScale.law Gumbel.loss l) := by
    apply LocScale.integrable_standardized_of_weighted hl Gumbel.contDiff_loss.continuous (F := id)
    have hi := Gumbel.integrable_weight 1 (r := 0) le_rfl
    simp only [pow_one,zero_mul,neg_zero,Real.exp_zero,mul_one] at hi
    refine hi.mono' (by unfold LocScale.baseDensity Gumbel.loss; fun_prop) (ae_of_all _ fun z ↦ ?_)
    simp [LocScale.baseDensity, Real.norm_eq_abs, abs_mul, abs_of_nonneg (Real.exp_pos _).le, mul_comm]
  have he : Integrable (fun z : ℝ ↦ Real.exp (-((z-l 0)/l 1)))
      (LocScale.law Gumbel.loss l) := by
    apply LocScale.integrable_standardized_of_weighted hl Gumbel.contDiff_loss.continuous
      (F := fun z ↦ Real.exp (-z))
    simpa using Gumbel.integrable_weight 0 (r := 1) (by norm_num)
  rw [law_eq_map_latent hp, integrable_map_measure
    (measurable_truthLog p).aestronglyMeasurable (by fun_prop)]
  change Integrable (fun z : ℝ ↦ truthLog p (p.2.1+Real.exp z))
    (LocScale.law Gumbel.loss l)
  refine (((integrable_const (Real.log p.1-Real.log p.2.2)).sub
    (hz.const_mul ((1+p.1)/p.1))).sub he).congr (ae_of_all _ fun z ↦ ?_)
  change Real.log p.1-Real.log p.2.2-(1+p.1)/p.1*((z-l 0)/l 1) -
      Real.exp (-((z-l 0)/l 1)) = truthLog p (p.2.1+Real.exp z)
  rw [truthLog, add_sub_cancel_left, Real.log_div (Real.exp_pos _).ne' hp.2.ne',
    Real.log_exp, hl0, hl1, div_inv_eq_mul]
  congr 1
  · field_simp
  · congr 1
    ring

theorem supportArg_eq {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    UnivariateML.GEV.supportArg (toGEV p).2.2 x ((toGEV p).1,(toGEV p).2.1) =
      (x-p.2.1)/p.2.2 := by
  have h1 : p.1 ≠ 0 := ne_of_gt (zero_lt_one.trans_le hp.1)
  have h2 := hp.2.ne'
  unfold UnivariateML.GEV.supportArg toGEV
  dsimp
  field_simp <;> ring

/-- On strict support the GEV and Fréchet likelihoods agree, not only up
to a parameter-independent term. -/
theorem gev_logLik_eq {n : ℕ} (x : Fin n → ℝ) {p : Param} (hp : p ∈ fitDomain)
    (hx : ∀ i, p.2.1 < x i) :
    UnivariateML.GEV.logLik x (toGEV p).2.2 ((toGEV p).1,(toGEV p).2.1) =
      ∑ i, UnivariateML.Frechet.logDensity p.1 p.2.2 (x i-p.2.1) := by
  have hk : 0 < p.1 := zero_lt_one.trans_le hp.1
  have hs := hp.2
  unfold UnivariateML.GEV.logLik
  apply Finset.sum_congr rfl
  intro i _
  have hxi : (toGEV p).2.2 ≠ 0 := inv_ne_zero hk.ne'
  rw [ite_eq_right hxi, supportArg_eq hp,
    UnivariateML.Frechet.logDensity]
  dsimp [toGEV]
  rw [Real.log_div hs.ne' hk.ne']
  congr 1
  · field_simp <;> ring
  · congr 1
    field_simp

/-- At held shape the GEV reporting identity extends to every positive
Fréchet shape, including k < 1 where the GEV shape exceeds one. -/
theorem extended_logDensity_eq_gev_positive {p : Param} (hp : p ∈ positiveDomain) (x : ℝ) :
    logDensity x p = Endpoint.GEV.logDensity (-x) (toGEV p) := by
  have hk : 0 < p.1 := hp.1
  have hs := hp.2
  have hxi : (toGEV p).2.2 ≠ 0 := inv_ne_zero hk.ne'
  have hxi' : (toGEV p).2.2 ≠ -1 := by
    change p.1⁻¹ ≠ -1
    linarith [inv_pos.mpr hk]
  let b := (x-p.2.1)/p.2.2
  have harg : 1+(toGEV p).2.2*((-(-x)-(toGEV p).1)/(toGEV p).2.1) = b := by
    dsimp [toGEV,b]
    field_simp [hk.ne', hs.ne']
    ring
  have hd : Endpoint.GEV.density (-x) (toGEV p) =
      if 0 < b then b^(-1-p.1)*Real.exp (-b^(-p.1))/(p.2.2/p.1) else 0 := by
    unfold Endpoint.GEV.density
    dsimp only
    rw [ite_eq_right hxi,harg]
    have he : -1/(toGEV p).2.2 = -p.1 := by simp [toGEV,div_inv_eq_mul]
    have he' : -1-1/(toGEV p).2.2 = -1-p.1 := by simp [toGEV,div_inv_eq_mul]
    rw [he,he']
    simp only [hxi',false_and,ite_false]
    rfl
  by_cases hx : p.2.1 < x
  · have hb : 0 < b := div_pos (sub_pos.mpr hx) hs
    have hpos : 0 < b^(-1-p.1)*Real.exp (-b^(-p.1))/(p.2.2/p.1) := by positivity
    rw [logDensity,ite_eq_left hx,Endpoint.GEV.logDensity,hd,ite_eq_left hb,ite_eq_left hpos]
    congr 1
    rw [UnivariateML.Frechet.logDensity,Real.log_div
      (mul_pos (Real.rpow_pos_of_pos hb _) (Real.exp_pos _)).ne' (div_pos hs hk).ne',
      Real.log_mul (Real.rpow_pos_of_pos hb _).ne' (Real.exp_pos _).ne',
      Real.log_rpow hb,Real.log_exp,Real.log_div hs.ne' hk.ne']
    dsimp [b]
    ring
  · have hb : ¬ 0 < b := by
      dsimp [b]
      exact not_lt.mpr (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (le_of_not_gt hx)) hs.le)
    rw [logDensity, ite_eq_right hx, Endpoint.GEV.logDensity, hd, ite_eq_right hb,
      ite_eq_right (by norm_num : ¬ (0 : ℝ) < 0)]

/-- Specialization to the all-free domain, including support violations. -/
theorem extended_logDensity_eq_gev {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    logDensity x p = Endpoint.GEV.logDensity (-x) (toGEV p) :=
  extended_logDensity_eq_gev_positive (fitDomain_positive hp) x

/-- The shifted inverse Weibull law is the actual Fréchet density against
Lebesgue measure, written using the GEV density in reflected data. -/
theorem law_eq_density {p : Param} (hp : p ∈ fitDomain) :
    law p = volume.withDensity (fun x ↦ ENNReal.ofReal
      (Endpoint.GEV.density (-x) (toGEV p))) := by
  let r : EuclideanSpace ℝ (Fin 2) := !₂[p.1,p.2.2]
  have hr : r ∈ LogLocScale.shapeScaleDomain := ⟨zero_lt_one.trans_le hp.1,hp.2⟩
  let e : ℝ ≃ᵐ ℝ := MeasurableEquiv.addLeft p.2.1
  let f (y : ℝ) := ENNReal.ofReal (Real.exp
    (LocScale.logDensity Gumbel.loss (LogLocScale.sign false * Real.log y)
      (LogLocScale.toLatent false r)-Real.log y))
  have hfm : Measurable f := by
    unfold f LocScale.logDensity Gumbel.loss
    fun_prop
  have he : (fun y : LogLocScale.Positive ↦ p.2.1+(y:ℝ)) = e ∘ Subtype.val := rfl
  unfold law
  rw [he,← Measure.map_map e.measurable measurable_subtype_coe]
  change ((LogLocScale.law Gumbel.loss false (LogLocScale.toLatent false r)).map
    (fun y : LogLocScale.Positive ↦ (y:ℝ))).map e = _
  rw [LogLocScale.law_map_coe_eq_withDensity,← withDensity_indicator measurableSet_Ioi,
    IIDSample.map_withDensity_equiv e (hfm.indicator measurableSet_Ioi)]
  have hevol : (volume : Measure ℝ).map e = volume :=
    Measure.IsAddLeftInvariant.map_add_left_eq_self (μ := volume) p.2.1
  rw [hevol]
  apply withDensity_congr_ae
  apply ae_of_all
  intro x
  have hes : e.symm x = x-p.2.1 := by simp [e,MeasurableEquiv.addLeft,sub_eq_add_neg,add_comm]
  change (Ioi (0:ℝ)).indicator f (e.symm x) =
    ENNReal.ofReal (Endpoint.GEV.density (-x) (toGEV p))
  rw [hes]
  have hlog := extended_logDensity_eq_gev hp x
  by_cases hx : p.2.1 < x
  · rw [indicator_of_mem (show x-p.2.1 ∈ Ioi (0:ℝ) from sub_pos.mpr hx)]
    let y : LogLocScale.Positive := ⟨x-p.2.1,sub_pos.mpr hx⟩
    have hy := LogLocScale.InvWeibull.logDensity_eq y hr
    change LogLocScale.logDensity Gumbel.loss false y (LogLocScale.toLatent false r) = _ at hy
    rw [LogLocScale.logDensity,LogLocScale.symm_dataEquiv] at hy
    have heq : f (x-p.2.1) = ENNReal.ofReal
        (Real.exp (UnivariateML.Frechet.logDensity p.1 p.2.2 (x-p.2.1))) := by
      unfold f
      change ENNReal.ofReal (Real.exp
        (LocScale.logDensity Gumbel.loss (LogLocScale.sign false * Real.log (y:ℝ))
          (LogLocScale.toLatent false r)-Real.log (y:ℝ))) = _
      rw [hy]
      congr 2
      change Real.log p.1 - Real.log (x-p.2.1) -
        p.1*Real.log ((x-p.2.1)/p.2.2) - ((x-p.2.1)/p.2.2)^(-p.1) = _
      rw [UnivariateML.Frechet.logDensity,Real.log_div (sub_pos.mpr hx).ne' hp.2.ne']
      ring
    rw [heq]
    rw [logDensity,ite_eq_left hx,Endpoint.GEV.logDensity] at hlog
    split at hlog
    · rename_i hpos
      have hl : UnivariateML.Frechet.logDensity p.1 p.2.2 (x-p.2.1) =
          Real.log (Endpoint.GEV.density (-x) (toGEV p)) :=
        by simpa only [EReal.toReal_coe] using congrArg EReal.toReal hlog
      rw [hl,Real.exp_log hpos]
    · simp at hlog
  · rw [indicator_of_notMem (show x-p.2.1 ∉ Ioi (0:ℝ) from
      fun h ↦ hx (sub_pos.mp h))]
    rw [logDensity,ite_eq_right hx,Endpoint.GEV.logDensity] at hlog
    split at hlog
    · simp at hlog
    · rename_i hn
      exact (ENNReal.ofReal_eq_zero.mpr (le_of_not_gt hn)).symm

/-- Uniform envelope in the effective extreme-value scale, not in the
physical Fréchet scale (which can diverge along the Gumbel seam). -/
theorem logDensity_scale_bound {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    logDensity x p ≤ (Real.log (2/(p.2.2/p.1)) : EReal) := by
  have hq := toGEV_mem hp
  have hp' : toGEV p ∈ Endpoint.GEV.fitDomain :=
    ⟨hq.1, by linarith [hq.2.1], hq.2.2⟩
  rw [extended_logDensity_eq_gev hp]
  unfold Endpoint.GEV.logDensity
  split
  · rename_i hpos
    exact EReal.coe_le_coe_iff.mpr
      (Real.log_le_log hpos (Endpoint.GEV.density_bound hp'))
  · exact bot_le

/-- The existing uniform GEV tail bound also controls the free threshold
and physical Fréchet scale in the effective location chart. -/
theorem logDensity_location_tail_bound {p : Param} (hp : p ∈ fitDomain)
    {x : ℝ} (hx : x ≠ p.2.1+p.2.2) :
    logDensity x p ≤
      (Real.log (3*(p.2.2/p.1)/(x-(p.2.1+p.2.2))^2) : EReal) := by
  have hq := toGEV_mem hp
  have hp' : toGEV p ∈ Endpoint.GEV.fitDomain :=
    ⟨hq.1, by linarith [hq.2.1], hq.2.2⟩
  rw [extended_logDensity_eq_gev hp]
  unfold Endpoint.GEV.logDensity
  split
  · rename_i hpos
    apply EReal.coe_le_coe_iff.mpr
    apply Real.log_le_log hpos
    simpa [toGEV] using Endpoint.GEV.density_tail_envelope hp'
      (show -(-x) ≠ (toGEV p).1 by simpa [toGEV] using hx)
  · exact bot_le

/-- The shifted inverse-Weibull law has no atoms. -/
theorem law_singleton {p : Param} (hp : p ∈ fitDomain) (x : ℝ) : law p {x} = 0 := by
  rw [law_eq_map_latent hp, Measure.map_apply (by fun_prop) (measurableSet_singleton _)]
  unfold LocScale.law
  apply Set.Subsingleton.measure_zero
  intro a ha b hb
  change p.2.1+Real.exp a = x at ha
  change p.2.1+Real.exp b = x at hb
  exact Real.exp_injective (by linarith)

theorem law_cdf_continuous {p : Param} (hp : p ∈ fitDomain) :
    Continuous (cdf (law p)) := by
  let := law_probability hp
  apply continuous_iff_continuousAt.mpr
  intro x
  rw [(cdf (law p)).mono.continuousAt_iff_leftLim_eq_rightLim,
    StieltjesFunction.rightLim_eq]
  have h := StieltjesFunction.measure_singleton (cdf (law p)) x
  rw [measure_cdf, law_singleton hp x, eq_comm, ENNReal.ofReal_eq_zero] at h
  exact le_antisymm ((cdf (law p)).mono.leftLim_le le_rfl) (by linarith)

theorem law_quantile_exists {p : Param} (hp : p ∈ fitDomain) {u : ℝ}
    (hu : 0 < u) (hu' : u < 1) : ∃ x, (law p).real (Iic x) = u := by
  let := law_probability hp
  obtain ⟨a,ha⟩ := ((tendsto_cdf_atBot (law p)).eventually (Iio_mem_nhds hu)).exists
  obtain ⟨b,hb⟩ := ((tendsto_cdf_atTop (law p)).eventually (Ioi_mem_nhds hu')).exists
  have hab : a ≤ b := by
    by_contra! hab
    have h := (monotone_cdf (law p)) hab.le
    exact (not_lt_of_ge h) (ha.trans hb)
  obtain ⟨x,hx,hval⟩ := intermediate_value_Icc hab (law_cdf_continuous hp).continuousOn
    ⟨ha.le,hb.le⟩
  exact ⟨x, (cdf_eq_real _ _).symm.trans hval⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Large effective scale is uniformly excluded at every fitted truth.
The integrable envelope is constant in the observation. -/
theorem large_scale_excludes {p : Param} (hp : p ∈ fitDomain)
    (sample : IIDSample P (law p)) :
    ∃ B > 0, ∃ δ > 0, Excludes P (extendedMeanGap sample (truthLog p) logDensity)
      {q | q ∈ fitDomain ∧ B ≤ q.2.2/q.1} δ := by
  let := law_probability hp
  let T := ∫ x, truthLog p x ∂law p
  let B := 2*Real.exp (1-T)
  have hB : 0 < B := by dsimp [B]; positivity
  refine ⟨B,hB,?_⟩
  apply excludes_of_extended_envelope sample (g := fun _ ↦ T-1)
    (measurable_truthLog p) (truthLog_integrable hp) measurable_const (integrable_const _) ?_ ?_
  · apply ae_of_all
    intro x q hq
    have h := logDensity_scale_bound hq.1 x
    refine h.trans (EReal.coe_le_coe_iff.mpr ?_)
    have he : 2/B = Real.exp (T-1) := by
      unfold B
      rw [Real.exp_sub,Real.exp_sub]
      field_simp [Real.exp_ne_zero]
    have hle := div_le_div_of_nonneg_left (by norm_num : (0:ℝ) ≤ 2) hB hq.2
    rw [he] at hle
    exact (Real.log_le_iff_le_exp (div_pos two_pos (div_pos hq.1.2
      (zero_lt_one.trans_le hq.1.1)))).mpr hle
  · simp [T]

/-- Uniform effective-scale collapse exclusion in a region separated from
an observation set carrying more than half the truth mass. -/
theorem small_scale_excludes_far {truth : Param} (htruth : truth ∈ fitDomain)
    (s : IIDSample P (law truth)) (A : Set ℝ) (hA : MeasurableSet A)
    (hmass : 1/2 < (law truth).real A) {ε : ℝ} (hε : 0 < ε) :
    ∃ B > 0, ∃ δ > 0, Excludes P (extendedMeanGap s (truthLog truth) logDensity)
      {p | p ∈ fitDomain ∧ (p.2.2/p.1) ≤ B ∧ ∀ d ∈ A, ε ≤ |d-(p.2.1+p.2.2)|} δ := by
  let := law_probability htruth
  let T := ∫ d,truthLog truth d ∂law truth
  obtain ⟨κ,hκ,hκm⟩ := exists_between hmass
  let C := max 2 (3/ε^2)
  have hC : 0 < C := (by norm_num : (0:ℝ)<2).trans_le (le_max_left _ _)
  let B := min 1 (Real.exp ((T-1-Real.log C)/(2*κ-1)))
  have hB : 0 < B := lt_min one_pos (Real.exp_pos _)
  refine ⟨B,hB,?_⟩
  let f : ℝ → ℝ := A.indicator (fun _ ↦ 1)
  have hfm : Measurable f := measurable_const.indicator hA
  have hfi : Integrable f (law truth) := (integrable_const _).indicator hA
  let H (n : ℕ) := {ω | κ < empiricalMean s f n ω ∧ 0 < n}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have hme : AEMeasurable (empiricalMean s f n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hfm.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      rw [show H n = {ω | κ < empiricalMean s f n ω} ∩ {ω : Ω | 0 < n} by rfl]
      apply (nullMeasurableSet_lt aemeasurable_const hme).inter
      by_cases hn : 0 < n <;> simp [hn]
    · filter_upwards [s.empiricalMean_tendsto_ae hfm hfi] with ω hw
      have he : (∫ d,f d ∂law truth) = (law truth).real A := by
        rw [show f = A.indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator hA,setIntegral_const,
          smul_eq_mul,mul_one]
      rw [he] at hw
      filter_upwards [hw.eventually (Ioi_mem_nhds hκm),eventually_gt_atTop (0:ℕ)] with n hn hn'
      exact ⟨hn,hn'⟩
  let R (d : ℝ) (p : Param) := Real.log C+(2*f d-1)*Real.log (p.2.2/p.1)
  let S : Set Param := {p | p ∈ fitDomain ∧ (p.2.2/p.1) ≤ B ∧ ∀ d ∈ A, ε ≤ |d-(p.2.1+p.2.2)|}
  have hE : ∃ δ > 0, Excludes P (fun n ω p ↦
      empiricalMean s (fun d ↦ truthLog truth d) n ω-
      empiricalMean s (fun d ↦ R d p) n ω) S δ := by
    apply excludes_of_mean_bound s (g := fun _ ↦ T-1)
      (measurable_truthLog truth) (truthLog_integrable htruth) measurable_const (integrable_const _)
      (by simp [T]) H hH
    intro n ω hw p hp
    have hn : 0 < (n:ℝ) := Nat.cast_pos.mpr hw.2
    have hs : 0 < (p.2.2/p.1) := (div_pos hp.1.2 (zero_lt_one.trans_le hp.1.1))
    have hσ : Real.log (p.2.2/p.1) ≤ 0 := Real.log_nonpos hs.le (hp.2.1.trans (min_le_left _ _))
    have hl : Real.log (p.2.2/p.1) ≤ (T-1-Real.log C)/(2*κ-1) :=
      (Real.log_le_iff_le_exp hs).mpr (hp.2.1.trans (min_le_right _ _))
    have hκ' : 0 < 2*κ-1 := by linarith
    have hmean : empiricalMean s (fun d ↦ R d p) n ω =
        Real.log C+(2*empiricalMean s f n ω-1)*Real.log (p.2.2/p.1) := by
      unfold empiricalMean R
      simp only [smul_eq_mul,add_mul,sub_mul,one_mul,Finset.sum_add_distrib,Finset.sum_sub_distrib,
        ← Finset.sum_mul,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      field_simp [hn.ne'] <;> ring
    have hconst : empiricalMean s (fun _ ↦ T-1) n ω = T-1 := by
      unfold empiricalMean
      simp only [smul_eq_mul,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      field_simp [hn.ne']
    rw [hmean,hconst]
    have hκw : κ < empiricalMean s f n ω := hw.1
    have hfirst := mul_le_mul_of_nonpos_right (show 2*κ-1 ≤ 2*empiricalMean s f n ω-1 by linarith) hσ
    have hsecond := (le_div_iff₀ hκ').mp hl
    linarith
  obtain ⟨δ,hδ,hE⟩ := hE
  refine ⟨min δ (1/2),lt_min hδ (by norm_num),hE.extended_of_dom s ?_⟩
  apply ae_of_all
  intro d p hp
  have hs : 0 < p.2.2/p.1 := div_pos hp.1.2 (zero_lt_one.trans_le hp.1.1)
  by_cases hd : d ∈ A
  · have hd' : ε ≤ |d-(p.2.1+p.2.2)| := hp.2.2 d hd
    have hz : d ≠ p.2.1+p.2.2 := by
      intro h
      rw [h,sub_self,abs_zero] at hd'
      linarith
    have hsq : ε^2 ≤ (d-(p.2.1+p.2.2))^2 := by
      nlinarith [sq_abs (d-(p.2.1+p.2.2))]
    have hbound := div_le_div_of_nonneg_left (mul_nonneg (by norm_num : (0:ℝ) ≤ 3) hs.le)
      (sq_pos_of_pos hε) hsq
    have hbound' : 3*(p.2.2/p.1)/(d-(p.2.1+p.2.2))^2 ≤ C*(p.2.2/p.1) := by
      apply hbound.trans
      have hh := mul_le_mul_of_nonneg_right (le_max_right 2 (3/ε^2)) hs.le
      convert hh using 1 <;> ring
    have hlog := Real.log_le_log (div_pos (mul_pos (by norm_num : (0:ℝ)<3) hs) (sq_pos_of_ne_zero (sub_ne_zero.mpr hz)))
      hbound'
    rw [Real.log_mul hC.ne' hs.ne'] at hlog
    apply (logDensity_location_tail_bound hp.1 hz).trans
    apply EReal.coe_le_coe_iff.mpr
    simp [R,f,hd]
    linarith
  · have hlog := Real.log_le_log (div_pos two_pos hs)
        (div_le_div_of_nonneg_right (le_max_left 2 (3/ε^2)) hs.le)
    rw [Real.log_div hC.ne' hs.ne'] at hlog
    apply (logDensity_scale_bound hp.1 d).trans
    apply EReal.coe_le_coe_iff.mpr
    simp [R,f,hd]
    linarith

/-- The three separated quantile sets exclude small effective scale at
every possible effective location, simultaneously. -/
theorem small_scale_excludes {truth : Param} (htruth : truth ∈ fitDomain)
    (s : IIDSample P (law truth)) :
    ∃ B > 0, ∃ δ > 0, Excludes P (extendedMeanGap s (truthLog truth) logDensity)
      {p | p ∈ fitDomain ∧ p.2.2/p.1 ≤ B} δ := by
  let := law_probability htruth
  obtain ⟨l,hl⟩ := law_quantile_exists htruth (u := 3/10) (by norm_num) (by norm_num)
  obtain ⟨m,hm⟩ := law_quantile_exists htruth (u := 7/20) (by norm_num) (by norm_num)
  obtain ⟨u,hu⟩ := law_quantile_exists htruth (u := 13/20) (by norm_num) (by norm_num)
  obtain ⟨v,hv⟩ := law_quantile_exists htruth (u := 7/10) (by norm_num) (by norm_num)
  have hmono : Monotone (fun x ↦ (law truth).real (Iic x)) := by
    intro x y hxy
    exact measureReal_mono (Iic_subset_Iic.mpr hxy)
  have hlm : l < m := by by_contra! h; have hh := hmono h; linarith
  have hmu : m < u := by by_contra! h; have hh := hmono h; linarith
  have huv : u < v := by by_contra! h; have hh := hmono h; linarith
  let A := Iic l
  let D := Ioc m u
  let E := Ioi v
  have hA : (law truth).real A = 3/10 := hl
  have hD : (law truth).real D = 3/10 := by
    unfold D
    rw [← Iic_sdiff_Iic,measureReal_sdiff (Iic_subset_Iic.mpr hmu.le) measurableSet_Iic,
      hu,
      hm]
    norm_num
  have hE : (law truth).real E = 3/10 := by
    unfold E
    rw [← compl_Iic,measureReal_compl measurableSet_Iic,probReal_univ,
      hv]
    norm_num
  have hAD : Disjoint A D := by
    rw [Set.disjoint_left]
    intro x hx hy
    change x ≤ l at hx
    change m < x ∧ x ≤ u at hy
    linarith
  have hAE : Disjoint A E := by
    rw [Set.disjoint_left]
    intro x hx hy
    change x ≤ l at hx
    change v < x at hy
    linarith
  have hDE : Disjoint D E := by
    rw [Set.disjoint_left]
    intro x hx hy
    change m < x ∧ x ≤ u at hx
    change v < x at hy
    linarith
  let ε := min (m-l) (v-u)/2
  have hε : 0 < ε := div_pos (lt_min (sub_pos.mpr hlm) (sub_pos.mpr huv)) (by norm_num)
  have hεl : 2*ε ≤ m-l := by dsimp [ε]; linarith [min_le_left (m-l) (v-u)]
  have hεu : 2*ε ≤ v-u := by dsimp [ε]; linarith [min_le_right (m-l) (v-u)]
  obtain ⟨B₁,hB₁,δ₁,hδ₁,h₁⟩ := small_scale_excludes_far htruth s (A ∪ D)
    (measurableSet_Iic.union measurableSet_Ioc) (by
      rw [measureReal_union hAD measurableSet_Ioc,hA,hD]; norm_num) hε
  obtain ⟨B₂,hB₂,δ₂,hδ₂,h₂⟩ := small_scale_excludes_far htruth s (A ∪ E)
    (measurableSet_Iic.union measurableSet_Ioi) (by
      rw [measureReal_union hAE measurableSet_Ioi,hA,hE]; norm_num) hε
  obtain ⟨B₃,hB₃,δ₃,hδ₃,h₃⟩ := small_scale_excludes_far htruth s (D ∪ E)
    (measurableSet_Ioc.union measurableSet_Ioi) (by
      rw [measureReal_union hDE measurableSet_Ioi,hD,hE]; norm_num) hε
  let B := min B₁ (min B₂ B₃)
  refine ⟨B,lt_min hB₁ (lt_min hB₂ hB₃),min (min δ₁ δ₂) δ₃,
    lt_min (lt_min hδ₁ hδ₂) hδ₃,?_⟩
  apply ((h₁.union h₂).union h₃).mono _ le_rfl
  intro p hp
  have hp₁ : p.2.2/p.1 ≤ B₁ := hp.2.trans (min_le_left _ _)
  have hp₂ : p.2.2/p.1 ≤ B₂ := hp.2.trans ((min_le_right _ _).trans (min_le_left _ _))
  have hp₃ : p.2.2/p.1 ≤ B₃ := hp.2.trans ((min_le_right _ _).trans (min_le_right _ _))
  by_cases hleft : (p.2.1+p.2.2) ≤ (l+m)/2
  · right
    refine ⟨hp.1,hp₃,?_⟩
    intro d hd
    rw [abs_of_nonneg (by
      rcases hd with hd|hd
      · have hh : m < d := hd.1; linarith
      · have hh : v < d := hd; linarith)]
    rcases hd with hd|hd
    · have hh : m < d := hd.1; linarith
    · have hh : v < d := hd; linarith
  · by_cases hright : (u+v)/2 ≤ (p.2.1+p.2.2)
    · left; left
      refine ⟨hp.1,hp₁,?_⟩
      intro d hd
      rw [abs_of_nonpos (by
        rcases hd with hd|hd
        · have hh : d ≤ l := hd; linarith
        · have hh : d ≤ u := hd.2; linarith)]
      rcases hd with hd|hd
      · have hh : d ≤ l := hd; linarith
      · have hh : d ≤ u := hd.2; linarith
    · left; right
      refine ⟨hp.1,hp₂,?_⟩
      intro d hd
      rcases hd with hd|hd
      · have hh : d ≤ l := hd
        rw [abs_of_nonpos (by linarith)]
        linarith
      · have hh : v < d := hd
        rw [abs_of_nonneg (by linarith)]
        linarith

/-- Uniform exclusion of effective location escape when the effective scale
is bounded above and bounded away from zero. The envelope uses any bounded
observation set of positive truth mass. -/
theorem location_excludes {p : Param} (hp : p ∈ fitDomain)
    (sample : IIDSample P (law p)) {L U : ℝ} (hL : 0 < L) (hU : 0 < U) :
    ∃ B > 0, ∃ δ > 0, Excludes P (extendedMeanGap sample (truthLog p) logDensity)
      {q | q ∈ fitDomain ∧ L ≤ q.2.2/q.1 ∧ q.2.2/q.1 ≤ U ∧
        B ≤ |q.2.1+q.2.2|} δ := by
  let := law_probability hp
  let A (n : ℕ) := Icc (-(n:ℝ)) (n:ℝ)
  have hcover : (⋃ n, A n) = univ := by
    ext x
    simp only [mem_iUnion,mem_univ,iff_true]
    obtain ⟨n,hn⟩ := exists_nat_ge |x|
    exact ⟨n,abs_le.mp hn⟩
  have hpos : law p (⋃ n, A n) ≠ 0 := by rw [hcover,measure_univ]; norm_num
  obtain ⟨n,hn⟩ := exists_measure_pos_of_not_measure_iUnion_null hpos
  let w := (law p).real (A n)
  have hw : 0 < w := by
    exact ENNReal.toReal_pos hn.ne' (measure_ne_top _ _)
  let R := (n:ℝ)
  let T := ∫ x, truthLog p x ∂law p
  let K := Real.log (2/L)
  let G := (T-1-(1-w)*K)/w
  let B := R+1+Real.sqrt (3*U/Real.exp G)
  have hB : 0 < B := by dsimp [B,R]; positivity
  let g (x : ℝ) := if x ∈ A n then G else K
  have hg : g = fun x ↦ (A n).indicator (fun _ ↦ G-K) x+K := by
    funext x
    by_cases h : x ∈ A n <;> simp [g,h]
  have hgm : Measurable g := by unfold g; exact measurable_const.ite measurableSet_Icc measurable_const
  have hgi : Integrable g (law p) := by
    rw [hg]
    exact ((integrable_const _).indicator measurableSet_Icc).add (integrable_const _)
  refine ⟨B,hB,?_⟩
  apply excludes_of_extended_envelope sample (measurable_truthLog p) (truthLog_integrable hp)
    hgm hgi ?_ ?_
  · apply ae_of_all
    intro x q hq
    have hq0 : 0 < q.2.2/q.1 := div_pos hq.1.2 (zero_lt_one.trans_le hq.1.1)
    by_cases hx : x ∈ A n
    · have hxR : |x| ≤ R := abs_le.mpr hx
      have hdist : B-R ≤ |x-(q.2.1+q.2.2)| := by
        have hh := abs_sub_abs_le_abs_sub (q.2.1+q.2.2) x
        rw [abs_sub_comm] at hh
        linarith [hq.2.2.2]
      have hclear : 0 < B-R := by dsimp [B]; linarith [Real.sqrt_nonneg (3*U/Real.exp G)]
      have hne : x ≠ q.2.1+q.2.2 := by
        intro h
        rw [h,sub_self,abs_zero] at hdist
        linarith
      have hsq : 3*U/Real.exp G ≤ (x-(q.2.1+q.2.2))^2 := by
        have hh := Real.sq_sqrt (show 0 ≤ 3*U/Real.exp G by positivity)
        have hh' := Real.sqrt_nonneg (3*U/Real.exp G)
        dsimp [B] at hdist
        nlinarith [sq_abs (x-(q.2.1+q.2.2)),abs_nonneg (x-(q.2.1+q.2.2))]
      have hbound : 3*(q.2.2/q.1)/(x-(q.2.1+q.2.2))^2 ≤ Real.exp G := by
        apply (div_le_iff₀ (sq_pos_of_ne_zero (sub_ne_zero.mpr hne))).mpr
        have hh := (div_le_iff₀ (Real.exp_pos G)).mp hsq
        nlinarith [hq.2.2.1]
      rw [show g x = G from ite_eq_left hx]
      exact (logDensity_location_tail_bound hq.1 hne).trans
        (EReal.coe_le_coe_iff.mpr ((Real.log_le_iff_le_exp (by positivity)).mpr hbound))
    · rw [show g x = K from ite_eq_right hx]
      exact (logDensity_scale_bound hq.1 x).trans
        (EReal.coe_le_coe_iff.mpr (Real.log_le_log (by positivity)
          (div_le_div_of_nonneg_left (by norm_num) hL hq.2.1)))
  · rw [hg,integral_add ((integrable_const _).indicator measurableSet_Icc) (integrable_const _),
      integral_indicator measurableSet_Icc,setIntegral_const,smul_eq_mul]
    change w*(G-K)+(∫ _ : ℝ, K ∂law p) < _
    simp only [integral_const,probReal_univ,one_smul]
    change w*(G-K)+K < T
    have he : w*G = T-1-(1-w)*K := by
      dsimp [G]
      field_simp [hw.ne']
    nlinarith

/-- All scale and effective-location escapes are excluded in the compact
GEV chart. The zero-shape face is kept in this compactification and must
be separated by a population argument. -/
theorem effective_confinement {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ Endpoint.GEV.fitDomain ∧
      ∃ δ > 0, Excludes P (extendedMeanGap s (truthLog p) logDensity)
        {q | q ∈ fitDomain ∧ toGEV q ∉ K} δ := by
  obtain ⟨L,hL,δl,hδl,hl⟩ := small_scale_excludes hp s
  obtain ⟨U,hU,δu,hδu,hu⟩ := large_scale_excludes hp s
  obtain ⟨B,hB,δb,hδb,hb⟩ := location_excludes hp s hL hU
  let K : Set Param := Icc (-B) B ×ˢ (Icc L U ×ˢ Icc 0 1)
  refine ⟨K,isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc),?_,
    min (min δl δu) δb,lt_min (lt_min hδl hδu) hδb,?_⟩
  · intro q hq
    exact ⟨hL.trans_le hq.2.1.1,(by norm_num : (-1:ℝ) ≤ 0).trans hq.2.2.1,hq.2.2.2⟩
  · apply ((hl.union hu).union hb).mono _ le_rfl
    intro q hq
    by_cases hs : q.2.2/q.1 ≤ L
    · exact Or.inl (Or.inl ⟨hq.1,hs⟩)
    · by_cases hu' : U ≤ q.2.2/q.1
      · exact Or.inl (Or.inr ⟨hq.1,hu'⟩)
      · right
        refine ⟨hq.1,le_of_not_ge hs,le_of_not_ge hu',?_⟩
        by_contra! hn
        have hchart := toGEV_mem hq.1
        exact hq.2 ⟨⟨(abs_lt.mp hn).1.le,(abs_lt.mp hn).2.le⟩,
          ⟨⟨le_of_not_ge hs,le_of_not_ge hu'⟩,hchart.2.1.le,hchart.2.2⟩⟩

/-! ## Compactification, including the Gumbel seam -/

open Endpoint

theorem toGEV_mem_full {p : Param} (hp : p ∈ fitDomain) :
    toGEV p ∈ GEV.fitDomain := by
  have h := toGEV_mem hp
  exact ⟨h.1,by linarith [h.2.1],h.2.2⟩

@[expose] noncomputable def reflectedLaw (p : Param) : Measure ℝ :=
  (law p).map (fun x ↦ -x)

theorem reflectedLaw_probability {p : Param} (hp : p ∈ fitDomain) :
    IsProbabilityMeasure (reflectedLaw p) := by
  let := law_probability hp
  exact (Measure.isProbabilityMeasure_map_iff
    (show AEMeasurable (fun x : ℝ ↦ -x) (law p) by fun_prop)).mpr inferInstance

theorem reflectedLaw_eq_density {p : Param} (hp : p ∈ fitDomain) :
    reflectedLaw p = volume.withDensity (fun d ↦ ENNReal.ofReal
      (GEV.density d (toGEV p))) := by
  let e : ℝ ≃ᵐ ℝ := (Homeomorph.neg ℝ).toMeasurableEquiv
  rw [reflectedLaw, law_eq_density hp]
  change (volume.withDensity (fun x ↦ ENNReal.ofReal (GEV.density (-x) (toGEV p)))).map e = _
  have hm : Measurable (fun x : ℝ ↦ ENNReal.ofReal (GEV.density (-x) (toGEV p))) :=
    ((GEV.density_measurable_on_data (toGEV p)).comp measurable_neg).ennreal_ofReal
  rw [IIDSample.map_withDensity_equiv e hm]
  have hvol : (volume : Measure ℝ).map e = volume := Measure.map_neg_eq_self _
  rw [hvol]
  congr 1
  funext x
  simp [Function.comp_def,e]

theorem reflected_truth_log {p : Param} (hp : p ∈ fitDomain) :
    ∀ᵐ x ∂law p, 0 < GEV.density (-x) (toGEV p) ∧
      Real.log (GEV.density (-x) (toGEV p)) = truthLog p x := by
  filter_upwards [ae_above_threshold p] with x hx
  have h := (truthLog_eq hp hx).symm.trans (extended_logDensity_eq_gev hp x)
  rw [GEV.logDensity] at h
  split at h
  · rename_i hpos
    exact ⟨hpos,by simpa only [EReal.toReal_coe] using (congrArg EReal.toReal h).symm⟩
  · simp at h

theorem reflected_density_pos {p : Param} (hp : p ∈ fitDomain) :
    ∀ᵐ d ∂reflectedLaw p, 0 < GEV.density d (toGEV p) := by
  unfold reflectedLaw
  have hm : Measurable (fun x : ℝ ↦ -x) := measurable_neg
  exact (ae_map_iff hm.aemeasurable
    (measurableSet_lt measurable_const (GEV.density_measurable_on_data _))).mpr
      ((reflected_truth_log hp).mono fun _ h ↦ h.1)

theorem reflected_log_integrable {p : Param} (hp : p ∈ fitDomain) :
    Integrable (fun d ↦ Real.log (GEV.density d (toGEV p))) (reflectedLaw p) := by
  unfold reflectedLaw
  have hm : Measurable (fun x : ℝ ↦ -x) := measurable_neg
  rw [integrable_map_measure (GEV.density_measurable_on_data _).log.aestronglyMeasurable
    hm.aemeasurable]
  exact (truthLog_integrable hp).congr ((reflected_truth_log hp).mono fun _ h ↦ h.2.symm)

theorem reflected_strict_affinity {truth : Param} (htruth : truth ∈ fitDomain) {p : Param}
    (hp : p ∈ GEV.fitDomain) (hne : p ≠ toGEV truth) :
    (∫ d,Real.sqrt (GEV.density d p/GEV.density d (toGEV truth)) ∂reflectedLaw truth) < 1 := by
  let f (d : ℝ) := GEV.density d (toGEV truth)
  let g (d : ℝ) := GEV.density d p
  have hf : ∀ d, 0 ≤ f d := fun d ↦ GEV.density_nonnegative_on_domain (d := d) (toGEV_mem_full htruth)
  have hg : ∀ d, 0 ≤ g d := fun d ↦ GEV.density_nonnegative_on_domain hp
  have hfm : Measurable f := GEV.density_measurable_on_data (toGEV truth)
  have hgm : Measurable g := GEV.density_measurable_on_data p
  have hfi' : (∫ d,f d) = 1 := by
    exact GEV.density_integral (toGEV_mem_full htruth)
  have hgi' : (∫ d,g d) = 1 := GEV.density_integral hp
  have hfi := Integrable.of_integral_ne_zero (show (∫ d,f d) ≠ 0 by rw [hfi'];norm_num)
  have hgi := Integrable.of_integral_ne_zero (show (∫ d,g d) ≠ 0 by rw [hgi'];norm_num)
  let H (d : ℝ) := Real.sqrt (f d)*Real.sqrt (g d)
  have hHm : Measurable H := hfm.sqrt.mul hgm.sqrt
  have hHi : Integrable H := by
    refine ((hfi.add hgi).div_const 2).mono' hHm.aestronglyMeasurable ?_
    apply ae_of_all
    intro d
    have h := sq_nonneg (Real.sqrt (f d)-Real.sqrt (g d))
    rw [Real.norm_of_nonneg (mul_nonneg (Real.sqrt_nonneg _) (Real.sqrt_nonneg _))]
    change H d ≤ (f d+g d)/2
    unfold H
    nlinarith [Real.sq_sqrt (hf d),Real.sq_sqrt (hg d)]
  let D (d : ℝ) := (Real.sqrt (f d)-Real.sqrt (g d))^2
  have hD : D = fun d ↦ f d+g d-2*H d := by
    funext d
    unfold D H
    nlinarith [Real.sq_sqrt (hf d),Real.sq_sqrt (hg d)]
  have hDi : Integrable D := by rw [hD]; exact (hfi.add hgi).sub (hHi.const_mul _)
  have hDint : (∫ d,D d) = 2-2*(∫ d,H d) := by
    rw [hD]
    change (∫ d, (f+g) d - 2*H d) = _
    rw [integral_sub (hfi.add hgi) (hHi.const_mul _)]
    simp only [Pi.add_apply]
    rw [integral_add hfi hgi,integral_const_mul,hfi',hgi']
    ring
  have hDpos : 0 < ∫ d,D d := by
    have hn : 0 ≤ ∫ d,D d := integral_nonneg fun _ ↦ sq_nonneg _
    refine lt_of_le_of_ne hn ?_
    intro hzero
    have hae : D =ᵐ[volume] 0 :=
      (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _) hDi).mp hzero.symm
    have hfg : f =ᵐ[volume] g := by
      filter_upwards [hae] with d hd
      have h' : Real.sqrt (f d)=Real.sqrt (g d) := by
        have hz : (Real.sqrt (f d)-Real.sqrt (g d))^2=0 := hd
        exact sub_eq_zero.mp (eq_zero_of_pow_eq_zero hz)
      change f d = g d
      rw [← Real.sq_sqrt (hf d),← Real.sq_sqrt (hg d),h']
    apply hne
    apply GEV.density_identifiable hp (toGEV_mem_full htruth)
    apply withDensity_congr_ae
    filter_upwards [hfg] with d hd
    exact congrArg ENNReal.ofReal hd.symm
  have hEq : (∫ d,Real.sqrt (g d/f d) ∂reflectedLaw truth) = ∫ d,H d := by
    rw [reflectedLaw_eq_density htruth,integral_withDensity_eq_integral_toReal_smul hfm.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    apply integral_congr_ae
    apply ae_of_all
    intro d
    dsimp only
    rw [ENNReal.toReal_ofReal (hf d),smul_eq_mul]
    by_cases h : f d=0
    · simp [H,h]
    · have hp' : 0 < f d := lt_of_le_of_ne (hf d) (Ne.symm h)
      rw [Real.sqrt_div (hg d),div_eq_mul_inv]
      unfold H
      have hh := Real.sq_sqrt (hf d)
      have hn := (Real.sqrt_pos.mpr hp').ne'
      field_simp [hn]
      rw [hh,mul_comm]
  change (∫ d,Real.sqrt (g d/f d) ∂reflectedLaw truth) < 1
  rw [hEq]
  linarith

theorem envelope_ratio_integrable {truth : Param} {C : ℝ} (htruth : truth ∈ fitDomain) (hC : 0 < C) :
    Integrable (fun d ↦ (C/(1+d^2))/GEV.density d (toGEV truth)) (reflectedLaw truth) := by
  rw [reflectedLaw_eq_density htruth,integrable_withDensity_iff_integrable_smul'
    (GEV.density_measurable_on_data (toGEV truth)).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have h := integrable_inv_one_add_sq.const_mul C
  have hf := GEV.density_measurable_on_data (toGEV truth)
  refine h.mono' ((hf.ennreal_ofReal.ennreal_toReal).smul ((by fun_prop : Measurable (fun d : ℝ ↦ C/(1+d^2))).div hf) |>.aestronglyMeasurable) (ae_of_all _ fun d ↦ ?_)
  simp only [ENNReal.toReal_ofReal (GEV.density_nonnegative_on_domain (toGEV_mem_full htruth)),smul_eq_mul]
  by_cases hd : GEV.density d (toGEV truth) = 0
  · simp [hd]
    positivity
  · rw [show GEV.density d (toGEV truth)*(C/(1+d^2)/GEV.density d (toGEV truth)) = C/(1+d^2) by field_simp]
    rw [Real.norm_of_nonneg (by positivity),div_eq_mul_inv]

@[expose] noncomputable def sqrtContrast (truth : Param) (d : ℝ) (p : Param) : ℝ :=
  Real.log (GEV.density d (toGEV truth)) + 2*(Real.sqrt (GEV.density d p/GEV.density d (toGEV truth))-1)

theorem logDensity_le_sqrtContrast {truth : Param} (htruth : truth ∈ fitDomain) {d : ℝ} (hf : 0 < GEV.density d (toGEV truth))
    {p : Param} (hp : p ∈ GEV.fitDomain) :
    GEV.logDensity d p ≤ (sqrtContrast truth d p : EReal) := by
  unfold GEV.logDensity sqrtContrast
  split
  · rename_i hg
    apply EReal.coe_le_coe_iff.mpr
    have h := Real.log_le_sub_one_of_pos (Real.sqrt_pos.mpr (div_pos hg hf))
    rw [Real.log_sqrt (div_nonneg hg.le hf.le),Real.log_div hg.ne' hf.ne'] at h
    linarith
  · exact bot_le

theorem compact_sqrt_envelope {truth : Param} (htruth : truth ∈ fitDomain)
    (K : Set Param) (hK : IsCompact K) (hdom : K ⊆ GEV.fitDomain)
    {p : Param} (hp : p ∈ K) (hne : p ≠ toGEV truth) :
    ∃ (U : Set Param) (g : ℝ → ℝ), IsOpen U ∧ p ∈ U ∧ Measurable g ∧
      Integrable g (reflectedLaw truth) ∧
      (∀ᵐ d ∂reflectedLaw truth, ∀ q ∈ K ∩ U, sqrtContrast truth d q ≤ g d) ∧
      (∫ d,g d ∂reflectedLaw truth) < ∫ d,Real.log (GEV.density d (toGEV truth)) ∂reflectedLaw truth := by
  let := reflectedLaw_probability htruth
  obtain ⟨C,hC,hbound⟩ := GEV.compact_density_envelope K hK hdom ⟨p,hp⟩
  let r (n : ℕ) : ℝ := 1/((n:ℝ)+1)
  let J (n : ℕ) := K ∩ Metric.closedBall p (r n)
  have hr (n : ℕ) : 0 < r n := by dsimp [r]; positivity
  have hpJ (n : ℕ) : p ∈ J n := ⟨hp,Metric.mem_closedBall_self (hr n).le⟩
  have hj (n : ℕ) : IsCompact (J n) := hK.inter_right Metric.isClosed_closedBall
  let e (n : ℕ) (d : ℝ) := sSup ((fun q ↦ GEV.density d q) '' J n)
  have heme (n : ℕ) : Measurable (e n) :=
    GEV.compact_density_sup (J n) (hj n) (fun q hq ↦ hdom hq.1) ⟨p,hpJ n⟩
  have hbd (n : ℕ) (d : ℝ) : BddAbove ((fun q ↦ GEV.density d q) '' J n) := by
    refine ⟨C/(1+d^2),?_⟩
    rintro y ⟨q,hq,rfl⟩
    exact hbound q hq.1 d
  have hle (n : ℕ) (d : ℝ) (q : Param) (hq : q ∈ J n) : GEV.density d q ≤ e n d :=
    le_csSup (hbd n d) (mem_image_of_mem _ hq)
  have he0 (n : ℕ) (d : ℝ) : 0 ≤ e n d :=
    (GEV.density_nonnegative_on_domain (hdom hp)).trans (hle n d p (hpJ n))
  have heB (n : ℕ) (d : ℝ) : e n d ≤ C/(1+d^2) := by
    apply csSup_le (show ((fun q ↦ GEV.density d q) '' J n).Nonempty from ⟨_,mem_image_of_mem _ (hpJ n)⟩)
    rintro y ⟨q,hq,rfl⟩
    exact hbound q hq.1 d
  have hlim (d : ℝ) : Tendsto (fun n ↦ e n d) atTop (𝓝 (GEV.density d p)) := by
    have hu : UpperSemicontinuousOn (fun q ↦ GEV.density d q) K :=
      GEV.density_usc.comp (continuous_const.prodMk continuous_id).continuousOn
        (fun q hq ↦ ⟨mem_univ _,hdom hq⟩)
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hh := hu p hp (GEV.density d p+ε/2) (by linarith)
    obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
    obtain ⟨ρ,hρ,hρsub⟩ := Metric.mem_nhds_iff.mp hV
    have hz : Tendsto r atTop (𝓝 0) := by
      have hh := tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
      have hh' := hh.inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)⁻¹) atTop (𝓝 0) at hh'
      simpa [r,one_div] using hh'
    filter_upwards [hz.eventually (Iio_mem_nhds hρ)] with n hn
    have hupper : e n d ≤ GEV.density d p+ε/2 := by
      apply csSup_le (show ((fun q ↦ GEV.density d q) '' J n).Nonempty from ⟨_,mem_image_of_mem _ (hpJ n)⟩)
      rintro y ⟨q,hq,rfl⟩
      have hball : q ∈ Metric.ball p ρ := lt_of_le_of_lt hq.2 hn
      exact (hsub ⟨hρsub hball,hq.1⟩).le
    rw [Real.dist_eq,abs_of_nonneg (sub_nonneg.mpr (hle n d p (hpJ n)))]
    linarith
  let F (n : ℕ) (d : ℝ) := Real.sqrt (e n d/GEV.density d (toGEV truth))
  have hFm (n : ℕ) : Measurable (F n) :=
    ((heme n).div (GEV.density_measurable_on_data (toGEV truth))).sqrt
  let D (d : ℝ) := 1+(C/(1+d^2))/GEV.density d (toGEV truth)
  have hDi : Integrable D (reflectedLaw truth) := (integrable_const _).add (envelope_ratio_integrable htruth hC)
  have hFB (n : ℕ) : ∀ᵐ d ∂reflectedLaw truth, ‖F n d‖ ≤ D d := by
    filter_upwards [reflected_density_pos htruth] with d hf
    rw [Real.norm_of_nonneg (Real.sqrt_nonneg _)]
    unfold D
    have h := Real.sq_sqrt (div_nonneg (he0 n d) hf.le)
    have hh := div_le_div_of_nonneg_right (heB n d) hf.le
    nlinarith [sq_nonneg (Real.sqrt (e n d/GEV.density d (toGEV truth))-1)]
  have hFi (n : ℕ) : Integrable (F n) (reflectedLaw truth) := hDi.mono' (hFm n).aestronglyMeasurable (hFB n)
  have hFlim : ∀ᵐ d ∂reflectedLaw truth, Tendsto (fun n ↦ F n d) atTop
      (𝓝 (Real.sqrt (GEV.density d p/GEV.density d (toGEV truth)))) := by
    exact ae_of_all _ fun d ↦ Real.continuous_sqrt.continuousAt.tendsto.comp ((hlim d).div_const _)
  have hi := tendsto_integral_filter_of_dominated_convergence D
    (Eventually.of_forall fun n ↦ (hFm n).aestronglyMeasurable)
    (Eventually.of_forall hFB) hDi hFlim
  obtain ⟨n,hn⟩ := (hi.eventually (Iio_mem_nhds (reflected_strict_affinity htruth (hdom hp) hne))).exists
  let g (d : ℝ) := Real.log (GEV.density d (toGEV truth))+2*(F n d-1)
  refine ⟨Metric.ball p (r n),g,Metric.isOpen_ball,Metric.mem_ball_self (hr n),
    (GEV.density_measurable_on_data (toGEV truth)).log.add ((hFm n).sub measurable_const |>.const_mul _),
    (reflected_log_integrable htruth).add (((hFi n).sub (integrable_const _)).const_mul _),?_,?_⟩
  · filter_upwards [reflected_density_pos htruth] with d hf q hq
    have hh := hle n d q ⟨hq.1,Metric.ball_subset_closedBall hq.2⟩
    have h := Real.sqrt_le_sqrt (div_le_div_of_nonneg_right hh hf.le)
    unfold sqrtContrast g F
    linarith
  · unfold g
    change (∫ d,Real.log (GEV.density d (toGEV truth))+2*((F n) - (fun _ : ℝ ↦ (1:ℝ))) d ∂reflectedLaw truth) < _
    rw [integral_add (reflected_log_integrable htruth) (((hFi n).sub (integrable_const _)).const_mul _),
      integral_const_mul]
    simp only [Pi.sub_apply]
    rw [integral_sub (hFi n) (integrable_const _)]
    simp only [integral_const,probReal_univ,smul_eq_mul,one_mul]
    linarith

/-- Compact Wald separation for the extended log likelihood (including contact). -/
theorem compact_separation {truth : Param} (htruth : truth ∈ fitDomain)
    (s : IIDSample P (reflectedLaw truth)) (K : Set Param)
    (hK : IsCompact K) (hdom : K ⊆ GEV.fitDomain) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun d ↦ Real.log (GEV.density d (toGEV truth))) GEV.logDensity)
      (K ∩ {p | ε ≤ dist p (toGEV truth)}) δ := by
  classical
  let A := K ∩ {p | ε ≤ dist p (toGEV truth)}
  have hc : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have h (p : A) := compact_sqrt_envelope htruth K hK hdom p.prop.1 (by
    intro he
    have hh := p.prop.2
    change ε ≤ dist (p:Param) (toGEV truth) at hh
    rw [he,dist_self] at hh
    linarith)
  choose U g ho hz hm hi hbound hgap using h
  obtain ⟨F,hF⟩ := hc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F (fun i ↦ K ∩ U i)
    (fun i _ ↦ excludes_of_extended_envelope s ((GEV.density_measurable_on_data (toGEV truth)).log)
      (reflected_log_integrable htruth) (hm i) (hi i) (by
        filter_upwards [hbound i,reflected_density_pos htruth] with d hd hpos q hq
        exact (logDensity_le_sqrtContrast htruth hpos (hdom hq.1)).trans
          (EReal.coe_le_coe_iff.mpr (hd q hq))) (hgap i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro z hz'
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hz')
  obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hit,hz'.1,hiU⟩⟩

/-- Pull back the chart contrast. The truth log densities agree on a single
full-measure event for every observation in the IID sequence. -/
theorem reflected_gap_eq_ae {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) :
    let sr := s.mapObservations (show Measurable (fun x : ℝ ↦ -x) from measurable_neg)
    ∀ᵐ ω ∂P, ∀ n q, q ∈ fitDomain →
      extendedMeanGap s (truthLog p) logDensity n ω q =
      extendedMeanGap sr (fun d ↦ Real.log (GEV.density d (toGEV p))) GEV.logDensity
        n ω (toGEV q) := by
  dsimp only
  have hAE : ∀ᵐ ω ∂P, ∀ i, Real.log (GEV.density (-s.obs i ω) (toGEV p)) =
      truthLog p (s.obs i ω) := by
    apply ae_all_iff.mpr
    intro i
    have h := (reflected_truth_log hp).mono fun _ h ↦ h.2
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  filter_upwards [hAE] with ω hw n q hq
  unfold extendedMeanGap
  have hsum : (∑ i ∈ Finset.range n, logDensity (s.obs i ω) q) =
      ∑ i ∈ Finset.range n, GEV.logDensity (-s.obs i ω) (toGEV q) :=
    Finset.sum_congr rfl fun i _ ↦ extended_logDensity_eq_gev hq _
  have hmean : empiricalMean s (truthLog p) n ω =
      empiricalMean (s.mapObservations (show Measurable (fun x : ℝ ↦ -x) from measurable_neg))
        (fun d ↦ Real.log (GEV.density d (toGEV p))) n ω := by
    unfold empiricalMean
    congr 1
    exact Finset.sum_congr rfl fun i _ ↦ (hw i).symm
  change (if (∑ i ∈ Finset.range n, logDensity (s.obs i ω) q) = ⊥ then 1 else _) =
    (if (∑ i ∈ Finset.range n, GEV.logDensity (-s.obs i ω) (toGEV q)) = ⊥ then 1 else _)
  rw [hsum,hmean]
  rfl

theorem reflected_excludes_pullback {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) (S : Set Param) {δ : ℝ}
    (h : Excludes P (extendedMeanGap
      (s.mapObservations (show Measurable (fun x : ℝ ↦ -x) from measurable_neg))
      (fun d ↦ Real.log (GEV.density d (toGEV p))) GEV.logDensity) S δ) :
    Excludes P (extendedMeanGap s (truthLog p) logDensity)
      {q | q ∈ fitDomain ∧ toGEV q ∈ S} δ := by
  obtain ⟨G,hG,hE⟩ := h
  let E := {ω | ∀ n q, q ∈ fitDomain →
    extendedMeanGap s (truthLog p) logDensity n ω q =
    extendedMeanGap
      (s.mapObservations (show Measurable (fun x : ℝ ↦ -x) from measurable_neg))
      (fun d ↦ Real.log (GEV.density d (toGEV p))) GEV.logDensity n ω (toGEV q)}
  have hE0 : P Eᶜ = 0 := mem_ae_iff.mp (reflected_gap_eq_ae hp s)
  refine ⟨fun n ↦ G n ∩ E,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by
      rw [compl_inter]
      exact (measure_union_le _ _).trans_eq (by rw [hE0,add_zero])
  · intro n ω hw q hq
    rw [hw.2 n q hq.1]
    exact hE n ω hw.1 (toGEV q) hq.2

/-- Full-domain exclusion at every positive reported-coordinate distance.
This separates the Gumbel seam as well as all noncompact scale and
location escapes. It can be restricted to any held slice. -/
theorem full_domain_excludes {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (truthLog p) logDensity)
      (fitDomain ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨K,hK,hdom,δc,hδc,hconf⟩ := effective_confinement hp s
  have hξ : (toGEV p).2.2 ≠ 0 := (toGEV_mem hp).2.1.ne'
  have hc : ContinuousAt fromGEV (toGEV p) := by
    unfold fromGEV
    fun_prop (disch := exact hξ)
  obtain ⟨η,hη,hball⟩ := Metric.continuousAt_iff.mp hc ε hε
  let sr := s.mapObservations (show Measurable (fun x : ℝ ↦ -x) from measurable_neg)
  obtain ⟨δw,hδw,hwald⟩ := compact_separation hp sr K hK hdom η hη
  have hw := reflected_excludes_pullback hp s _ hwald
  refine ⟨min δc δw,lt_min hδc hδw,(hconf.union hw).mono ?_ le_rfl⟩
  intro q hq
  by_cases hqK : toGEV q ∈ K
  · right
    refine ⟨hq.1,hqK,?_⟩
    change η ≤ dist (toGEV q) (toGEV p)
    by_contra! hdist
    have h := hball hdist
    rw [fromGEV_toGEV hq.1,fromGEV_toGEV hp] at h
    exact (not_lt_of_ge hq.2) h
  · exact Or.inl ⟨hq.1,hqK⟩

/-- Consistency of every measurable sequence competitive with the truth
in mean log likelihood, with vanishing slack. -/
theorem consistent_of_gap {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fitDomain ∧
      extendedMeanGap s (truthLog p) logDensity n ω (m.estimate n ω) ≤ slack n ω)})
      atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := fitDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun n ↦ univ,by simp,?_⟩
    intro n ω hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes hp s hε

/-- The actual extended log-likelihood comparison with a finite
truth and nonnegative vanishing mean slack implies consistency. -/
theorem consistent_of_competitive {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fitDomain ∧
      0 ≤ slack n ω ∧
      ((∑ i ∈ Finset.range n, truthLog p (s.obs i ω)) : ℝ) ≤
        (∑ i ∈ Finset.range n, logDensity (s.obs i ω) (m.estimate n ω)) +
          (((n:ℝ)*slack n ω : ℝ):EReal))}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_gap hp s m hs
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro ω hw h
  exact hw ⟨h.1,extendedMeanGap_le_of_competitive s hn h.2.1 h.2.2⟩

end Asymptotics.Frechet

end
