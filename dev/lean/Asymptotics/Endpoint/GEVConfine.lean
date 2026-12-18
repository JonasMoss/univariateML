module

public import Asymptotics.Endpoint.GEVScore

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

/-!
# Confinement for global GEV fits

## Deviations

The exact global fit assumption starts at sample size two. When location
and scale are free, even a fixed shape permits arbitrarily large density
at a single observation. Measurable maximizing sequences on the stated
sample sizes are hypotheses.
-/


public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

@[expose] noncomputable def gap {a α : ℝ} (s : IIDSample P (distanceLaw a α)) :
    ℕ → Ω → Param → ℝ :=
  extendedMeanGap s (fun d ↦ Real.log (distanceDensity a α d)) logDensity

theorem log_distance_integrable {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    Integrable Real.log (distanceLaw a α) := by
  have hi := (distance_power_integrable (β := 1) ha h1 (by linarith)).add
    (inverse_distance_integrable ha h1)
  refine hi.mono' Real.measurable_log.aestronglyMeasurable ?_
  filter_upwards [(edgeLaw ha (show 0 < α by linarith)).distance_pos] with d hd
  change ‖Real.log d‖ ≤ d^(1:ℝ)+d⁻¹
  rw [Real.rpow_one,Real.norm_eq_abs]
  by_cases h : 1 ≤ d
  · rw [abs_of_nonneg (Real.log_nonneg h)]
    linarith [Real.log_le_sub_one_of_pos hd,inv_nonneg.mpr hd.le]
  · rw [abs_of_neg (Real.log_neg hd (lt_of_not_ge h)),← Real.log_inv]
    linarith [Real.log_le_sub_one_of_pos (inv_pos.mpr hd)]

theorem truth_log_integrable {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    Integrable (fun d ↦ Real.log (distanceDensity a α d)) (distanceLaw a α) := by
  let := distanceLaw_probability (α := α) ha
  have hp := (distance_power_integrable (β := α) ha h1 (by linarith)).const_mul (coefficient a α)
  have hi := ((integrable_const (Real.log α-α*Real.log a)).add
    ((log_distance_integrable ha h1).const_mul (α-1))).sub hp
  apply hi.congr
  filter_upwards [(edgeLaw ha (show 0 < α by linarith)).distance_pos] with d hd
  have h := log_distanceDensity (e := 0) (d := d) ha h1 (by simpa using hd)
  rw [zero_add] at h
  rw [h]
  simp only [Pi.sub_apply,Pi.add_apply,endpointLog,zero_add,div_eq_mul_inv,
    Real.mul_rpow hd.le (inv_nonneg.mpr ha.le)]
  unfold coefficient
  ring

theorem large_scale_excludes {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ B > 0, ∃ δ > 0, Excludes P (gap s) {p | p ∈ fitDomain ∧ B ≤ p.2.1} δ := by
  let := distanceLaw_probability (α := α) ha
  let T := ∫ d,Real.log (distanceDensity a α d) ∂distanceLaw a α
  let B := 2*Real.exp (1-T)
  have hB : 0 < B := by dsimp [B]; positivity
  refine ⟨B,hB,?_⟩
  apply excludes_of_extended_envelope s (g := fun _ ↦ T-1)
    ((density_measurable a α).log) (truth_log_integrable ha h1) measurable_const (integrable_const _) ?_ ?_
  · apply ae_of_all
    intro d p hp
    have hs : 0 < p.2.1 := hp.1.1
    unfold logDensity
    split
    · rename_i hpos
      apply EReal.coe_le_coe_iff.mpr
      have hh := (density_bound (d := d) hp.1).trans (div_le_div_of_nonneg_left (by norm_num) hB hp.2)
      have he : 2/B = Real.exp (T-1) := by
        unfold B
        rw [Real.exp_sub,Real.exp_sub]
        field_simp [Real.exp_ne_zero]
      rw [he] at hh
      exact (Real.log_le_iff_le_exp hpos).mpr hh
    · exact bot_le
  · simp [T]

/-- On any fixed observation region of mass greater than one half, if
the candidate location stays a positive distance away, the small-scale
escape is excluded. -/
theorem small_scale_excludes_far {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (A : Set ℝ) (hA : MeasurableSet A)
    (hmass : 1/2 < (distanceLaw a α).real A) {ε : ℝ} (hε : 0 < ε) :
    ∃ B > 0, ∃ δ > 0, Excludes P (gap s)
      {p | p ∈ fitDomain ∧ p.2.1 ≤ B ∧ ∀ d ∈ A, ε ≤ |-d-p.1|} δ := by
  let := distanceLaw_probability (α := α) ha
  let T := ∫ d,Real.log (distanceDensity a α d) ∂distanceLaw a α
  obtain ⟨κ,hκ,hκm⟩ := exists_between hmass
  let C := max 2 (3/ε^2)
  have hC : 0 < C := (by norm_num : (0:ℝ)<2).trans_le (le_max_left _ _)
  let B := min 1 (Real.exp ((T-1-Real.log C)/(2*κ-1)))
  have hB : 0 < B := lt_min one_pos (Real.exp_pos _)
  refine ⟨B,hB,?_⟩
  let f : ℝ → ℝ := A.indicator (fun _ ↦ 1)
  have hfm : Measurable f := measurable_const.indicator hA
  have hfi : Integrable f (distanceLaw a α) := (integrable_const _).indicator hA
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
      have he : (∫ d,f d ∂distanceLaw a α) = (distanceLaw a α).real A := by
        rw [show f = A.indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator hA,setIntegral_const,
          smul_eq_mul,mul_one]
      rw [he] at hw
      filter_upwards [hw.eventually (Ioi_mem_nhds hκm),eventually_gt_atTop (0:ℕ)] with n hn hn'
      exact ⟨hn,hn'⟩
  let R (d : ℝ) (p : Param) := Real.log C+(2*f d-1)*Real.log p.2.1
  let S : Set Param := {p | p ∈ fitDomain ∧ p.2.1 ≤ B ∧ ∀ d ∈ A, ε ≤ |-d-p.1|}
  have hE : ∃ δ > 0, Excludes P (fun n ω p ↦
      empiricalMean s (fun d ↦ Real.log (distanceDensity a α d)) n ω-
      empiricalMean s (fun d ↦ R d p) n ω) S δ := by
    apply excludes_of_mean_bound s (g := fun _ ↦ T-1)
      ((density_measurable a α).log) (truth_log_integrable ha h1) measurable_const (integrable_const _)
      (by simp [T]) H hH
    intro n ω hw p hp
    have hn : 0 < (n:ℝ) := Nat.cast_pos.mpr hw.2
    have hs : 0 < p.2.1 := hp.1.1
    have hσ : Real.log p.2.1 ≤ 0 := Real.log_nonpos hs.le (hp.2.1.trans (min_le_left _ _))
    have hl : Real.log p.2.1 ≤ (T-1-Real.log C)/(2*κ-1) :=
      (Real.log_le_iff_le_exp hs).mpr (hp.2.1.trans (min_le_right _ _))
    have hκ' : 0 < 2*κ-1 := by linarith
    have hmean : empiricalMean s (fun d ↦ R d p) n ω =
        Real.log C+(2*empiricalMean s f n ω-1)*Real.log p.2.1 := by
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
  have hs : 0 < p.2.1 := hp.1.1
  unfold logDensity
  split
  · rename_i hpos
    apply EReal.coe_le_coe_iff.mpr
    by_cases hd : d ∈ A
    · have hd' : ε ≤ |-d-p.1| := hp.2.2 d hd
      have hz : -d ≠ p.1 := by
        intro h
        rw [h,sub_self,abs_zero] at hd'
        linarith
      have hsq : ε^2 ≤ (-d-p.1)^2 := by nlinarith [sq_abs (-d-p.1)]
      have hbound := (density_tail_envelope hp.1 hz).trans
        (div_le_div_of_nonneg_left (by positivity) (sq_pos_of_pos hε) hsq)
      have hbound' : density d p ≤ C*p.2.1 := by
        apply hbound.trans
        have hh := mul_le_mul_of_nonneg_right (le_max_right 2 (3/ε^2)) hs.le
        convert hh using 1 <;> ring
      have hlog := Real.log_le_log hpos hbound'
      rw [Real.log_mul hC.ne' hs.ne'] at hlog
      simp [R,f,hd]
      linarith
    · have hbound := (density_bound (d := d) hp.1).trans
        (div_le_div_of_nonneg_right (le_max_left 2 (3/ε^2)) hs.le)
      have hlog := Real.log_le_log hpos hbound
      rw [Real.log_div hC.ne' hs.ne'] at hlog
      simp [R,f,hd]
      linarith
  · exact bot_le

@[expose] noncomputable def distanceQuantile (a α p : ℝ) : ℝ :=
  a*(-Real.log (1-p))^α⁻¹

theorem distanceQuantile_cdf {a α p : ℝ} (ha : 0 < a) (hα : 0 < α)
    (hp : 0 < p) (hp' : p < 1) :
    (distanceLaw a α).real (Iic (distanceQuantile a α p)) = p := by
  have hlog : 0 < -Real.log (1-p) := neg_pos.mpr (Real.log_neg (by linarith) (by linarith))
  have hq : 0 < distanceQuantile a α p := mul_pos ha (Real.rpow_pos_of_pos hlog _)
  rw [distance_cdf ha hα,ite_eq_left hq.le]
  unfold distanceQuantile
  rw [← mul_assoc,inv_mul_cancel₀ ha.ne',one_mul,
    ← Real.rpow_mul hlog.le,inv_mul_cancel₀ hα.ne',Real.rpow_one,neg_neg,Real.exp_log (by linarith : 0 < 1-p)]
  ring

theorem distanceQuantile_strictMono {a α p q : ℝ} (ha : 0 < a) (hα : 0 < α)
    (hp : 0 < p) (hpq : p < q) (hq : q < 1) :
    distanceQuantile a α p < distanceQuantile a α q := by
  unfold distanceQuantile
  apply mul_lt_mul_of_pos_left _ ha
  have hlog : 0 ≤ -Real.log (1-p) := by
    exact neg_nonneg.mpr (Real.log_nonpos (by linarith) (by linarith))
  apply Real.rpow_lt_rpow hlog _ (inv_pos.mpr hα)
  exact neg_lt_neg (Real.log_lt_log (by linarith : 0 < 1-q) (by linarith : 1-q < 1-p))

theorem small_scale_excludes {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ B > 0, ∃ δ > 0, Excludes P (gap s) {p | p ∈ fitDomain ∧ p.2.1 ≤ B} δ := by
  let := distanceLaw_probability (α := α) ha
  have hα : 0 < α := by linarith
  let l := distanceQuantile a α (3/10)
  let m := distanceQuantile a α (7/20)
  let u := distanceQuantile a α (13/20)
  let v := distanceQuantile a α (7/10)
  have hlm : l < m := distanceQuantile_strictMono ha hα (by norm_num) (by norm_num) (by norm_num)
  have hmu : m < u := distanceQuantile_strictMono ha hα (by norm_num) (by norm_num) (by norm_num)
  have huv : u < v := distanceQuantile_strictMono ha hα (by norm_num) (by norm_num) (by norm_num)
  let A := Iic l
  let D := Ioc m u
  let E := Ioi v
  have hA : (distanceLaw a α).real A = 3/10 := distanceQuantile_cdf ha hα (by norm_num) (by norm_num)
  have hD : (distanceLaw a α).real D = 3/10 := by
    unfold D
    rw [← Iic_sdiff_Iic,measureReal_sdiff (Iic_subset_Iic.mpr hmu.le) measurableSet_Iic,
      show (distanceLaw a α).real (Iic u)=13/20 from distanceQuantile_cdf ha hα (by norm_num) (by norm_num),
      show (distanceLaw a α).real (Iic m)=7/20 from distanceQuantile_cdf ha hα (by norm_num) (by norm_num)]
    norm_num
  have hE : (distanceLaw a α).real E = 3/10 := by
    unfold E
    rw [← compl_Iic,measureReal_compl measurableSet_Iic,probReal_univ,
      show (distanceLaw a α).real (Iic v)=7/10 from distanceQuantile_cdf ha hα (by norm_num) (by norm_num)]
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
  obtain ⟨B₁,hB₁,δ₁,hδ₁,h₁⟩ := small_scale_excludes_far ha h1 s (A ∪ D)
    (measurableSet_Iic.union measurableSet_Ioc) (by
      rw [measureReal_union hAD measurableSet_Ioc,hA,hD]; norm_num) hε
  obtain ⟨B₂,hB₂,δ₂,hδ₂,h₂⟩ := small_scale_excludes_far ha h1 s (A ∪ E)
    (measurableSet_Iic.union measurableSet_Ioi) (by
      rw [measureReal_union hAE measurableSet_Ioi,hA,hE]; norm_num) hε
  obtain ⟨B₃,hB₃,δ₃,hδ₃,h₃⟩ := small_scale_excludes_far ha h1 s (D ∪ E)
    (measurableSet_Ioc.union measurableSet_Ioi) (by
      rw [measureReal_union hDE measurableSet_Ioi,hD,hE]; norm_num) hε
  let B := min B₁ (min B₂ B₃)
  refine ⟨B,lt_min hB₁ (lt_min hB₂ hB₃),min (min δ₁ δ₂) δ₃,
    lt_min (lt_min hδ₁ hδ₂) hδ₃,?_⟩
  apply ((h₁.union h₂).union h₃).mono _ le_rfl
  intro p hp
  have hp₁ : p.2.1 ≤ B₁ := hp.2.trans (min_le_left _ _)
  have hp₂ : p.2.1 ≤ B₂ := hp.2.trans ((min_le_right _ _).trans (min_le_left _ _))
  have hp₃ : p.2.1 ≤ B₃ := hp.2.trans ((min_le_right _ _).trans (min_le_right _ _))
  by_cases hleft : -p.1 ≤ (l+m)/2
  · right
    refine ⟨hp.1,hp₃,?_⟩
    intro d hd
    rw [abs_of_nonpos (by
      rcases hd with hd|hd
      · have hh : m < d := hd.1; linarith
      · have hh : v < d := hd; linarith)]
    rcases hd with hd|hd
    · have hh : m < d := hd.1; linarith
    · have hh : v < d := hd; linarith
  · by_cases hright : (u+v)/2 ≤ -p.1
    · left; left
      refine ⟨hp.1,hp₁,?_⟩
      intro d hd
      rw [abs_of_nonneg (by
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
        rw [abs_of_nonneg (by linarith)]
        linarith
      · have hh : v < d := hd
        rw [abs_of_nonpos (by linarith)]
        linarith

theorem location_excludes {a α L U : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (hL : 0 < L) (hU : 0 < U) (s : IIDSample P (distanceLaw a α)) :
    ∃ B > 0, ∃ δ > 0, Excludes P (gap s)
      {p | p ∈ fitDomain ∧ L ≤ p.2.1 ∧ p.2.1 ≤ U ∧ B ≤ |p.1|} δ := by
  let := distanceLaw_probability (α := α) ha
  let T := ∫ d,Real.log (distanceDensity a α d) ∂distanceLaw a α
  let q := distanceQuantile a α (1/2)
  have hq : 0 < q := by
    unfold q distanceQuantile
    apply mul_pos ha
    apply Real.rpow_pos_of_pos
    exact neg_pos.mpr (Real.log_neg (by norm_num) (by norm_num))
  let A := Ioc 0 q
  have hA : (distanceLaw a α).real A = 1/2 := by
    unfold A
    rw [← Iic_sdiff_Iic,measureReal_sdiff (Iic_subset_Iic.mpr hq.le) measurableSet_Iic,
      show (distanceLaw a α).real (Iic q)=1/2 from distanceQuantile_cdf ha (by linarith) (by norm_num) (by norm_num),
      distance_cdf ha (by linarith) 0]
    simp [Real.zero_rpow (show α ≠ 0 by linarith)]
  let K := Real.log (2/L)
  let G := 2*(T-1)-K
  let B := q+1+Real.sqrt (3*U/Real.exp G)
  have hB : 0 < B := by dsimp [B]; linarith [Real.sqrt_nonneg (3*U/Real.exp G)]
  let g (d : ℝ) := if d ∈ A then G else K
  have hgm : Measurable g := measurable_const.ite measurableSet_Ioc measurable_const
  have hgi : Integrable g (distanceLaw a α) := by
    have he : g = fun d ↦ A.indicator (fun _ ↦ G-K) d+K := by
      funext d
      by_cases h : d ∈ A <;> simp [g,h]
    rw [he]
    exact ((integrable_const _).indicator measurableSet_Ioc).add (integrable_const _)
  refine ⟨B,hB,?_⟩
  apply excludes_of_extended_envelope s ((density_measurable a α).log)
    (truth_log_integrable ha h1) hgm hgi ?_ ?_
  · apply ae_of_all
    intro d p hp
    have hs : 0 < p.2.1 := hp.1.1
    unfold logDensity
    split
    · rename_i hpos
      apply EReal.coe_le_coe_iff.mpr
      by_cases hd : d ∈ A
      · have hdp : 0 < d := hd.1
        have hdl : d ≤ q := hd.2
        have hdist : B-q ≤ |-d-p.1| := by
          have hh := abs_sub_abs_le_abs_sub p.1 (-d)
          rw [abs_neg,abs_of_pos hdp,abs_sub_comm] at hh
          linarith [hp.2.2.2]
        have hclear : 0 < B-q := by dsimp [B]; linarith [Real.sqrt_nonneg (3*U/Real.exp G)]
        have hn : -d ≠ p.1 := by
          intro h
          rw [h,sub_self,abs_zero] at hdist
          linarith
        have hsq : 3*U/Real.exp G ≤ (-d-p.1)^2 := by
          have hr : 0 ≤ 3*U/Real.exp G := by positivity
          have hh := Real.sq_sqrt hr
          have hh' := Real.sqrt_nonneg (3*U/Real.exp G)
          dsimp [B] at hdist
          nlinarith [sq_abs (-d-p.1),abs_nonneg (-d-p.1)]
        have hbound : density d p ≤ Real.exp G := by
          apply (density_tail_envelope hp.1 hn).trans
          apply (div_le_iff₀ (sq_pos_of_ne_zero (sub_ne_zero.mpr hn))).mpr
          have hh := (div_le_iff₀ (Real.exp_pos G)).mp hsq
          nlinarith [hp.2.2.1]
        rw [show g d = G from ite_eq_left hd]
        exact (Real.log_le_iff_le_exp hpos).mpr hbound
      · rw [show g d = K from ite_eq_right hd]
        apply Real.log_le_log hpos
        exact (density_bound hp.1).trans (div_le_div_of_nonneg_left (by norm_num) hL hp.2.1)
    · exact bot_le
  · have he : g = fun d ↦ A.indicator (fun _ ↦ G-K) d+K := by
      funext d
      by_cases h : d ∈ A <;> simp [g,h]
    rw [he,integral_add ((integrable_const _).indicator measurableSet_Ioc) (integrable_const _),
      integral_indicator measurableSet_Ioc,setIntegral_const,smul_eq_mul,hA]
    simp [G,T]
    linarith

theorem density_measurable_on_data (p : Param) : Measurable (fun d ↦ density d p) := by
  unfold density
  split
  · fun_prop
  · apply Measurable.ite (measurableSet_lt measurable_const (by fun_prop))
    · fun_prop
    · apply Measurable.ite (by
        by_cases h : p.2.2 = -1
        · simp only [h,true_and]
          exact measurableSet_eq_fun (by fun_prop) measurable_const
        · simp [h]) measurable_const measurable_const

theorem truth_density_eq {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (d : ℝ) :
    density d (unchart (0,a,α)) = distanceDensity a α d := by
  by_cases hd : 0 < d
  · simpa only [zero_add] using density_chart (e := 0) ha h1 (by simpa using hd)
  · have hα : 0 < α := by linarith
    have hb : 1 + (-1/α)*((-d- (0-a))/(a/α)) = a⁻¹*d := by field_simp; ring
    unfold density unchart distanceDensity
    dsimp only
    rw [ite_eq_right (show -1/α ≠ 0 by positivity),hb,ite_eq_right hd,
      ite_eq_right (not_lt.mpr (mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr ha.le) (le_of_not_gt hd)))]
    have hne : -1/α ≠ -1 := by
      intro h
      have hh := (div_eq_iff hα.ne').mp h
      linarith
    simp [hne]

theorem strict_affinity {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) {p : Param}
    (hp : p ∈ fitDomain) (hne : p ≠ unchart (0,a,α)) :
    (∫ d,Real.sqrt (density d p/distanceDensity a α d) ∂distanceLaw a α) < 1 := by
  let f := distanceDensity a α
  let g (d : ℝ) := density d p
  have hf : ∀ d, 0 ≤ f d := density_nonnegative ha (by linarith)
  have hg : ∀ d, 0 ≤ g d := fun d ↦ density_nonnegative_on_domain hp
  have hfm : Measurable f := density_measurable a α
  have hgm : Measurable g := density_measurable_on_data p
  have hfi' : (∫ d,f d) = 1 := by
    simp_rw [f,← truth_density_eq ha h1]
    exact density_integral (truth_mem ha h1)
  have hgi' : (∫ d,g d) = 1 := density_integral hp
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
    apply density_identifiable hp (truth_mem ha h1)
    apply withDensity_congr_ae
    filter_upwards [hfg] with d hd
    rw [truth_density_eq ha h1 d]
    exact congrArg ENNReal.ofReal hd.symm
  have hEq : (∫ d,Real.sqrt (g d/f d) ∂distanceLaw a α) = ∫ d,H d := by
    rw [distance_density ha h1,integral_withDensity_eq_integral_toReal_smul hfm.ennreal_ofReal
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
  change (∫ d,Real.sqrt (g d/f d) ∂distanceLaw a α) < 1
  rw [hEq]
  linarith

/-- Small-scale, large-scale and escaping-location exclusion, on the full domain. -/
theorem confinement {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ fitDomain ∧
      ∃ δ > 0, Excludes P (gap s) (fitDomain \ K) δ := by
  obtain ⟨L,hL,δl,hδl,hl⟩ := small_scale_excludes ha h1 s
  obtain ⟨U,hU,δu,hδu,hu⟩ := large_scale_excludes ha h1 s
  obtain ⟨B,hB,δb,hδb,hb⟩ := location_excludes ha h1 hL hU s
  let K : Set Param := Icc (-B) B ×ˢ (Icc L U ×ˢ Icc (-1) 1)
  refine ⟨K,isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc),?_,
    min (min δl δu) δb,lt_min (lt_min hδl hδu) hδb,?_⟩
  · intro p hp
    exact ⟨hL.trans_le hp.2.1.1,hp.2.2.1,hp.2.2.2⟩
  · apply ((hl.union hu).union hb).mono _ le_rfl
    intro p hp
    by_cases hn : p.2.1 ≤ L
    · exact Or.inl (Or.inl ⟨hp.1,hn⟩)
    · by_cases hx : U ≤ p.2.1
      · exact Or.inl (Or.inr ⟨hp.1,hx⟩)
      · right
        refine ⟨hp.1,(le_of_not_ge hn),(le_of_not_ge hx),?_⟩
        by_contra! h
        exact hp.2 ⟨⟨(abs_lt.mp h).1.le,(abs_lt.mp h).2.le⟩,
          ⟨(le_of_not_ge hn),(le_of_not_ge hx)⟩,hp.1.2⟩

theorem compact_density_envelope (K : Set Param) (hK : IsCompact K) (hdom : K ⊆ fitDomain)
    (hne : K.Nonempty) :
    ∃ C > 0, ∀ p ∈ K, ∀ d : ℝ, density d p ≤ C/(1+d^2) := by
  obtain ⟨p,hp,hm⟩ := hK.exists_isMinOn hne
    (continuous_snd.fst.continuousOn : ContinuousOn (fun p : Param ↦ p.2.1) K)
  obtain ⟨U,hU⟩ := hK.bddAbove_image (continuous_snd.fst.continuousOn : ContinuousOn (fun p : Param ↦ p.2.1) K)
  obtain ⟨M,hM⟩ := hK.bddAbove_image (continuous_fst.abs.continuousOn : ContinuousOn (fun p : Param ↦ |p.1|) K)
  let L := p.2.1
  have hL : 0 < L := (hdom hp).1
  have hU' : 0 < U := hL.trans_le (hU (mem_image_of_mem _ hp))
  have hM' : 0 ≤ M := (abs_nonneg p.1).trans (hM (mem_image_of_mem _ hp))
  let R := 2*M+1
  let C := max (2/L*(1+R^2)) (24*U)
  have hC : 0 < C := (by positivity : 0 < 2/L*(1+R^2)).trans_le (le_max_left _ _)
  refine ⟨C,hC,?_⟩
  intro q hq d
  have hqL : L ≤ q.2.1 := hm hq
  have hqU : q.2.1 ≤ U := hU (mem_image_of_mem _ hq)
  have hqM : |q.1| ≤ M := hM (mem_image_of_mem _ hq)
  have hs : 0 < q.2.1 := (hdom hq).1
  by_cases hd : |d| ≤ R
  · apply (le_div_iff₀ (by positivity : 0 < 1+d^2)).mpr
    have hh := (density_bound (d := d) (hdom hq)).trans (div_le_div_of_nonneg_left (by norm_num) hL hqL)
    have hR : d^2 ≤ R^2 := by nlinarith [sq_abs d,abs_nonneg d]
    exact (mul_le_mul hh (show 1+d^2 ≤ 1+R^2 by linarith) (by positivity)
      (by positivity)).trans (le_max_left _ _)
  · have hR : R < |d| := lt_of_not_ge hd
    have hclear : |d|/2 ≤ |-d-q.1| := by
      have hh := abs_sub_abs_le_abs_sub (-d) q.1
      rw [abs_neg] at hh
      dsimp [R] at hR
      linarith
    have hdn : -d ≠ q.1 := by
      intro h
      rw [h,sub_self,abs_zero] at hclear
      dsimp [R] at hR
      linarith
    have hd0 : 0 < |d| := by dsimp [R] at hR; linarith
    have hsq : d^2/4 ≤ (-d-q.1)^2 := by nlinarith [sq_abs d,sq_abs (-d-q.1),abs_nonneg (-d-q.1)]
    have hbound := (density_tail_envelope (hdom hq) hdn).trans
      (div_le_div₀ (by positivity) (show 3*q.2.1 ≤ 3*U by linarith)
        (by nlinarith [sq_abs d]) hsq)
    apply hbound.trans
    apply (div_le_div_iff₀ (by nlinarith [sq_abs d]) (by positivity : 0 < 1+d^2)).mpr
    have hh : 1 ≤ d^2 := by dsimp [R] at hR; nlinarith [sq_abs d]
    have hC' : 24*U ≤ C := le_max_right _ _
    nlinarith [mul_le_mul_of_nonneg_right hC' (show 0 ≤ d^2/4 by positivity),
      mul_nonneg hU'.le (show 0 ≤ d^2-1 by linarith)]

/-- A compact supremum of the jointly USC density is measurable. -/
theorem compact_density_sup (K : Set Param) (hK : IsCompact K) (hdom : K ⊆ fitDomain)
    (hne : K.Nonempty) :
    Measurable (fun d ↦ sSup ((fun p ↦ density d p) '' K)) := by
  let e (d : ℝ) := sSup ((fun p ↦ density d p) '' K)
  have hm (d : ℝ) : ∃ p ∈ K, density d p = e d := by
    have hu : UpperSemicontinuousOn (fun p ↦ density d p) K :=
      density_usc.comp (continuous_const.prodMk continuous_id).continuousOn
        (fun p hp ↦ ⟨mem_univ _,hdom hp⟩)
    obtain ⟨p,hp,hmax⟩ := hu.exists_isMaxOn hne hK
    refine ⟨p,hp,le_antisymm (le_csSup (hu.bddAbove_of_isCompact hK) (mem_image_of_mem _ hp)) ?_⟩
    apply csSup_le (hne.image _)
    rintro y ⟨q,hq,rfl⟩
    exact hmax hq
  apply UpperSemicontinuous.measurable
  rw [upperSemicontinuous_iff_isClosed_preimage]
  intro c
  let : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let F (w : ℝ × K) := density w.1 w.2
  have hF : UpperSemicontinuous F := by
    rw [← upperSemicontinuousOn_univ_iff]
    exact density_usc.comp (continuous_fst.prodMk (continuous_subtype_val.comp continuous_snd)).continuousOn
      (fun w _ ↦ ⟨mem_univ _,hdom w.2.prop⟩)
  have he : e ⁻¹' Ici c = Prod.fst '' (F ⁻¹' Ici c) := by
    ext d
    constructor
    · intro hd
      obtain ⟨p,hp,he⟩ := hm d
      exact ⟨(d,⟨p,hp⟩),by change c ≤ density d p; rw [he]; exact hd,rfl⟩
    · rintro ⟨⟨x,p⟩,hx,rfl⟩
      have hle : density x p ≤ e x :=
        le_csSup ((density_usc.comp (continuous_const.prodMk continuous_id).continuousOn
          (fun q hq ↦ show (x,q) ∈ univ ×ˢ fitDomain from ⟨mem_univ _,hdom hq⟩)).bddAbove_of_isCompact hK)
          (mem_image_of_mem _ p.prop)
      exact (show c ≤ density x p from hx).trans hle
  change IsClosed (e ⁻¹' Ici c)
  rw [he]
  exact isClosedMap_fst_of_compactSpace _ (hF.isClosed_preimage c)

/-- The density envelope divided by the true density is integrable under
the distance law. The polynomial tail envelope is essential here. -/
theorem envelope_ratio_integrable {a α C : ℝ} (ha : 0 < a) (h1 : 1 < α) (hC : 0 < C) :
    Integrable (fun d ↦ (C/(1+d^2))/distanceDensity a α d) (distanceLaw a α) := by
  rw [distance_density ha h1,integrable_withDensity_iff_integrable_smul'
    (density_measurable a α).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have h := integrable_inv_one_add_sq.const_mul C
  have hf := density_measurable a α
  refine h.mono' ((hf.ennreal_ofReal.ennreal_toReal).smul ((by fun_prop : Measurable (fun d : ℝ ↦ C/(1+d^2))).div hf) |>.aestronglyMeasurable) (ae_of_all _ fun d ↦ ?_)
  simp only [ENNReal.toReal_ofReal (density_nonnegative ha (show 0 < α by linarith) d),smul_eq_mul]
  by_cases hd : distanceDensity a α d = 0
  · simp [hd]
    positivity
  · rw [show distanceDensity a α d*(C/(1+d^2)/distanceDensity a α d) = C/(1+d^2) by field_simp]
    rw [Real.norm_of_nonneg (by positivity),div_eq_mul_inv]

@[expose] noncomputable def sqrtContrast {a α : ℝ} (d : ℝ) (p : Param) : ℝ :=
  Real.log (distanceDensity a α d) + 2*(Real.sqrt (density d p/distanceDensity a α d)-1)

theorem logDensity_le_sqrtContrast {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) {d : ℝ} (hd : 0 < d)
    {p : Param} (hp : p ∈ fitDomain) :
    logDensity d p ≤ (sqrtContrast (a := a) (α := α) d p : EReal) := by
  have hf : 0 < distanceDensity a α d := by
    rw [distanceDensity,ite_eq_left hd]
    unfold coefficient
    positivity
  unfold logDensity sqrtContrast
  split
  · rename_i hg
    apply EReal.coe_le_coe_iff.mpr
    have h := Real.log_le_sub_one_of_pos (Real.sqrt_pos.mpr (div_pos hg hf))
    rw [Real.log_sqrt (div_nonneg hg.le hf.le),Real.log_div hg.ne' hf.ne'] at h
    linarith
  · exact bot_le

theorem compact_sqrt_envelope {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (K : Set Param) (hK : IsCompact K) (hdom : K ⊆ fitDomain)
    {p : Param} (hp : p ∈ K) (hne : p ≠ unchart (0,a,α)) :
    ∃ (U : Set Param) (g : ℝ → ℝ), IsOpen U ∧ p ∈ U ∧ Measurable g ∧
      Integrable g (distanceLaw a α) ∧
      (∀ᵐ d ∂distanceLaw a α, ∀ q ∈ K ∩ U, sqrtContrast (a := a) (α := α) d q ≤ g d) ∧
      (∫ d,g d ∂distanceLaw a α) < ∫ d,Real.log (distanceDensity a α d) ∂distanceLaw a α := by
  let := distanceLaw_probability (α := α) ha
  obtain ⟨C,hC,hbound⟩ := compact_density_envelope K hK hdom ⟨p,hp⟩
  let r (n : ℕ) : ℝ := 1/((n:ℝ)+1)
  let J (n : ℕ) := K ∩ Metric.closedBall p (r n)
  have hr (n : ℕ) : 0 < r n := by dsimp [r]; positivity
  have hpJ (n : ℕ) : p ∈ J n := ⟨hp,Metric.mem_closedBall_self (hr n).le⟩
  have hj (n : ℕ) : IsCompact (J n) := hK.inter_right Metric.isClosed_closedBall
  let e (n : ℕ) (d : ℝ) := sSup ((fun q ↦ density d q) '' J n)
  have heme (n : ℕ) : Measurable (e n) :=
    compact_density_sup (J n) (hj n) (fun q hq ↦ hdom hq.1) ⟨p,hpJ n⟩
  have hbd (n : ℕ) (d : ℝ) : BddAbove ((fun q ↦ density d q) '' J n) := by
    refine ⟨C/(1+d^2),?_⟩
    rintro y ⟨q,hq,rfl⟩
    exact hbound q hq.1 d
  have hle (n : ℕ) (d : ℝ) (q : Param) (hq : q ∈ J n) : density d q ≤ e n d :=
    le_csSup (hbd n d) (mem_image_of_mem _ hq)
  have he0 (n : ℕ) (d : ℝ) : 0 ≤ e n d :=
    (density_nonnegative_on_domain (hdom hp)).trans (hle n d p (hpJ n))
  have heB (n : ℕ) (d : ℝ) : e n d ≤ C/(1+d^2) := by
    apply csSup_le (show ((fun q ↦ density d q) '' J n).Nonempty from ⟨_,mem_image_of_mem _ (hpJ n)⟩)
    rintro y ⟨q,hq,rfl⟩
    exact hbound q hq.1 d
  have hlim (d : ℝ) : Tendsto (fun n ↦ e n d) atTop (𝓝 (density d p)) := by
    have hu : UpperSemicontinuousOn (fun q ↦ density d q) K :=
      density_usc.comp (continuous_const.prodMk continuous_id).continuousOn
        (fun q hq ↦ ⟨mem_univ _,hdom hq⟩)
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hh := hu p hp (density d p+ε/2) (by linarith)
    obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
    obtain ⟨ρ,hρ,hρsub⟩ := Metric.mem_nhds_iff.mp hV
    have hz : Tendsto r atTop (𝓝 0) := by
      have hh := tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
      have hh' := hh.inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)⁻¹) atTop (𝓝 0) at hh'
      simpa [r,one_div] using hh'
    filter_upwards [hz.eventually (Iio_mem_nhds hρ)] with n hn
    have hupper : e n d ≤ density d p+ε/2 := by
      apply csSup_le (show ((fun q ↦ density d q) '' J n).Nonempty from ⟨_,mem_image_of_mem _ (hpJ n)⟩)
      rintro y ⟨q,hq,rfl⟩
      have hball : q ∈ Metric.ball p ρ := lt_of_le_of_lt hq.2 hn
      exact (hsub ⟨hρsub hball,hq.1⟩).le
    rw [Real.dist_eq,abs_of_nonneg (sub_nonneg.mpr (hle n d p (hpJ n)))]
    linarith
  let F (n : ℕ) (d : ℝ) := Real.sqrt (e n d/distanceDensity a α d)
  have hFm (n : ℕ) : Measurable (F n) :=
    ((heme n).div (density_measurable a α)).sqrt
  let D (d : ℝ) := 1+(C/(1+d^2))/distanceDensity a α d
  have hDi : Integrable D (distanceLaw a α) := (integrable_const _).add (envelope_ratio_integrable ha h1 hC)
  have hFB (n : ℕ) : ∀ᵐ d ∂distanceLaw a α, ‖F n d‖ ≤ D d := by
    filter_upwards [(edgeLaw ha (show 0 < α by linarith)).distance_pos] with d hd
    have hf : 0 < distanceDensity a α d := by
      rw [distanceDensity,ite_eq_left hd]
      unfold coefficient
      positivity
    rw [Real.norm_of_nonneg (Real.sqrt_nonneg _)]
    unfold D
    have h := Real.sq_sqrt (div_nonneg (he0 n d) hf.le)
    have hh := div_le_div_of_nonneg_right (heB n d) hf.le
    nlinarith [sq_nonneg (Real.sqrt (e n d/distanceDensity a α d)-1)]
  have hFi (n : ℕ) : Integrable (F n) (distanceLaw a α) := hDi.mono' (hFm n).aestronglyMeasurable (hFB n)
  have hFlim : ∀ᵐ d ∂distanceLaw a α, Tendsto (fun n ↦ F n d) atTop
      (𝓝 (Real.sqrt (density d p/distanceDensity a α d))) := by
    exact ae_of_all _ fun d ↦ Real.continuous_sqrt.continuousAt.tendsto.comp ((hlim d).div_const _)
  have hi := tendsto_integral_filter_of_dominated_convergence D
    (Eventually.of_forall fun n ↦ (hFm n).aestronglyMeasurable)
    (Eventually.of_forall hFB) hDi hFlim
  obtain ⟨n,hn⟩ := (hi.eventually (Iio_mem_nhds (strict_affinity ha h1 (hdom hp) hne))).exists
  let g (d : ℝ) := Real.log (distanceDensity a α d)+2*(F n d-1)
  refine ⟨Metric.ball p (r n),g,Metric.isOpen_ball,Metric.mem_ball_self (hr n),
    (density_measurable a α).log.add ((hFm n).sub measurable_const |>.const_mul _),
    (truth_log_integrable ha h1).add (((hFi n).sub (integrable_const _)).const_mul _),?_,?_⟩
  · filter_upwards [(edgeLaw ha (show 0 < α by linarith)).distance_pos] with d hd q hq
    have hf : 0 < distanceDensity a α d := by rw [distanceDensity,ite_eq_left hd]; unfold coefficient; positivity
    have hh := hle n d q ⟨hq.1,Metric.ball_subset_closedBall hq.2⟩
    have h := Real.sqrt_le_sqrt (div_le_div_of_nonneg_right hh hf.le)
    unfold sqrtContrast g F
    linarith
  · unfold g
    change (∫ d,Real.log (distanceDensity a α d)+2*((F n) - (fun _ : ℝ ↦ (1:ℝ))) d ∂distanceLaw a α) < _
    rw [integral_add (truth_log_integrable ha h1) (((hFi n).sub (integrable_const _)).const_mul _),
      integral_const_mul]
    simp only [Pi.sub_apply]
    rw [integral_sub (hFi n) (integrable_const _)]
    simp only [integral_const,probReal_univ,smul_eq_mul,one_mul]
    linarith

/-- Compact Wald separation for the extended log likelihood (including contact). -/
theorem compact_separation {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (K : Set Param)
    (hK : IsCompact K) (hdom : K ⊆ fitDomain) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (gap s)
      (K ∩ {p | ε ≤ dist p (unchart (0,a,α))}) δ := by
  classical
  let A := K ∩ {p | ε ≤ dist p (unchart (0,a,α))}
  have hc : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have h (p : A) := compact_sqrt_envelope ha h1 K hK hdom p.prop.1 (by
    intro he
    have hh := p.prop.2
    change ε ≤ dist (p:Param) (unchart (0,a,α)) at hh
    rw [he,dist_self] at hh
    linarith)
  choose U g ho hz hm hi hbound hgap using h
  obtain ⟨F,hF⟩ := hc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F (fun i ↦ K ∩ U i)
    (fun i _ ↦ excludes_of_extended_envelope s ((density_measurable a α).log)
      (truth_log_integrable ha h1) (hm i) (hi i) (by
        filter_upwards [hbound i,(edgeLaw ha (show 0 < α by linarith)).distance_pos] with d hd hpos q hq
        exact (logDensity_le_sqrtContrast ha h1 hpos (hdom hq.1)).trans
          (EReal.coe_le_coe_iff.mpr (hd q hq))) (hgap i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro z hz'
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hz')
  obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hit,hz'.1,hiU⟩⟩

theorem competitive {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fitDomain ∧
      gap s n ω (m.estimate n ω) ≤ 0)}) atTop (𝓝 0) := by
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hnon (d : ℝ) (p : Param) (hp : p ∈ fitDomain) : 0 ≤ density d p := by
    have hs : 0 < p.2.1 := hp.1
    unfold density
    split
    · positivity
    · dsimp only; split
      · rename_i hb
        positivity
      · split <;> positivity
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_gt_atTop (1 : ℕ)] with n hn1
  have hn : 0 < n := by omega
  have hw : ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧ gap s n ω (m.estimate n ω) ≤ 0 := by
    filter_upwards [hsupport, hm n hn1] with ω hω hfit
    let p := m.estimate n ω
    let q := unchart (0,a,α)
    have ht (i : Fin n) : 0 < density (s.obs i ω) q := by
      have hd := hω i
      rw [show q = unchart (0,a,α) from rfl, density_chart ha h1 (by simpa using hd), zero_add,
        distanceDensity, ite_eq_left hd]
      unfold coefficient
      positivity
    have hprod : 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) q :=
      Finset.prod_pos fun i _ ↦ ht i
    have hle := hfit.2 (truth_mem ha h1)
    have hfpos : 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) p := hprod.trans_le hle
    have hfp (i : Fin n) : 0 < density (s.obs i ω) p := by
      refine lt_of_le_of_ne (hnon _ _ hfit.1) ?_
      intro he
      exact hfpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) he.symm)
    have hsum := Real.strictMonoOn_log.monotoneOn hprod hfpos hle
    unfold fitLikelihood at hsum
    rw [Real.log_prod (fun i _ ↦ (ht i).ne'), Real.log_prod (fun i _ ↦ (hfp i).ne')] at hsum
    have hs : (∑ i ∈ Finset.range n, Real.log (distanceDensity a α (s.obs i ω))) ≤
        ∑ i ∈ Finset.range n, Real.log (density (s.obs i ω) p) := by
      rw [← Fin.sum_univ_eq_sum_range, ← Fin.sum_univ_eq_sum_range]
      convert hsum using 1
      apply Finset.sum_congr rfl
      intro i _
      rw [show q = unchart (0,a,α) from rfl, density_chart ha h1 (by simpa using hω i), zero_add]
    refine ⟨hfit.1, ?_⟩
    apply extendedMeanGap_le_of_competitive s hn (by norm_num)
    have hlog : (∑ i ∈ Finset.range n, logDensity (s.obs i ω) p) =
        ((∑ i ∈ Finset.range n, Real.log (density (s.obs i ω) p)) : ℝ) := by
      change _ = Real.toERealAddHom _
      rw [map_sum]
      apply Finset.sum_congr rfl
      intro i hi
      simp [logDensity, hfp ⟨i, Finset.mem_range.mp hi⟩]
    rw [hlog]
    simpa using (EReal.coe_le_coe_iff.mpr hs)
  exact (ae_iff.mp hw).symm

theorem consistency {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart (0,a,α)) := by
  obtain ⟨K,hK,hdom,hconf⟩ := confinement ha h1 h2 s
  exact consistent_of_positive_excludes m hconf
    (compact_separation ha h1 h2 s K hK hdom)
    (tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)) (competitive ha h1 s m hm)


end Asymptotics.Endpoint.GEV

end
