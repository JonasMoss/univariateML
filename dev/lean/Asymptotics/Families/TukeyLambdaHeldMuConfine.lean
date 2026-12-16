module

public import Asymptotics.Families.TukeyLambdaInformation
import all UnivariateML.Family.TL3HeldMu
import all UnivariateML.Family.AE10TukeyLambda
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false

/-! # The held-location exception to the fitted lower shape bound

## Deviations

Escape to minus infinity uses only log moment conditions and a fixed
location. The subsequent small-scale and compact arguments specialize
to the original interior negative-shape domain.
-/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.TLHeldScale (Q)
open UnivariateML.LocScaleTukeyLambda (weight)
open StudentSmallDf (weighted_kernel_integrable)

theorem negative_density_graph {q : V} (hq : q∈wideDomain) (hl : q 2≤0) (x : ℝ) :
    ∃ u∈Ioo (0:ℝ) 1,Q (q 2) u=(x-q 0)/q 1 ∧
      density x q=weight (q 2) u/q 1 := by
  obtain ⟨u,hu,he⟩ := UnivariateML.TLHeldScale.nonpositive_quantile_surjective hl ((x-q 0)/q 1)
  exact ⟨u,hu,he,density_on_observation ⟨hq,hl.trans (by norm_num)⟩ hu he⟩

theorem negative_density_peak {q : V} (hq : q∈wideDomain) (hl : q 2≤0) (x : ℝ) :
    density x q≤1/(2*q 1) := by
  obtain ⟨u,hu,he,hd⟩ := negative_density_graph hq hl x
  rw [hd]
  have h := UnivariateML.TL3HeldMu.fitted_weight_bounds hq.2 (Ioo_subset_Icc_self hu)
  exact (div_le_div_of_nonneg_right h.2 hq.1.le).trans_eq (by ring)

theorem negative_density_shape {q : V} (hq : q∈wideDomain) (hl : q 2<0) {x : ℝ}
    (hx : x≠q 0) : density x q≤1/(2*(-q 2)*|x-q 0|) := by
  obtain ⟨u,hu,he,hd⟩ := negative_density_graph hq hl.le x
  have h := UnivariateML.TL3HeldMu.inverse_shape_density (a:= -q 2) (neg_pos.mpr hl) hu
  rw [neg_neg,he,abs_div,abs_of_pos hq.1] at h
  rw [hd]
  have hp : 0<2*(-q 2)*|x-q 0| := by positivity [neg_pos.mpr hl,abs_pos.mpr (sub_ne_zero.mpr hx)]
  apply (le_div_iff₀ hp).mpr
  linarith only [h,show weight (q 2) u/q 1*(2*(-q 2)*|x-q 0|)=
    2*((-q 2)*(|x-q 0|/q 1)*weight (q 2) u) by ring]

theorem negative_density_small {q : V} (hq : q∈wideDomain) (hl : q 2≤0)
    {A ε x : ℝ} (hA : -A≤q 2) (he : 0<ε) (he' : ε≤1/2) (hx : x≠q 0) :
    density x q≤2*ε/|x-q 0|+2*ε^(-A-1)*q 1/|x-q 0|^2 := by
  obtain ⟨u,hu,huq,hd⟩ := negative_density_graph hq hl x
  rw [hd]
  exact UnivariateML.TL3HeldMu.radial_likelihood_bound hA hq.2 hq.1 (sub_ne_zero.mpr hx) hu huq he he'

theorem logE_le_log {q : V} (hq : q∈wideDomain) {x U : ℝ} (hU : 0<U)
    (h : density x q≤U) : logE x q≤(log U:EReal) := by
  by_cases hz : density x q=0
  · simp [logE,hz]
  · rw [logE,if_neg hz,EReal.coe_le_coe_iff]
    exact log_le_log (lt_of_le_of_ne (density_nonneg_wide hq x) (Ne.symm hz)) h

theorem residual_log_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ log |x-p 0|) (law p) := by
  let S := Icc (p 0-1) (p 0+1)
  have hS : MeasurableSet S := measurableSet_Icc
  have hm : Measurable (fun x : ℝ ↦ log |x-p 0|) :=
    Real.measurable_log.comp (continuous_id.sub continuous_const).abs.measurable
  obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  have hpeak (x : ℝ) : density x p≤C :=
    (hD x p (Metric.mem_closedBall_self hr.le)).trans
      (mul_le_of_le_one_right hC.le (rpow_le_one_of_one_le_of_nonpos (by nlinarith [sq_nonneg x]) (by norm_num)))
  have hi : IntegrableOn (fun x : ℝ ↦ log (x-p 0)) S := by
    have h := (intervalIntegral.intervalIntegrable_log' (a:= -1) (b:=1)).comp_sub_right (p 0)
    apply intervalIntegrable_iff_integrableOn_Icc_of_le (by dsimp [S]; linarith) |>.mp
    simpa [S,add_comm,sub_eq_add_neg] using h
  have hi' : IntegrableOn (fun x : ℝ ↦ log |x-p 0|) S := by
    simpa only [Real.log_abs] using hi
  rw [withDensity_integrable_iff hp,← integrableOn_univ,← union_compl_self S,integrableOn_union]
  constructor
  · apply (hi'.abs.const_mul C).mono' ((truth_density_continuous hp).measurable.mul hm).aestronglyMeasurable
    filter_upwards [] with x
    rw [Real.norm_eq_abs,Pi.mul_apply,abs_mul,abs_of_nonneg (truth_density_pos hp x).le]
    exact mul_le_mul_of_nonneg_right (hpeak x) (abs_nonneg _)
  · have hI := (weighted_kernel_integrable (a:=1) (b:=1/4) (by norm_num)).const_mul
      (C*(4*(2+|p 0|)^(1/4:ℝ)))
    apply hI.restrict.mono' ((truth_density_continuous hp).measurable.mul hm).aestronglyMeasurable
    filter_upwards [ae_restrict_mem hS.compl] with x hx
    have hfar : 1≤|x-p 0| := by
      by_contra! h
      apply hx
      exact ⟨by linarith [(abs_lt.mp h).1],by linarith [(abs_lt.mp h).2]⟩
    have hlog : 0≤log |x-p 0| := log_nonneg hfar
    have habs : |x-p 0|≤(2+|p 0|)*(1+x^2) := by
      have h := abs_sub x (p 0)
      nlinarith [sq_nonneg (|x|-1),sq_abs x,mul_nonneg (abs_nonneg (p 0)) (sq_nonneg x)]
    have hlog' : log |x-p 0|≤4*(2+|p 0|)^(1/4:ℝ)*StudentSmallDf.weight (1/4:ℝ) x := by
      have h := log_le_rpow_div (abs_nonneg (x-p 0)) (by norm_num : (0:ℝ)<1/4)
      have hh := rpow_le_rpow (abs_nonneg _) habs (by norm_num : (0:ℝ)≤1/4)
      rw [mul_rpow (by positivity) (by positivity)] at hh
      unfold StudentSmallDf.weight
      linarith only [h,hh]
    rw [Real.norm_eq_abs,Pi.mul_apply,abs_mul,abs_of_nonneg (truth_density_pos hp x).le,abs_of_nonneg hlog]
    calc
      _ ≤ (C*(1+x^2)^(-1:ℝ))*(4*(2+|p 0|)^(1/4:ℝ)*StudentSmallDf.weight (1/4:ℝ) x) :=
        mul_le_mul (hD x p (Metric.mem_closedBall_self hr.le)) hlog' hlog (by positivity)
      _ = _ := by ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def extraDomain (p : V) : Set V := {q∈wideDomain | q 0=p 0 ∧ q 2≤-1}

theorem extra_shape_excludes_of_moments {p : V} (s : IIDSample P (law p))
    [IsProbabilityMeasure (law p)] {T : ℝ → ℝ} (hmT : Measurable T)
    (hiT : Integrable T (law p)) (hi : Integrable (fun x ↦ log |x-p 0|) (law p)) :
    ∃ A≥(1:ℝ), ∃ δ>0, Excludes P (extendedMeanGap s T logE)
      {q∈extraDomain p | q 2≤-A} δ := by
  let L := ∫ x, T x ∂law p
  let M := ∫ x, log |x-p 0| ∂law p
  let A := max 1 (exp (-L-M+2))
  have hA : 1≤A := le_max_left _ _
  let g (x : ℝ) := -log (2*A)-log |x-p 0|
  have hm : Measurable (fun x : ℝ ↦ log |x-p 0|) :=
    Real.measurable_log.comp (continuous_id.sub continuous_const).abs.measurable
  have hgi : Integrable g (law p) := (integrable_const _).sub hi
  have hgap : (∫ x,g x ∂law p)<L := by
    have ha : exp (-L-M+2)≤2*A := by
      have h := le_max_right (1:ℝ) (exp (-L-M+2))
      linarith
    have hlog := log_le_log (exp_pos _) ha
    rw [log_exp] at hlog
    dsimp [g]
    rw [integral_sub (integrable_const _) hi]
    simp only [integral_const,probReal_univ,one_smul]
    change -log (2*A)-M<L
    linarith
  have hb : ∀ᵐ x ∂law p, ∀ q∈{q∈extraDomain p | q 2≤-A}, logE x q≤(g x:EReal) := by
    have hae : ∀ᵐ x ∂law p,x≠p 0 := by
      rw [ae_iff]
      have hz : law p {p 0} = 0 := withDensity_absolutelyContinuous volume _ (measure_singleton _)
      simpa using hz
    filter_upwards [hae] with x hx q hq
    have hq' : q∈wideDomain := hq.1.1
    have hneg : q 2<0 := by linarith [hq.2,hA]
    have h := negative_density_shape hq' hneg (show x≠q 0 by rw [hq.1.2.1]; exact hx)
    rw [hq.1.2.1] at h
    have h' : density x q≤1/(2*A*|x-p 0|) := h.trans
      (one_div_le_one_div_of_le (by positivity [abs_pos.mpr (sub_ne_zero.mpr hx),show 0<A by linarith])
        (by gcongr; linarith [hq.2]))
    apply (logE_le_log hq' (by positivity [abs_pos.mpr (sub_ne_zero.mpr hx),show 0<A by linarith]) h').trans
    rw [EReal.coe_le_coe_iff,log_div one_ne_zero (by positivity [abs_pos.mpr (sub_ne_zero.mpr hx),show 0<A by linarith]),
      log_mul (by positivity : 2*A≠0) (abs_pos.mpr (sub_ne_zero.mpr hx)).ne',log_one]
    dsimp [g]
    linarith

  obtain ⟨δ,hδ,hE⟩ := excludes_of_extended_envelope s hmT hiT (measurable_const.sub hm) hgi hb hgap
  exact ⟨A,hA,δ,hδ,hE⟩

theorem extra_shape_excludes {p : V} (hp : p∈domain) (s : IIDSample P (law p)) :
    ∃ A≥(1:ℝ), ∃ δ>0, Excludes P (extendedMeanGap s (fun x ↦ logDensity x p) logE)
      {q∈extraDomain p | q 2≤-A} δ := by
  letI := probability hp
  exact extra_shape_excludes_of_moments s (truth_log_continuous hp).measurable
    (truth_log_integrable hp) (residual_log_integrable hp)

theorem extra_large_scale_excludes {p : V} (hp : p∈domain) (s : IIDSample P (law p)) :
    ∃ S>0, ∃ δ>0, Excludes P (extendedMeanGap s (fun x ↦ logDensity x p) logE)
      {q∈extraDomain p | S≤q 1} δ := by
  letI := probability hp
  let L := ∫ x,logDensity x p ∂law p
  let S := exp (-L+2)
  have hS : 0<S := exp_pos _
  let g := -log (2*S)
  have hgap : (∫ _ : ℝ,g ∂law p)<L := by
    simp only [integral_const,probReal_univ,one_smul]
    have h := log_le_log hS (by linarith : S≤2*S)
    dsimp [S] at h
    rw [log_exp] at h
    dsimp [g,S]
    linarith
  have hb : ∀ᵐ x ∂law p, ∀ q∈{q∈extraDomain p | S≤q 1}, logE x q≤(g:EReal) := by
    filter_upwards [] with x q hq
    have hq' : q∈wideDomain := hq.1.1
    have hneg : q 2≤0 := by linarith [hq.1.2.2]
    have h := (negative_density_peak hq' hneg x).trans
      (one_div_le_one_div_of_le (by positivity) (by linarith [hq.2] : 2*S≤2*q 1))
    apply (logE_le_log hq' (by positivity) h).trans
    rw [EReal.coe_le_coe_iff,log_div one_ne_zero (by positivity),log_one]
    dsimp [g]
    linarith
  obtain ⟨δ,hδ,hE⟩ := excludes_of_extended_envelope s (truth_log_continuous hp).measurable
    (truth_log_integrable hp) measurable_const (integrable_const g) hb hgap
  exact ⟨S,hS,δ,hδ,hE⟩

theorem extra_small_scale_excludes {p : V} (hp : p∈domain) (s : IIDSample P (law p)) (A : ℝ) :
    ∃ d>0, ∃ δ>0, Excludes P (extendedMeanGap s (fun x ↦ logDensity x p) logE)
      {q∈extraDomain p | -A≤q 2 ∧ q 1≤d} δ := by
  letI := probability hp
  let f (x : ℝ) := (Ioi (p 0+1)).indicator (fun _ ↦ (1:ℝ)) x
  have hfm : Measurable f := measurable_const.indicator measurableSet_Ioi
  have hfi : Integrable f (law p) := (integrable_const _).indicator measurableSet_Ioi
  let c := ∫ x,f x ∂law p
  have hc : 0<c := by
    unfold c f
    rw [integral_indicator measurableSet_Ioi,integral_const]
    simpa [Measure.real] using tail_mass_positive hp (p 0+1)
  let M := ∫ x,log |x-p 0| ∂law p
  let L := ∫ x,logDensity x p ∂law p
  let D := min (-1:ℝ) ((L+M-2)/c)
  have hD : D≤-1 := min_le_left _ _
  have hDc : D*c≤L+M-2 := (le_div_iff₀ hc).mp (min_le_right _ _)
  let ε := exp D/4
  have he : 0<ε := by dsimp [ε]; positivity
  have he' : ε≤1/2 := by
    have hh := exp_le_one_iff.mpr (show D≤0 by linarith)
    dsimp [ε]
    linarith
  let d := ε/ε^(-A-1)
  have hd : 0<d := by dsimp [d]; positivity
  let g (x : ℝ) := -log |x-p 0|+D*f x
  have hi := residual_log_integrable hp
  have hm : Measurable (fun x : ℝ ↦ log |x-p 0|) :=
    Real.measurable_log.comp (continuous_id.sub continuous_const).abs.measurable
  have hgi : Integrable g (law p) := hi.neg.add (hfi.const_mul D)
  have hgm : Measurable g := hm.neg.add (hfm.const_mul D)
  have hgap : (∫ x,g x ∂law p)<L := by
    dsimp [g]
    rw [integral_add (show Integrable (fun x ↦ -log |x-p 0|) (law p) from hi.neg) (hfi.const_mul D),integral_neg,integral_const_mul]
    change -M+D*c<L
    linarith
  have hb : ∀ᵐ x ∂law p, ∀ q∈{q∈extraDomain p | -A≤q 2 ∧ q 1≤d}, logE x q≤(g x:EReal) := by
    have hae : ∀ᵐ x ∂law p,x≠p 0 := by
      rw [ae_iff]
      simpa using (law_null_iff hp {p 0}).mpr (measure_singleton (p 0))
    filter_upwards [hae] with x hx q hq
    have hq' : q∈wideDomain := hq.1.1
    have hneg : q 2<0 := by linarith [hq.1.2.2]
    have hx' : x≠q 0 := by rw [hq.1.2.1]; exact hx
    have hy : 0 < |x-p 0| := abs_pos.mpr (sub_ne_zero.mpr hx)
    by_cases htail : x∈Ioi (p 0+1)
    · have hfar : 1≤|x-p 0| := by
        have hh : p 0+1<x := htail
        exact (by linarith : 1≤x-p 0).trans (le_abs_self _)
      have h := negative_density_small hq' hneg.le hq.2.1 he he' hx'
      rw [hq.1.2.1] at h
      have hh : ε^(-A-1)*q 1≤ε := by
        have h' := (le_div_iff₀ (rpow_pos_of_pos he (-A-1))).mp hq.2.2
        simpa [mul_comm] using h'
      have hbound : density x q≤exp D/|x-p 0| := by
        apply (le_div_iff₀ hy).mpr
        have h' := mul_le_mul_of_nonneg_right h hy.le
        have heq : (2*ε/|x-p 0|+2*ε^(-A-1)*q 1/|x-p 0|^2)*|x-p 0|=
            2*ε+2*ε^(-A-1)*q 1/|x-p 0| := by field_simp [hy.ne'] <;> ring
        rw [heq] at h'
        have hb' : 2*ε^(-A-1)*q 1/|x-p 0|≤2*ε :=
          (div_le_iff₀ hy).mpr (by nlinarith [hh,mul_nonneg he.le (sub_nonneg.mpr hfar)])
        dsimp [ε] at h' hb'
        linarith
      apply (logE_le_log hq' (by positivity) hbound).trans
      rw [EReal.coe_le_coe_iff,log_div (exp_pos D).ne' hy.ne',log_exp]
      dsimp [g,f]
      rw [indicator_of_mem htail]
      linarith
    · have h := negative_density_shape hq' hneg hx'
      rw [hq.1.2.1] at h
      have hmul : 1≤2*(-q 2) := by linarith [hq.1.2.2]
      have hden : |x-p 0|≤2*(-q 2)*|x-p 0| := by
        simpa using mul_le_mul_of_nonneg_right hmul hy.le
      have hbound : density x q≤1/|x-p 0| := h.trans (one_div_le_one_div_of_le hy hden)
      apply (logE_le_log hq' (by positivity) hbound).trans
      rw [EReal.coe_le_coe_iff,log_div one_ne_zero hy.ne',log_one]
      dsimp [g,f]
      rw [indicator_of_notMem htail]
      linarith
  obtain ⟨δ,hδ,hE⟩ := excludes_of_extended_envelope s (truth_log_continuous hp).measurable
    (truth_log_integrable hp) hgm hgi hb hgap
  exact ⟨d,hd,δ,hδ,hE⟩

theorem extra_density_envelope {p q : V} (hq : q∈extraDomain p)
    {d : ℝ} (hd : 0<d) (hs : d≤q 1) (x : ℝ) :
    density x q≤((1+|p 0|)/(2*d)+1/2)*(1+x^2)^(-1/2:ℝ) := by
  let C := (1+|p 0|)/(2*d)+1/2
  have hq' : q∈wideDomain := hq.1
  have hneg : q 2<0 := by linarith [hq.2.2]
  have h0 := (negative_density_peak hq' hneg.le x).trans
    (one_div_le_one_div_of_le (by positivity) (by linarith : 2*d≤2*q 1))
  have h1 : density x q*|x-p 0|≤1/2 := by
    by_cases hx : x=p 0
    · rw [hx,sub_self,abs_zero,mul_zero]; norm_num
    · have h := negative_density_shape hq' hneg (show x≠q 0 by rw [hq.2.1]; exact hx)
      rw [hq.2.1] at h
      have hy : 0 < |x-p 0| := abs_pos.mpr (sub_ne_zero.mpr hx)
      have h' := h.trans (one_div_le_one_div_of_le (by positivity : 0 < 2*|x-p 0|)
        (by nlinarith [hq.2.2,mul_nonneg hy.le (show 0 ≤ -q 2 - 1 by linarith [hq.2.2])]))
      have hh := (le_div_iff₀ (by positivity : 0 < 2*|x-p 0|)).mp h'
      linarith
  have hx : |x|≤|x-p 0|+|p 0| := by
    simpa only [sub_add_cancel] using abs_add_le (x-p 0) (p 0)
  have hD : density x q*(1+|x|)≤C := by
    calc
      _ ≤ density x q*(1+|x-p 0|+|p 0|) :=
        mul_le_mul_of_nonneg_left (by linarith [hx]) (density_nonneg_wide hq' x)
      _ = density x q*(1+|p 0|)+density x q*|x-p 0| := by ring
      _ ≤ (1/(2*d))*(1+|p 0|)+1/2 :=
        add_le_add (mul_le_mul_of_nonneg_right h0 (by positivity)) h1
      _ = C := by dsimp [C]; ring
  have hroot : sqrt (1+x^2)≤1+|x| := by
    apply (sqrt_le_iff).2 ⟨by positivity,?_⟩
    nlinarith [sq_abs x,abs_nonneg x]
  have hr : 0<sqrt (1+x^2) := sqrt_pos.2 (by positivity)
  have h := (mul_le_mul_of_nonneg_left hroot (density_nonneg_wide hq' x)).trans hD
  have he : (1+x^2)^(-1/2:ℝ)=(sqrt (1+x^2))⁻¹ := by
    rw [show (-1/2:ℝ)= -(1/2) by ring,rpow_neg (by positivity),← sqrt_eq_rpow]
  rw [he]
  exact (le_div_iff₀ hr).mpr h |>.trans_eq (by rw [div_eq_mul_inv])

theorem extra_ratio_envelope {p : V} (hp : p∈domain) {d : ℝ} (hd : 0<d) :
    ∃ g : ℝ→ℝ, Integrable g (law p) ∧
      ∀ q∈extraDomain p, d≤q 1 → ∀ x,ratio p q x≤g x := by
  let C := (1+|p 0|)/(2*d)+1/2
  let g (x : ℝ) := sqrt (C*(1+x^2)^(-1/2:ℝ)/density x p)
  have hC : 0<C := by dsimp [C]; positivity
  refine ⟨g,?_,fun q hq hs x ↦ sqrt_le_sqrt (div_le_div_of_nonneg_right
    (extra_density_envelope hq hd hs x) (truth_density_pos hp x).le)⟩
  obtain ⟨r,hr,hball,D,B,hD,hB,hden,hE,hL⟩ := joint_envelopes hp
  rw [withDensity_integrable_iff hp]
  have hI : Integrable (fun x : ℝ ↦ sqrt (D*C)*(1+x^2)^(-3/4:ℝ)) := by
    simpa [StudentSmallDf.weight,show -(3/4:ℝ)=-3/4 by ring] using
      (weighted_kernel_integrable (a:=3/4) (b:=0) (by norm_num)).const_mul (sqrt (D*C))
  have hm : Measurable g := Real.continuous_sqrt.measurable.comp
    ((measurable_const.mul (continuous_id.pow 2 |>.const_add (1:ℝ) |>.rpow_const
      (fun x ↦ Or.inl (by positivity : 1+x^2≠0)) |>.measurable)).div
      (truth_density_continuous hp).measurable)
  apply hI.mono' ((truth_density_continuous hp).measurable.mul hm).aestronglyMeasurable
  filter_upwards [] with x
  have hf := truth_density_pos hp x
  have hW : 0≤C*(1+x^2)^(-1/2:ℝ) := by positivity
  change ‖density x p*g x‖≤_
  rw [Real.norm_of_nonneg (mul_nonneg hf.le (show 0≤g x from sqrt_nonneg _))]
  unfold g
  have he : density x p*sqrt (C*(1+x^2)^(-1/2:ℝ)/density x p)=
      sqrt (density x p*(C*(1+x^2)^(-1/2:ℝ))) := by
    rw [sqrt_div hW, sqrt_mul hf.le]
    have hs := sq_sqrt hf.le
    have hh := sqrt_pos.2 hf
    have hdiv : density x p/sqrt (density x p)=sqrt (density x p) :=
      (div_eq_iff hh.ne').mpr (by nlinarith only [hs])
    calc
      _ = (density x p/sqrt (density x p))*sqrt (C*(1+x^2)^(-1/2:ℝ)) := by ring
      _ = _ := by rw [hdiv]
  rw [he]
  refine (sqrt_le_sqrt (mul_le_mul_of_nonneg_right
    (hden x p (Metric.mem_closedBall_self hr.le)) hW)).trans_eq ?_
  rw [show D*(1+x^2)^(-1:ℝ)*(C*(1+x^2)^(-1/2:ℝ))=
    D*C*((1+x^2)^(-1:ℝ)*(1+x^2)^(-1/2:ℝ)) by ring,
    ← rpow_add (by positivity : 0<1+x^2),sqrt_mul (by positivity : 0≤D*C),sqrt_eq_rpow ((1+x^2)^(-1 + -1/2:ℝ)),
    ← rpow_mul (by positivity : 0≤1+x^2)]
  congr 2 <;> ring

theorem extra_excludes {p : V} (hp : p∈domain) (s : IIDSample P (law p)) :
    ∃ δ>0, Excludes P (extendedMeanGap s (fun x ↦ logDensity x p) logE) (extraDomain p) δ := by
  obtain ⟨A,hA,δA,hδA,hEA⟩ := extra_shape_excludes hp s
  obtain ⟨S,hS,δS,hδS,hES⟩ := extra_large_scale_excludes hp s
  obtain ⟨d,hd,δd,hδd,hEd⟩ := extra_small_scale_excludes hp s A
  let K : Set V := {q | q 0=p 0 ∧ d≤q 1 ∧ q 1≤S ∧ -A≤q 2 ∧ q 2≤-1}
  have hK : K⊆extraDomain p := by
    intro q hq
    exact ⟨⟨hd.trans_le hq.2.1,hq.2.2.2.2.trans (by norm_num)⟩,hq.1,hq.2.2.2.2⟩
  have hc : K⊆compactDomain := fun q hq ↦ ⟨(hK hq).1,(hK hq).2.2.trans (by norm_num)⟩
  have hcl : IsClosed K := by
    exact (isClosed_eq (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      ((isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const))))
  have hcompact : IsCompact K := by
    apply (isCompact_closedBall (0:V) (|p 0|+S+A)).of_isClosed_subset hcl
    intro q hq
    rw [Metric.mem_closedBall,dist_zero_right]
    have h0 : (q 0)^2=|p 0|^2 := by rw [hq.1,sq_abs]
    have h1 := pow_le_pow_left₀ (hc hq).1.1.le hq.2.2.1 2
    have h2 := pow_le_pow_left₀ (abs_nonneg (q 2)) (abs_le.mpr ⟨hq.2.2.2.1,by linarith [hq.2.2.2.2,hA]⟩) 2
    rw [sq_abs] at h2
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity [show 0≤A by linarith] : 0≤|p 0|+S+A)).mp
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    nlinarith only [h0,h1,h2,mul_nonneg (abs_nonneg (p 0)) hS.le,
      mul_nonneg (abs_nonneg (p 0)) (show 0≤A by linarith),mul_nonneg hS.le (show 0≤A by linarith)]
  have hpK : p∉K := by intro h; linarith [h.2.2.2.2,hp.2.1]
  obtain ⟨g,hgi,hg⟩ := extra_ratio_envelope hp hd
  obtain ⟨δ,hδ,hW⟩ := compact_exclusion_with_envelope hp s hcompact (subset_refl K) hpK hc g hgi
    (fun q hq ↦ hg q (hK hq) hq.2.1)
  refine ⟨min (min (min δA δS) δd) δ,lt_min (lt_min (lt_min hδA hδS) hδd) hδ,
    (((hEA.union hES).union hEd).union hW).mono ?_ le_rfl⟩
  intro q hq
  by_cases ha : q 2≤-A
  · exact Or.inl (Or.inl (Or.inl ⟨hq,ha⟩))
  · by_cases hs : S≤q 1
    · exact Or.inl (Or.inl (Or.inr ⟨hq,hs⟩))
    · by_cases hsmall : q 1≤d
      · exact Or.inl (Or.inr ⟨hq,(lt_of_not_ge ha).le,hsmall⟩)
      · exact Or.inr ⟨hq.2.1,(lt_of_not_ge hsmall).le,(lt_of_not_ge hs).le,(lt_of_not_ge ha).le,hq.2.2⟩

theorem held_mu_excludes_outside_ball {p : V} (hp : p∈domain) (s : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (extendedMeanGap s (fun x ↦ logDensity x p) logE)
      ({q∈wideDomain | q 0=p 0} \ Metric.ball p r) δ := by
  obtain ⟨a,ha,hA⟩ := excludes_outside_ball hp s hr
  obtain ⟨b,hb,hB⟩ := extra_excludes hp s
  refine ⟨min a b,lt_min ha hb,(hA.union hB).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : -1≤q 2
  · exact Or.inl ⟨⟨hq.1.1.1,h,hq.1.1.2⟩,hq.2⟩
  · exact Or.inr ⟨hq.1.1,hq.1.2,(lt_of_not_ge h).le⟩

end Asymptotics.TukeyLambdaRegular
