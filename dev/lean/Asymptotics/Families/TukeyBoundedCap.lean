module
public import Asymptotics.Families.TukeyLambdaWald
import all Asymptotics.Families.TukeyLambdaCompact
public import Asymptotics.Families.FrechetMajorantComparison
import all Asymptotics.Families.TukeyLambdaBase
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.TL3HeldMu
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
set_option linter.style.header false
/-! # Tukey likelihood separation on compact sets

Quantile identifiability and Hellinger affinity separation cover the entire
wide domain, including a uniform truth or candidate. A volume-integrable density
envelope suffices even if the true support is unbounded.

## Deviations

The compact result assumes an envelope. The final specialization in this
module uses bounded positive truth and the fitted shape interval.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda (weight)
open UnivariateML.TLHeldScale (Q)

/-- Compactable parameter domain capped strictly below the uniform alias. -/
def boundedCap (c : ℝ) : Set V := {q∈wideDomain | q 2≤c}

theorem boundedCap_density_off_image {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) {x : ℝ}
    (hx : x∉physical p '' Ioo 0 1) : density x p=0 := by
  have h1 : p 2≠1 := by linarith [hp.2]
  have hn : ¬∃ u∈Ioo (0:ℝ) 1, Q (p 2) u=(x-p 0)/p 1 := by
    rintro ⟨u,hu,he⟩
    apply hx
    refine ⟨u,hu,?_⟩
    unfold physical
    rw [he]
    field_simp [hp.1.1.ne']
    ring
  rw [density,if_neg h1,if_neg hn]

theorem boundedCap_density_on_observation {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) {x u : ℝ}
    (hu : u∈Ioo (0:ℝ) 1) (he : Q (p 2) u=(x-p 0)/p 1) :
    density x p=weight (p 2) u/p 1 := by
  have h1 : p 2≠1 := by linarith [hp.2]
  rw [density,if_neg h1,if_pos (show ∃ v∈Ioo (0:ℝ) 1,Q (p 2) v=(x-p 0)/p 1 from ⟨u,hu,he⟩),
    UnivariateML.AE10TukeyLambda.interiorCDF_eq hu he]

theorem boundedCap_density_graph_exp {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) {x u : ℝ}
    (hu : u∈Ioo (0:ℝ) 1) (he : Q (p 2) u=(x-p 0)/p 1) :
    density x p=exp (logDensity x p) := by
  rw [boundedCap_density_on_observation hc hp hu he,logDensity,UnivariateML.AE10TukeyLambda.interior_logDensity_eq hp.1.1 hu he]
  rw [exp_log]
  rw [UnivariateML.AE10TukeyLambda.weight_eq_jac hu]
  exact div_pos (inv_pos.mpr (UnivariateML.AE10TukeyLambda.jac_pos hu)) hp.1.1

theorem boundedCap_weight_small {c l u : ℝ} (hc : c<1) (hl : l≤c) (hu : u∈Ioo (0:ℝ) 1) :
    weight l u≤u^(1-c) ∧ weight l u≤(1-u)^(1-c) := by
  have h₁ : l<1 := by linarith
  rw [weight,if_pos h₁]
  let a := u^(1-l)
  let b := (1-u)^(1-l)
  have ha : 0<a := rpow_pos_of_pos hu.1 _
  have hb : 0<b := rpow_pos_of_pos (sub_pos.mpr hu.2) _
  have h₁ : a*b/(a+b)≤a := (div_le_iff₀ (add_pos ha hb)).mpr (by nlinarith [sq_nonneg a])
  have h₂ : a*b/(a+b)≤b := (div_le_iff₀ (add_pos ha hb)).mpr (by nlinarith [sq_nonneg b])
  exact ⟨h₁.trans (rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (by linarith)),
    h₂.trans (rpow_le_rpow_of_exponent_ge (sub_pos.mpr hu.2) (by linarith [hu.1]) (by linarith))⟩

theorem boundedCap_density_joint {c : ℝ} (hc : c<1) : ContinuousOn (fun z : ℝ×V ↦ density z.1 z.2)
    (univ ×ˢ boundedCap c) := by
  intro z hz
  let p := z.2
  let x := z.1
  have hp : p∈boundedCap c := hz.2
  by_cases hg : ∃ u∈Ioo (0:ℝ) 1,Q (p 2) u=(x-p 0)/p 1
  · obtain ⟨u,hu,he⟩ := hg
    have h := UnivariateML.AE10TukeyLambda.interior_logDensity_analytic hp.1.1 hu he
    have hj (i : Fin 3) : AnalyticAt ℝ (fun w : ℝ×V ↦ w.2 i) z :=
      ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).analyticAt _).comp analyticAt_snd
    have hmap : AnalyticAt ℝ (fun w : ℝ×V ↦ (w.2 2,w.2 0,w.2 1,w.1)) z :=
      (hj 2).prod ((hj 0).prod ((hj 1).prod analyticAt_fst))
    have hcont : ContinuousAt (fun w : ℝ×V ↦ exp (logDensity w.1 w.2)) z :=
      Real.continuous_exp.continuousAt.comp (h.comp (f:=fun w : ℝ×V ↦ (w.2 2,w.2 0,w.2 1,w.1)) hmap).continuousAt
    have hnear := UnivariateML.AE10TukeyLambda.close_inversion hu he
    have hnum : Continuous (fun w : ℝ×V ↦ w.1-w.2 0) :=
      continuous_fst.sub ((PiLp.continuous_apply 2 _ 0).comp continuous_snd)
    have hden : Continuous (fun w : ℝ×V ↦ w.2 1) :=
      (PiLp.continuous_apply 2 _ 1).comp continuous_snd
    have hshape : Continuous (fun w : ℝ×V ↦ w.2 2) :=
      (PiLp.continuous_apply 2 _ 2).comp continuous_snd
    have hm : ContinuousAt (fun w : ℝ×V ↦ (w.2 2,(w.1-w.2 0)/w.2 1)) z :=
      hshape.continuousAt.prodMk (hnum.continuousAt.div hden.continuousAt hp.1.1.ne')
    have hev := hm.tendsto.eventually hnear
    apply hcont.continuousWithinAt.congr_of_eventuallyEq
    · filter_upwards [hev.filter_mono nhdsWithin_le_nhds,self_mem_nhdsWithin] with w hw hwD
      exact boundedCap_density_graph_exp hc hwD.2 hw.1 hw.2
    · exact boundedCap_density_graph_exp hc hp hu he
  · have hpos : 0<p 2 := by
      by_contra! h
      exact hg (UnivariateML.TLHeldScale.nonpositive_quantile_surjective h _)
    have hm : x∉physical p '' Ioo 0 1 := by
      rintro ⟨u,hu,he⟩
      apply hg
      refine ⟨u,hu,?_⟩
      rw [← he,physical,add_sub_cancel_left,mul_div_cancel_left₀ _ hp.1.1.ne']
    have hz0 : density x p=0 := boundedCap_density_off_image hc hp hm
    rw [Metric.continuousWithinAt_iff]
    intro ε hε
    let d := min (1/4:ℝ) ((ε*p 1/4)^(1/(1-c)))
    have hd : 0<d := lt_min (by norm_num) (rpow_pos_of_pos (by positivity [hp.1.1]) _)
    have hd1 : d<1 := (min_le_left _ _).trans_lt (by norm_num)
    have hδ : 0<ε*p 1/4 := by positivity [hp.1.1]
    have hd' : d^(1-c)≤ε*p 1/4 := by
      calc
        _ ≤ ((ε*p 1/4)^(1/(1-c)))^(1-c) :=
          rpow_le_rpow hd.le (min_le_right _ _) (sub_nonneg.mpr hc.le)
        _ = _ := by rw [←rpow_mul hδ.le]; rw [one_div_mul_cancel (sub_ne_zero.mpr hc.ne'),rpow_one]
    have hlr : x≤p 0-p 1/p 2 ∨ p 0+p 1/p 2≤x := by
      rw [physical_image_positive hp.1.1 hpos] at hm
      exact (not_and_or.mp hm).imp le_of_not_gt le_of_not_gt
    let u := if x≤p 0-p 1/p 2 then d else 1-d
    have hu : u∈Ioo 0 1 := by
      by_cases h : x≤p 0-p 1/p 2
      · simpa [u,h] using (show d∈Ioo 0 1 from ⟨hd,hd1⟩)
      · simp [u,h,hd,hd1]
    have hphys : Continuous (fun w : ℝ×V ↦ physical w.2 u) := (physical_continuous u hu).comp continuous_snd
    have hs := ((PiLp.continuous_apply 2 _ 1).comp continuous_snd).continuousAt (x:=z)
      (Ioi_mem_nhds (show p 1/2<p 1 by linarith [hp.1.1]))
    have hnear : ∀ᶠ w : ℝ×V in 𝓝 z,
        p 1/2<w.2 1 ∧ (if x≤p 0-p 1/p 2 then w.1<physical w.2 u else physical w.2 u<w.1) := by
      by_cases hleft : x≤p 0-p 1/p 2
      · have hq : x<physical p u := hleft.trans_lt (by
          have hh : physical p u∈physical p '' Ioo 0 1 := mem_image_of_mem _ hu
          rw [physical_image_positive hp.1.1 hpos] at hh
          exact hh.1)
        have hev := (continuous_fst.continuousAt (x:=z)).eventually_lt hphys.continuousAt hq
        filter_upwards [hs,hev] with w hw hw'
        exact ⟨hw,by simpa [hleft] using hw'⟩
      · have hq : physical p u<x := (show physical p u<p 0+p 1/p 2 from by
          have hh : physical p u∈physical p '' Ioo 0 1 := mem_image_of_mem _ hu
          rw [physical_image_positive hp.1.1 hpos] at hh
          exact hh.2).trans_le (hlr.resolve_left hleft)
        have hev := hphys.continuousAt.eventually_lt continuous_fst.continuousAt hq
        filter_upwards [hs,hev] with w hw hw'
        exact ⟨hw,by simpa [hleft] using hw'⟩
    have hgood : ∀ᶠ w : ℝ×V in 𝓝 z, w∈univ ×ˢ boundedCap c →
        dist (density w.1 w.2) (density x p)<ε := by
      filter_upwards [hnear] with w hw hwD
      rw [hz0,dist_zero_right,Real.norm_of_nonneg (density_nonneg_wide hwD.2.1 _)]
      by_cases hG : ∃ v∈Ioo (0:ℝ) 1,Q (w.2 2) v=(w.1-w.2 0)/w.2 1
      · obtain ⟨v,hv,he⟩ := hG
        have hvx : physical w.2 v=w.1 := by
          unfold physical; rw [he]; field_simp [hwD.2.1.1.ne']; ring
        have hb : weight (w.2 2) v≤d^(1-c) := by
          by_cases hleft : x≤p 0-p 1/p 2
          · have hlt : physical w.2 v<physical w.2 d := by
              rw [hvx]; simpa [hleft,u] using hw.2
            have hvd : v≤d := by
              by_contra! hh
              exact hlt.not_ge ((physical_strictMono hwD.2.1.1).monotoneOn ⟨hd,hd1⟩ hv hh.le)
            exact (boundedCap_weight_small hc hwD.2.2 hv).1.trans
              (rpow_le_rpow hv.1.le hvd (sub_nonneg.mpr hc.le))
          · have hlt : physical w.2 (1-d)<physical w.2 v := by
              rw [hvx]; simpa [hleft,u] using hw.2
            have hvd : 1-v≤d := by
              by_contra! hh
              have hvd' : v≤1-d := by linarith
              exact hlt.not_ge ((physical_strictMono hwD.2.1.1).monotoneOn hv ⟨by linarith,by linarith⟩ hvd')
            exact (boundedCap_weight_small hc hwD.2.2 hv).2.trans
              (rpow_le_rpow (sub_nonneg.mpr hv.2.le) hvd (sub_nonneg.mpr hc.le))
        rw [boundedCap_density_on_observation hc hwD.2 hv he]
        apply (div_lt_iff₀ hwD.2.1.1).mpr
        exact (hb.trans hd').trans_lt (by nlinarith [hw.1,hε,hp.1.1])
      · have h1 : w.2 2≠1 := by linarith [hwD.2.2]
        rw [density,if_neg h1,if_neg hG]
        exact hε
    obtain ⟨r,hr,hh⟩ := Metric.mem_nhds_iff.mp hgood
    exact ⟨r,hr,fun w hw hd ↦ hh hd hw⟩

theorem boundedCap_density_integrable {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) :
    Integrable (fun x ↦ density x p) ∧ (∫ x,density x p)=1 := by
  let A := physical p '' Ioo 0 1
  have hA : MeasurableSet A := physical_image_measurable hp.1.1
  have hd (u : ℝ) (hu : u∈Ioo (0:ℝ) 1) :
      HasDerivWithinAt (physical p) (p 1*(u^(p 2-1)+(1-u)^(p 2-1))) (Ioo 0 1) u :=
    (physical_deriv hu).hasDerivWithinAt
  have he : (fun u ↦ |p 1*(u^(p 2-1)+(1-u)^(p 2-1))| • density (physical p u) p)
      =ᵐ[volume.restrict (Ioo (0:ℝ) 1)] fun _ ↦ (1:ℝ) := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    rw [abs_of_pos (by positivity [hp.1.1,hu.1,sub_pos.mpr hu.2]),smul_eq_mul]
    exact density_mul_jac hp.1 hu
  have hvol : volume (Ioo (0:ℝ) 1)=1 := by simp
  letI : IsFiniteMeasure (volume.restrict (Ioo (0:ℝ) 1)) := ⟨by rw [Measure.restrict_apply_univ,hvol]; norm_num⟩
  have hi : IntegrableOn (fun x ↦ density x p) A :=
    (integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioo hd
      (physical_inj hp.1.1) (fun x ↦ density x p)).mpr ((integrable_const 1).congr he.symm)
  have hInt := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo hd
    (physical_inj hp.1.1) (fun x ↦ density x p)
  rw [integral_congr_ae he,integral_const] at hInt
  have hEq : A.indicator (fun x ↦ density x p)=fun x ↦ density x p := by
    funext x
    by_cases hx : x∈A
    · exact indicator_of_mem hx _
    · rw [indicator_of_notMem hx,boundedCap_density_off_image hc hp hx]
  rw [← hEq]
  refine ⟨(integrable_indicator_iff hA).mpr hi,?_⟩
  rw [integral_indicator hA]
  simpa [A,Measure.real,hvol] using hInt

theorem boundedCap_quantile_integral {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) {u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    (∫ x in Iio (physical p u), density x p)=u := by
  let A := physical p '' Ioo 0 1
  have hA : MeasurableSet A := physical_image_measurable hp.1.1
  have hset : physical p '' Ioo 0 u = A ∩ Iio (physical p u) := by
    ext x
    constructor
    · rintro ⟨v,hv,rfl⟩
      have hv' : v∈Ioo 0 1 := ⟨hv.1,hv.2.trans hu.2⟩
      exact ⟨⟨v,hv',rfl⟩,physical_strictMono hp.1.1 hv' hu hv.2⟩
    · rintro ⟨⟨v,hv,rfl⟩,hx⟩
      have hvu : v<u := by
        by_contra! hh
        exact (not_lt_of_ge ((physical_strictMono hp.1.1).monotoneOn hu hv hh)) hx
      exact ⟨v,⟨hv.1,hvu⟩,rfl⟩
  have hd (v : ℝ) (hv : v∈Ioo 0 u) :
      HasDerivWithinAt (physical p) (p 1*(v^(p 2-1)+(1-v)^(p 2-1))) (Ioo 0 u) v :=
    (physical_deriv ⟨hv.1,hv.2.trans hu.2⟩).hasDerivWithinAt
  have hi := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo hd
    ((physical_inj hp.1.1).mono (Ioo_subset_Ioo le_rfl hu.2.le)) (fun x ↦ density x p)
  have he : (fun v ↦ |p 1*(v^(p 2-1)+(1-v)^(p 2-1))| • density (physical p v) p)
      =ᵐ[volume.restrict (Ioo 0 u)] fun _ ↦ (1:ℝ) := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with v hv
    have hv' : v∈Ioo 0 1 := ⟨hv.1,hv.2.trans hu.2⟩
    rw [abs_of_pos (by positivity [hp.1.1,hv'.1,sub_pos.mpr hv'.2]),smul_eq_mul]
    exact density_mul_jac hp.1 hv'
  rw [hset,integral_congr_ae he,integral_const] at hi
  have heq : A.indicator (fun x ↦ density x p)=fun x ↦ density x p := by
    funext x
    by_cases hx : x∈A
    · exact indicator_of_mem hx _
    · rw [indicator_of_notMem hx,boundedCap_density_off_image hc hp hx]
  rw [← heq,integral_indicator hA,Measure.restrict_restrict hA]
  simpa [Measure.real,Real.volume_Ioo,hu.1.le] using hi


theorem boundedCap_fixed_density_continuous {p : V} {c : ℝ} (hc : c<1)
    (hp : p∈boundedCap c) : Continuous (fun x ↦ density x p) := by
  rw [←continuousOn_univ]
  exact (boundedCap_density_joint hc).comp (continuousOn_id.prodMk continuousOn_const)
    (fun x hx ↦ ⟨hx,hp⟩)

theorem boundedCap_probability {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) :
    IsProbabilityMeasure (law p) := by
  obtain ⟨hi,hI⟩ := boundedCap_density_integrable hc hp
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ←ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun x ↦ density_nonneg_wide hp.1 x),
    hI,ENNReal.ofReal_one]

theorem boundedCap_density_positive_ae {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) :
    ∀ᵐ x ∂law p,0<density x p := by
  rw [ae_iff]
  have h := (boundedCap_fixed_density_continuous hc hp).measurable.ennreal_ofReal
  rw [law,withDensity_apply_eq_zero h]
  have he : {x | ¬0<density x p} ∩ {x | ENNReal.ofReal (density x p)≠0}=∅ := by
    ext x; simp [ENNReal.ofReal_ne_zero_iff]
  rw [inter_comm,he,measure_empty]

theorem boundedCap_log_integrable {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c)
    (hl : 0<p 2) : Integrable (fun x ↦ Real.log (density x p)) (law p) := by
  have hcont := boundedCap_fixed_density_continuous hc hp
  have hcomp : HasCompactSupport (fun x ↦ density x p*Real.log (density x p)) := by
    apply HasCompactSupport.of_support_subset_isCompact (isCompact_Icc (a:=p 0-p 1/p 2) (b:=p 0+p 1/p 2))
    intro x hx
    by_contra hn
    have hx' : x∉physical p '' Ioo 0 1 := by
      rw [physical_image_positive hp.1.1 hl]
      exact fun h ↦ hn (Ioo_subset_Icc_self h)
    have h0 := boundedCap_density_off_image hc hp hx'
    exact hx (by simp [h0])
  have hi : Integrable (fun x ↦ density x p*Real.log (density x p)) :=
    (Real.continuous_mul_log.comp hcont).integrable_of_hasCompactSupport hcomp
  rw [law,integrable_withDensity_iff_integrable_smul' hcont.measurable.ennreal_ofReal
    (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)]
  simpa only [ENNReal.toReal_ofReal (density_nonneg_wide hp.1 _),smul_eq_mul] using hi

noncomputable def boundedTruthLog (p : V) (x : ℝ) : ℝ :=
  min (Real.log (density x p)) (Real.log 513-Real.log (p 1)-Real.log (1+((x-p 0)/p 1)^2))

theorem boundedTruthLog_ae {p : V} {c : ℝ} (hc : c<1) (hp : p∈boundedCap c) (hf : p∈fitDomain) :
    boundedTruthLog p=ᵐ[law p] fun x ↦ Real.log (density x p) := by
  filter_upwards [boundedCap_density_positive_ae hc hp] with x hx
  have h := logE_upper hf x
  rw [logE,if_neg hx.ne',EReal.coe_le_coe_iff] at h
  exact min_eq_left h

noncomputable def boundedTruthUpper (p : V) (x : ℝ) (q : V) :=
  if q=p then boundedTruthLog p x else Real.log 513-Real.log (q 1)-Real.log (1+((x-q 0)/q 1)^2)

theorem boundedTruthUpper_dom {p : V} (hf : p∈fitDomain) (x : ℝ) {q : V} (hq : q∈fitDomain) :
    logE x q≤(boundedTruthUpper p x q:EReal) := by
  by_cases h : q=p
  · subst q
    rw [boundedTruthUpper,if_pos rfl]
    by_cases hx : density x p=0
    · simp [logE,hx]
    · have H := logE_upper hf x
      rw [logE,if_neg hx,EReal.coe_le_coe_iff] at H
      rw [boundedTruthLog,min_eq_left H,logE,if_neg hx]
  · rw [boundedTruthUpper,if_neg h]
    exact logE_upper hq x

theorem boundedTruthUpper_radial {p : V} (x : ℝ) {q : V} (hq : q∈fitDomain) :
    boundedTruthUpper p x q≤Real.log 513-(project q) 1-StudentSmallDf.tailPenalty x (project q) := by
  have hA : boundedTruthUpper p x q≤Real.log 513-Real.log (q 1)-Real.log (1+((x-q 0)/q 1)^2) := by
    by_cases h : q=p
    · subst q; simp only [boundedTruthUpper,if_pos rfl,boundedTruthLog]; exact min_le_right _ _
    · simp [boundedTruthUpper,h]
  have hb : StudentSmallDf.tailPenalty x (project q)≤Real.log (1+((x-q 0)/q 1)^2) := by
    change Real.log (1+((x-q 0)*Real.exp (-Real.log (q 1)))^2/2)≤_
    rw [Real.exp_neg,Real.exp_log hq.1,←div_eq_mul_inv]
    exact Real.log_le_log (by positivity) (by nlinarith [sq_nonneg ((x-q 0)/q 1)])
  change boundedTruthUpper p x q≤Real.log 513-Real.log (q 1)-_
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem boundedTruth_interval_bound {p : V} (hp : p ∈ wideDomain)
    (hiD : Integrable (fun x ↦ density x p))
    {C : ℝ} (hC : ∀ x,density x p≤C) (m d : ℝ) (hd : 0<d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal≤C*(4*d) := by
  let S := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := hiD.restrict (s:=S)
  have hn : 0≤ᵐ[volume.restrict S] fun x ↦ density x p := ae_of_all _ fun x ↦ density_nonneg_wide hp x
  change (law p S).toReal≤_
  rw [law,withDensity_apply _ hm,←ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp

/-- Entire fitted location-scale escape box at a bounded true shape in
(0,1), including all critical and fractional support-changing truths.
No artificial upper cap below one is needed for the competitors. -/
theorem boundedTruth_nuisance_excludes {p : V} (hp : p∈fitDomain) (hl : 0<p 2) (hl1 : p 2<1)
    (sample : IIDSample P (law p)) :
    ∃ M H : ℝ,0≤M ∧ 0≤H ∧
      Excludes P (extendedMeanGap sample (boundedTruthLog p) logE)
        (fitDomain \ {q | |q 0|≤M ∧ |Real.log (q 1)|≤H}) (1/2) := by
  let c := p 2
  have hcap : p∈boundedCap c := ⟨fit_wide hp,le_rfl⟩
  letI := boundedCap_probability hl1 hcap
  have hC : 0<513/p 1 := by positivity [hp.1]
  have hpeak (x : ℝ) : density x p≤513/p 1 := by
    apply (density_radial hp x).trans
    apply (div_le_div_iff₀ (by positivity [hp.1]) hp.1).mpr
    nlinarith [mul_nonneg hp.1.le (sq_nonneg ((x-p 0)/p 1))]
  have hlog : Measurable (boundedTruthLog p) := by
    unfold boundedTruthLog
    exact (Real.measurable_log.comp (boundedCap_fixed_density_continuous hl1 hcap).measurable).min (by fun_prop)
  have hInt : Integrable (boundedTruthLog p) (law p) :=
    (boundedCap_log_integrable hl1 hcap hl).congr (boundedTruthLog_ae hl1 hcap hp).symm
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=law p) (u:=7/8) (by norm_num)
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC
    (boundedTruth_interval_bound (fit_wide hp) (boundedCap_density_integrable hl1 hcap).1 hpeak) (u:=7/8) (by norm_num)
  obtain ⟨a,b,ha,hb,hE⟩ := StudentNuisance.nuisance_exclusion sample (boundedTruthUpper p) p fitDomain project
    (by simpa [boundedTruthUpper] using hlog)
    (by simpa [boundedTruthUpper] using hInt)
    (a₀:=1) one_pos (fun x q hq ↦ by simpa using boundedTruthUpper_radial (p:=p) x hq)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num)
    hM hd (by norm_num at hbulk ⊢; exact hbulk)
    (fun m ↦ by norm_num at haway ⊢; exact haway m)
  have hE' : Excludes P (fun n ω q ↦ empiricalMean sample (boundedTruthLog p) n ω -
        empiricalMean sample (fun x ↦ boundedTruthUpper p x q) n ω)
      (fitDomain \ {q | |q 0|≤a ∧ |Real.log (q 1)|≤b}) 1 := by
    have heq : meanGap sample (boundedTruthUpper p) p = (fun n ω q ↦
        empiricalMean sample (boundedTruthLog p) n ω -
        empiricalMean sample (fun x ↦ boundedTruthUpper p x q) n ω) := by
      funext n ω q
      unfold meanGap
      simp [boundedTruthUpper]
    rw [←heq]
    exact hE
  have h := hE'.extended_of_dom sample (L:=logE)
    (ae_of_all _ fun x q hq ↦ boundedTruthUpper_dom hp x hq.1)
  exact ⟨a,b,ha,hb,by rw [min_eq_right (by norm_num : (1:ℝ)/2≤1)] at h; exact h⟩


/-- The exact fitted uniform alias contributes probability one and has
the same quantile integral formula. -/
theorem fitted_uniform_density {q : V} (hq : q∈wideDomain) (h1 : q 2=1) :
    (fun x ↦ density x q)=(Icc (q 0-q 1) (q 0+q 1)).indicator (fun _ ↦ 1/(2*q 1)) := by
  funext x
  unfold density
  rw [if_pos h1]
  by_cases hx : |x-q 0|≤q 1
  · rw [if_pos hx,indicator_of_mem]
    exact ⟨by linarith [(abs_le.mp hx).1],by linarith [(abs_le.mp hx).2]⟩
  · rw [if_neg hx,indicator_of_notMem]
    intro he
    exact hx (abs_le.mpr ⟨by linarith [he.1],by linarith [he.2]⟩)

theorem fitted_density_integrable {q : V} (hq : q∈wideDomain) :
    Integrable (fun x ↦ density x q) ∧ (∫ x,density x q)=1 := by
  rcases hq.2.eq_or_lt with h1|h1
  · rw [fitted_uniform_density hq h1]
    have hvol : volume (Icc (q 0-q 1) (q 0+q 1))=ENNReal.ofReal (2*q 1) := by
      rw [Real.volume_Icc]; congr 1; ring
    refine ⟨(integrable_indicator_iff measurableSet_Icc).mpr ?_,?_⟩
    · exact integrable_const_iff.mpr (Or.inr (isFiniteMeasure_restrict.mpr
        (by rw [hvol]; exact ENNReal.ofReal_ne_top)))
    · rw [integral_indicator measurableSet_Icc,integral_const,measureReal_def,Measure.restrict_apply_univ,
        hvol,ENNReal.toReal_ofReal (by positivity [hq.1]),smul_eq_mul]
      field_simp [hq.1.ne']
  · exact boundedCap_density_integrable h1 (show q∈boundedCap (q 2) from ⟨hq,le_rfl⟩)

theorem fitted_quantile_integral {q : V} (hq : q∈wideDomain) {u : ℝ} (hu : u∈Ioo 0 1) :
    (∫ x in Iio (physical q u),density x q)=u := by
  rcases hq.2.eq_or_lt with h1|h1
  · have hphys : physical q u=q 0+q 1*(2*u-1) := by
      unfold physical
      rw [h1]
      simp [Q,UnivariateML.LocScaleTukeyLambda.quantile]
      left; ring
    have hlo : q 0-q 1<physical q u := by rw [hphys]; nlinarith [hq.1,hu.1]
    have hhi : physical q u<q 0+q 1 := by rw [hphys]; nlinarith [hq.1,hu.2]
    rw [fitted_uniform_density hq h1,integral_indicator measurableSet_Icc,Measure.restrict_restrict measurableSet_Icc]
    have he : Icc (q 0-q 1) (q 0+q 1) ∩ Iio (physical q u)=Ico (q 0-q 1) (physical q u) := by
      ext x; simp only [mem_inter_iff,mem_Icc,mem_Iio,mem_Ico]
      exact ⟨fun h ↦ ⟨h.1.1,h.2⟩,fun h ↦ ⟨⟨h.1,h.2.le.trans hhi.le⟩,h.2⟩⟩
    rw [he,integral_const,measureReal_def,Measure.restrict_apply_univ,Real.volume_Ico,
      ENNReal.toReal_ofReal (sub_nonneg.mpr hlo.le),smul_eq_mul,hphys]
    field_simp [hq.1.ne']
    ring
  · exact boundedCap_quantile_integral h1 (show q∈boundedCap (q 2) from ⟨hq,le_rfl⟩) hu

theorem fitted_quantile_unique {p q : V} (hp : p∈wideDomain) (hq : q∈wideDomain)
    (h : (fun x ↦ density x p)=ᵐ[volume] fun x ↦ density x q)
    {u : ℝ} (hu : u∈Ioo 0 1) : physical p u=physical q u := by
  have hA := fitted_quantile_integral hp hu
  have hB := fitted_quantile_integral hq hu
  have hB' : (∫ x in Iio (physical q u),density x p)=u :=
    (integral_congr_ae (ae_restrict_of_ae h)).trans hB
  have hm (a b : ℝ) (hab : a≤b) :
      (∫ x in Iio a,density x p)≤∫ x in Iio b,density x p :=
    setIntegral_mono_set ((fitted_density_integrable hp).1.integrableOn)
      (ae_of_all _ fun x ↦ density_nonneg_wide hp x) (Filter.Eventually.of_forall fun x hx ↦ hx.trans_le hab)
  have hcont : ContinuousAt (physical p) u := (physical_deriv hu).continuousAt
  rcases lt_trichotomy (physical p u) (physical q u) with hn|hn|hn
  · have hev : ∀ᶠ v in 𝓝 u,physical p v<physical q u :=
      hcont.eventually (Iio_mem_nhds hn)
    obtain ⟨v,hv,hpV,hv'⟩ := ((eventually_nhdsWithin_of_eventually_nhds
      (Ioo_mem_nhds hu.1 hu.2)).and ((eventually_nhdsWithin_of_eventually_nhds hev).and
        (self_mem_nhdsWithin (s:=Ioi u)))).exists
    have hle := hm _ _ hpV.le
    rw [fitted_quantile_integral hp hv,hB'] at hle
    exact False.elim (hv'.not_ge hle)
  · exact hn
  · have hev : ∀ᶠ v in 𝓝 u,physical q u<physical p v :=
      hcont.eventually (Ioi_mem_nhds hn)
    obtain ⟨v,hv,hpV,hv'⟩ := ((eventually_nhdsWithin_of_eventually_nhds
      (Ioo_mem_nhds hu.1 hu.2)).and ((eventually_nhdsWithin_of_eventually_nhds hev).and
        (self_mem_nhdsWithin (s:=Iio u)))).exists
    have hle := hm _ _ hpV.le
    rw [fitted_quantile_integral hp hv,hB'] at hle
    exact False.elim (hv'.not_ge hle)

theorem fitted_quantile_identifiable {p q : V} (hp : p∈wideDomain) (hq : q∈wideDomain)
    (h : (fun x ↦ density x p)=ᵐ[volume] fun x ↦ density x q) : p=q := by
  have he (u : ℝ) (hu : u∈Ioo 0 1) : physical p u=physical q u :=
    fitted_quantile_unique hp hq h hu
  have hc : (1/2:ℝ)∈Ioo 0 1 := by norm_num
  have h0 : p 0=q 0 := by
    have hh := he (1/2) hc
    have hc' (l : ℝ) : Q l (1/2)=0 := by
      unfold Q UnivariateML.LocScaleTukeyLambda.quantile
      rw [show (1:ℝ)-1/2=1/2 by ring]
      simp
    simpa only [physical,hc',mul_zero,add_zero] using hh
  let D (r : V) (u : ℝ) := r 1*(u^(r 2-1)+(1-u)^(r 2-1))
  let E (r : V) (u : ℝ) := r 1*(r 2-1)*(u^(r 2-2)-(1-u)^(r 2-2))
  let F (r : V) (u : ℝ) := r 1*(r 2-1)*(r 2-2)*(u^(r 2-3)+(1-u)^(r 2-3))
  have hD (u : ℝ) (hu : u∈Ioo 0 1) : D p u=D q u := by
    have hv : physical p =ᶠ[𝓝 u] physical q := by
      filter_upwards [Ioo_mem_nhds hu.1 hu.2] with v hv
      exact he v hv
    exact ((physical_deriv (p:=p) hu).congr_of_eventuallyEq hv.symm).unique (physical_deriv (p:=q) hu)
  have hd (r : V) (u : ℝ) (hu : u∈Ioo 0 1) : HasDerivAt (D r) (E r u) u := by
    have h1 := hasDerivAt_rpow_const (p:=r 2-1) (x:=u) (Or.inl hu.1.ne')
    have h2 := (hasDerivAt_rpow_const (p:=r 2-1) (x:=1-u)
      (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
    have h := (h1.add h2).const_mul (r 1)
    convert h using 1 <;> first | rfl | (dsimp [E]; ring_nf)
  have hE (u : ℝ) (hu : u∈Ioo 0 1) : E p u=E q u := by
    have hv : D p =ᶠ[𝓝 u] D q := by
      filter_upwards [Ioo_mem_nhds hu.1 hu.2] with v hv
      exact hD v hv
    exact ((hd p u hu).congr_of_eventuallyEq hv.symm).unique (hd q u hu)
  have hd' (r : V) (u : ℝ) (hu : u∈Ioo 0 1) : HasDerivAt (E r) (F r u) u := by
    have h1 := hasDerivAt_rpow_const (p:=r 2-2) (x:=u) (Or.inl hu.1.ne')
    have h2 := (hasDerivAt_rpow_const (p:=r 2-2) (x:=1-u)
      (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
    have h := (h1.sub h2).const_mul (r 1*(r 2-1))
    convert h using 1 <;> first | rfl | (dsimp [F]; ring_nf)
  have hF : F p (1/2)=F q (1/2) := by
    have hv : E p =ᶠ[𝓝 (1/2:ℝ)] E q := by
      filter_upwards [Ioo_mem_nhds hc.1 hc.2] with v hv
      exact hE v hv
    exact ((hd' p _ hc).congr_of_eventuallyEq hv.symm).unique (hd' q _ hc)
  have hD0 := hD (1/2) hc
  have hrel (r : V) : F r (1/2)=4*(r 2-1)*(r 2-2)*D r (1/2) := by
    dsimp [D,F]
    rw [show (1:ℝ)-1/2=1/2 by ring]
    have he : (1/2:ℝ)^(r 2-3)=(1/2:ℝ)^(r 2-1)*4 := by
      rw [show r 2-3=r 2-1+(-2:ℝ) by ring,rpow_add (by norm_num : (0:ℝ)<1/2)]
      norm_num [rpow_neg (by norm_num : (0:ℝ)≤1/2),rpow_two]
    rw [he]
    ring
  rw [hrel,hrel,← hD0] at hF
  have hdp : D p (1/2)≠0 := by dsimp [D]; positivity [hp.1]
  have hh := mul_right_cancel₀ hdp hF
  have hprod : (p 2-q 2)*(p 2+q 2-3)=0 := by nlinarith only [hh]
  have h2 : p 2=q 2 := by
    rcases mul_eq_zero.mp hprod with h|h
    · linarith
    · exfalso; linarith [hp.2,hq.2]
  have h1 : p 1=q 1 := by
    dsimp [D] at hD0
    rw [h2] at hD0
    exact mul_right_cancel₀ (by positivity : (1/2:ℝ)^(q 2-1)+(1-1/2)^(q 2-1)≠0) hD0
  ext i
  fin_cases i <;> assumption


theorem fitted_density_measurable {q : V} (hq : q∈wideDomain) :
    Measurable (fun x ↦ density x q) := by
  rcases hq.2.eq_or_lt with h1|h1
  · rw [fitted_uniform_density hq h1]
    exact measurable_const.indicator measurableSet_Icc
  · exact (boundedCap_fixed_density_continuous h1 (show q∈boundedCap (q 2) from ⟨hq,le_rfl⟩)).measurable

theorem fitted_probability {p : V} (hp : p ∈ wideDomain) : IsProbabilityMeasure (law p) := by
  obtain ⟨hi, hI⟩ := fitted_density_integrable hp
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun x ↦ density_nonneg_wide hp x),
    hI, ENNReal.ofReal_one]

theorem fitted_density_positive_ae {p : V} (hp : p ∈ wideDomain) :
    ∀ᵐ x ∂law p, 0 < density x p := by
  rw [ae_iff, law, withDensity_apply_eq_zero (fitted_density_measurable hp).ennreal_ofReal]
  have he : {x | ¬ 0 < density x p} ∩ {x | ENNReal.ofReal (density x p) ≠ 0} = ∅ := by
    ext x
    simp [ENNReal.ofReal_ne_zero_iff]
  rw [inter_comm, he, measure_empty]

theorem boundedTruth_ratio_measurable {p q : V} (hp : p∈wideDomain) (hq : q∈wideDomain) :
    Measurable (ratio p q) :=
  Real.continuous_sqrt.measurable.comp ((fitted_density_measurable hq).div (fitted_density_measurable hp))

theorem boundedTruth_ratio_integral {p q : V} (hp : p∈wideDomain) (hq : q∈wideDomain) :
    (∫ x,ratio p q x ∂law p) = ∫ x,Real.sqrt (density x p)*Real.sqrt (density x q) := by
  rw [law,integral_withDensity_eq_integral_toReal_smul
    (fitted_density_measurable hp).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg_wide hp _),smul_eq_mul]
  apply integral_congr_ae
  filter_upwards [] with x
  by_cases h : density x p=0
  · simp [h]
  · have hp0 : 0<density x p := lt_of_le_of_ne' (density_nonneg_wide hp x) h
    unfold ratio
    rw [Real.sqrt_div (density_nonneg_wide hq x)]
    have hs : Real.sqrt (density x p)≠0 := (Real.sqrt_pos.mpr hp0).ne'
    field_simp [hs]
    rw [Real.sq_sqrt hp0.le]
    ring

theorem boundedTruth_ratio_integrable {p q : V} (hp : p∈wideDomain) (hq : q∈wideDomain) :
    Integrable (ratio p q) (law p) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (fitted_density_measurable hp).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hI : Integrable (fun x ↦ density x p+density x q) :=
    (fitted_density_integrable hp).1.add (fitted_density_integrable hq).1
  apply hI.mono' ((fitted_density_measurable hp).ennreal_ofReal.ennreal_toReal.smul
    (boundedTruth_ratio_measurable hp hq)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(ENNReal.ofReal (density x p)).toReal • ratio p q x‖≤_
  rw [ENNReal.toReal_ofReal (density_nonneg_wide hp x),smul_eq_mul,Real.norm_eq_abs]
  have h : density x p*ratio p q x=Real.sqrt (density x p)*Real.sqrt (density x q) := by
    by_cases h : density x p=0
    · simp [h]
    · have hp0 : 0<density x p := lt_of_le_of_ne' (density_nonneg_wide hp x) h
      unfold ratio
      rw [Real.sqrt_div (density_nonneg_wide hq x)]
      have hs : Real.sqrt (density x p)≠0 := (Real.sqrt_pos.mpr hp0).ne'
      field_simp [hs]
      rw [Real.sq_sqrt hp0.le]
      ring
  rw [h,abs_of_nonneg (by positivity)]
  nlinarith [sq_nonneg (Real.sqrt (density x p)-Real.sqrt (density x q)),
    Real.sq_sqrt (density_nonneg_wide hp x),Real.sq_sqrt (density_nonneg_wide hq x),
    density_nonneg_wide hp x,density_nonneg_wide hq x]

/-- Full squared Hellinger distance, including any mass of the
candidate outside the support of the truth. -/
theorem wide_hellinger_identity {p q : V} (hp : p ∈ wideDomain) (hq : q ∈ wideDomain) :
    Integrable (fun x ↦ (Real.sqrt (density x p) - Real.sqrt (density x q))^2) ∧
    (∫ x, (Real.sqrt (density x p) - Real.sqrt (density x q))^2) =
      2 * (1 - ∫ x, ratio p q x ∂law p) := by
  rw [boundedTruth_ratio_integral hp hq]
  let f := fun x ↦ Real.sqrt (density x p)
  let g := fun x ↦ Real.sqrt (density x q)
  have hf : MemLp f 2 volume := (memLp_two_iff_integrable_sq
    (Real.continuous_sqrt.measurable.comp (fitted_density_measurable hp)).aestronglyMeasurable).mpr
    ((fitted_density_integrable hp).1.congr (ae_of_all _ fun x ↦ (Real.sq_sqrt (density_nonneg_wide hp x)).symm))
  have hg : MemLp g 2 volume := (memLp_two_iff_integrable_sq
    (Real.continuous_sqrt.measurable.comp (fitted_density_measurable hq)).aestronglyMeasurable).mpr
    ((fitted_density_integrable hq).1.congr (ae_of_all _ fun x ↦ (Real.sq_sqrt (density_nonneg_wide hq x)).symm))
  have hfg : Integrable (fun x ↦ f x*g x) := hf.integrable_mul hg
  have hsq : Integrable (fun x ↦ (f x-g x)^2) := (hf.sub hg).integrable_sq
  have he : (∫ x,(f x-g x)^2)=2-2*(∫ x,f x*g x) := by
    have hfun : (fun x ↦ (f x-g x)^2)=fun x ↦ density x p+density x q-2*(f x*g x) := by
      funext x; dsimp [f,g]; nlinarith only [Real.sq_sqrt (density_nonneg_wide hp x),Real.sq_sqrt (density_nonneg_wide hq x)]
    rw [hfun]
    have h12 : Integrable (fun x ↦ density x p+density x q) :=
      (fitted_density_integrable hp).1.add (fitted_density_integrable hq).1
    rw [integral_sub h12 (hfg.const_mul _),
      integral_add (fitted_density_integrable hp).1 (fitted_density_integrable hq).1,
      integral_const_mul,(fitted_density_integrable hp).2,(fitted_density_integrable hq).2]
    ring
  exact ⟨hsq, he.trans (by dsimp [f,g]; ring)⟩

theorem boundedTruth_ratio_strict {p q : V} (hp : p∈wideDomain) (hq : q∈wideDomain)
    (hne : q≠p) : (∫ x,ratio p q x ∂law p)<1 := by
  let f := fun x ↦ Real.sqrt (density x p)
  let g := fun x ↦ Real.sqrt (density x q)
  obtain ⟨hsq,he⟩ := wide_hellinger_identity hp hq
  have hpos : 0<∫ x,(f x-g x)^2 := by
    apply lt_of_le_of_ne' (integral_nonneg fun x ↦ sq_nonneg _)
    intro hz
    have hae := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun x ↦ sq_nonneg (f x-g x)) hsq).mp hz
    apply hne
    symm
    apply fitted_quantile_identifiable hp hq
    filter_upwards [hae] with x hx
    change (f x-g x)^2=0 at hx
    have hh : f x=g x := by nlinarith only [hx]
    have hh' := congrArg (fun v : ℝ ↦ v^2) hh
    simpa [f,g,Real.sq_sqrt (density_nonneg_wide hp x),Real.sq_sqrt (density_nonneg_wide hq x)] using hh'
  rw [he] at hpos
  change _ < 1
  linarith


/-- A Lebesgue envelope can be divided by the truth even with support mismatch.
On the zero set the product with the true density vanishes. -/
theorem wide_ratio_bound_integrable {p : V} (hp : p∈wideDomain)
    {G : ℝ → ℝ} (hm : Measurable G) (hi : Integrable G) :
    Integrable (fun x ↦ 1+G x/density x p) (law p) := by
  let := fitted_probability hp
  apply (integrable_const 1).add
  have hf := fitted_density_measurable hp
  rw [law,integrable_withDensity_iff_integrable_smul' hf.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply hi.norm.mono' (hf.ennreal_ofReal.ennreal_toReal.smul (hm.div hf)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(ENNReal.ofReal (density x p)).toReal • (G x/density x p)‖ ≤ ‖G x‖
  rw [ENNReal.toReal_ofReal (density_nonneg_wide hp x),smul_eq_mul]
  by_cases h : density x p=0
  · simp [h]
  · rw [mul_div_cancel₀ _ h]

theorem wide_fitted_density_peak {q : V} (hq : q∈wideDomain) (x : ℝ) :
    density x q≤1/(2*q 1) := by
  by_cases h1 : q 2=1
  · rw [density,if_pos h1]; split_ifs <;> first | exact le_rfl | positivity [hq.1]
  · unfold density
    rw [if_neg h1]; split_ifs with h
    · obtain ⟨u,hu,he⟩ := h
      rw [UnivariateML.AE10TukeyLambda.interiorCDF_eq hu he]
      have hW := (UnivariateML.TL3HeldMu.fitted_weight_bounds hq.2 (Ioo_subset_Icc_self hu)).2
      exact (div_le_div_of_nonneg_right hW hq.1.le).trans_eq (by ring)
    · positivity [hq.1]

theorem fitted_density_peak {q : V} (hq : q∈fitDomain) (x : ℝ) :
    density x q≤1/(2*q 1) := wide_fitted_density_peak (fit_wide hq) x

theorem boundedTruth_ratio_majorant {p q : V} (hp : p∈wideDomain) (hq : q∈wideDomain)
    {C x : ℝ} (hpeak : density x q≤C) :
    ratio p q x≤1+C/density x p := by
  unfold ratio
  have h := div_le_div_of_nonneg_right hpeak (density_nonneg_wide hp x)
  have h0 := Real.sqrt_nonneg (density x q/density x p)
  have hh := Real.sq_sqrt (div_nonneg (density_nonneg_wide hq x) (density_nonneg_wide hp x))
  nlinarith [sq_nonneg (Real.sqrt (density x q/density x p)-1)]


/-- The uniform candidate's discontinuity is handled by an explicit
slightly enlarged support envelope, not by a false global continuity
claim on the closed shape domain. -/
theorem boundedTruth_uniform_neighborhood {p q : V} (hp : p∈wideDomain)
    (hne : q ≠ p) (hq : q∈wideDomain) (hq1 : q 2=1) :
    ∃ U : Set V,∃ g : ℝ→ℝ,IsOpen U ∧ q∈U ∧ Measurable g ∧ Integrable g (law p) ∧
      (∀ᵐ x ∂law p,∀ θ∈wideDomain∩U,ratio p θ x≤g x) ∧
      (∫ x,g x ∂law p)<1 := by
  let s := q 1
  have hs : 0<s := hq.1
  let a := q 0-s
  let b := q 0+s
  let f (t x : ℝ) := (Icc (a-t) (b+t)).indicator (fun _ ↦ 1/(2*(s-t))) x
  let g t x := Real.sqrt (f t x/density x p)
  let C := 1/s
  have hC : 0≤C := (one_div_pos.mpr hs).le
  let B := (Icc (a-s) (b+s)).indicator (fun _ ↦ C)
  have hB : Integrable B :=
    (integrable_indicator_iff measurableSet_Icc).mpr (integrableOn_const (by simp))
  have hdom := wide_ratio_bound_integrable hp
    (show Measurable B from measurable_const.indicator measurableSet_Icc) hB
  have hm (t : ℝ) : Measurable (g t) :=
    Real.continuous_sqrt.measurable.comp ((measurable_const.indicator measurableSet_Icc).div
      (fitted_density_measurable hp))
  have hbnd (t : ℝ) (ht : t∈Ioo 0 (s/2)) (x : ℝ) :
      ‖g t x‖≤1+B x/density x p := by
    have hf : 0≤f t x ∧ f t x≤B x := by
      unfold f
      by_cases hx : x∈Icc (a-t) (b+t)
      · unfold B
        rw [indicator_of_mem hx,indicator_of_mem (show x∈Icc (a-s) (b+s) from
          ⟨by linarith [hx.1,ht.2],by linarith [hx.2,ht.2]⟩)]
        exact ⟨one_div_nonneg.mpr (by linarith [ht.2]),one_div_le_one_div_of_le hs (by linarith [ht.2])⟩
      · rw [indicator_of_notMem hx]
        exact ⟨le_rfl,indicator_nonneg (fun _ _ ↦ hC) _⟩
    have hle := div_le_div_of_nonneg_right hf.2 (density_nonneg_wide hp x)
    have hsq := Real.sq_sqrt (div_nonneg hf.1 (density_nonneg_wide hp x))
    rw [Real.norm_eq_abs,abs_of_nonneg (Real.sqrt_nonneg _)]
    dsimp [g]
    nlinarith [sq_nonneg (Real.sqrt (f t x/density x p)-1)]
  have hlim (x : ℝ) : Tendsto (fun t ↦ g t x) (𝓝[>] 0) (𝓝 (ratio p q x)) := by
    apply Real.continuous_sqrt.continuousAt.tendsto.comp
    apply Tendsto.div_const
    rw [congrFun (fitted_uniform_density hq hq1) x]
    change Tendsto (fun t ↦ f t x) (𝓝[>] 0)
      (𝓝 ((Icc a b).indicator (fun _ ↦ 1/(2*s)) x))
    by_cases hx : x∈Icc a b
    · rw [indicator_of_mem hx]
      have h : Tendsto (fun t : ℝ ↦ 1/(2*(s-t))) (𝓝[>] 0) (𝓝 (1/(2*s))) := by
        apply Tendsto.mono_left _ nhdsWithin_le_nhds
        have ht : ContinuousAt (fun t : ℝ ↦ 1/(2*(s-t))) 0 := by fun_prop (disch := positivity)
        simpa using ht.tendsto
      apply h.congr'
      filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
      symm
      unfold f
      rw [indicator_of_mem (show x∈Icc (a-t) (b+t) from
        ⟨by linarith [hx.1,show 0<t from ht],by linarith [hx.2,show 0<t from ht]⟩)]
    · rw [indicator_of_notMem hx]
      apply tendsto_const_nhds.congr'
      have h : x<a ∨ b<x := by
        by_cases h : a≤x
        · exact Or.inr (lt_of_not_ge (fun h' ↦ hx ⟨h,h'⟩))
        · exact Or.inl (lt_of_not_ge h)
      rcases h with h|h
      · filter_upwards [eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (sub_pos.mpr h))] with t ht
        symm
        unfold f
        rw [indicator_of_notMem (show x∉Icc (a-t) (b+t) from fun hx ↦ by linarith [hx.1])]
      · filter_upwards [eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (sub_pos.mpr h))] with t ht
        symm
        unfold f
        rw [indicator_of_notMem (show x∉Icc (a-t) (b+t) from fun hx ↦ by linarith [hx.2])]
  have ht : ∀ᶠ t : ℝ in 𝓝[>] 0,t∈Ioo 0 (s/2) := by
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),
      eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (half_pos hs))] with t h1 h2
    exact ⟨h1,h2⟩
  have H := tendsto_integral_filter_of_dominated_convergence (μ:=law p) (fun x ↦ 1+B x/density x p)
    (Eventually.of_forall fun t ↦ (hm t).aestronglyMeasurable)
    (ht.mono fun t ht ↦ ae_of_all _ (hbnd t ht)) hdom (ae_of_all _ hlim)
  have hstrict := boundedTruth_ratio_strict hp hq hne
  obtain ⟨t,ht,hgap⟩ := (ht.and (H.eventually (Iio_mem_nhds hstrict))).exists
  let U : Set V := {θ | 0<θ 2 ∧ s-t<θ 1 ∧ a-t<θ 0-θ 1/θ 2 ∧ θ 0+θ 1/θ 2<b+t}
  have hU : U∈𝓝 q := by
    have hθ (i : Fin 3) := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
    have hdiv := (hθ 1).continuousAt.div (hθ 2).continuousAt (by rw [hq1]; norm_num)
    have hL := (hθ 0).continuousAt.sub hdiv
    have hR := (hθ 0).continuousAt.add hdiv
    have hLq : a-t<q 0-q 1/q 2 := by rw [hq1,div_one]; dsimp [a,s]; linarith [ht.1]
    have hRq : q 0+q 1/q 2<b+t := by rw [hq1,div_one]; dsimp [b,s]; linarith [ht.1]
    filter_upwards [(hθ 2).continuousAt (Ioi_mem_nhds (show 0<q 2 by rw [hq1]; norm_num)),
      (hθ 1).continuousAt (Ioi_mem_nhds (show s-t<q 1 by dsimp [s]; linarith [ht.1])),
      hL (Ioi_mem_nhds hLq),hR (Iio_mem_nhds hRq)] with θ hh1 hh2 hh3 hh4
    exact ⟨hh1,hh2,hh3,hh4⟩
  obtain ⟨W,hWU,hWo,hWq⟩ := mem_nhds_iff.mp hU
  refine ⟨W,g t,hWo,hWq,hm t,hdom.mono' (hm t).aestronglyMeasurable (ae_of_all _ (hbnd t ht)),?_,hgap⟩
  filter_upwards [] with x
  intro θ hθ
  have hh := hWU hθ.2
  have hpeak : density x θ≤f t x := by
    by_cases hx : x∈Icc (a-t) (b+t)
    · unfold f
      rw [indicator_of_mem hx]
      exact (wide_fitted_density_peak hθ.1 x).trans
        (one_div_le_one_div_of_le (show 0<2*(s-t) by linarith [ht.2]) (by linarith [hh.2.1]))
    · have hzero : density x θ=0 := by
        apply positive_shape_off_support ⟨hθ.1.1,by linarith [hh.1],hθ.1.2⟩ hh.1
        by_contra! h
        have h1 := (abs_le.mp h).1
        have h2 := (abs_le.mp h).2
        exact hx ⟨by linarith [hh.2.2.1],by linarith [hh.2.2.2]⟩
      rw [hzero,show f t x=0 from indicator_of_notMem hx _]
  exact Real.sqrt_le_sqrt (div_le_div_of_nonneg_right hpeak (density_nonneg_wide hp x))


theorem boundedTruth_ratio_truth_ae {p : V} (hp : p∈wideDomain) :
    ratio p p=ᵐ[law p] fun _ ↦ 1 := by
  filter_upwards [fitted_density_positive_ae hp] with x hx
  simp [ratio,hx.ne']

theorem wide_compact_exclusion {p : V} (hp : p∈wideDomain)
    (sample : IIDSample P (law p)) {A K : Set V} (hA : IsCompact A) (hAK : A⊆K)
    (hpA : p∉A) (hfit : K⊆wideDomain) {G T : ℝ → ℝ}
    (hG : Measurable G) (hi : Integrable G) (hpeak : ∀ x, density x p ≠ 0 → ∀ q∈K, density x q≤G x)
    (hT : T =ᵐ[law p] fun x ↦ Real.log (density x p)) :
    ∃ δ>0, Excludes P (extendedMeanGap sample T logE) A δ := by
  let := fitted_probability hp
  have ht := boundedTruth_ratio_truth_ae hp
  have hInt : (∫ x,ratio p p x ∂law p)=1 := by rw [integral_congr_ae ht,integral_const,probReal_univ,one_smul]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes sample hA hAK (boundedTruth_ratio_measurable hp hp)
    (boundedTruth_ratio_integrable hp hp) (truth:=p) (L:=fun x q ↦ ratio p q x)
    (by
      intro q hq
      have hqfit := hfit (hAK hq)
      have hn : q≠p := by intro h; exact hpA (h ▸ hq)
      rcases hqfit.2.eq_or_lt with h1|h1
      · obtain ⟨U,g,hU,hUq,hgm,hgi,hdom,hgap⟩ :=
          boundedTruth_uniform_neighborhood hp hn hqfit h1
        refine ⟨U,g,hU,hUq,hgm,hgi,?_,by rwa [hInt]⟩
        filter_upwards [hdom] with x hx θ hθ
        exact hx θ ⟨hfit hθ.1,hθ.2⟩
      · let c := (q 2+1)/2
        have hc : c<1 := by dsimp [c]; linarith
        have hqc : q 2<c := by dsimp [c]; linarith
        let W : Set V := {θ | θ 2<c}
        have hW : IsOpen W := isOpen_lt (PiLp.continuous_apply 2 _ 2) continuous_const
        have hKW : K∩W⊆boundedCap c := fun θ hθ ↦ ⟨hfit hθ.1,(show θ 2<c from hθ.2).le⟩
        have hqKW : q∈K∩W := ⟨hAK hq,hqc⟩
        have hcont (x : ℝ) : ContinuousOn (fun θ ↦ ratio p θ x) (K∩W) := by
          apply Real.continuous_sqrt.comp_continuousOn
          apply ContinuousOn.div_const
          exact (boundedCap_density_joint hc).comp (continuousOn_const.prodMk continuousOn_id)
            (fun θ hθ ↦ ⟨mem_univ _,hKW hθ⟩)
        have hgap := boundedTruth_ratio_strict hp hqfit hn
        obtain ⟨U,g,hU,hUq,hgm,hgi,hdom,hgap'⟩ :=
          exists_integrable_neighborhood_envelope (z:=q) (domain:=K∩W) (embed:=id)
            (L:=fun x θ ↦ ratio p θ x) (floor:=ratio p q)
            (upper:=fun x ↦ 1+G x/density x p)
            (fun θ hθ ↦ boundedTruth_ratio_measurable hp (hfit hθ.1)) hcont
            (boundedTruth_ratio_measurable hp hqfit) (boundedTruth_ratio_integrable hp hqfit)
            (wide_ratio_bound_integrable hp hG hi)
            (by
              filter_upwards [fitted_density_positive_ae hp] with x hx θ hθ
              exact boundedTruth_ratio_majorant hp (hfit hθ.1) (hpeak x hx.ne' θ hθ.1))
            (ae_of_all _ fun x ε hε ↦ by
              have hnear := (hcont x q hqKW) (Iio_mem_nhds (show ratio p q x<ratio p q x+ε by linarith))
              obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hnear
              exact ⟨V,hV,fun θ hθ ↦ (show ratio p θ x<ratio p q x+ε from hsub ⟨hθ.2,hθ.1⟩).le⟩)
            hgap
        refine ⟨U∩W,g,hU.inter hW,⟨hUq,hqc⟩,hgm,hgi,?_,by rwa [hInt]⟩
        filter_upwards [hdom] with x hx θ hθ
        exact hx θ ⟨⟨hθ.1,hθ.2.2⟩,hθ.2.1⟩)
  let L x q := T x+2*(ratio p q x-ratio p p x)
  have hLdom : ∀ᵐ x ∂law p,∀ q∈A,logE x q≤(L x q:EReal) := by
    filter_upwards [fitted_density_positive_ae hp,
      hT,ht] with x hx hlog hr q hq
    have hqfit := hfit (hAK hq)
    by_cases h : density x q=0
    · simp [logE,h]
    · have hpos := lt_of_le_of_ne' (density_nonneg_wide hqfit x) h
      have hratio : ratio p q x=Real.exp ((Real.log (density x q)-Real.log (density x p))/2) := by
        unfold ratio
        rw [sqrt_eq_rpow,rpow_def_of_pos (div_pos hpos hx),Real.log_div hpos.ne' hx.ne']
        congr 1; ring
      change T x=Real.log (density x p) at hlog
      change ratio p p x=1 at hr
      rw [logE,if_neg h,EReal.coe_le_coe_iff]
      dsimp [L]
      rw [hlog,hr,hratio]
      linarith [Real.add_one_le_exp ((Real.log (density x q)-Real.log (density x p))/2)]
  have hF : Excludes P (fun n ω q ↦ empiricalMean sample T n ω-
      empiricalMean sample (fun x ↦ L x q) n ω) A (2*δ) := by
    obtain ⟨G,hG,hG'⟩ := hE
    refine ⟨G,hG,fun n ω hw q hq ↦ ?_⟩
    have h := hG' n ω hw q hq
    have he : empiricalMean sample (fun x ↦ L x q) n ω =
        empiricalMean sample T n ω+
        2*(empiricalMean sample (ratio p q) n ω-empiricalMean sample (ratio p p) n ω) := by
      simp only [empiricalMean,L,smul_eq_mul,Finset.sum_add_distrib,←Finset.mul_sum,Finset.sum_sub_distrib]
      ring
    change 2*δ < empiricalMean sample T n ω-empiricalMean sample (fun x ↦ L x q) n ω
    rw [he]
    unfold meanGap at h
    linarith
  exact ⟨min (2*δ) (1/2),lt_min (by positivity) (by norm_num),
    hF.extended_of_dom sample hLdom⟩

theorem boundedTruth_compact_exclusion {p : V} (hp : p∈fitDomain) (hl : 0<p 2) (hl1 : p 2<1)
    (sample : IIDSample P (law p)) {A K : Set V} (hA : IsCompact A) (hAK : A⊆K)
    (hpA : p∉A) (hfit : K⊆fitDomain) {C : ℝ} (_hC : 0≤C)
    (hpeak : ∀ q∈K,∀ x,density x q≤C) :
    ∃ δ>0, Excludes P (extendedMeanGap sample (boundedTruthLog p) logE) A δ := by
  have hcap : p∈boundedCap (p 2) := ⟨fit_wide hp,le_rfl⟩
  let I := Ioo (p 0-p 1/p 2) (p 0+p 1/p 2)
  let G := I.indicator (fun _ ↦ C)
  have hI : Integrable G :=
    (integrable_indicator_iff measurableSet_Ioo).mpr (integrableOn_const (by simp [Real.volume_Ioo]))
  apply wide_compact_exclusion (fit_wide hp) sample hA hAK hpA (fun _ h ↦ fit_wide (hfit h))
    (show Measurable G from measurable_const.indicator measurableSet_Ioo) hI _
    (boundedTruthLog_ae hl1 hcap hp)
  intro x hx q hq
  have hxI : x∈I := by
    by_contra h
    exact hx (boundedCap_density_off_image hl1 hcap (by rw [physical_image_positive hp.1 hl]; exact h))
  simpa only [G,indicator_of_mem hxI] using hpeak q hq x

theorem boundedTruth_excludes_outside_ball {p : V} (hp : p∈fitDomain) (hl : 0<p 2) (hl1 : p 2<1) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (extendedMeanGap sample (boundedTruthLog p) logE)
      (fitDomain \ Metric.ball p r) δ := by
  obtain ⟨M,H,hM,hH,hN⟩ := boundedTruth_nuisance_excludes hp hl hl1 sample
  let K : Set V := {q | |q 0|≤M ∧ exp (-H)≤q 1 ∧ q 1≤exp H ∧ -1≤q 2 ∧ q 2≤1}
  have hK : K⊆fitDomain := by
    intro q hq
    exact ⟨(exp_pos (-H)).trans_le hq.2.1,hq.2.2.2.1,hq.2.2.2.2⟩
  have hcl : IsClosed K := by
    exact (isClosed_le ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).abs) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      ((isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const))))
  have hcompact : IsCompact K := by
    apply (isCompact_closedBall (0:V) (M+exp H+1)).of_isClosed_subset hcl
    intro q hq
    rw [Metric.mem_closedBall,dist_zero_right]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hq.1 2
    have h1 := pow_le_pow_left₀ (hK hq).1.le hq.2.2.1 2
    have h2 := pow_le_pow_left₀ (abs_nonneg (q 2))
      (abs_le.mpr ⟨hq.2.2.2.1,hq.2.2.2.2.trans (by norm_num)⟩) 2
    rw [sq_abs] at h0 h2
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity : 0≤M+exp H+1)).mp
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    nlinarith only [h0,h1,h2,hM,exp_pos H,mul_nonneg hM (exp_pos H).le]
  have hbox : ∀ q∈K, |q 0|≤M ∧ |log (q 1)|≤H := by
    intro q hq
    refine ⟨hq.1,abs_le.mpr ⟨?_,?_⟩⟩
    · have hh := log_le_log (exp_pos (-H)) hq.2.1
      rw [log_exp] at hh
      exact hh
    · have hh := log_le_log (hK hq).1 hq.2.2.1
      rw [log_exp] at hh
      exact hh
  let A := K \ Metric.ball p r
  have hA : IsCompact A := hcompact.diff Metric.isOpen_ball
  have hpA : p∉A := fun h ↦ h.2 (Metric.mem_ball_self hr)
  let C := (exp H)/2
  have hC : 0≤C := by dsimp [C]; positivity
  have hpeak : ∀ q∈K,∀ x,density x q≤C := by
    intro q hq x
    refine (fitted_density_peak (hK hq) x).trans ?_
    have hh := inv_anti₀ (exp_pos (-H)) hq.2.1
    rw [exp_neg,inv_inv] at hh
    dsimp [C]
    rw [show 1/(2*q 1)=(q 1)⁻¹/2 by ring]
    exact div_le_div_of_nonneg_right hh (by norm_num)
  obtain ⟨δ,hδ,hW⟩ := boundedTruth_compact_exclusion hp hl hl1 sample hA diff_subset hpA hK hC hpeak
  refine ⟨min (1/2) δ,lt_min (by norm_num) hδ,(hN.union hW).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : |q 0|≤M ∧ |log (q 1)|≤H
  · right
    have hS : exp (-H)≤q 1 := by rw [←exp_log hq.1.1]; exact exp_le_exp.mpr (abs_le.mp h.2).1
    have hT : q 1≤exp H := by rw [←exp_log hq.1.1]; exact exp_le_exp.mpr (abs_le.mp h.2).2
    exact ⟨⟨h.1,hS,hT,hq.1.2.1,hq.1.2.2⟩,hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

/-- The whole-domain competitive fit event is sufficient for every held
coordinate regime, since each true-containing slice contains the truth. -/
def BoundedTruthCompetitive {p : V} (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈fitDomain ∧
    (∑ i∈Finset.range n,logE (sample.obs i ω) p)≤
      ∑ i∈Finset.range n,logE (sample.obs i ω) (m.estimate n ω))}) atTop (𝓝 0)

theorem boundedTruth_consistency {p : V} (hp : p∈fitDomain) (hl : 0<p 2) (hl1 : p 2<1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : BoundedTruthCompetitive sample m) : Consistent P m.estimate p := by
  let C := extendedMeanGap sample (boundedTruthLog p) logE
  have hs : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
    exact ae_of_all _ fun _ ↦ tendsto_const_nhds
  apply consistent_of_positive_excludes m (K:=fitDomain) (domain:=fitDomain) (C:=C)
    (slack:=fun _ _ ↦ 0) ?_ ?_ hs ?_
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,hE⟩ := boundedTruth_excludes_outside_ball hp hl hl1 sample hε
    exact ⟨δ,hδ,hE.mono (fun q hq ↦ ⟨hq.1,by rw [Metric.mem_ball]; exact not_lt_of_ge hq.2⟩) le_rfl⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono_ae
    have hAE : ∀ᵐ x ∂law p,logE x p=(boundedTruthLog p x:EReal) := by
      filter_upwards [boundedCap_density_positive_ae hl1 (show p∈boundedCap (p 2) from ⟨fit_wide hp,le_rfl⟩),
        boundedTruthLog_ae hl1 (show p∈boundedCap (p 2) from ⟨fit_wide hp,le_rfl⟩) hp] with x hx hlog
      rw [logE,if_neg hx.ne',show boundedTruthLog p x=Real.log (density x p) from hlog]
    have hAll : ∀ᵐ ω ∂P,∀ i,logE (sample.obs i ω) p=(boundedTruthLog p (sample.obs i ω):EReal) := by
      apply ae_all_iff.mpr
      intro i
      exact ((sample.law i).ae_iff (p:=fun x ↦ logE x p=(boundedTruthLog p x:EReal))
        (by
          change Measurable (fun x ↦ x∈{x : ℝ | logE x p=(boundedTruthLog p x:EReal)})
          apply MeasurableSet.mem
          apply measurableSet_eq_fun
          · unfold logE
            exact Measurable.ite (measurableSet_eq_fun (fitted_density_measurable (fit_wide hp)) measurable_const)
              measurable_const (continuous_coe_real_ereal.measurable.comp (Real.measurable_log.comp (fitted_density_measurable (fit_wide hp))))
          · exact continuous_coe_real_ereal.measurable.comp
              (show Measurable (boundedTruthLog p) from by unfold boundedTruthLog; exact (Real.measurable_log.comp (fitted_density_measurable (fit_wide hp))).min (by fun_prop)))).mpr hAE
    filter_upwards [hAll] with ω hx
    intro hbad
    by_contra hnot
    obtain ⟨hdom,hcomp⟩ := hnot
    apply hbad
    refine ⟨hdom,?_⟩
    have he : (∑ i∈Finset.range n,logE (sample.obs i ω) p)=
        ((∑ i∈Finset.range n,boundedTruthLog p (sample.obs i ω)):ℝ) := by
      rw [Frechet.coe_sum_ereal]
      exact Finset.sum_congr rfl fun i _ ↦ hx i
    rw [he] at hcomp
    apply extendedMeanGap_le_of_competitive sample hn (by norm_num)
    simpa using hcomp

end Asymptotics.TukeyLambdaRegular
end
