module

public import Asymptotics.Families.NIGTraceCompactification
import all UnivariateML.Family.NIG3Identification
import Mathlib.Analysis.SpecialFunctions.Log.Basic
import all UnivariateML.Family.NIGFaces
import all Asymptotics.Families.NIGQuasiUnimodal
public import Asymptotics.Wald.BlocksEnvelope
public import Asymptotics.Wald.Blocks

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse UnivariateML.NIGExponent UnivariateML.NIGBessel
open UnivariateML.NIG3Identification

namespace Asymptotics.NIGDistinctEscape

theorem closed_cone_ne_truth {p : Param} (hp : p∈feasible)
    {a b d z : ℝ} (ha : 0<a) (hb : |b|=a) (hd : 0<d) :
    (fun x ↦ density a b d (x-z)) ≠ observationDensity p := by
  intro h
  have H (x : ℝ) : log (density a b d (x-z))-log (observationDensity p x)=0 := by
    rw [← h]; ring
  have hα : 0<p.1 := (abs_nonneg _).trans_lt hp.2
  obtain ⟨hr,_⟩ := tail_difference ha hα hd hp.1 H
  have H' (x : ℝ) : log (density a (-b) d (x- -z))-
      log (density p.1 (-p.2.1) p.2.2.1 (x- -p.2.2.2))=0 := by
    rw [show x - -z = -(-x-z) by ring,show x - -p.2.2.2 = -(-x-p.2.2.2) by ring,
      density_reflect,density_reflect]
    exact H (-x)
  obtain ⟨hl,_⟩ := tail_difference ha hα hd hp.1 H'
  have he : a=p.1 := by linarith
  have he' : b=p.2.1 := by linarith
  rw [he,he'] at hb
  exact (ne_of_lt hp.2) hb

theorem truth_log_slope {p : Param} (hp : p∈feasible) :
    Tendsto (fun x : ℝ ↦ log (observationDensity p x)/x) atTop (𝓝 (-(p.1-p.2.1))) := by
  have H := log_tail (b:=p.2.1) (m:=p.2.2.2) ((abs_nonneg _).trans_lt hp.2) hp.1
  have H' := H.mul tendsto_inv_atTop_zero
  rw [mul_zero] at H'
  have hlog : Tendsto (fun x : ℝ ↦ log x/x) atTop (𝓝 0) := by
    simpa using Real.tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hr := ((H'.sub (hlog.const_mul (3/2:ℝ))).sub
    (tendsto_const_nhds (x:=p.1-p.2.1)))
  simp only [mul_zero,sub_zero,zero_sub] at hr
  apply hr.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
  change (log (observationDensity p x)+(p.1-p.2.1)*x+3/2*log x)*x⁻¹-
    (3/2)*(log x/x)-(p.1-p.2.1)=_
  field_simp [hx.ne']; ring

theorem normal_ne_truth {p : Param} (hp : p∈feasible) {κ c : ℝ} (hk : 0<κ) :
    (fun x ↦ √(κ/(2*π))*exp (-(κ*(x-c)^2/2))) ≠ observationDensity p := by
  intro h
  have H := (truth_log_slope hp).mul tendsto_inv_atTop_zero
  rw [mul_zero] at H
  have H' : Tendsto (fun x : ℝ ↦ log (observationDensity p x)/x^2)
      atTop (𝓝 0) := H.congr fun x ↦ by ring
  have hrat := (tendsto_inv_atTop_zero.const_mul c).const_sub 1
  rw [mul_zero,sub_zero] at hrat
  have hn := ((hrat.pow 2).const_mul (-κ/2)).add
    ((tendsto_inv_atTop_zero.pow 2).const_mul (log (√(κ/(2*π)))))
  simp only [one_pow,mul_one,zero_pow (by decide : 2≠0),mul_zero,add_zero] at hn
  have he : Tendsto (fun x : ℝ ↦ log (observationDensity p x)/x^2)
      atTop (𝓝 (-κ/2)) := by
    apply hn.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    rw [← h]
    simp only [Function.comp_apply]
    rw [log_mul (by positivity) (exp_pos _).ne',log_exp]
    field_simp [hx.ne']
    <;> ring
  have := tendsto_nhds_unique H' he
  linarith

theorem ig_ne_truth {p : Param} (hp : p∈feasible) {s h t z : ℝ}
    (hs : s=1 ∨ s= -1) :
    (fun x ↦ UnivariateML.NIGFaces.igDensity h t (s*(x-z))) ≠ observationDensity p := by
  intro he
  have hh := congrFun he z
  have hzero : UnivariateML.NIGFaces.igDensity h t (s*(z-z))=0 := by
    simp [UnivariateML.NIGFaces.igDensity]
  rw [hzero] at hh
  exact (observationDensity_pos hp z).ne' hh.symm

theorem zero_cone_ne_truth {p : Param} (hp : p∈feasible) {d z : ℝ} (hd : 0<d) :
    (fun x ↦ density 0 0 d (x-z)) ≠ observationDensity p := by
  intro he
  have hQ (x : ℝ) : 0<q d (x-z) := by unfold q; positivity
  have hlog : Tendsto (fun x : ℝ ↦ log x/x) atTop (𝓝 0) := by
    simpa using Real.tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hqu : ∀ᶠ x : ℝ in atTop, q d (x-z)≤2*x := by
    filter_upwards [eventually_gt_atTop (d+|z|+1)] with x hx
    have hx' : 0<x := by linarith [abs_nonneg z]
    have h1 : q d (x-z)≤d+|x-z| := by
      unfold q
      rw [sqrt_le_left (by positivity)]
      nlinarith [sq_abs (x-z),mul_nonneg hd.le (abs_nonneg (x-z))]
    have h2 : |x-z|≤x+|z| := by simpa [sub_eq_add_neg,abs_of_pos hx'] using abs_add_le x (-z)
    linarith
  have hql : ∀ᶠ x : ℝ in atTop, d≤q d (x-z) := Eventually.of_forall fun x ↦ by
    unfold q
    rw [le_sqrt hd.le (by positivity)]
    nlinarith [sq_nonneg (x-z)]
  have hL : Tendsto (fun x : ℝ ↦ log (q d (x-z))/x) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
      (show Tendsto (fun x : ℝ ↦ log d/x) atTop (𝓝 0) from by
        simpa [div_eq_mul_inv] using tendsto_inv_atTop_zero.const_mul (log d))
      (show Tendsto (fun x : ℝ ↦ log 2/x+log x/x) atTop (𝓝 0) from by
        simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.const_mul (log 2)).add hlog)
    · filter_upwards [hql,eventually_gt_atTop (0:ℝ)] with x hx hx'
      exact div_le_div_of_nonneg_right (log_le_log hd hx) hx'.le
    · filter_upwards [hqu,eventually_gt_atTop (0:ℝ)] with x hx hx'
      rw [← add_div,← log_mul (by norm_num : (2:ℝ)≠0) hx'.ne']
      exact div_le_div_of_nonneg_right (log_le_log (hQ x) hx) hx'.le
  have H := (show Tendsto (fun x : ℝ ↦ log d/x-log π/x) atTop (𝓝 0) from by
      simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.const_mul (log d)).sub
        (tendsto_inv_atTop_zero.const_mul (log π))).sub (hL.const_mul 2)
  simp only [mul_zero,sub_zero] at H
  have H' : Tendsto (fun x : ℝ ↦ log (observationDensity p x)/x) atTop (𝓝 0) := by
    apply H.congr
    intro x
    rw [← he]
    change log d/x-log π/x-2*(log (q d (x-z))/x)=log (density 0 0 d (x-z))/x
    unfold density prefactor exponent
    simp [scaled_zero]
    rw [log_div hd.ne' (mul_ne_zero pi_ne_zero (pow_ne_zero _ (hQ x).ne')),log_mul pi_ne_zero (pow_ne_zero _ (hQ x).ne'),log_pow]
    ring
  have h := tendsto_nhds_unique (truth_log_slope hp) H'
  have hb := le_abs_self p.2.1
  linarith [hp.2]

/-- Every competitive distinct block has a subsequence with a continuous
density trace different from the interior truth. -/
theorem separated_law_trace {truth : Param} (ht : truth∈feasible)
    {x : Fin 4→ℝ} (hx : Function.Injective x)
    {i j : Fin 4} (hij : x i<x j) {u : ℕ→Param} {ε : ℝ} (he : 0<ε)
    (hp : ∀ᶠ k in atTop,u k∈feasible)
    (hL : ∀ᶠ k in atTop,ε≤joint x (u k)) (hescape : escaping u) :
    ∃ φ : ℕ→ℕ, StrictMono φ ∧ ∃ f : ℝ→ℝ, Continuous f ∧ f≠observationDensity truth ∧
        ∀ y, Tendsto (fun k ↦ observationDensity (u (φ k)) y) atTop (𝓝 (f y)) := by
  obtain ⟨φ,hφ,L,hpos,hl,ht'⟩ := competitive_escape_subsequence x hij
    (strict_mass_safe (by decide : 4≤4) hx) he hp hL hescape
  refine ⟨φ,hφ,?_⟩
  cases ht' with
  | normal κ c hκ hd hL =>
    exact ⟨_,by fun_prop,normal_ne_truth ht hκ,hd⟩
  | boundedShape a b d z ha hb hd hα hβ hδ hμ hpoint hL =>
    refine ⟨fun x ↦ density a b d (x-z),(closedCone_density_continuous ha hd).comp (continuous_id.sub continuous_const),?_,hpoint⟩
    rcases ha.eq_or_lt with h|h
    · have hb' : b=0 := abs_eq_zero.mp (hb.trans h.symm)
      subst a; subst b
      simpa only [abs_zero] using (zero_cone_ne_truth (z:=z) ht hd)
    · exact closed_cone_ne_truth ht h hb hd
  | inverseGaussian s h t z hs hh ht' _ _ _ hd hL =>
    exact ⟨_,(igDensity_continuous hh ht').comp (continuous_const.mul (continuous_id.sub continuous_const)),
      ig_ne_truth ht hs,hd⟩
  | halfMass z a b v hm ha hb hα hβ hδ hμ hv hL hU =>
    have := multiplicity_le_one hx z
    omega
  | thirdMass z s T hs hside hm hα hδ hμ hh hT ht' hr hL =>
    have := multiplicity_le_one hx z
    omega

theorem density_integrable_of_mass {f : ℝ→ℝ} (hf : Continuous f) (hn : ∀ x,0≤f x)
    (hm : (∫⁻ x,ENNReal.ofReal (f x))≤1) : Integrable f := by
  exact (lintegral_ofReal_ne_top_iff_integrable hf.measurable.aestronglyMeasurable
    (ae_of_all _ hn)).mp (ne_top_of_le_ne_top (by simp) hm)

theorem subprobability_log_floor {p : Param} (hp : p∈feasible)
    {f : ℝ→ℝ} (hf : Continuous f) (hn : ∀ x,0≤f x)
    (hm : (∫⁻ x,ENNReal.ofReal (f x))≤1) (hne : f≠observationDensity p) :
    ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g (observationLaw p) ∧
      (∀ x,f x≤exp (g x)) ∧
      (∫ x,g x ∂observationLaw p)<∫ x,log (observationDensity p x) ∂observationLaw p := by
  letI := observationLaw_probability hp
  let d := observationDensity p
  have hd : Continuous d := observationDensity_continuous hp
  have hdp : ∀ x,0<d x := observationDensity_pos hp
  have hdm : (∫⁻ x,ENNReal.ofReal (d x))=1 := by
    have h := (observationLaw_probability hp).measure_univ
    rwa [observationLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  have hdi := density_integrable_of_mass hd (fun x ↦ (hdp x).le) hdm.le
  have hfi := density_integrable_of_mass hf hn hm
  have hd1 : (∫ x,d x)=1 := by
    have h := ofReal_integral_eq_lintegral_ofReal hdi (ae_of_all _ fun x ↦ (hdp x).le)
    rw [hdm] at h
    exact ENNReal.ofReal_eq_one.mp h
  have hf1 : (∫ x,f x)≤1 := by
    have h := ofReal_integral_eq_lintegral_ofReal hfi (ae_of_all _ hn)
    rw [← h] at hm
    exact (ENNReal.ofReal_le_ofReal_iff (by norm_num : 0≤(1:ℝ))).mp (by simpa using hm)
  let r (x : ℝ) := √(f x/d x)
  have hr : Continuous r := (hf.div hd fun x ↦ (hdp x).ne').sqrt
  have hrn (x : ℝ) : 0≤r x := sqrt_nonneg _
  have he (x : ℝ) : d x*r x^2=f x := by
    dsimp [r]
    rw [sq_sqrt (div_nonneg (hn x) (hdp x).le)]
    field_simp [(hdp x).ne']
  have hb (x : ℝ) : d x*r x≤(d x+f x)/2 := by
    nlinarith [mul_nonneg (hdp x).le (sq_nonneg (r x-1)),he x]
  have hwi : Integrable (fun x ↦ d x*r x) := by
    apply ((hdi.add hfi).div_const 2).mono' (hd.mul hr).measurable.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      change ‖d x*r x‖≤(d x+f x)/2
      rw [Real.norm_of_nonneg (mul_nonneg (hdp x).le (hrn x))]
      exact hb x
  have hri : Integrable r (observationLaw p) := by
    rw [observationLaw,integrable_withDensity_iff_integrable_smul' hd.measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa only [ENNReal.toReal_ofReal (hdp _).le,smul_eq_mul] using hwi
  let F (x : ℝ) := d x*(r x-1)^2
  have hF : Continuous F := hd.mul ((hr.sub continuous_const).pow 2)
  have hFn (x : ℝ) : 0≤F x := mul_nonneg (hdp x).le (sq_nonneg _)
  have hFe (x : ℝ) : F x=d x+f x-2*(d x*r x) := by
    dsimp [F]; nlinarith [he x]
  have hFi : Integrable F := ((hdi.add hfi).sub (hwi.const_mul 2)).congr
    (ae_of_all _ fun x ↦ (hFe x).symm)
  obtain ⟨y,hy⟩ : ∃ y,r y≠1 := by
    by_contra! h
    apply hne
    funext y
    have hh := he y
    rw [h y,one_pow,mul_one] at hh
    exact hh.symm
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF hFi hFn
    (x:=y) (mul_pos (hdp y) (sq_pos_of_ne_zero (sub_ne_zero.mpr hy))).ne'
  have hri_eq : (∫ x,r x ∂observationLaw p)=∫ x,d x*r x := by
    rw [observationLaw,integral_withDensity_eq_integral_toReal_smul hd.measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by
      change (ENNReal.ofReal (d x)).toReal • r x = d x*r x
      rw [ENNReal.toReal_ofReal (hdp x).le,smul_eq_mul]
  simp_rw [hFe] at hpos
  change 0 < ∫ x, (d+f) x-2*(d x*r x) at hpos
  rw [integral_sub (hdi.add hfi) (hwi.const_mul 2),integral_add' hdi hfi,
    integral_const_mul,hd1,← hri_eq] at hpos
  have hr1 : (∫ x,r x ∂observationLaw p)<1 := by linarith
  let g (x : ℝ) := log (d x)+2*r x-2
  have hli := observationLog_integrable hp
  have hg : Integrable g (observationLaw p) := (hli.add (hri.const_mul 2)).sub (integrable_const _)
  refine ⟨g,(Real.measurable_log.comp hd.measurable |>.add (hr.measurable.const_mul 2)).sub measurable_const,
    hg,fun x ↦ ?_,?_⟩
  · by_cases hx : f x=0
    · rw [hx]; exact exp_nonneg _
    have hfp : 0<f x := lt_of_le_of_ne (hn x) (Ne.symm hx)
    have hrp : 0<r x := sqrt_pos.mpr (div_pos hfp (hdp x))
    have H := log_le_sub_one_of_pos hrp
    have hh := congrArg log (he x)
    rw [log_mul (hdp x).ne' (pow_ne_zero _ hrp.ne'),log_pow] at hh
    rw [← exp_log hfp]
    apply exp_le_exp.mpr
    dsimp [g]
    norm_num at hh
    linarith only [H,hh]
  · have hli' : Integrable (fun x ↦ log (d x)) (observationLaw p) := hli
    change (∫ x, ((fun x ↦ log (d x)) + (fun x ↦ 2*r x)) x-2 ∂observationLaw p)<∫ x,log (d x) ∂observationLaw p
    rw [integral_sub (hli'.add (hri.const_mul 2)) (integrable_const _),
      integral_add' hli' (hri.const_mul 2),integral_const_mul,integral_const]
    simp only [probReal_univ,one_smul]
    linarith

theorem trace_parameter_tendsto {u : ℕ→Param} {z : TraceSpace} {p : Param}
    (hz : parameterTrace p=z.1) (hu : Tendsto (traceEmbed ∘ u) atTop (𝓝 z)) :
    Tendsto u atTop (𝓝 p) := by
  have h := continuous_fst.continuousAt.tendsto.comp hu
  rw [← hz] at h
  have h1 := EReal.tendsto_coe.mp (continuous_fst.continuousAt.tendsto.comp h)
  have h2 := EReal.tendsto_coe.mp ((continuous_fst.comp continuous_snd).continuousAt.tendsto.comp h)
  have h3 := EReal.tendsto_coe.mp ((continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousAt.tendsto.comp h)
  have h4 := EReal.tendsto_coe.mp ((continuous_snd.comp (continuous_snd.comp continuous_snd)).continuousAt.tendsto.comp h)
  exact h1.prodMk_nhds (h2.prodMk_nhds (h3.prodMk_nhds h4))

theorem density_continuousOn_param (x : ℝ) :
    ContinuousOn (fun p : Param ↦ observationDensity p x) feasible := by
  intro p hp
  exact UnivariateML.NIGFaces.bounded_shape_face ((abs_nonneg _).trans hp.2.le) hp.1
    (continuous_fst.continuousWithinAt) ((continuous_fst.comp continuous_snd).continuousWithinAt)
    ((continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousWithinAt)
    (continuous_const.sub (continuous_snd.comp (continuous_snd.comp continuous_snd))).continuousWithinAt
    (eventually_mem_nhdsWithin.mono fun q hq ↦ (abs_nonneg _).trans hq.2.le)

theorem log_continuousOn_param (x : ℝ) :
    ContinuousOn (fun p : Param ↦ log (observationDensity p x)) feasible :=
  (density_continuousOn_param x).log fun p hp ↦ (observationDensity_pos hp x).ne'

theorem joint_eq_prod (x : Fin 4→ℝ) (p : Param) :
    joint x p=∏ i,observationDensity p (x i) := rfl

theorem exp_block_log {p : Param} (hp : p∈feasible) (x : Fin 4→ℝ) :
    exp (finLogLikelihood (fun y p ↦ log (observationDensity p y)) x p)=joint x p := by
  rw [finLogLikelihood,exp_sum,joint_eq_prod]
  exact Finset.prod_congr rfl fun i _ ↦ exp_log (observationDensity_pos hp _)

/-- Every compactified competitor has a different subprobability upper
trace, including the identically zero trace for an inaccessible point. -/
theorem competitor_upper_trace {truth : Param} (ht : truth∈feasible)
    {z : TraceSpace} (hz : z≠traceEmbed truth) :
    ∃ f : ℝ→ℝ, Continuous f ∧ (∀ y,0≤f y) ∧
      (∫⁻ y,ENNReal.ofReal (f y))≤1 ∧ f≠observationDensity truth ∧
      ∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
        ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
          ∀ p∈feasible, traceEmbed p∈U → joint x p≤(∏ i,f (x i))+ε := by
  classical
  by_cases h : ∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
      ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
        ∀ p∈feasible, traceEmbed p∈U → joint x p≤ε
  · refine ⟨fun _ ↦ 0,continuous_const,fun _ ↦ le_rfl,by simp,?_,?_⟩
    · intro he
      exact (observationDensity_pos ht 0).ne' (congrFun he 0).symm
    · intro x hx ε he
      simpa using h x hx ε he
  push_neg at h
  obtain ⟨x,hx,ε,he,hbad⟩ := h
  obtain ⟨u,hu,hl⟩ := bad_trace_sequence (B:={p | p∈feasible ∧ ε<joint x p})
    (z:=z) (fun U hU hzU ↦ by
      obtain ⟨p,hp,hpu,hbad⟩ := hbad U hU hzU
      exact ⟨p,⟨hp,hbad⟩,hpu⟩)
  by_cases hpar : ∃ p∈feasible, parameterTrace p=z.1
  · obtain ⟨p,hp,hzpar⟩ := hpar
    have hlim := trace_parameter_tendsto hzpar hl
    have hpoint (y : ℝ) : Tendsto (fun n ↦ observationDensity (u n) y) atTop
        (𝓝 (observationDensity p y)) := (density_continuousOn_param y p hp).tendsto.comp
      (tendsto_nhdsWithin_iff.mpr ⟨hlim,Eventually.of_forall fun n ↦ (hu n).1⟩)
    have hr (r : ℚ) : z.2 r=(observationDensity p r : EReal) :=
      tendsto_nhds_unique (((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp hl)
        (EReal.tendsto_coe.mpr (hpoint r))
    have hne : p≠truth := by
      intro he
      subst p
      apply hz
      exact Prod.ext hzpar.symm (funext hr)
    obtain ⟨hn,hm⟩ := trace_subprobability (fun n ↦ (hu n).1) hpoint
    refine ⟨_,observationDensity_continuous hp,hn,hm,?_,?_⟩
    · intro he
      apply hne
      exact eq_of_constant_log_density_difference hp ht (C:=0) (fun x ↦ by
        change log (observationDensity p x)-log (observationDensity truth x)=0
        rw [he,sub_self])
    · intro y hy η hη
      by_contra! hb
      obtain ⟨v,hv,hvlim⟩ := bad_trace_sequence
        (B:={q | q∈feasible ∧ (∏ i,observationDensity p (y i))+η<joint y q})
        (z:=z) (fun U hU hzU ↦ by
          obtain ⟨q,hq,hqu,hbad⟩ := hb U hU hzU
          exact ⟨q,⟨hq,hbad⟩,hqu⟩)
      have hvp := trace_parameter_tendsto hzpar hvlim
      have hprod : Tendsto (fun n ↦ joint y (v n)) atTop
          (𝓝 (∏ i,observationDensity p (y i))) := by
        simp only [joint_eq_prod]
        exact (continuousOn_finsetProd _ (fun i _ ↦ density_continuousOn_param (y i)) p hp).tendsto.comp
          (tendsto_nhdsWithin_iff.mpr ⟨hvp,Eventually.of_forall fun n ↦ (hv n).1⟩)
      obtain ⟨n,hn⟩ := (hprod.eventually_lt_const (lt_add_of_pos_right _ hη)).exists
      exact (not_lt_of_ge (hv n).2.le) hn
  · have hi : x 0≠x 1 := fun e ↦ (by decide : (0:Fin 4)≠1) (hx e)
    obtain ⟨i,j,hij⟩ : ∃ i j : Fin 4,x i<x j := by
      rcases lt_or_gt_of_ne hi with h|h
      · exact ⟨0,1,h⟩
      · exact ⟨1,0,h⟩
    obtain ⟨φ,hφ,f,hf,hne,hpoint⟩ := separated_law_trace ht hx hij he
      (Eventually.of_forall fun n ↦ (hu n).1)
      (Eventually.of_forall fun n ↦ (hu n).2.le) (trace_escape hpar hl)
    obtain ⟨hn,hm⟩ := trace_subprobability (fun n ↦ (hu (φ n)).1) hpoint
    have hr (r : ℚ) : z.2 r=(f r : EReal) :=
      tendsto_nhds_unique (((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp
        (hl.comp hφ.tendsto_atTop)) (EReal.tendsto_coe.mpr (hpoint r))
    exact ⟨f,hf,hn,hm,hne,fun x hx ε he ↦ boundary_block_upper hpar hf hn hr x hx he⟩

theorem ae_distinct_block {p : Param} (hp : p∈feasible) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw p), Function.Injective x := by
  let ν := observationLaw p
  letI := observationLaw_probability hp
  have hsingle (y : ℝ) : ν {y}=0 := by unfold ν observationLaw; exact measure_singleton _
  have hpair : ∀ᵐ z ∂ν.prod ν, z.1≠z.2 := by
    apply (Measure.ae_prod_iff_ae_ae ((measurableSet_eq_fun measurable_fst measurable_snd).compl)).mpr
    exact ae_of_all _ fun y ↦ by
      rw [ae_iff]
      change ν {z | ¬ y≠z}=0
      rw [show {z | ¬ y≠z}={y} from by ext z; simp [eq_comm]]
      exact hsingle y
  have hne (i j : Fin 4) : ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ ν), i≠j → x i≠x j := by
    by_cases hij : i=j
    · exact ae_of_all _ fun _ h ↦ (h hij).elim
    · filter_upwards [(pair_map hij).quasiMeasurePreserving.ae hpair] with x hx _
      exact hx
  filter_upwards [ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (hne i)] with x hx
  exact fun i j he ↦ by by_contra hij; exact hx i j hij he

theorem block_sum_integrable {p : Param} (hp : p∈feasible) {g : ℝ→ℝ}
    (hg : Integrable g (observationLaw p)) :
    Integrable (fun x : Fin 4→ℝ ↦ ∑ i,g (x i)) (Measure.pi fun _ : Fin 4 ↦ observationLaw p) := by
  letI := observationLaw_probability hp
  exact integrable_finsetSum _ fun i _ ↦
    (measurePreserving_eval (fun _ : Fin 4 ↦ observationLaw p) i).integrable_comp_of_integrable hg

theorem block_sum_integral {p : Param} (hp : p∈feasible) {g : ℝ→ℝ}
    (hg : Integrable g (observationLaw p)) :
    (∫ x : Fin 4→ℝ, ∑ i,g (x i) ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw p))=
      4*(∫ x,g x ∂observationLaw p) := by
  letI := observationLaw_probability hp
  rw [integral_finsetSum _ (f := fun i (x : Fin 4→ℝ) ↦ g (x i)) (fun i _ ↦
    (measurePreserving_eval (fun _ : Fin 4 ↦ observationLaw p) i).integrable_comp_of_integrable hg)]
  have he (i : Fin 4) : (∫ x : Fin 4→ℝ,g (x i) ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw p))=
      ∫ x,g x ∂observationLaw p := by
    let h := measurePreserving_eval (fun _ : Fin 4 ↦ observationLaw p) i
    have hh := integral_map (μ:=Measure.pi fun _ : Fin 4 ↦ observationLaw p)
      (φ:=Function.eval i) (f:=g) h.measurable.aemeasurable (by rw [h.map_eq]; exact hg.aestronglyMeasurable)
    rw [h.map_eq] at hh
    exact hh.symm
  simp only [he,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,Nat.cast_ofNat]

noncomputable def nigLog (x : ℝ) (p : Param) : ℝ := log (observationDensity p x)

/-- The uniform expected separation required by the disjoint-block Wald
theorem, for the full all-free domain. -/
theorem nig_blockWald {p : Param} (hp : p∈feasible) :
    BlockWaldCondition (observationLaw p) 4 traceEmbed feasible p nigLog := by
  letI := observationLaw_probability hp
  have hlm (q : Param) (hq : q∈feasible) : Measurable (fun x ↦ nigLog x q) :=
    Real.measurable_log.comp (observationDensity_measurable q hq)
  have hli : Integrable (fun x ↦ nigLog x p) (observationLaw p) := observationLog_integrable hp
  refine ⟨hlm,block_sum_integrable hp hli,?_⟩
  intro z hz
  obtain ⟨f,hf,hn,hm,hne,htrace⟩ := competitor_upper_trace hp hz
  obtain ⟨g,hgm,hgi,hg,hgap⟩ := subprobability_log_floor hp hf hn hm hne
  let G (x : Fin 4→ℝ) := ∑ i,g (x i)
  obtain ⟨upper,hum,hui,hub⟩ := nig_integrable_block_envelope hp
  have hGm : Measurable G := Finset.measurable_fun_sum _ fun i _ ↦ hgm.comp (measurable_pi_apply i)
  have hGi : Integrable G (Measure.pi fun _ : Fin 4 ↦ observationLaw p) := block_sum_integrable hp hgi
  have hGap : (∫ x,G x ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw p)) <
      ∫ x,finLogLikelihood nigLog x p ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw p) := by
    change (∫ x : Fin 4→ℝ,∑ i,g (x i) ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw p)) <
      ∫ x : Fin 4→ℝ,∑ i,nigLog (x i) p ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw p)
    rw [block_sum_integral hp hgi,block_sum_integral hp hli]
    exact mul_lt_mul_of_pos_left hgap (by norm_num)
  apply exists_integrable_neighborhood_envelope (floor:=G) (upper:=upper)
      (fun q hq ↦ Finset.measurable_fun_sum _ fun i _ ↦ (hlm q hq).comp (measurable_pi_apply i))
      (fun x ↦ continuousOn_finsetSum _ fun i _ ↦ log_continuousOn_param (x i))
      hGm hGi hui hub ?_ hGap
  filter_upwards [ae_distinct_block hp] with x hx
  intro ε he
  have hprod : (∏ i,f (x i))≤exp (G x) := by
    rw [show G x=∑ i,g (x i) from rfl,exp_sum]
    exact Finset.prod_le_prod₀ (fun i _ ↦ hn _) (fun i _ ↦ hg _)
  let δ := exp (G x+ε)-exp (G x)
  have hd : 0<δ := sub_pos.mpr (exp_lt_exp.mpr (lt_add_of_pos_right _ he))
  obtain ⟨U,hU,hzU,hbound⟩ := htrace x hx δ hd
  refine ⟨U,hU.mem_nhds hzU,fun q hq ↦ ?_⟩
  apply exp_le_exp.mp
  change exp (finLogLikelihood nigLog x q)≤exp (G x+ε)
  rw [show exp (finLogLikelihood nigLog x q)=joint x q from exp_block_log hq.1 x]
  have hh := hbound q hq.1 hq.2
  dsimp [δ] at hh
  linarith

theorem truth_trace_neighborhood {p : Param} (hp : p∈feasible) (ε : ℝ) (he : 0<ε) :
    ∃ V : Set TraceSpace, IsOpen V ∧ traceEmbed p∈V ∧
      feasible ∩ traceEmbed ⁻¹' V ⊆ Metric.ball p ε := by
  by_contra! h
  obtain ⟨u,hu,hl⟩ := bad_trace_sequence (B:={q | q∈feasible ∧ q∉Metric.ball p ε})
    (z:=traceEmbed p) (fun U hU hpU ↦ by
      have nh := h U hU hpU
      have hex : ∃ q ∈ feasible ∩ traceEmbed ⁻¹' U, q∉Metric.ball p ε := by
        by_contra! hh
        exact nh hh
      obtain ⟨q,hq,hqb⟩ := hex
      exact ⟨q,⟨hq.1,hqb⟩,hq.2⟩)
  have ht := trace_parameter_tendsto (p:=p) rfl hl
  obtain ⟨n,hn⟩ := (ht.eventually (Metric.ball_mem_nhds p he)).exists
  exact (hu n).2 hn

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Full-domain consistency of measurable global log-likelihood maximizers,
with probability of global maximization tending to one. -/
theorem nig_consistent {p : Param} (hp : p∈feasible)
    (s : IIDSample P (observationLaw p)) (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability s nigLog feasible m) : Consistent P m.estimate p :=
  (nig_blockWald hp).consistent (by decide) (fun ε he ↦ truth_trace_neighborhood hp ε he)
    hp log_continuousOn_param s m hm

theorem nig_excludes_away {p : Param} (hp : p∈feasible)
    (sample : IIDSample P (observationLaw p)) (ε : ℝ) (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap sample nigLog p) {q | q∈feasible ∧ ε≤dist q p} δ := by
  letI := observationLaw_probability hp
  obtain ⟨V,hV,hpV,hsub⟩ := truth_trace_neighborhood hp ε hε
  let A := Vᶜ
  have hA : IsCompact A := hV.isClosed_compl.isCompact
  have hne (z : A) : (z : TraceSpace) ≠ traceEmbed p := by
    intro h
    exact z.prop (h.symm ▸ hpV)
  have h (z : A) := (nig_blockWald hp).separates _ (hne z)
  choose U g ho hz hm hi hb hg using h
  obtain ⟨F,hF⟩ := hA.elim_finite_subcover U ho (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P:=P) F (fun i ↦ feasible ∩ traceEmbed ⁻¹' U i)
    (fun i _ ↦ excludes_of_block_envelope_block_truth sample (by decide : 0<4)
      ((nig_blockWald hp).measurable p hp) (nig_blockWald hp).integrable_truth
      (hm i) (hi i) (hb i) (hg i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro q hq
  have hqA : traceEmbed q∈A := by
    intro h
    exact (not_lt_of_ge hq.2) (hsub ⟨hq.1,h⟩)
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hqA)
  obtain ⟨hif,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hif,hq.1,hiU⟩⟩

end Asymptotics.NIGDistinctEscape
