module

public import Asymptotics.Families.GB2PowerConfine
public import Asymptotics.Families.TrGammaSmallPower
import all Asymptotics.Families.BurrSeamConfine
public import Asymptotics.Special.Binet
import all Asymptotics.Special.Binet
import all UnivariateML.Family.GBTGB2
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GB2
noncomputable section

theorem binet_remainder_nonneg {x : ℝ} (hx : 0<x) : 0≤Binet.remainder x := by
  have h := Azurite.DLMF.dlmf_5_9_10_2_real hx
  unfold Binet.remainder
  rw [h]
  have hh : 0≤Azurite.DLMF.binetJR x := by
    unfold Azurite.DLMF.binetJR
    apply integral_nonneg_of_ae
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with t ht
    exact mul_nonneg (exp_pos _).le (TrGamma.binet_kernel_nonneg ht)
  unfold Azurite.DLMF.binetJR Azurite.DLMF.binetPhi at hh
  linarith

theorem binet_remainder_antitone {x y : ℝ} (hx : 0<x) (hxy : x≤y) :
    Binet.remainder y≤Binet.remainder x := by
  have hy := hx.trans_le hxy
  have hx' := Azurite.DLMF.dlmf_5_9_10_2_real hx
  have hy' := Azurite.DLMF.dlmf_5_9_10_2_real hy
  have hh : Azurite.DLMF.binetJR y≤Azurite.DLMF.binetJR x := by
    unfold Azurite.DLMF.binetJR
    apply setIntegral_mono_on (Azurite.DLMF.integrableOn_binetJR hy)
      (Azurite.DLMF.integrableOn_binetJR hx) measurableSet_Ioi
    intro t ht
    exact mul_le_mul_of_nonneg_right (exp_le_exp.mpr (by
      nlinarith only [mul_le_mul_of_nonneg_right hxy (le_of_lt ht)]))
      (TrGamma.binet_kernel_nonneg ht)
  unfold Binet.remainder
  rw [hx',hy']
  unfold Azurite.DLMF.binetJR Azurite.DLMF.binetPhi at hh
  linarith

def mode (v a p q : ℝ) : ℝ := v+log (p/q)/a
def precision (a p q : ℝ) : ℝ := a^2*p*q/(p+q)

/-- The peak is at most the Gaussian peak of the same modal curvature.
The inequality holds even when the two beta shapes move in different
directions. -/
theorem peak_le_curvature {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q)
    (v : ℝ) : GB2LogLaw.logDensity v a p q (mode v a p q)≤
      log (precision a p q)/2-log (2*Real.pi)/2 := by
  have hsum := add_pos hp hq
  have he : a*(mode v a p q-v)=log (p/q) := by unfold mode; field_simp; ring
  have hsig : sigmoid (a*(mode v a p q-v))=p/(p+q) := by
    rw [he,sigmoid_def,← log_inv,exp_log (inv_pos.mpr (div_pos hp hq))]
    field_simp
  change log a-UnivariateML.Beta.logBeta (p,q)+
    p*log (sigmoid (a*(mode v a p q-v)))+
    q*log (1-sigmoid (a*(mode v a p q-v)))≤_
  rw [hsig,show 1-p/(p+q)=q/(p+q) by field_simp; ring,
    log_div hp.ne' hsum.ne',log_div hq.ne' hsum.ne']
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer precision
  rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
    (Gamma_pos_of_pos hsum).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne',
    log_div (by positivity) hsum.ne',
    log_mul (by positivity : a^2*p≠0) hq.ne',log_mul (by positivity : a^2≠0) hp.ne',
    log_pow]
  have h1 := binet_remainder_antitone hp (le_add_of_nonneg_right hq.le)
  have h2 := binet_remainder_nonneg hq
  unfold Binet.remainder at h1 h2
  nlinarith only [h1,h2]

theorem precision_pos {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) :
    0<precision a p q := by unfold precision; positivity

theorem scalar_deriv_shift {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q)
    (v z : ℝ) :
    HasDerivAt (fun z ↦ GB2LogLaw.logDensity v a p q (mode v a p q+z))
      (-a*p*q*(exp (a*z)-1)/(q+p*exp (a*z))) z := by
  have he : a*(mode v a p q+z-v)=log (p/q)+a*z := by
    unfold mode; field_simp [ha.ne']; ring
  have h := (UnivariateML.GBTGB2.logDensity_deriv v a p q (mode v a p q+z)).comp z
    ((hasDerivAt_id z).const_add (mode v a p q))
  convert h using 1
  · rfl
  · rw [mul_one,he,sigmoid_def,neg_add,exp_add,← log_inv,exp_log (inv_pos.mpr (div_pos hp hq)),exp_neg]
    have hE := exp_pos (a*z)
    field_simp [ha.ne',hp.ne',hq.ne',hE.ne',show q+p*exp (a*z)≠0 by positivity]
    ring

/-- Uniform lower loss in any bounded interval around the mode for small
power, independent of the ratio of the two beta shapes. -/
theorem modal_quadratic_upper {a p q R : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q)
    (v : ℝ) {z : ℝ} (hz : |z|≤R) :
    GB2LogLaw.logDensity v a p q (mode v a p q+z)≤
      GB2LogLaw.logDensity v a p q (mode v a p q)-
        precision a p q*exp (-a*R)*z^2/2 := by
  let L := precision a p q*exp (-a*R)
  have hL : 0<L := mul_pos (precision_pos ha hp hq) (exp_pos _)
  have hs := add_pos hp hq
  have hr : 0≤R := (abs_nonneg z).trans hz
  have hright (t : ℝ) (ht : 0≤t) (htR : t≤R) :
      L*t≤a*p*q*(exp (a*t)-1)/(q+p*exp (a*t)) := by
    have hE : 1≤exp (a*t) := one_le_exp_iff.mpr (mul_nonneg ha.le ht)
    have hD : 0<q+p*exp (a*t) := by positivity
    have hD' : q+p*exp (a*t)≤(p+q)*exp (a*t) := by
      nlinarith only [mul_le_mul_of_nonneg_left hE hq.le]
    have hpos : 0≤exp (a*t)-1 := sub_nonneg.mpr hE
    have h1 : a*t≤exp (a*t)-1 := by linarith [add_one_le_exp (a*t)]
    have h2 : exp (-a*R)*exp (a*t)≤1 := by
      rw [← exp_add,← exp_zero]
      exact exp_le_exp.mpr (by nlinarith only [mul_le_mul_of_nonneg_left htR ha.le])
    apply (le_div_iff₀ hD).mpr
    calc
      L*t*(q+p*exp (a*t))≤L*t*((p+q)*exp (a*t)) :=
        mul_le_mul_of_nonneg_left hD' (mul_nonneg hL.le ht)
      _ = (a*p*q)*(a*t)*(exp (-a*R)*exp (a*t)) := by
        unfold L precision
        field_simp [hs.ne']
      _ ≤ (a*p*q)*(a*t)*1 := mul_le_mul_of_nonneg_left h2 (by positivity)
      _ ≤ _ := by rw [mul_one]; exact mul_le_mul_of_nonneg_left h1 (by positivity)
  have hleft (t : ℝ) (ht : t≤0) (htR : -R≤t) :
      L*(-t)≤(-a*p*q*(exp (a*t)-1))/(q+p*exp (a*t)) := by
    have hE : exp (a*t)≤1 := exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos ha.le ht)
    have hD : 0<q+p*exp (a*t) := by positivity
    have hD' : q+p*exp (a*t)≤p+q := by
      nlinarith only [mul_le_mul_of_nonneg_left hE hp.le]
    have h1 : (-a*t)*exp (a*t)≤1-exp (a*t) := by
      have h := add_one_le_exp (-a*t)
      rw [show -a*t=-(a*t) by ring,exp_neg] at h
      have hh := mul_le_mul_of_nonneg_right h (exp_pos (a*t)).le
      rw [inv_mul_cancel₀ (exp_pos (a*t)).ne'] at hh
      nlinarith
    have h2 : exp (-a*R)≤exp (a*t) := exp_le_exp.mpr (by
      nlinarith only [mul_le_mul_of_nonneg_left htR ha.le])
    apply (le_div_iff₀ hD).mpr
    calc
      L*(-t)*(q+p*exp (a*t))≤L*(-t)*(p+q) :=
        mul_le_mul_of_nonneg_left hD' (mul_nonneg hL.le (neg_nonneg.mpr ht))
      _ = (a*p*q)*(-a*t)*exp (-a*R) := by
        unfold L precision
        field_simp [hs.ne']
      _ ≤ (a*p*q)*(-a*t)*exp (a*t) :=
        mul_le_mul_of_nonneg_left h2 (mul_nonneg (by positivity) (mul_nonneg_of_nonpos_of_nonpos (neg_nonpos.mpr ha.le) ht))
      _ = (a*p*q)*((-a*t)*exp (a*t)) := by ring
      _ ≤ (a*p*q)*(1-exp (a*t)) := mul_le_mul_of_nonneg_left h1 (by positivity)
      _ = _ := by ring
  let g (t : ℝ) := GB2LogLaw.logDensity v a p q (mode v a p q+t)+L*t^2/2
  have hder (t : ℝ) : HasDerivAt g
      (-a*p*q*(exp (a*t)-1)/(q+p*exp (a*t))+L*t) t := by
    have h := (scalar_deriv_shift ha hp hq v t).add (((hasDerivAt_id t).pow 2).const_mul L |>.div_const 2)
    convert h using 1
    · funext x; unfold g; simp
    · simp [id_eq]; ring
  have hmono : MonotoneOn g (Icc (-R) 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun t _ ↦ (hder t).continuousAt.continuousWithinAt)
      (fun t _ ↦ (hder t).differentiableAt.differentiableWithinAt)
    intro t ht
    rw [(hder t).deriv]
    have hm : t∈Icc (-R) (0:ℝ) := interior_subset ht
    linarith only [hleft t hm.2 hm.1]
  have hanti : AntitoneOn g (Icc 0 R) := by
    apply antitoneOn_of_deriv_nonpos (convex_Icc _ _)
      (fun t _ ↦ (hder t).continuousAt.continuousWithinAt)
      (fun t _ ↦ (hder t).differentiableAt.differentiableWithinAt)
    intro t ht
    rw [(hder t).deriv,neg_mul,neg_mul,neg_mul,neg_div]
    have hm : t∈Icc (0:ℝ) R := interior_subset ht
    linarith only [hright t hm.1 hm.2]
  have hg : g z≤g 0 := by
    rcases le_total z 0 with h|h
    · exact hmono ⟨(abs_le.mp hz).1,h⟩ ⟨by linarith,le_rfl⟩ h
    · exact hanti ⟨le_rfl,hr⟩ ⟨h,(abs_le.mp hz).2⟩ h
  unfold g at hg
  simp only [add_zero,zero_pow (by norm_num : 2≠0),mul_zero,zero_div] at hg
  change GB2LogLaw.logDensity v a p q (mode v a p q+z)≤
    GB2LogLaw.logDensity v a p q (mode v a p q)-L*z^2/2
  linarith


def meanY (p : Parameter) : ℝ := ∫ y : ℝ,y ∂law p
def varY (p : Parameter) : ℝ := ∫ y,(y-meanY p)^2 ∂law p

theorem power_integrable {p : Parameter} (hp : p∈domain) (j : ℕ) :
    Integrable (fun y : ℝ ↦ y^j) (law p) :=
  integrable_pow_of_mem_interior_integrableExpSet
    (GB2LogLaw.expSet_interior _ hp.1 hp.2.1 hp.2.2.1) j

theorem centered_square_integrable {p : Parameter} (hp : p∈domain) :
    Integrable (fun y ↦ (y-meanY p)^2) (law p) := by
  let := law_isProbabilityMeasure hp
  have h := ((power_integrable hp 2).sub ((power_integrable hp 1).const_mul
    (2*meanY p))).add (integrable_const ((meanY p)^2))
  refine h.congr (ae_of_all _ fun y ↦ ?_)
  change y^2-2*meanY p*y^1+(meanY p)^2=(y-meanY p)^2
  ring

theorem varY_pos {p : Parameter} (hp : p∈domain) : 0<varY p := by
  let := law_isProbabilityMeasure hp
  have hLp : MemLp (fun y : ℝ ↦ y) 2 (law p) :=
    memLp_of_mem_interior_integrableExpSet (GB2LogLaw.expSet_interior _ hp.1 hp.2.1 hp.2.2.1) 2
  have hv : Var[(fun y : ℝ ↦ y); law p]=varY p := by rw [variance_eq_integral hLp.aemeasurable]; rfl
  rw [← hv]
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hz
  have hae := ae_eq_integral_of_variance_eq_zero hLp hz
  have he := Measure.eq_of_ae_eq ((GB2LogLaw.law_volume_ac _ _ _ _).ae_eq hae) continuous_id continuous_const
  have h0 := congrFun he (0:ℝ)
  have h1 := congrFun he (1:ℝ)
  linarith

theorem varY_eq {p : Parameter} (hp : p∈domain) :
    varY p=(∫ y : ℝ,y^2 ∂law p)-(meanY p)^2 := by
  let := law_isProbabilityMeasure hp
  unfold varY
  simp_rw [show ∀ y : ℝ,(y-meanY p)^2=y^2-2*meanY p*y+meanY p^2 by intro y; ring]
  have h1 : Integrable (fun y : ℝ ↦ y) (law p) := by simpa using power_integrable hp 1
  rw [integral_add (f:=fun y : ℝ ↦ y^2-2*meanY p*y)
      ((power_integrable hp 2).sub (h1.const_mul (2*meanY p))) (integrable_const ((meanY p)^2)),
    integral_sub (power_integrable hp 2) (h1.const_mul (2*meanY p))]
  simp only [integral_const,probReal_univ,one_smul]
  rw [show (∫ y : ℝ, 2*meanY p*y ∂law p)=2*meanY p*(∫ y : ℝ,y ∂law p) from integral_const_mul _ _]
  change _-2*meanY p*meanY p+meanY p^2=_
  ring

def normalPar (p : Parameter) : GenGamma.Parameter :=
  !₂[meanY p,sqrt (varY p),0]
def normalValue (v : ℝ) : ℝ := TrGamma.normalValue v
def normalLog (p : Parameter) (y : ℝ) := GenGamma.logDensity y (normalPar p)

theorem normalPar_mem {p : Parameter} (hp : p∈domain) : normalPar p∈GenGamma.domain :=
  sqrt_pos.mpr (varY_pos hp)

theorem normalLog_eq {p : Parameter} (hp : p∈domain) (y : ℝ) :
    normalLog p y=-log (varY p)/2-log (2*Real.pi)/2-(y-meanY p)^2/(2*varY p) := by
  change UnivariateML.GenGammaTwoPoint.logDensity (meanY p) (sqrt (varY p)) 0 y=_
  rw [UnivariateML.GenGammaTwoPoint.logDensity,ite_eq_left rfl,
    log_sqrt (varY_pos hp).le,div_pow,sq_sqrt (varY_pos hp).le]
  ring

theorem normalLog_integrable {p : Parameter} (hp : p∈domain) : Integrable (normalLog p) (law p) := by
  let := law_isProbabilityMeasure hp
  change Integrable (fun y ↦ normalLog p y) (law p)
  simp_rw [normalLog_eq hp]
  exact (integrable_const _).sub ((centered_square_integrable hp).div_const _)

theorem integral_normalLog {p : Parameter} (hp : p∈domain) :
    (∫ y,normalLog p y ∂law p)=normalValue (varY p) := by
  let := law_isProbabilityMeasure hp
  simp_rw [normalLog_eq hp]
  rw [integral_sub (integrable_const _) ((centered_square_integrable hp).div_const _)]
  simp only [integral_const,probReal_univ,one_smul,integral_div]
  change _-varY p/(2*varY p)=_
  unfold normalValue TrGamma.normalValue
  field_simp [(varY_pos hp).ne']
  ring

theorem normalLog_distinct {p : Parameter} (hp : p∈domain) :
    ∃ y,normalLog p y≠logDensity y p := by
  by_contra! h
  have he : normalLog p=(fun y ↦ logDensity y p) := funext h
  let y := meanY p+(p 0*p 2+1)*varY p
  have hd : HasDerivAt (normalLog p) (-(p 0*p 2+1)) y := by
    rw [show normalLog p=(fun y ↦ -log (varY p)/2-log (2*Real.pi)/2-(y-meanY p)^2/(2*varY p)) from funext (normalLog_eq hp)]
    have h' := ((((hasDerivAt_id y).sub_const (meanY p)).pow 2).div_const (2*varY p)).const_sub
      (-log (varY p)/2-log (2*Real.pi)/2)
    convert h' using 1
    · rfl
    · simp [id_eq]; unfold y; field_simp [(varY_pos hp).ne']; ring
  rw [he] at hd
  have hgb := UnivariateML.GBTGB2.logDensity_deriv (log (p 3)) (p 0) (p 1) (p 2) y
  have hh := hd.unique hgb
  have hpos := mul_pos hp.1 (add_pos hp.2.1 hp.2.2.1)
  have hsig := sigmoid_le_one (p 0*(y-log (p 3)))
  have hbound := mul_le_mul_of_nonneg_left hsig hpos.le
  nlinarith only [hh,hbound]

/-- The optimally fitted normal in log observations has strictly smaller
population log likelihood than any strictly interior GB2 law. -/
theorem normalValue_lt_truth {p : Parameter} (hp : p∈domain) :
    normalValue (varY p)<∫ y,logDensity y p ∂law p := by
  let := law_isProbabilityMeasure hp
  let L := normalLog p
  let d := fun y ↦ L y-logDensity y p
  let r := fun y ↦ exp (d y)
  have hd : Continuous d := (by
    change Continuous (fun y ↦ normalLog p y)
    simp_rw [normalLog_eq hp]
    fun_prop : Continuous L).sub (GB2LogLaw.continuous_logDensity _ _ _ _)
  have hr : Continuous r := continuous_exp.comp hd
  have hnorm : (∫⁻ y,ENNReal.ofReal (exp (L y)))=1 := by
    have h := (GenGamma.law_isProbabilityMeasure (normalPar_mem hp)).measure_univ
    rw [GenGamma.law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
    exact h
  have hlin : (∫⁻ y,ENNReal.ofReal (r y) ∂law p)=1 := by
    unfold law GB2LogLaw.law
    rw [lintegral_withDensity_eq_lintegral_mul _ (GB2LogLaw.measurable_logDensity _ _ _ _).exp.ennreal_ofReal
      hr.measurable.ennreal_ofReal,← hnorm]
    apply lintegral_congr
    intro y
    rw [Pi.mul_apply,← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
    congr 2
    unfold d L logDensity
    ring
  have hri : Integrable r (law p) := (lintegral_ofReal_ne_top_iff_integrable
    hr.aestronglyMeasurable (ae_of_all _ fun y ↦ (exp_pos _).le)).mp (hlin ▸ ENNReal.one_ne_top)
  have hrmean : (∫ y,r y ∂law p)=1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
      hr.aestronglyMeasurable,hlin,ENNReal.toReal_one]
  have hdi : Integrable d (law p) := (normalLog_integrable hp).sub (integrable_logDensity hp hp)
  let F := fun y ↦ r y-1-d y
  have hF : Continuous F := (hr.sub continuous_const).sub hd
  have hFi : Integrable F (law p) := (hri.sub (integrable_const _)).sub hdi
  have hFnon (y : ℝ) : 0≤F y := by
    change 0≤exp (d y)-1-d y
    linarith [add_one_le_exp (d y)]
  obtain ⟨y,hy⟩ := normalLog_distinct hp
  have hdne : d y≠0 := sub_ne_zero.mpr hy
  have hpos : 0<F y := by
    change 0<exp (d y)-1-d y
    linarith [add_one_lt_exp hdne]
  have ho : IsOpen (F ⁻¹' Ioi 0) := isOpen_Ioi.preimage hF
  obtain ⟨e,he,heb⟩ := Metric.isOpen_iff.mp ho y hpos
  have hsub : Metric.ball y e⊆Function.support F := by
    intro z hz
    exact (show 0<F z from heb hz).ne'
  have hmass : 0<law p (Metric.ball y e) := by
    apply bot_lt_iff_ne_bot.mpr
    intro hz
    exact (Metric.isOpen_ball.measure_pos (μ:=(volume:Measure ℝ))
      ⟨y,Metric.mem_ball_self he⟩).ne' (GB2LogLaw.law_volume_ac _ _ _ _ hz)
  have hI := (integral_pos_iff_support_of_nonneg hFnon hFi).mpr (hmass.trans_le (measure_mono hsub))
  change 0<∫ y,r y-1-d y ∂law p at hI
  rw [integral_sub (f:=fun y ↦ r y-1) (hri.sub (integrable_const (1:ℝ))) hdi,
    integral_sub hri (integrable_const _),hrmean,integral_const] at hI
  simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul] at hI
  unfold d L at hI
  rw [integral_sub (normalLog_integrable hp) (integrable_logDensity hp hp),integral_normalLog hp] at hI
  linarith


def clip (R y : ℝ) : ℝ := max (-R) (min R y)

theorem clip_continuous (R : ℝ) : Continuous (clip R) := by unfold clip; fun_prop

theorem clip_bound {R : ℝ} (hR : 0≤R) (y : ℝ) : |clip R y|≤R := by
  apply abs_le.mpr
  exact ⟨le_max_left _ _,max_le (by linarith) (min_le_left _ _)⟩

theorem clip_eq {R y : ℝ} (hy : |y|≤R) : clip R y=y := by
  unfold clip
  rw [min_eq_right (abs_le.mp hy).2,max_eq_right (abs_le.mp hy).1]

theorem clip_abs_le {R : ℝ} (hR : 0≤R) (y : ℝ) : |clip R y|≤|y| := by
  by_cases hy : |y|≤R
  · rw [clip_eq hy]
  · exact (clip_bound hR y).trans (le_of_not_ge hy)

theorem clip_monotone (R : ℝ) : Monotone (clip R) := by
  intro x y hxy
  unfold clip
  gcongr

theorem clip_diff_le (R x y : ℝ) : |clip R x-clip R y|≤|x-y| := by
  unfold clip
  have h := abs_max_sub_max_le_max (-R) (min R x) (-R) (min R y)
  have h' := abs_min_sub_min_le_max R x R y
  simpa only [sub_self,abs_zero,zero_le,abs_nonneg,zero_max] using h.trans (by simpa using h')

/-- A global envelope with clipped observations and modal center.
The actual mode is not required to be in the observation window. -/
theorem clipped_log_upper {a p q R : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (hR : 0≤R)
    (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y≤
      log (precision a p q)/2-log (2*Real.pi)/2-
        precision a p q*exp (-a*(2*R))*(clip R y-clip R (mode v a p q))^2/2 := by
  let f := GB2LogLaw.logDensity v a p q
  let m := mode v a p q
  let z := clip R y-clip R m
  have hconc : ConcaveOn ℝ univ f :=
    UnivariateML.GBTGB2.logDensity_concave _ ha hp hq
  have hmode : ∀ y, f y≤f m := UnivariateML.GBTGB2.mode_max _ ha hp hq
  have hz : |z|≤2*R := by
    unfold z
    calc
      _ ≤ |clip R y|+|clip R m| := by
        simpa only [sub_eq_add_neg,abs_neg] using abs_add_le (clip R y) (-clip R m)
      _ ≤ _ := by linarith [clip_bound hR y,clip_bound hR m]
  have hf : f y≤f (m+z) := by
    by_cases he : y=m
    · simp [z,he]
    let t := z/(y-m)
    have ht : 0≤t ∧ t≤1 := by
      have hd := clip_diff_le R y m
      rcases lt_or_gt_of_ne he with hy|hy
      · have hz' : z≤0 := sub_nonpos.mpr ((clip_monotone R) hy.le)
        refine ⟨div_nonneg_of_nonpos hz' (sub_nonpos.mpr hy.le),?_⟩
        apply (div_le_iff_of_neg (sub_neg.mpr hy)).mpr
        rw [one_mul]
        change |z|≤|y-m| at hd
        rw [abs_of_nonpos hz',abs_of_neg (sub_neg.mpr hy)] at hd
        linarith
      · have hz' : 0≤z := sub_nonneg.mpr ((clip_monotone R) hy.le)
        refine ⟨div_nonneg hz' (sub_nonneg.mpr hy.le),?_⟩
        apply (div_le_iff₀ (sub_pos.mpr hy)).mpr
        rw [one_mul]
        change |z|≤|y-m| at hd
        rw [abs_of_nonneg hz',abs_of_pos (sub_pos.mpr hy)] at hd
        exact hd
    have h := hconc.2 (mem_univ m) (mem_univ y) (sub_nonneg.mpr ht.2) ht.1
      (show 1-t+t=1 by ring)
    have heq : (1-t)*m+t*y=m+z := by unfold t; field_simp [sub_ne_zero.mpr he]; ring
    change (1-t)*f m+t*f y≤f ((1-t)*m+t*y) at h
    rw [heq] at h
    nlinarith only [h,mul_le_mul_of_nonneg_left (hmode y) (sub_nonneg.mpr ht.2)]
  have hquad := modal_quadratic_upper ha hp hq v hz
  have hpeak := peak_le_curvature ha hp hq v
  exact hf.trans (hquad.trans (sub_le_sub_right hpeak _))

theorem clip_power_integrable {p : Parameter} (hp : p∈domain) {R : ℝ} (hR : 0≤R) (j : ℕ) :
    Integrable (fun y ↦ (clip R y)^j) (law p) := by
  apply (power_integrable hp j).abs.mono'
    ((clip_continuous R).pow j).aestronglyMeasurable
  exact ae_of_all _ fun y ↦ by
    change |(clip R y)^j|≤|y^j|
    rw [abs_pow,abs_pow]
    exact pow_le_pow_left₀ (abs_nonneg _) (clip_abs_le hR y) _

theorem clip_power_limit {p : Parameter} (hp : p∈domain) (j : ℕ) :
    Tendsto (fun n : ℕ ↦ ∫ y,(clip n y)^j ∂law p) atTop (𝓝 (∫ y : ℝ,y^j ∂law p)) := by
  apply tendsto_integral_of_dominated_convergence (fun y : ℝ ↦ |y^j|)
  · intro n
    exact ((clip_continuous n).pow j).aestronglyMeasurable
  · exact (power_integrable hp j).abs
  · intro n
    exact ae_of_all _ fun y ↦ by
      simp only [Real.norm_eq_abs,abs_pow]
      exact pow_le_pow_left₀ (abs_nonneg _) (clip_abs_le (Nat.cast_nonneg n) y) _
  · exact ae_of_all _ fun y ↦ by
      apply tendsto_const_nhds.congr'
      obtain ⟨N,hN⟩ := exists_nat_ge |y|
      filter_upwards [eventually_ge_atTop N] with n hn
      rw [clip_eq (hN.trans (by exact_mod_cast hn))]

def clipVariance (p : Parameter) (R : ℝ) :=
  (∫ y,(clip R y)^2 ∂law p)-(∫ y,clip R y ∂law p)^2

theorem clipVariance_limit {p : Parameter} (hp : p∈domain) :
    Tendsto (fun n : ℕ ↦ clipVariance p n) atTop (𝓝 (varY p)) := by
  rw [varY_eq hp]
  have h1 : Tendsto (fun n : ℕ ↦ ∫ y,clip n y ∂law p) atTop (𝓝 (meanY p)) := by
    simpa [meanY] using clip_power_limit hp 1
  exact (clip_power_limit hp 2).sub (h1.pow 2)


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def empClipMean (s : IIDSample P ν) (R : ℝ) (n : ℕ) (w : Ω) :=
  empiricalMean s (clip R) n w

def empClipVariance (s : IIDSample P ν) (R : ℝ) (n : ℕ) (w : Ω) :=
  empiricalMean s (fun y ↦ (clip R y)^2) n w-(empClipMean s R n w)^2

theorem mean_clipped_square (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω)
    (R b : ℝ) :
    empiricalMean s (fun y ↦ (clip R y-b)^2) n w=
      empClipVariance s R n w+(empClipMean s R n w-b)^2 := by
  have hn' : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  simp_rw [show ∀ y : ℝ,(clip R y-b)^2=(clip R y)^2-2*b*clip R y+b^2 by intro y; ring]
  unfold empClipVariance empClipMean empiricalMean
  simp only [smul_eq_mul,Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  field_simp
  ring

theorem empClipVariance_event [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (s : IIDSample P (law p)) {R v : ℝ} (hR : 0≤R) (hv : v<clipVariance p R) :
    ∃ G : ℕ→Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ v≤empClipVariance s R n w := by
  let G (n : ℕ) := {w | 0<n ∧ v≤empClipVariance s R n w}
  refine ⟨G,?_,fun n w hw ↦ hw⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0<n
    · have h1 : AEMeasurable (empClipMean s R n) P := by
        unfold empClipMean empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (clip_continuous R).measurable.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      have h2 : AEMeasurable (empiricalMean s (fun y ↦ (clip R y)^2) n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          ((clip_continuous R).pow 2).measurable.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      simpa [G,hn,empClipVariance] using nullMeasurableSet_le (aemeasurable_const (b:=v)) (h2.sub (h1.pow_const 2))
    · simp [G,hn]
  · have h1 : Integrable (clip R) (law p) := by simpa using clip_power_integrable hp hR 1
    filter_upwards [s.empiricalMean_tendsto_ae (clip_continuous R).measurable h1,
      s.empiricalMean_tendsto_ae ((clip_continuous R).pow 2).measurable (clip_power_integrable hp hR 2)] with w h1 h2
    have ht : Tendsto (fun n ↦ empClipVariance s R n w) atTop (𝓝 (clipVariance p R)) :=
      h2.sub (h1.pow 2)
    filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually_const_lt hv] with n hn hv'
    exact ⟨hn,hv'.le⟩

theorem mean_logDensity_le_profile [IsProbabilityMeasure P] [IsProbabilityMeasure ν] (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω)
    {q : Parameter} (hq : q∈domain) {R v : ℝ} (hR : 0≤R) (hv : 0<v)
    (hV : v≤exp (-q 0*(2*R))*empClipVariance s R n w) :
    empiricalMean s (fun y ↦ logDensity y q) n w≤
      log (precision (q 0) (q 1) (q 2))/2-log (2*Real.pi)/2-precision (q 0) (q 1) (q 2)*v/2 := by
  let a := q 0
  let p := q 1
  let r := q 2
  let b := clip R (mode (log (q 3)) a p r)
  let prec := precision a p r
  have hprec : 0<prec := precision_pos hq.1 hq.2.1 hq.2.2.1
  have hE (y : ℝ) : logDensity y q≤log prec/2-log (2*Real.pi)/2-
      (prec*exp (-a*(2*R))/2)*(clip R y-b)^2 := by
    have h := clipped_log_upper hq.1 hq.2.1 hq.2.2.1 hR (log (q 3)) y
    change GB2LogLaw.logDensity (log (q 3)) a p r y≤_
    convert h using 1 <;> dsimp [prec,b,a,p,r] <;> ring
  have h := BurrSeamConfine.mean_le s (n:=n) (w:=w) hE
  rw [BurrSeamConfine.mean_affine s hn,mean_clipped_square s hn] at h
  have he : 0≤prec*exp (-a*(2*R))/2 := by positivity
  have hbound : empiricalMean s (fun y ↦ logDensity y q) n w≤
      log prec/2-log (2*Real.pi)/2-prec*v/2 := by
    have hh := mul_le_mul_of_nonneg_left hV hprec.le
    have h' := mul_nonneg he (sq_nonneg (empClipMean s R n w-b))
    change v≤exp (-a*(2*R))*empClipVariance s R n w at hV
    nlinarith only [h,hh,h']
  exact hbound

theorem mean_logDensity_le_normalValue [IsProbabilityMeasure P] [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω) {q : Parameter} (hq : q∈domain)
    {R v : ℝ} (hR : 0≤R) (hv : 0<v)
    (hV : v≤exp (-q 0*(2*R))*empClipVariance s R n w) :
    empiricalMean s (fun y ↦ logDensity y q) n w≤normalValue v := by
  have hbound := mean_logDensity_le_profile s hn w hq hR hv hV
  have hprec := precision_pos hq.1 hq.2.1 hq.2.2.1
  have hprof := log_le_sub_one_of_pos (mul_pos hprec hv)
  rw [log_mul hprec.ne' hv.ne'] at hprof
  unfold normalValue TrGamma.normalValue
  linarith

/-- Uniform exclusion of the entire small-power collar. The clipped
variance envelope is independent of both beta shapes and of the mode. -/
theorem excludes_small_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (s : IIDSample P (law p)) :
    ∃ ε>0,∃ δ>0,Excludes P (meanGap s logDensity p) {q∈domain | q 0≤ε} δ := by
  let := law_isProbabilityMeasure hp
  let V := varY p
  have hV : 0<V := varY_pos hp
  let l := ∫ y,logDensity y p ∂law p
  let d := l-normalValue V
  have hd : 0<d := sub_pos.mpr (normalValue_lt_truth hp)
  let v₀ := V*exp (-d)
  have hv₀ : 0<v₀ := mul_pos hV (exp_pos _)
  have hv₀V : v₀<V := by
    dsimp [v₀]
    exact mul_lt_of_lt_one_right hV (exp_lt_one_iff.mpr (neg_neg_of_pos hd))
  let v₁ := (v₀+V)/2
  have hv₁ : 0<v₁ := by dsimp [v₁]; positivity
  have hv₁V : v₁<V := by dsimp [v₁]; linarith
  have hv₀₁ : v₀<v₁ := by dsimp [v₁]; linarith
  have hgap : normalValue v₀<l := by
    have he : normalValue v₀=normalValue V+d/2 := by
      unfold normalValue TrGamma.normalValue v₀
      rw [log_mul hV.ne' (exp_ne_zero _),log_exp]
      ring
    rw [he]
    unfold d
    linarith
  obtain ⟨N,hN⟩ := eventually_atTop.mp ((clipVariance_limit hp).eventually_const_lt hv₁V)
  let R : ℝ := (max 1 N:ℕ)
  have hR : 0<R := by
    unfold R
    exact_mod_cast (zero_lt_one.trans_le (le_max_left 1 N))
  have hVR : v₁<clipVariance p R := hN _ (le_max_right _ _)
  obtain ⟨G,hG,hg⟩ := empClipVariance_event hp s hR.le hVR
  let ε := log (v₁/v₀)/(2*R)
  have hε : 0<ε := div_pos (log_pos ((lt_div_iff₀ hv₀).mpr (by simpa using hv₀₁))) (by positivity)
  refine ⟨ε,hε,?_⟩
  apply excludes_of_mean_bound s (t:=fun y ↦ logDensity y p) (g:=fun _ ↦ normalValue v₀)
    (GB2LogLaw.measurable_logDensity _ _ _ _) (integrable_logDensity hp hp)
    measurable_const (integrable_const _) (by simpa using hgap) G hG
  intro n w hw q hq
  obtain ⟨hn,hVn⟩ := hg n w hw
  have he : exp (-q 0*(2*R))≥v₀/v₁ := by
    have h := mul_le_mul_of_nonneg_right hq.2 (show 0≤2*R by positivity)
    have hE : ε*(2*R)=log (v₁/v₀) := by unfold ε; field_simp
    rw [hE] at h
    -- The exponential is decreasing after the sign change.
    calc
      v₀/v₁ = exp (-(log (v₁/v₀))) := by rw [exp_neg,exp_log (div_pos hv₁ hv₀),inv_div]
      _ ≤ _ := exp_le_exp.mpr (by linarith)
  have hv : v₀≤exp (-q 0*(2*R))*empClipVariance s R n w := by
    calc
      v₀ = (v₀/v₁)*v₁ := by field_simp
      _ ≤ _ := mul_le_mul he hVn hv₁.le (exp_pos _).le
  have h := mean_logDensity_le_normalValue s hn w hq.1 hR.le hv₀ hv
  have hc : empiricalMean s (fun _ ↦ normalValue v₀) n w=normalValue v₀ := by
    simpa using BurrSeamConfine.mean_affine s (w:=w) hn (normalValue v₀) 0 (fun _ ↦ 0)
  rw [hc]
  unfold meanGap
  linarith


/-- On a bounded-power collar away from zero, the smaller beta shape is
uniformly bounded on competitive superlevels. This removes the
simultaneous two-shapes-to-infinity escape. -/
theorem min_shape_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (s : IIDSample P (law p)) {a₀ A : ℝ} (ha : 0<a₀) (hA : 0<A) (c : ℝ) :
    ∃ M>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,w∈G n → 0<n ∧ ∀ q∈domain,
        a₀≤q 0 → q 0≤A → c≤empiricalMean s (fun y ↦ logDensity y q) n w →
        min (q 1) (q 2)≤M := by
  let := law_isProbabilityMeasure hp
  let v₀ := varY p/2
  have hv₀ : 0<v₀ := half_pos (varY_pos hp)
  have hv : v₀<varY p := by unfold v₀; linarith [varY_pos hp]
  obtain ⟨N,hN⟩ := eventually_atTop.mp ((clipVariance_limit hp).eventually_const_lt hv)
  let R : ℝ := (max 1 N:ℕ)
  have hR : 0<R := by unfold R; exact_mod_cast (zero_lt_one.trans_le (le_max_left 1 N))
  have hVR : v₀<clipVariance p R := hN _ (le_max_right _ _)
  obtain ⟨G,hG,hg⟩ := empClipVariance_event hp s hR.le hVR
  let v := exp (-A*(2*R))*v₀
  have hv' : 0<v := mul_pos (exp_pos _) hv₀
  have hlog : Tendsto (fun x : ℝ ↦ log x/x) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  obtain ⟨B₀,hB₀⟩ := eventually_atTop.mp (hlog.eventually (Iio_mem_nhds (half_pos hv')))
  let B := max 1 (max B₀ (4*(|c|+|log (2*Real.pi)|+1)/v))
  have hB : 0<B := zero_lt_one.trans_le (le_max_left _ _)
  let M := 2*B/a₀^2
  have hM : 0<M := by unfold M; positivity
  refine ⟨M,hM,G,hG,?_⟩
  intro n w hw
  obtain ⟨hn,hVn⟩ := hg n w hw
  refine ⟨hn,fun q hq hqa hqA hc ↦ ?_⟩
  have hExp : exp (-A*(2*R))≤exp (-q 0*(2*R)) := exp_le_exp.mpr (by
    nlinarith only [mul_le_mul_of_nonneg_right hqA (show 0≤2*R by positivity)])
  have hV : v≤exp (-q 0*(2*R))*empClipVariance s R n w :=
    mul_le_mul hExp hVn hv₀.le (exp_pos _).le
  have hmean := mean_logDensity_le_profile s hn w hq hR.le hv' hV
  let prec := precision (q 0) (q 1) (q 2)
  have hprec : 0<prec := precision_pos hq.1 hq.2.1 hq.2.2.1
  have hb : prec≤B := by
    by_contra! hh
    have hf : log prec/prec<v/2 := hB₀ _ ((le_max_left _ _).trans ((le_max_right _ _).trans hh.le))
    have hf' := (div_lt_iff₀ hprec).mp hf
    have hB' : 4*(|c|+|log (2*Real.pi)|+1)≤prec*v :=
      (div_le_iff₀ hv').mp ((le_max_right _ _).trans ((le_max_right _ _).trans hh.le))
    change empiricalMean s (fun y ↦ logDensity y q) n w≤
      log prec/2-log (2*Real.pi)/2-prec*v/2 at hmean
    nlinarith only [hc,hmean,hf',hB',le_abs_self c,neg_abs_le c,
      le_abs_self (log (2*Real.pi)),neg_abs_le (log (2*Real.pi))]
  have hshape : min (q 1) (q 2)/2≤q 1*q 2/(q 1+q 2) := by
    apply (le_div_iff₀ (add_pos hq.2.1 hq.2.2.1)).mpr
    rcases le_total (q 1) (q 2) with h|h
    · rw [min_eq_left h]
      nlinarith only [mul_le_mul_of_nonneg_left h hq.2.1.le]
    · rw [min_eq_right h]
      nlinarith only [mul_le_mul_of_nonneg_left h hq.2.2.1.le]
  have hmin : 0<min (q 1) (q 2) := lt_min hq.2.1 hq.2.2.1
  have hsq := pow_le_pow_left₀ ha.le hqa 2
  have hl : a₀^2*(min (q 1) (q 2)/2)≤prec := by
    calc
      _ ≤ (q 0)^2*(min (q 1) (q 2)/2) := mul_le_mul_of_nonneg_right hsq (by positivity)
      _ ≤ (q 0)^2*(q 1*q 2/(q 1+q 2)) := mul_le_mul_of_nonneg_left hshape (sq_nonneg _)
      _ = prec := by unfold prec precision; ring
  apply (le_div_iff₀ (sq_pos_of_pos ha)).mpr
  nlinarith only [hl,hb]


end
end Asymptotics.GB2
end
