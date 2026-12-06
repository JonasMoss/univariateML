module

public import Asymptotics.Families.GB2PowerConfine
public import Asymptotics.Families.DoubleParetoConsistency
import all Asymptotics.Families.DoubleParetoConsistency
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GB2DoubleParetoEnvelope
noncomputable section

/-- P,Q are log-scale tail rates, v the log-kink location. -/
def limitLog (P Q v y : ℝ) : ℝ :=
  log (P*Q/(P+Q))-P*max (v-y) 0-Q*max (y-v) 0

def correction (p q : ℝ) : ℝ :=
  log (Gamma (1+p+q))-log (Gamma (1+p))-log (Gamma (1+q))

theorem correction_tendsto_zero :
    ContinuousAt (fun z : ℝ×ℝ ↦ correction z.1 z.2) (0,0) := by
  have hG := (hasDerivAt_Gamma_of_pos (s:=1) one_pos).continuousAt
  have h1 : ContinuousAt (fun z : ℝ×ℝ ↦ Gamma (1+z.1+z.2)) (0,0) := by
    have h' : ContinuousAt Gamma ((fun z : ℝ×ℝ ↦ 1+z.1+z.2) (0,0)) := by simpa using hG
    have hc : ContinuousAt (fun z : ℝ×ℝ ↦ 1+z.1+z.2) (0,0) := by fun_prop
    exact ContinuousAt.comp (x:=((0:ℝ),(0:ℝ))) (f:=fun z : ℝ×ℝ ↦ 1+z.1+z.2) h' hc
  have h2 : ContinuousAt (fun z : ℝ×ℝ ↦ Gamma (1+z.1)) (0,0) := by
    have h' : ContinuousAt Gamma ((fun z : ℝ×ℝ ↦ 1+z.1) (0,0)) := by simpa using hG
    have hc : ContinuousAt (fun z : ℝ×ℝ ↦ 1+z.1) (0,0) := by fun_prop
    exact ContinuousAt.comp (x:=((0:ℝ),(0:ℝ))) (f:=fun z : ℝ×ℝ ↦ 1+z.1) h' hc
  have h3 : ContinuousAt (fun z : ℝ×ℝ ↦ Gamma (1+z.2)) (0,0) := by
    have h' : ContinuousAt Gamma ((fun z : ℝ×ℝ ↦ 1+z.2) (0,0)) := by simpa using hG
    have hc : ContinuousAt (fun z : ℝ×ℝ ↦ 1+z.2) (0,0) := by fun_prop
    exact ContinuousAt.comp (x:=((0:ℝ),(0:ℝ))) (f:=fun z : ℝ×ℝ ↦ 1+z.2) h' hc
  unfold correction
  exact ((h1.log (by simp [Gamma_one])).sub (h2.log (by simp [Gamma_one]))).sub
    (h3.log (by simp [Gamma_one]))

theorem correction_zero : correction 0 0=0 := by simp [correction,Gamma_one]

theorem normalizer_identity {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) :
    log a-UnivariateML.Beta.logBeta (p,q) =
      log ((a*p)*(a*q)/(a*p+a*q))+correction p q := by
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer correction
  have hs : 0<p+q := add_pos hp hq
  have hgp := (Gamma_pos_of_pos hp).ne'
  have hgq := (Gamma_pos_of_pos hq).ne'
  have hgs := (Gamma_pos_of_pos hs).ne'
  rw [show 1+p+q=(p+q)+1 by ring,add_comm 1 p,add_comm 1 q,
    Gamma_add_one hs.ne',Gamma_add_one hp.ne',Gamma_add_one hq.ne',
    log_div (mul_ne_zero hgp hgq) hgs,log_mul hgp hgq,
    log_mul hs.ne' hgs,log_mul hp.ne' hgp,log_mul hq.ne' hgq,
    log_div (by positivity) (by positivity)]
  rw [show a*p+a*q=a*(p+q) by ring,
    log_mul ha.ne' hs.ne',log_mul (mul_pos ha hp).ne' (mul_pos ha hq).ne',
    log_mul ha.ne' hp.ne',log_mul ha.ne' hq.ne']
  ring

theorem softplus_lower (z : ℝ) : max z 0 ≤ log (1+exp z) := by
  apply max_le
  · calc
      z = log (exp z) := (log_exp z).symm
      _ ≤ _ := log_le_log (exp_pos z) (by linarith)
  · exact log_nonneg (by linarith [exp_pos z])

/-- Uniform over all observations and locations, not just pointwise
convergence along a fixed double-Pareto path. -/
theorem upper_envelope {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y ≤
      limitLog (a*p) (a*q) v y+correction p q := by
  rw [GB2LogLaw.logDensity_eq,normalizer_identity ha hp hq]
  unfold limitLog
  have h := mul_le_mul_of_nonneg_left (softplus_lower (a*(y-v))) (add_pos hp hq).le
  by_cases hy : v≤y
  · rw [max_eq_left (sub_nonneg.mpr hy),max_eq_right (sub_nonpos.mpr hy),
      max_eq_left (mul_nonneg ha.le (sub_nonneg.mpr hy))] at *
    nlinarith only [h]
  · have hy' : y≤v := le_of_not_ge hy
    rw [max_eq_right (sub_nonpos.mpr hy'),max_eq_left (sub_nonneg.mpr hy'),
      max_eq_right (mul_nonpos_of_nonneg_of_nonpos ha.le (sub_nonpos.mpr hy'))] at *
    nlinarith only [h]

/-- For bounded log-tail rates P,Q and sufficiently large power, the
whole double-Pareto path family has a common additive error tending to
zero. This does not require a compact restriction on location or data. -/
theorem bounded_rates_envelope {M ε : ℝ} (hM : 0<M) (hε : 0<ε) :
    ∃ A>0, ∀ a p q v y : ℝ, A≤a → 0<p → 0<q → a*p≤M → a*q≤M →
      GB2LogLaw.logDensity v a p q y ≤ limitLog (a*p) (a*q) v y+ε := by
  obtain ⟨d,hd,hnear⟩ := Metric.continuousAt_iff.mp correction_tendsto_zero ε hε
  let A := 2*M/d
  have hA : 0<A := by dsimp [A]; positivity
  refine ⟨A,hA,?_⟩
  intro a p q v y ha hp hq hpM hqM
  have ha0 := hA.trans_le ha
  have hpd : p<d := by
    have h := mul_le_mul_of_nonneg_right ha hp.le
    dsimp [A] at h
    have h' : 2*M*p≤M*d := by
      apply (div_le_iff₀ hd).mp
      calc
        2*M*p/d = (2*M/d)*p := by ring
        _ ≤ a*p := h
        _ ≤ M := hpM
    by_contra! hbad
    nlinarith only [h',mul_le_mul_of_nonneg_left hbad hM.le,mul_pos hM hd]
  have hqd : q<d := by
    have h := mul_le_mul_of_nonneg_right ha hq.le
    dsimp [A] at h
    have h' : 2*M*q≤M*d := by
      apply (div_le_iff₀ hd).mp
      calc
        2*M*q/d = (2*M/d)*q := by ring
        _ ≤ a*q := h
        _ ≤ M := hqM
    by_contra! hbad
    nlinarith only [h',mul_le_mul_of_nonneg_left hbad hM.le,mul_pos hM hd]
  have he := hnear (show dist (p,q) (0,0) < d by
    simp [Prod.dist_eq,Real.dist_eq,max_lt_iff,abs_of_pos hp,abs_of_pos hq,hpd,hqd])
  change dist (correction p q) (correction 0 0)<ε at he
  rw [correction_zero,Real.dist_eq,sub_zero] at he
  linarith [(upper_envelope ha0 hp hq v y),(abs_lt.mp he).2]

theorem limit_normalized {P Q : ℝ} (hP : 0<P) (hQ : 0<Q) (v : ℝ) :
    (∫⁻ y,ENNReal.ofReal (exp (limitLog P Q v y)))=1 := by
  have h := DoubleParetoMoving.probability (p:=(P,Q,v)) ⟨hP,hQ⟩
  have hh := h.measure_univ
  unfold DoubleParetoMoving.law at hh
  rw [withDensity_apply _ MeasurableSet.univ] at hh
  simpa [Measure.restrict_univ,DoubleParetoMoving.logDensity,DoubleParetoMoving.rates,
    DoubleParetoHeld.logDensity,UnivariateML.DoublePareto.objective,limitLog,neg_sub] using hh

theorem continuous_limit (P Q v : ℝ) : Continuous (limitLog P Q v) := by
  unfold limitLog
  fun_prop

theorem continuousOn_limit_param {c M B : ℝ} (hc : 0<c) (y : ℝ) :
    ContinuousOn (fun z : ℝ×ℝ×ℝ ↦ limitLog z.1 z.2.1 z.2.2 y)
      (Icc c M ×ˢ (Icc c M ×ˢ Icc (-B) B)) := by
  intro z hz
  have hP : 0<z.1 := hc.trans_le hz.1.1
  have hQ : 0<z.2.1 := hc.trans_le hz.2.1.1
  apply ContinuousAt.continuousWithinAt
  unfold limitLog
  fun_prop (disch := positivity)

theorem limit_abs_bound {P Q v y : ℝ} (hP : 0<P) (hQ : 0<Q) :
    |limitLog P Q v y| ≤ |log (P*Q/(P+Q))|+(P+Q)*(|y|+|v|) := by
  have h1 : max (v-y) 0≤|y|+|v| := by
    apply max_le
    · linarith [le_abs_self v,neg_le_abs y]
    · positivity
  have h2 : max (y-v) 0≤|y|+|v| := by
    apply max_le
    · linarith [le_abs_self y,neg_le_abs v]
    · positivity
  unfold limitLog
  rw [abs_le]
  have h3 := mul_le_mul_of_nonneg_left h1 hP.le
  have h4 := mul_le_mul_of_nonneg_left h2 hQ.le
  constructor
  · nlinarith [neg_le_abs (log (P*Q/(P+Q)))]
  · nlinarith [le_abs_self (log (P*Q/(P+Q))),
      mul_nonneg hP.le (le_max_right (v-y) 0),mul_nonneg hQ.le (le_max_right (y-v) 0)]

theorem integrable_logObservation {p : GB2.Parameter} (hp : p∈GB2.domain) :
    Integrable (fun y : ℝ ↦ y) (GB2.law p) :=
  integrable_of_mem_interior_integrableExpSet
      (GB2LogLaw.expSet_interior _ hp.1 hp.2.1 hp.2.2.1)

theorem limit_integrable {p : GB2.Parameter} (hp : p∈GB2.domain)
    {P Q : ℝ} (hP : 0<P) (hQ : 0<Q) (v : ℝ) :
    Integrable (limitLog P Q v) (GB2.law p) := by
  let := GB2.law_isProbabilityMeasure hp
  refine ((integrable_const |log (P*Q/(P+Q))|).add (((integrable_logObservation hp).abs.add
    (integrable_const |v|)).const_mul (P+Q))).mono' (continuous_limit P Q v).aestronglyMeasurable ?_
  exact ae_of_all _ fun y ↦ by
    change |limitLog P Q v y|≤|log (P*Q/(P+Q))|+(P+Q)*(|y|+|v|)
    exact limit_abs_bound hP hQ

-- The smooth GB2 log likelihood has strictly negative midpoint second difference.
theorem strict_midpoint {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y+GB2LogLaw.logDensity v a p q (y+2) <
      2*GB2LogLaw.logDensity v a p q (y+1) := by
  simp_rw [GB2LogLaw.logDensity_eq]
  have h0 : 0<exp (a*(y-v)) := exp_pos _
  have h1 : 1<exp a := by rw [← exp_zero]; exact exp_lt_exp.mpr ha
  have he1 : exp (a*(y+1-v))=exp (a*(y-v))*exp a := by
    rw [← exp_add]; congr 1; ring
  have he2 : exp (a*(y+2-v))=exp (a*(y-v))*exp a^2 := by
    rw [← exp_nat_mul,← exp_add]; congr 1; push_cast; ring
  have hmul : (1+exp (a*(y+1-v)))^2 <
      (1+exp (a*(y-v)))*(1+exp (a*(y+2-v))) := by
    rw [he1,he2]
    have hh := mul_pos h0 (sq_pos_of_pos (sub_pos.mpr h1))
    nlinarith only [hh]
  have hh := log_lt_log (by positivity : 0<(1+exp (a*(y+1-v)))^2) hmul
  rw [log_pow,log_mul (by positivity) (by positivity)] at hh
  have hh' := mul_pos (add_pos hp hq) (sub_pos.mpr hh)
  push_cast at hh'
  nlinarith only [hh']

theorem limit_distinct {p : GB2.Parameter} (hp : p∈GB2.domain)
    (P Q v : ℝ) : ∃ y, limitLog P Q v y≠GB2.logDensity y p := by
  by_contra! he
  have h := strict_midpoint hp.1 hp.2.1 hp.2.2.1 (log (p 3)) (v+1)
  change GB2.logDensity (v+1) p+GB2.logDensity (v+1+2) p<
    2*GB2.logDensity (v+1+1) p at h
  rw [← he,← he,← he] at h
  unfold limitLog at h
  rw [max_eq_right (by linarith : v-(v+1)≤0),max_eq_left (by linarith : 0≤v+1-v),
      max_eq_right (by linarith : v-(v+1+2)≤0),max_eq_left (by linarith : 0≤v+1+2-v),
      max_eq_right (by linarith : v-(v+1+1)≤0),max_eq_left (by linarith : 0≤v+1+1-v)] at h
  linarith

/-- A strict KL gap at every member of the double-Pareto limit family. -/
theorem population_gap {p : GB2.Parameter} (hp : p∈GB2.domain)
    {P Q : ℝ} (hP : 0<P) (hQ : 0<Q) (v : ℝ) :
    (∫ y,limitLog P Q v y ∂GB2.law p)<∫ y,GB2.logDensity y p ∂GB2.law p := by
  let := GB2.law_isProbabilityMeasure hp
  let L := limitLog P Q v
  let d := fun y ↦ L y-GB2.logDensity y p
  let r := fun y ↦ exp (d y)
  have hd : Continuous d := (continuous_limit P Q v).sub (GB2LogLaw.continuous_logDensity _ _ _ _)
  have hr : Continuous r := continuous_exp.comp hd
  have hlin : (∫⁻ y,ENNReal.ofReal (r y) ∂GB2.law p)=1 := by
    unfold GB2.law GB2LogLaw.law
    rw [lintegral_withDensity_eq_lintegral_mul _ (GB2LogLaw.measurable_logDensity _ _ _ _).exp.ennreal_ofReal
      hr.measurable.ennreal_ofReal,← limit_normalized hP hQ v]
    apply lintegral_congr
    intro y
    rw [Pi.mul_apply,← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
    congr 2
    unfold d L GB2.logDensity
    ring
  have hri : Integrable r (GB2.law p) := (lintegral_ofReal_ne_top_iff_integrable
    hr.aestronglyMeasurable (ae_of_all _ fun y ↦ (exp_pos _).le)).mp (hlin ▸ ENNReal.one_ne_top)
  have hrmean : (∫ y,r y ∂GB2.law p)=1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun y ↦ (exp_pos _).le)
      hr.aestronglyMeasurable,hlin,ENNReal.toReal_one]
  have hdi : Integrable d (GB2.law p) := (limit_integrable hp hP hQ v).sub (GB2.integrable_logDensity hp hp)
  let F := fun y ↦ r y-1-d y
  have hF : Continuous F := (hr.sub continuous_const).sub hd
  have hFi : Integrable F (GB2.law p) := (hri.sub (integrable_const _)).sub hdi
  have hFnon (y : ℝ) : 0≤F y := by
    change 0≤exp (d y)-1-d y
    linarith [add_one_le_exp (d y)]
  obtain ⟨y,hy⟩ := limit_distinct hp P Q v
  have hdne : d y≠0 := sub_ne_zero.mpr hy
  have hpos : 0<F y := by
    change 0<exp (d y)-1-d y
    linarith [add_one_lt_exp hdne]
  have ho : IsOpen (F ⁻¹' Ioi 0) := isOpen_Ioi.preimage hF
  obtain ⟨e,he,heb⟩ := Metric.isOpen_iff.mp ho y hpos
  have hsub : Metric.ball y e⊆Function.support F := by
    intro z hz
    exact (show 0<F z from heb hz).ne'
  have hmass : 0<GB2.law p (Metric.ball y e) := by
    apply bot_lt_iff_ne_bot.mpr
    intro hz
    exact (Metric.isOpen_ball.measure_pos (μ:=(volume:Measure ℝ))
      ⟨y,Metric.mem_ball_self he⟩).ne' (GB2LogLaw.law_volume_ac _ _ _ _ hz)
  have hI := (integral_pos_iff_support_of_nonneg hFnon hFi).mpr (hmass.trans_le (measure_mono hsub))
  change 0<∫ y,r y-1-d y ∂GB2.law p at hI
  rw [integral_sub (f:=fun y ↦ r y-1) (hri.sub (integrable_const (1:ℝ))) hdi,integral_sub hri (integrable_const _),
    hrmean,integral_const] at hI
  simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul] at hI
  unfold d L at hI
  rw [integral_sub (limit_integrable hp hP hQ v) (GB2.integrable_logDensity hp hp)] at hI
  linarith


def limitBox (c M B : ℝ) : Set (ℝ×ℝ×ℝ) := Icc c M ×ˢ (Icc c M ×ˢ Icc (-B) B)

-- Use an auxiliary reference point outside the positive-rate box, so the
-- generic compact Wald lemma compares the limiting law with the GB2 truth.
def comparison (p : GB2.Parameter) (y : ℝ) (z : ℝ×ℝ×ℝ) : ℝ :=
  if z=(0,0,0) then GB2.logDensity y p else limitLog z.1 z.2.1 z.2.2 y

theorem comparison_eq {p : GB2.Parameter} {c M B : ℝ} (hc : 0<c)
    {z : ℝ×ℝ×ℝ} (hz : z∈limitBox c M B) (y : ℝ) :
    comparison p y z=limitLog z.1 z.2.1 z.2.2 y := by
  have hne : z≠(0,0,0) := by
    intro h
    have h' : c≤z.1 := hz.1.1
    rw [h] at h'
    linarith
  simp only [comparison,ite_eq_right hne]

theorem limit_upper_log_rate {P Q : ℝ} (hP : 0<P) (hQ : 0<Q) (v y : ℝ) :
    limitLog P Q v y≤log P := by
  have h : P*Q/(P+Q)≤P := by
    apply (div_le_iff₀ (add_pos hP hQ)).mpr
    nlinarith [sq_nonneg P]
  have hh := log_le_log (div_pos (mul_pos hP hQ) (add_pos hP hQ)) h
  unfold limitLog
  linarith [mul_nonneg hP.le (le_max_right (v-y) 0),
    mul_nonneg hQ.le (le_max_right (y-v) 0)]

theorem compact_limit_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : GB2.Parameter} (hp : p∈GB2.domain)
    (sample : IIDSample P (GB2.law p)) {c M B : ℝ} (hc : 0<c) (hM : 0<M) :
    ∃ δ>0,Excludes P (meanGap sample (comparison p) (0,0,0)) (limitBox c M B) δ := by
  let := GB2.law_isProbabilityMeasure hp
  have hK : IsCompact (limitBox c M B) :=
    isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have h0 : (0,0,0)∉limitBox c M B := by
    intro hz
    have h : c≤0 := hz.1.1
    linarith
  have ht (y : ℝ) : comparison p y (0,0,0)=GB2.logDensity y p := by simp [comparison]
  refine compact_excludes_of_continuous sample hK Subset.rfl h0
    ?_ ?_ ?_ ?_ ?_ ?_ ?_
  · simp_rw [ht]
    exact GB2LogLaw.measurable_logDensity _ _ _ _
  · simp_rw [ht]
    exact GB2.integrable_logDensity hp hp
  · intro θ hθ
    simp_rw [comparison_eq hc hθ]
    exact (continuous_limit _ _ _).measurable
  · intro θ hθ
    simp_rw [comparison_eq hc hθ]
    exact limit_integrable hp (hc.trans_le hθ.1.1) (hc.trans_le hθ.2.1.1) _
  · intro y
    apply (continuousOn_limit_param hc y).congr
    intro θ hθ
    exact comparison_eq hc hθ y
  · intro z hz
    refine ⟨univ,fun _ ↦ log M,isOpen_univ,mem_univ _,integrable_const _,?_⟩
    exact ae_of_all _ fun y θ hθ ↦ by
      rw [comparison_eq hc hθ.1]
      exact (limit_upper_log_rate (hc.trans_le hθ.1.1.1) (hc.trans_le hθ.1.2.1.1) _ _).trans
        (log_le_log (hc.trans_le hθ.1.1.1) hθ.1.1.2)
  · intro θ hθ hne
    simp_rw [comparison_eq hc hθ,ht]
    exact population_gap hp (hc.trans_le hθ.1.1) (hc.trans_le hθ.2.1.1) _

/-- Uniform exclusion of the complete bounded-rate, bounded-log-location
double-Pareto path box; the error estimate is uniform in y and in the
whole moving path, not an assertion about each fixed limit separately. -/
theorem excludes_bounded_doublePareto {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : GB2.Parameter} (hp : p∈GB2.domain)
    (sample : IIDSample P (GB2.law p)) {c M B : ℝ} (hc : 0<c) (hM : 0<M) :
    ∃ A>0, ∃ δ>0, Excludes P (meanGap sample GB2.logDensity p)
      {q∈GB2.domain | A≤q 0 ∧
        (q 0*q 1,q 0*q 2,log (q 3))∈limitBox c M B} δ := by
  obtain ⟨d,hd,G,hG,hgood⟩ := compact_limit_exclusion hp sample (B:=B) hc hM
  obtain ⟨A,hA,hA'⟩ := bounded_rates_envelope hM (half_pos hd)
  refine ⟨A,hA,d/2,half_pos hd,G,hG,?_⟩
  intro n ω hω q hq
  let z := (q 0*q 1,q 0*q 2,log (q 3))
  have hz : z∈limitBox c M B := hq.2.2
  have hh := hgood n ω hω z hz
  have hb (y : ℝ) : GB2.logDensity y q≤comparison p y z+d/2 := by
    rw [comparison_eq hc hz]
    exact hA' (q 0) (q 1) (q 2) _ y hq.2.1 hq.1.2.1 hq.1.2.2.1 hz.1.2 hz.2.1.2
  have hm := mul_le_mul_of_nonneg_left
    (Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦ hb (sample.obs i ω))
    (show 0≤(n:ℝ)⁻¹ by positivity)
  rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_add] at hm
  have hsum : (n:ℝ)⁻¹*((n:ℝ)*(d/2))≤d/2 := by
    by_cases hn : n=0
    · simp [hn]; positivity
    · rw [← mul_assoc,inv_mul_cancel₀ (by exact_mod_cast hn),one_mul]
  have ht (y:ℝ) : comparison p y (0,0,0)=GB2.logDensity y p := by simp [comparison]
  unfold meanGap at hh
  simp_rw [ht] at hh
  unfold meanGap empiricalMean at *
  simp only [smul_eq_mul] at *
  linarith


theorem limit_location_penalty {c M P Q : ℝ} (hc : 0<c)
    (hP : P∈Icc c M) (hQ : Q∈Icc c M) (v y : ℝ) :
    limitLog P Q v y≤log M-c*|v|+c*|y| := by
  have hP0 := hc.trans_le hP.1
  have hQ0 := hc.trans_le hQ.1
  have hnorm : log (P*Q/(P+Q))≤log M := by
    apply log_le_log (div_pos (mul_pos hP0 hQ0) (add_pos hP0 hQ0))
    apply (le_trans ?_ hP.2)
    apply (div_le_iff₀ (add_pos hP0 hQ0)).mpr
    nlinarith [sq_nonneg P]
  have htri : |v|≤|v-y|+|y| := by
    simpa only [sub_add_cancel] using abs_add_le (v-y) y
  unfold limitLog
  by_cases h : v≤y
  · rw [max_eq_right (sub_nonpos.mpr h),max_eq_left (sub_nonneg.mpr h),
       abs_of_nonpos (sub_nonpos.mpr h)] at *
    nlinarith only [hnorm,mul_le_mul_of_nonneg_left htri hc.le,
      mul_le_mul_of_nonneg_right hQ.1 (sub_nonneg.mpr h)]
  · have hh : y≤v := le_of_not_ge h
    rw [max_eq_left (sub_nonneg.mpr hh),max_eq_right (sub_nonpos.mpr hh),
      abs_of_nonneg (sub_nonneg.mpr hh)] at *
    nlinarith only [hnorm,mul_le_mul_of_nonneg_left htri hc.le,
      mul_le_mul_of_nonneg_right hP.1 (sub_nonneg.mpr hh)]

theorem excludes_large_location {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : GB2.Parameter} (hp : p∈GB2.domain)
    (sample : IIDSample P (GB2.law p)) {c M : ℝ} (hc : 0<c) (hM : 0<M) :
    ∃ A>0, ∃ B>0, ∃ δ>0, Excludes P (meanGap sample GB2.logDensity p)
      {q∈GB2.domain | A≤q 0 ∧ q 0*q 1∈Icc c M ∧ q 0*q 2∈Icc c M ∧ B≤|log (q 3)|} δ := by
  let := GB2.law_isProbabilityMeasure hp
  obtain ⟨A,hA,hA'⟩ := bounded_rates_envelope hM one_pos
  let J := ∫ y,|y| ∂GB2.law p
  let L := ∫ y,GB2.logDensity y p ∂GB2.law p
  let B := max 1 ((log M+2+c*J-L)/c)
  have hB : 0<B := zero_lt_one.trans_le (le_max_left _ _)
  have hB' := (div_le_iff₀ hc).mp (le_max_right 1 ((log M+2+c*J-L)/c))
  refine ⟨A,hA,B,hB,?_⟩
  apply excludes_of_envelope sample (g:=fun y ↦ log M+1-c*B+c*|y|)
    (GB2LogLaw.measurable_logDensity _ _ _ _) (GB2.integrable_logDensity hp hp)
    (by fun_prop) ((integrable_const _).add ((integrable_logObservation hp).abs.const_mul c))
  · exact ae_of_all _ fun y q hq ↦ by
      have h := hA' (q 0) (q 1) (q 2) (log (q 3)) y hq.2.1 hq.1.2.1 hq.1.2.2.1
        hq.2.2.1.2 hq.2.2.2.1.2
      have hL := limit_location_penalty hc hq.2.2.1 hq.2.2.2.1 (log (q 3)) y
      have hB'' := mul_le_mul_of_nonneg_left hq.2.2.2.2 hc.le
      change GB2.logDensity y q≤_
      change GB2.logDensity y q≤_ at h
      linarith
  · rw [integral_add (integrable_const _) ((integrable_logObservation hp).abs.const_mul c),
      integral_const,integral_const_mul]
    simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul]
    change log M+1-c*B+c*J<L
    change log M+2+c*J-L≤B*c at hB'
    linarith

/-- Entire double-Pareto escape family with both log-tail rates bounded
above: no restriction on scale or on their lower bounds. -/
theorem excludes_large_power_bounded_tail_rates {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : GB2.Parameter} (hp : p∈GB2.domain)
    (sample : IIDSample P (GB2.law p)) {M : ℝ} (hM : 0<M) :
    ∃ A>0,∃ δ>0,Excludes P (meanGap sample GB2.logDensity p)
      {q∈GB2.domain | A≤q 0 ∧ q 0*q 1≤M ∧ q 0*q 2≤M} δ := by
  obtain ⟨c,hc,d₀,hd₀,h₀⟩ := GB2.excludes_small_tail_rates hp sample
  obtain ⟨A₁,hA₁,B,hB,d₁,hd₁,h₁⟩ := excludes_large_location hp sample hc hM
  obtain ⟨A₂,hA₂,d₂,hd₂,h₂⟩ := excludes_bounded_doublePareto hp sample (B:=B) hc hM
  refine ⟨max A₁ A₂,hA₁.trans_le (le_max_left _ _),min (min d₀ d₁) d₂,
    lt_min (lt_min hd₀ hd₁) hd₂,((h₀.union h₁).union h₂).mono ?_ le_rfl⟩
  intro q hq
  by_cases hsmall : q 0*q 1≤c ∨ q 0*q 2≤c
  · exact Or.inl (Or.inl ⟨hq.1,hsmall⟩)
  have hP : q 0*q 1∈Icc c M := ⟨by by_contra! h; exact hsmall (Or.inl h.le),hq.2.2.1⟩
  have hQ : q 0*q 2∈Icc c M := ⟨by by_contra! h; exact hsmall (Or.inr h.le),hq.2.2.2⟩
  by_cases hloc : B≤|log (q 3)|
  · exact Or.inl (Or.inr ⟨hq.1,(le_max_left _ _).trans hq.2.1,hP,hQ,hloc⟩)
  · exact Or.inr ⟨hq.1,(le_max_right _ _).trans hq.2.1,hP,hQ,abs_le.mp (le_of_not_ge hloc)⟩

end
end Asymptotics.GB2DoubleParetoEnvelope
end
