module

public import Asymptotics.Families.GB2LogLaw
public import Asymptotics.Families.BetaPrimeCommon
public import Asymptotics.Families.InvTrGamma
public import UnivariateML.Family.BPJoint

set_option linter.style.header false

/-! # Beta-prime completed harmonic-concentration chart -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.BetaPrime

noncomputable section

abbrev Parameter := EuclideanSpace ℝ (Fin 3)
abbrev Chart := ℝ × ℝ × ℝ

def domain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1 ∧ 0 < p 2}

def logDensity (y : ℝ) (p : Parameter) : ℝ :=
  GB2LogLaw.logDensity (Real.log (p 2)) 1 (p 0) (p 1) y

def law (p : Parameter) : Measure ℝ :=
  GB2LogLaw.law (Real.log (p 2)) 1 (p 0) (p 1)

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) :=
  GB2LogLaw.law_isProbabilityMeasure _ one_pos hp.1 hp.2.1

def chart (p : Parameter) : Chart :=
  (p 0/(p 0+p 1),UnivariateML.BPJoint.concentration (p 0) (p 1),
    log (p 2)+log (p 0/p 1))

def unchart (c : Chart) : Parameter :=
  WithLp.toLp 2 ![c.2.1/(1-c.1),c.2.1/c.1,exp c.2.2*(1-c.1)/c.1]

theorem chart_mem {p : Parameter} (hp : p ∈ domain) :
    chart p ∈ UnivariateML.BPJoint.domain := by
  have hs := add_pos hp.1 hp.2.1
  exact ⟨⟨div_pos hp.1 hs,(div_lt_one hs).mpr (by linarith [hp.2.1])⟩,
    div_pos (mul_pos hp.1 hp.2.1) hs,mem_univ _⟩

theorem unchart_mem {c : Chart} (hc : c ∈ UnivariateML.BPJoint.domain) :
    unchart c ∈ domain :=
  ⟨div_pos hc.2.1 (sub_pos.mpr hc.1.2),div_pos hc.2.1 hc.1.1,
    div_pos (mul_pos (exp_pos _) (sub_pos.mpr hc.1.2)) hc.1.1⟩

theorem unchart_chart {p : Parameter} (hp : p ∈ domain) : unchart (chart p) = p := by
  have hs := add_pos hp.1 hp.2.1
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · change (p 0*p 1/(p 0+p 1))/(1-p 0/(p 0+p 1)) = p 0
    field_simp [hs.ne',hp.2.1.ne']
    ring
  · change (p 0*p 1/(p 0+p 1))/(p 0/(p 0+p 1)) = p 1
    field_simp [hp.1.ne']
  · change exp (log (p 2)+log (p 0/p 1))*(1-p 0/(p 0+p 1))/(p 0/(p 0+p 1)) = p 2
    rw [exp_add,exp_log hp.2.2,exp_log (div_pos hp.1 hp.2.1)]
    field_simp [hp.1.ne',hp.2.1.ne',hs.ne']
    ring

theorem chart_unchart {c : Chart} (hc : c ∈ UnivariateML.BPJoint.domain) :
    chart (unchart c) = c := by
  rcases c with ⟨r,k,m⟩
  have hr : 0 < r := hc.1.1
  have hs : 0 < 1-r := sub_pos.mpr hc.1.2
  have hk : 0 < k := hc.2.1
  have hsum : k/(1-r)+k/r = k/(r*(1-r)) := by field_simp; ring
  change (k/(1-r)/(k/(1-r)+k/r),
    (k/(1-r))*(k/r)/(k/(1-r)+k/r),
    log (exp m*(1-r)/r)+log ((k/(1-r))/(k/r))) = _
  rw [hsum]
  congr 1
  · field_simp
  · apply Prod.ext
    · field_simp
    · rw [log_div (mul_pos (exp_pos _) hs).ne' hr.ne',
        log_mul (exp_ne_zero _) hs.ne',log_exp,
        log_div (div_pos hk hs).ne' (div_pos hk hr).ne',
        log_div hk.ne' hs.ne',log_div hk.ne' hr.ne']
      ring

theorem continuousOn_unchart : ContinuousOn unchart UnivariateML.BPJoint.domain := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  have h1 : Continuous (fun c : Chart ↦ c.1) := continuous_fst
  have h2 : Continuous (fun c : Chart ↦ c.2.1) := continuous_fst.comp continuous_snd
  have h3 : Continuous (fun c : Chart ↦ c.2.2) := continuous_snd.comp continuous_snd
  fin_cases i
  · exact h2.continuousOn.div (continuousOn_const.sub h1.continuousOn)
      (fun c hc ↦ (sub_pos.mpr hc.1.2).ne')
  · exact h2.continuousOn.div h1.continuousOn (fun c hc ↦ hc.1.1.ne')
  · exact ((Real.continuous_exp.comp h3).continuousOn.mul
      (continuousOn_const.sub h1.continuousOn)).div h1.continuousOn
        (fun c hc ↦ hc.1.1.ne')

def completedLogDensity (y : ℝ) (c : Chart) : ℝ :=
  UnivariateML.BPJoint.completedObjective (fun _ : Fin 1 ↦ exp y) c+y

theorem completedLogDensity_continuousOn (y : ℝ) :
    ContinuousOn (completedLogDensity y) UnivariateML.BPJoint.completedDomain :=
  (UnivariateML.BPJoint.continuous_completed (fun _ : Fin 1 ↦ exp y)
    (fun _ ↦ exp_pos _)).add continuousOn_const

theorem completed_interior {c : Chart} (hc : c ∈ UnivariateML.BPJoint.domain) (y : ℝ) :
    completedLogDensity y c = logDensity y (unchart c) := by
  have h := unchart_mem hc
  unfold completedLogDensity UnivariateML.BPJoint.completedObjective
  rw [ite_eq_right hc.1.1.ne',ite_eq_right hc.1.2.ne,
    UnivariateML.BPJoint.objective,UnivariateML.BetaPrime.logLik]
  simp only [Fin.sum_univ_one]
  unfold logDensity
  rw [GB2LogLaw.logDensity_eq]
  change _ = log 1 - UnivariateML.Beta.logBeta ((unchart c) 0,(unchart c) 1) +
    (unchart c) 0*(1*(y-log ((unchart c) 2)))-
    ((unchart c) 0+(unchart c) 1)*log (1+exp (1*(y-log ((unchart c) 2))))
  change ((unchart c) 0-1)*log (exp y/(unchart c) 2)-log ((unchart c) 2)-
    ((unchart c) 0+(unchart c) 1)*log (1+exp y/(unchart c) 2)-
    UnivariateML.Beta.logBeta ((unchart c) 0,(unchart c) 1)+y = _
  rw [log_div (exp_ne_zero _) h.2.2.ne',log_exp,log_one,one_mul,
    exp_sub,exp_log h.2.2]
  ring

theorem completed_chart {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    completedLogDensity y (chart p) = logDensity y p := by
  rw [completed_interior (chart_mem hp),unchart_chart hp]

def faceParam (k m : ℝ) : TrGamma.Parameter :=
  WithLp.toLp 2 ![k,1,exp m/k]

theorem faceParam_mem {k m : ℝ} (hk : 0 < k) :
    faceParam k m ∈ TrGamma.domain := ⟨hk,one_pos,div_pos (exp_pos _) hk⟩

theorem completed_left {k m : ℝ} (hk : 0 < k) (y : ℝ) :
    completedLogDensity y (0,k,m) = TrGamma.logDensity y (faceParam k m) := by
  unfold completedLogDensity UnivariateML.BPJoint.completedObjective
  simp only [ite_true,UnivariateML.BPJoint.gammaValue,Fin.sum_univ_one,
    UnivariateML.Gamma.logDensity,log_exp]
  unfold TrGamma.logDensity UnivariateML.TransformedGamma.loss
  change k*log (k/exp m)-log (Real.Gamma k)+(k-1)*y-k/exp m*exp y+y =
    log 1-log (Real.Gamma k)-(exp (1*(y-log (exp m/k)))-k*(1*(y-log (exp m/k))))
  rw [log_div hk.ne' (exp_ne_zero _),log_exp,log_div (exp_ne_zero _) hk.ne',log_exp,
    log_one,one_mul,exp_sub,exp_sub,exp_log hk]
  field_simp
  ring

theorem completed_right {k m : ℝ} (hk : 0 < k) (y : ℝ) :
    completedLogDensity y (1,k,m) = TrGamma.logDensity (-y) (faceParam k (-m)) := by
  have he : completedLogDensity y (1,k,m) = completedLogDensity (-y) (0,k,-m) := by
    unfold completedLogDensity UnivariateML.BPJoint.completedObjective
      UnivariateML.BPJoint.inverseGammaValue UnivariateML.BPJoint.gammaValue
    simp [UnivariateML.Gamma.logDensity,← exp_neg]
    ring
  rw [he,completed_left hk]

theorem completed_continuous_observation {c : Chart}
    (hc : c ∈ UnivariateML.BPJoint.completedDomain) :
    Continuous (fun y ↦ completedLogDensity y c) := by
  rcases c with ⟨r,k,m⟩
  by_cases h0 : r = 0
  · subst r
    simp_rw [completed_left hc.2.1]
    exact TrGamma.continuous_logDensity _
  by_cases h1 : r = 1
  · subst r
    simp_rw [completed_right hc.2.1]
    exact (TrGamma.continuous_logDensity _).comp continuous_neg
  have hd : (r,k,m) ∈ UnivariateML.BPJoint.domain :=
    ⟨⟨lt_of_le_of_ne hc.1.1 (Ne.symm h0),lt_of_le_of_ne hc.1.2 h1⟩,hc.2⟩
  simp_rw [completed_interior hd]
  exact GB2LogLaw.continuous_logDensity _ _ _ _

theorem completed_normalized {c : Chart} (hc : c ∈ UnivariateML.BPJoint.completedDomain) :
    (∫⁻ y, ENNReal.ofReal (exp (completedLogDensity y c))) = 1 := by
  have hg (k m : ℝ) (hk : 0 < k) :
      (∫⁻ y, ENNReal.ofReal (exp (TrGamma.logDensity y (faceParam k m)))) = 1 := by
    have h := (TrGamma.law_isProbabilityMeasure (faceParam_mem (m := m) hk)).measure_univ
    rw [TrGamma.law_eq_withDensity (faceParam_mem hk),withDensity_apply _ MeasurableSet.univ,
      Measure.restrict_univ] at h
    exact h
  rcases c with ⟨r,k,m⟩
  by_cases h0 : r = 0
  · subst r
    simp_rw [completed_left hc.2.1]
    exact hg k m hc.2.1
  by_cases h1 : r = 1
  · subst r
    simp_rw [completed_right hc.2.1]
    have hn := Measure.measurePreserving_neg (volume : Measure ℝ)
    have he : (∫⁻ y : ℝ, ENNReal.ofReal (exp (TrGamma.logDensity (-y) (faceParam k (-m))))) =
        ∫⁻ y : ℝ, ENNReal.ofReal (exp (TrGamma.logDensity y (faceParam k (-m)))) := by
      rw [← lintegral_map ((TrGamma.measurable_logDensity (faceParam k (-m))).exp.ennreal_ofReal)
        (by fun_prop : Measurable (fun y : ℝ ↦ -y)),hn.map_eq]
    rw [he,hg k (-m) hc.2.1]
  have hd : (r,k,m) ∈ UnivariateML.BPJoint.domain :=
    ⟨⟨lt_of_le_of_ne hc.1.1 (Ne.symm h0),lt_of_le_of_ne hc.1.2 h1⟩,hc.2⟩
  simp_rw [completed_interior hd]
  exact GB2LogLaw.density_normalized _ one_pos (unchart_mem hd).1 (unchart_mem hd).2.1

theorem ratio_normalized {p : Parameter} (_hp : p ∈ domain) {c : Chart}
    (hc : c ∈ UnivariateML.BPJoint.completedDomain) :
    Integrable (fun y ↦ exp (completedLogDensity y c-logDensity y p)) (law p) ∧
      (∫ y, exp (completedLogDensity y c-logDensity y p) ∂law p) = 1 := by
  have hm : Measurable (fun y ↦ exp (completedLogDensity y c-logDensity y p)) :=
    ((completed_continuous_observation hc).measurable.sub
      (GB2LogLaw.measurable_logDensity _ _ _ _)).exp
  have hn : (∫⁻ y, ENNReal.ofReal (exp (completedLogDensity y c-logDensity y p)) ∂law p) = 1 := by
    unfold law
    rw [GB2LogLaw.lintegral_law_exp _ _ _ _ _ (by
      exact (completed_continuous_observation hc).measurable.sub (GB2LogLaw.measurable_logDensity _ _ _ _))]
    change (∫⁻ y, ENNReal.ofReal (exp (logDensity y p+(completedLogDensity y c-logDensity y p)))) = 1
    simp_rw [show ∀ y, logDensity y p+(completedLogDensity y c-logDensity y p) =
      completedLogDensity y c by intro y; ring]
    exact completed_normalized hc
  have hi := (lintegral_ofReal_ne_top_iff_integrable hm.aestronglyMeasurable
    (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp (by rw [hn]; exact ENNReal.one_ne_top)
  refine ⟨hi,?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
    hm.aestronglyMeasurable,hn]
  simp

theorem logDensity_obs_deriv (p : Parameter) (y : ℝ) :
    HasDerivAt (fun y ↦ logDensity y p)
      (p 0-(p 0+p 1)*sigmoid (y-log (p 2))) y := by
  let z := y-log (p 2)
  have hu := (hasDerivAt_sigmoid z).comp y ((hasDerivAt_id y).sub_const (log (p 2)))
  have hu' := hu.log (sigmoid_pos _).ne'
  have hv := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  have h := ((hu'.const_mul (p 0)).const_add
    (log 1-UnivariateML.Beta.logBeta (p 0,p 1))).add (hv.const_mul (p 1))
  convert h using 1
  · funext u
    unfold logDensity GB2LogLaw.logDensity UnivariateML.GBTGB2.logDensity
    simp [Function.comp_apply,id_eq,one_mul,Pi.add_apply,sub_eq_add_neg]
  · dsimp [z]
    have h1 := (sigmoid_pos (y-log (p 2))).ne'
    have h2 := (sub_pos.mpr (sigmoid_lt_one (y-log (p 2)))).ne'
    field_simp
    ring

theorem logDensity_identifiable {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (h : (fun y ↦ logDensity y p) = fun y ↦ logDensity y q) : p = q := by
  have hd (y : ℝ) : p 0-(p 0+p 1)*sigmoid (y-log (p 2)) =
      q 0-(q 0+q 1)*sigmoid (y-log (q 2)) := by
    rw [← (logDensity_obs_deriv p y).deriv,← (logDensity_obs_deriv q y).deriv,h]
  have hbot (r : Parameter) : Tendsto
      (fun y ↦ r 0-(r 0+r 1)*sigmoid (y-log (r 2))) atBot (𝓝 (r 0)) := by
    have hh := tendsto_sigmoid_atBot.comp (tendsto_atBot_add_const_right atBot (-log (r 2)) tendsto_id)
    simpa [Function.comp_def,sub_eq_add_neg,add_comm,add_left_comm,add_assoc] using (hh.const_mul (r 0+r 1)).const_sub (r 0)
  have htop (r : Parameter) : Tendsto
      (fun y ↦ r 0-(r 0+r 1)*sigmoid (y-log (r 2))) atTop (𝓝 (-r 1)) := by
    have hh := tendsto_sigmoid_atTop.comp (tendsto_atTop_add_const_right atTop (-log (r 2)) tendsto_id)
    simpa [Function.comp_def,sub_eq_add_neg,add_comm,add_left_comm,add_assoc] using (hh.const_mul (r 0+r 1)).const_sub (r 0)
  have h0 : p 0 = q 0 := tendsto_nhds_unique (hbot p) ((hbot q).congr fun y ↦ (hd y).symm)
  have h1 : p 1 = q 1 := neg_injective (tendsto_nhds_unique (htop p)
    ((htop q).congr fun y ↦ (hd y).symm))
  have h2 : p 2 = q 2 := by
    have hh := hd 0
    rw [h0,h1] at hh
    have he := sigmoid_injective (mul_left_cancel₀ (add_pos hq.1 hq.2.1).ne'
      (sub_right_injective hh))
    exact (Real.log_injOn_pos hp.2.2 hq.2.2) (by linarith)
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact h0
  · exact h1
  · exact h2

theorem face_obs_deriv (k m y : ℝ) :
    HasDerivAt (fun y ↦ TrGamma.logDensity y (faceParam k m))
      (k-exp (y-log (exp m/k))) y := by
  have h := (hasDerivAt_id y).sub_const (log (exp m/k))
  have hd := (h.exp.sub (h.const_mul k)).const_sub (log 1-log (Real.Gamma k))
  convert hd using 1
  · funext u
    unfold TrGamma.logDensity UnivariateML.TransformedGamma.loss faceParam
    simp
  · simp

theorem completed_identifiable {p : Parameter} (hp : p ∈ domain) {c : Chart}
    (hc : c ∈ UnivariateML.BPJoint.completedDomain)
    (h : (fun y ↦ completedLogDensity y c) = fun y ↦ logDensity y p) :
    c = chart p := by
  rcases c with ⟨r,k,m⟩
  have hk : 0 < k := hc.2.1
  have hs (y : ℝ) : -p 1 < p 0-(p 0+p 1)*sigmoid (y-log (p 2)) ∧
      p 0-(p 0+p 1)*sigmoid (y-log (p 2)) < p 0 := by
    constructor
    · have hh := mul_lt_mul_of_pos_left (sigmoid_lt_one (y-log (p 2))) (add_pos hp.1 hp.2.1)
      linarith
    · have hh := mul_pos (add_pos hp.1 hp.2.1) (sigmoid_pos (y-log (p 2)))
      linarith
  by_cases h0 : r = 0
  · subst r
    simp_rw [completed_left hk] at h
    let y := log (exp m/k)+log (k+p 1+1)
    have he : k-exp (y-log (exp m/k)) =
        p 0-(p 0+p 1)*sigmoid (y-log (p 2)) := by
      rw [← (face_obs_deriv k m y).deriv,← (logDensity_obs_deriv p y).deriv,h]
    have hh : exp (y-log (exp m/k)) = k+p 1+1 := by
      dsimp [y]
      rw [add_sub_cancel_left,exp_log (by linarith [hp.2.1])]
    rw [hh] at he
    linarith [(hs y).1]
  by_cases h1 : r = 1
  · subst r
    simp_rw [completed_right hk] at h
    let y := -(log (exp (-m)/k)+log (k+p 0+1))
    have hd := (face_obs_deriv k (-m) (-y)).comp y (hasDerivAt_id y).neg
    have hd' : HasDerivAt (fun y ↦ TrGamma.logDensity (-y) (faceParam k (-m)))
        (exp (-y-log (exp (-m)/k))-k) y := by
      convert hd using 1
      · rfl
      · ring
    have he : exp (-y-log (exp (-m)/k))-k =
        p 0-(p 0+p 1)*sigmoid (y-log (p 2)) := by
      rw [← hd'.deriv,← (logDensity_obs_deriv p y).deriv,h]
    have hh : exp (-y-log (exp (-m)/k)) = k+p 0+1 := by
      dsimp [y]
      rw [neg_neg,add_sub_cancel_left,exp_log (by linarith [hp.1])]
    rw [hh] at he
    linarith [(hs y).2]
  have hd : (r,k,m) ∈ UnivariateML.BPJoint.domain :=
    ⟨⟨lt_of_le_of_ne hc.1.1 (Ne.symm h0),lt_of_le_of_ne hc.1.2 h1⟩,hc.2⟩
  simp_rw [completed_interior hd] at h
  have he := logDensity_identifiable (unchart_mem hd) hp h
  rw [← chart_unchart hd,he]

theorem completed_ne_ae {p : Parameter} (hp : p ∈ domain) {c : Chart}
    (hc : c ∈ UnivariateML.BPJoint.completedDomain) (hne : c ≠ chart p) :
    ¬ (fun y ↦ completedLogDensity y c) =ᵐ[law p] fun y ↦ completedLogDensity y (chart p) := by
  intro h
  simp_rw [completed_chart hp] at h
  have ha := (GB2LogLaw.law_volume_ac (log (p 2)) 1 (p 0) (p 1)).ae_eq h
  have he := Measure.eq_of_ae_eq ha (completed_continuous_observation hc)
    (GB2LogLaw.continuous_logDensity _ _ _ _)
  exact hne (completed_identifiable hp hc he)

private theorem deviance_deriv {r : ℝ} (hr : r ∈ Ioo (0 : ℝ) 1) (z : ℝ) :
    HasDerivAt (UnivariateML.BPJoint.deviance r) ((exp z - 1) / (1 + r * (exp z - 1))) z := by
  have ha : 0 < r := hr.1
  have hb : 0 < 1 - r := sub_pos.mpr hr.2
  have hd : 0 < 1 + r * (exp z - 1) := by
    nlinarith [mul_pos ha (exp_pos z)]
  have h := (((((hasDerivAt_exp z).sub_const 1).const_mul r).const_add 1).log hd.ne').sub
    ((hasDerivAt_id z).const_mul r)
  convert h.div_const (r * (1 - r)) using 1
  · rfl
  · have he : 1 + r * (exp z - 1) = 1 + exp z * r - r := by ring
    rw [he] at hd ⊢
    field_simp [hd.ne', ha.ne', hb.ne']
    ring

theorem deviance_lower {r : ℝ} (hr : r ∈ Ioo (0 : ℝ) 1) (z : ℝ) :
    |z| + exp (-|z|) - 1 ≤ UnivariateML.BPJoint.deviance r z := by
  have ha : 0 < r := hr.1
  have hb : 0 < 1 - r := sub_pos.mpr hr.2
  have hd (t : ℝ) : 0 < 1 + r * (exp t - 1) := by
    nlinarith [mul_pos ha (exp_pos t)]
  have hzero : UnivariateML.BPJoint.deviance r 0 = 0 := by simp [UnivariateML.BPJoint.deviance]
  by_cases hz : 0 ≤ z
  · rw [abs_of_nonneg hz]
    let f := fun t : ℝ ↦ UnivariateML.BPJoint.deviance r t - (t + exp (-t) - 1)
    have hder (t : ℝ) : HasDerivAt f
        ((exp t - 1) / (1 + r * (exp t - 1)) - (1 - exp (-t))) t := by
      convert (deviance_deriv hr t).sub (((hasDerivAt_id t).add
        ((hasDerivAt_exp (-t)).comp t ((hasDerivAt_id t).neg))).sub_const 1) using 1
      · rfl
      · ring
    have hmono : MonotoneOn f (Ici 0) := by
      apply monotoneOn_of_deriv_nonneg (convex_Ici _)
        (fun t _ ↦ (hder t).continuousAt.continuousWithinAt)
        (fun t _ ↦ (hder t).differentiableAt.differentiableWithinAt)
      intro t ht
      have ht' : 0 ≤ t := interior_subset ht
      rw [(hder t).deriv, exp_neg]
      apply sub_nonneg.mpr
      have he : 1 - (exp t)⁻¹ = (exp t - 1) / exp t := by
        field_simp [(exp_pos t).ne']
      rw [he]
      have hx : 1 ≤ exp t := one_le_exp_iff.mpr ht'
      exact div_le_div_of_nonneg_left (sub_nonneg.mpr hx) (hd t) (by nlinarith)
    have h := hmono (show (0 : ℝ) ∈ Ici 0 from le_rfl) hz hz
    simp only [f, hzero, neg_zero, exp_zero, zero_add, sub_self] at h
    linarith
  · have hz' : z ≤ 0 := le_of_not_ge hz
    rw [abs_of_nonpos hz', neg_neg]
    let f := fun t : ℝ ↦ UnivariateML.BPJoint.deviance r t - (-t + exp t - 1)
    have hder (t : ℝ) : HasDerivAt f
        ((exp t - 1) / (1 + r * (exp t - 1)) - (-1 + exp t)) t := by
      convert (deviance_deriv hr t).sub ((((hasDerivAt_id t).neg).add
        (hasDerivAt_exp t)).sub_const 1) using 1
      rfl
    have hanti : AntitoneOn f (Iic 0) := by
      apply antitoneOn_of_deriv_nonpos (convex_Iic _)
        (fun t _ ↦ (hder t).continuousAt.continuousWithinAt)
        (fun t _ ↦ (hder t).differentiableAt.differentiableWithinAt)
      intro t ht
      have ht' : t ≤ 0 := interior_subset ht
      rw [(hder t).deriv]
      apply sub_nonpos.mpr
      have hx : exp t ≤ 1 := exp_le_one_iff.mpr ht'
      apply (div_le_iff₀ (hd t)).2
      nlinarith [mul_nonneg ha.le (sq_nonneg (exp t - 1))]
    have h := hanti hz' (show (0 : ℝ) ∈ Iic 0 from le_rfl) hz'
    simp only [f, hzero, neg_zero, exp_zero, zero_add, sub_self] at h
    linarith



open UnivariateML.BPJoint (objective peak deviance concentration)

private theorem centered_likelihood {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {r k m : ℝ} (hr : r ∈ Ioo (0 : ℝ) 1) (hk : 0 < k) :
    objective x (r, k, m) = n * peak (k / (1 - r)) (k / r) -
      k * (∑ i, deviance r (log (x i) - m)) - ∑ i, log (x i) := by
  have hr0 : 0 < r := hr.1
  have hr1 : 0 < 1 - r := sub_pos.mpr hr.2
  let p := k / (1 - r)
  let q := k / r
  let b := exp m * (1 - r) / r
  have hb : 0 < b := div_pos (mul_pos (exp_pos _) hr1) hr0
  have hsum : p + q = k / (r * (1 - r)) := by
    dsimp [p, q]
    field_simp [hr0.ne', hr1.ne']
    ring
  have hp : p / (p + q) = r := by
    rw [hsum]
    dsimp [p]
    field_simp [hk.ne', hr0.ne', hr1.ne']
  have hq : q / (p + q) = 1 - r := by
    rw [hsum]
    dsimp [q]
    field_simp [hk.ne', hr0.ne', hr1.ne']
  have hlogb : log b = m + log (1 - r) - log r := by
    dsimp [b]
    rw [log_div (mul_pos (exp_pos _) hr1).ne' hr0.ne', log_mul (exp_pos _).ne' hr1.ne',
      log_exp]
  change UnivariateML.BetaPrime.logLik x b (p, q) = _
  unfold UnivariateML.BetaPrime.logLik
  change _ = n * peak p q - k * (∑ i, deviance r (log (x i) - m)) - ∑ i, log (x i)
  rw [← show (∑ _ : Fin n, peak p q) = n * peak p q by simp, Finset.mul_sum,
    ← Finset.sum_sub_distrib, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  dsimp only [Prod.fst, Prod.snd]
  have hd : 1 + r * (exp (log (x i) - m) - 1) = (1 - r) * (1 + x i / b) := by
    rw [exp_sub, exp_log (hx i)]
    dsimp [b]
    field_simp [hr0.ne', hr1.ne', (exp_pos m).ne']
    ring
  have hz : 0 < 1 + x i / b := add_pos one_pos (div_pos (hx i) hb)
  rw [peak, hp, hq, deviance, hd, log_mul hr1.ne' hz.ne',
    log_div (hx i).ne' hb.ne', hlogb]
  dsimp [p, q]
  field_simp [hr0.ne', hr1.ne']
  ring

private theorem concentration_chart {r k : ℝ} (hr : r ∈ Ioo (0 : ℝ) 1) (hk : 0 < k) :
    concentration (k / (1 - r)) (k / r) = k := by
  unfold concentration
  field_simp [hr.1.ne', (sub_pos.mpr hr.2).ne',
    (add_pos (div_pos hk (sub_pos.mpr hr.2)) (div_pos hk hr.1)).ne']
  ring


theorem completed_upper_interior {c : Chart} (hc : c ∈ UnivariateML.BPJoint.domain) (y : ℝ) :
    completedLogDensity y c ≤ log c.2.1 -
      c.2.1*(|y-c.2.2|+exp (-|y-c.2.2|)-1) := by
  rcases c with ⟨r,k,m⟩
  have h := centered_likelihood (x := fun _ : Fin 1 ↦ exp y) (m := m)
    (fun _ ↦ exp_pos _) hc.1 hc.2.1
  have hp := UnivariateML.BPJoint.peak_le_log_concentration
    (div_pos hc.2.1 (sub_pos.mpr hc.1.2)) (div_pos hc.2.1 hc.1.1)
  rw [concentration_chart hc.1 hc.2.1] at hp
  unfold completedLogDensity UnivariateML.BPJoint.completedObjective
  rw [ite_eq_right hc.1.1.ne',ite_eq_right hc.1.2.ne,h]
  simp only [Fin.sum_univ_one,Nat.cast_one,one_mul,log_exp]
  have hd := mul_le_mul_of_nonneg_left (deviance_lower hc.1 (y-m)) hc.2.1.le
  linarith

theorem completed_upper {c : Chart} (hc : c ∈ UnivariateML.BPJoint.completedDomain) (y : ℝ) :
    completedLogDensity y c ≤ log c.2.1 := by
  rcases c with ⟨r,k,m⟩
  by_cases h0 : r = 0
  · subst r
    rw [completed_left hc.2.1]
    exact (TrGamma.logDensity_le_peak (faceParam_mem hc.2.1) y).trans (by
      simpa [faceParam] using TrGamma.peak_le_log_shape_power (faceParam_mem (m := m) hc.2.1))
  by_cases h1 : r = 1
  · subst r
    rw [completed_right hc.2.1]
    exact (TrGamma.logDensity_le_peak (faceParam_mem hc.2.1) (-y)).trans (by
      simpa [faceParam] using TrGamma.peak_le_log_shape_power (faceParam_mem (m := -m) hc.2.1))
  have hd : (r,k,m) ∈ UnivariateML.BPJoint.domain :=
    ⟨⟨lt_of_le_of_ne hc.1.1 (Ne.symm h0),lt_of_le_of_ne hc.1.2 h1⟩,hc.2⟩
  have hb := completed_upper_interior hd y
  have hnon : 0 ≤ |y-m|+exp (-|y-m|)-1 := by
    linarith [Real.add_one_le_exp (-|y-m|)]
  exact hb.trans (sub_le_self _ (mul_nonneg hc.2.1.le hnon))

theorem softplus_bounds (z : ℝ) : 0 ≤ log (1+exp z) ∧
    log (1+exp z) ≤ log 2+|z| := by
  constructor
  · exact log_nonneg (by linarith [exp_pos z])
  · have h1 : 1+exp z ≤ 2*exp |z| := by
      have h := exp_le_exp.mpr (le_abs_self z)
      have he := one_le_exp_iff.mpr (abs_nonneg z)
      linarith
    have h := log_le_log (by positivity : 0 < 1+exp z) h1
    rw [log_mul two_ne_zero (exp_ne_zero _),log_exp] at h
    exact h

theorem integrable_obs {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y : ℝ ↦ y) (law p) :=
  integrable_of_mem_interior_integrableExpSet (GB2LogLaw.expSet_interior _ one_pos hp.1 hp.2.1)

theorem integrable_logDensity {p : Parameter} (hp : p ∈ domain) (q : Parameter) :
    Integrable (fun y ↦ logDensity y q) (law p) := by
  let := law_isProbabilityMeasure hp
  have hy := integrable_obs hp
  have hz := hy.sub (integrable_const (log (q 2)))
  have hs : Integrable (fun y ↦ log (1+exp (y-log (q 2)))) (law p) := by
    refine ((integrable_const (log 2)).add hz.abs).mono' (by exact (show Measurable (fun y ↦ log (1+exp (y-log (q 2)))) from by fun_prop).aestronglyMeasurable) (ae_of_all _ fun y ↦ ?_)
    rw [Real.norm_eq_abs,abs_of_nonneg (softplus_bounds _).1]
    exact (softplus_bounds _).2
  simp_rw [logDensity,GB2LogLaw.logDensity_eq,one_mul,log_one,zero_sub]
  exact ((integrable_const (-UnivariateML.Beta.logBeta (q 0,q 1))).add
    (hz.const_mul (q 0))).sub (hs.const_mul (q 0+q 1))


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem tail_event [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ r > 0, ∃ M > 0, ∃ H : ℕ → Set Ω, Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ H n → 0 < n ∧
        r ≤ empiricalMean sample ((Ici (2:ℝ)).indicator (fun _ ↦ (1:ℝ))) n ω ∧
        r ≤ empiricalMean sample ((Iic (-2:ℝ)).indicator (fun _ ↦ (1:ℝ))) n ω ∧
        empiricalMean sample abs n ω ≤ M := by
  let := law_isProbabilityMeasure hp
  let f : ℝ → ℝ := (Ici (2:ℝ)).indicator (fun _ ↦ 1)
  let g : ℝ → ℝ := (Iic (-2:ℝ)).indicator (fun _ ↦ 1)
  have hf : Measurable f := measurable_const.indicator measurableSet_Ici
  have hg : Measurable g := measurable_const.indicator measurableSet_Iic
  have hfi : Integrable f (law p) := (integrable_const 1).indicator measurableSet_Ici
  have hgi : Integrable g (law p) := (integrable_const 1).indicator measurableSet_Iic
  have hai : Integrable (fun y : ℝ ↦ |y|) (law p) := (integrable_obs hp).abs
  have hac : (volume : Measure ℝ) ≪ law p := GB2LogLaw.law_volume_ac _ _ _ _
  have hpos (S : Set ℝ) (hS : MeasurableSet S) (hv : volume S ≠ 0) :
      0 < ∫ y, S.indicator (fun _ ↦ (1:ℝ)) y ∂law p := by
    have hm : law p S ≠ 0 := fun h ↦ hv (hac h)
    rw [integral_indicator hS]
    simp only [integral_const,smul_eq_mul,mul_one]
    change 0 < (((law p).restrict S) univ).toReal
    rw [Measure.restrict_apply MeasurableSet.univ,univ_inter]
    exact ENNReal.toReal_pos hm (measure_ne_top _ _)
  have hfpos : 0 < ∫ y, f y ∂law p := hpos _ measurableSet_Ici (by simp)
  have hgpos : 0 < ∫ y, g y ∂law p := hpos _ measurableSet_Iic (by simp)
  let r := min (∫ y, f y ∂law p) (∫ y, g y ∂law p)/2
  have hr : 0 < r := half_pos (lt_min hfpos hgpos)
  let M := (∫ y, |y| ∂law p)+1
  have hM : 0 < M := by dsimp [M]; linarith [integral_nonneg (fun y : ℝ ↦ abs_nonneg y) (μ := law p)]
  let H (n : ℕ) : Set Ω := {ω | 0 < n ∧ r < empiricalMean sample f n ω ∧
    r < empiricalMean sample g n ω ∧ empiricalMean sample abs n ω < M}
  have mm {h : ℝ → ℝ} (hh : Measurable h) (n : ℕ) : AEMeasurable (empiricalMean sample h n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hh.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  refine ⟨r,hr,M,hM,H,?_,fun n ω hw ↦ ⟨hw.1,hw.2.1.le,hw.2.2.1.le,hw.2.2.2.le⟩⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0 < n
    · have he : H n = {ω | r < empiricalMean sample f n ω} ∩
          ({ω | r < empiricalMean sample g n ω} ∩ {ω | empiricalMean sample abs n ω < M}) := by
        ext ω
        simp [H,hn]
      rw [he]
      exact (nullMeasurableSet_lt aemeasurable_const (mm hf n)).inter
        ((nullMeasurableSet_lt aemeasurable_const (mm hg n)).inter
          (nullMeasurableSet_lt (mm (by fun_prop : Measurable (abs : ℝ → ℝ)) n) aemeasurable_const))
    · simp [H,hn]
  · filter_upwards [sample.empiricalMean_tendsto_ae hf hfi,sample.empiricalMean_tendsto_ae hg hgi,
      sample.empiricalMean_tendsto_ae (by fun_prop : Measurable (abs : ℝ → ℝ)) hai] with ω h1 h2 h3
    have hfr : r < ∫ y, f y ∂law p := by dsimp [r]; linarith [min_le_left (∫ y, f y ∂law p) (∫ y, g y ∂law p)]
    have hgr : r < ∫ y, g y ∂law p := by dsimp [r]; linarith [min_le_right (∫ y, f y ∂law p) (∫ y, g y ∂law p)]
    have hMr : (∫ y, |y| ∂law p) < M := by dsimp [M]; linarith
    filter_upwards [eventually_gt_atTop (0:ℕ),h1.eventually (Ioi_mem_nhds hfr),
      h2.eventually (Ioi_mem_nhds hgr),h3.eventually (Iio_mem_nhds hMr)] with n hn ha hb hc
    exact ⟨hn,ha,hb,hc⟩

def spreadLoss (m y : ℝ) : ℝ := |y-m|+exp (-|y-m|)-1

theorem spreadLoss_nonneg (m y : ℝ) : 0 ≤ spreadLoss m y := by
  unfold spreadLoss
  linarith [add_one_le_exp (-|y-m|)]

theorem empiricalMean_const_eq {ν : Measure ℝ} (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) (c : ℝ) :
    empiricalMean sample (fun _ ↦ c) n ω = c := by
  unfold empiricalMean
  simp [smul_eq_mul]
  field_simp [show (n:ℝ) ≠ 0 by exact_mod_cast hn.ne']

theorem mean_completed_upper {ν : Measure ℝ} (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) {c : Chart} (hc : c ∈ UnivariateML.BPJoint.domain) :
    empiricalMean sample (fun y ↦ completedLogDensity y c) n ω ≤
      log c.2.1-c.2.1*empiricalMean sample (spreadLoss c.2.2) n ω := by
  have h := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s := Finset.range n)
    (fun i _ ↦ completed_upper_interior hc (sample.obs i ω))) (by positivity : 0 ≤ (n:ℝ)⁻¹)
  change (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, completedLogDensity (sample.obs i ω) c) ≤
    (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, (log c.2.1-c.2.1*spreadLoss c.2.2 (sample.obs i ω))) at h
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum] at h
  unfold empiricalMean
  simp only [smul_eq_mul]
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have he : (n:ℝ)⁻¹*((n:ℝ)*log c.2.1-c.2.1*∑ i ∈ Finset.range n, spreadLoss c.2.2 (sample.obs i ω)) =
      log c.2.1-c.2.1*((n:ℝ)⁻¹*∑ i ∈ Finset.range n, spreadLoss c.2.2 (sample.obs i ω)) := by
    field_simp
  exact h.trans_eq he

theorem mean_spread_lower {ν : Measure ℝ} (sample : IIDSample P ν)
    {n : ℕ} (ω : Ω) {r : ℝ} (m : ℝ)
    (h1 : r ≤ empiricalMean sample ((Ici (2:ℝ)).indicator (fun _ ↦ (1:ℝ))) n ω)
    (h2 : r ≤ empiricalMean sample ((Iic (-2:ℝ)).indicator (fun _ ↦ (1:ℝ))) n ω) :
    r ≤ empiricalMean sample (spreadLoss m) n ω := by
  by_cases hm : 0 ≤ m
  · apply h2.trans
    unfold empiricalMean
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    apply Finset.sum_le_sum
    intro i hi
    by_cases hy : sample.obs i ω ≤ -2
    · rw [Set.indicator_of_mem (show sample.obs i ω ∈ Iic (-2:ℝ) from hy)]
      have hab := neg_le_abs (sample.obs i ω-m)
      unfold spreadLoss
      linarith [exp_pos (-|sample.obs i ω-m|)]
    · rw [Set.indicator_of_notMem (show sample.obs i ω ∉ Iic (-2:ℝ) from hy)]
      exact spreadLoss_nonneg _ _
  · apply h1.trans
    unfold empiricalMean
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    apply Finset.sum_le_sum
    intro i hi
    by_cases hy : 2 ≤ sample.obs i ω
    · rw [Set.indicator_of_mem (show sample.obs i ω ∈ Ici (2:ℝ) from hy)]
      have hab := le_abs_self (sample.obs i ω-m)
      unfold spreadLoss
      linarith [exp_pos (-|sample.obs i ω-m|)]
    · rw [Set.indicator_of_notMem (show sample.obs i ω ∉ Ici (2:ℝ) from hy)]
      exact spreadLoss_nonneg _ _

theorem mean_spread_mode {ν : Measure ℝ} (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) (m : ℝ) {M : ℝ}
    (hM : empiricalMean sample abs n ω ≤ M) :
    |m|-M-1 ≤ empiricalMean sample (spreadLoss m) n ω := by
  have h (y : ℝ) : |m|-|y|-1 ≤ spreadLoss m y := by
    have he := abs_sub_abs_le_abs_sub m y
    rw [abs_sub_comm] at he
    unfold spreadLoss
    linarith [exp_pos (-|y-m|)]
  have hh : empiricalMean sample (fun y ↦ |m|-|y|-1) n ω ≤
      empiricalMean sample (spreadLoss m) n ω := by
    unfold empiricalMean
    exact mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ h _) (by positivity)
  have he : empiricalMean sample (fun y ↦ |m|-|y|-1) n ω =
      |m|-empiricalMean sample abs n ω-1 := by
    unfold empiricalMean
    simp only [smul_eq_mul,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one]
    field_simp [show (n:ℝ) ≠ 0 by exact_mod_cast hn.ne']
  rw [he] at hh
  linarith

def completedBox (lo hi R : ℝ) : Set Chart := Icc 0 1 ×ˢ (Icc lo hi ×ˢ Icc (-R) R)

theorem completedBox_compact (lo hi R : ℝ) : IsCompact (completedBox lo hi R) :=
  isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)

theorem completedBox_subset {lo hi R : ℝ} (hlo : 0 < lo) :
    completedBox lo hi R ⊆ UnivariateML.BPJoint.completedDomain :=
  fun _ h ↦ ⟨h.1,hlo.trans_le h.2.1.1,mem_univ _⟩

theorem chart_confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ lo hi R : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < R ∧ chart p ∈ completedBox lo hi R ∧
      ∃ δ > 0, Excludes P (meanGap sample completedLogDensity (chart p))
        (UnivariateML.BPJoint.domain \ completedBox lo hi R) δ := by
  let := law_isProbabilityMeasure hp
  obtain ⟨r,hr,M,hM,H,hH,hgood⟩ := tail_event hp sample
  let l := ∫ y, logDensity y p ∂law p
  let lo := min (exp (l-1)) ((chart p).2.1/2)
  let hi := max ((chart p).2.1+1) (max 1 ((-log (r/2)-l)/(r/2)))
  let R := max (|(chart p).2.2|+1) (M+1+max 1 ((log hi-l+1)/lo))
  have htruth := chart_mem hp
  have hkt : 0 < (chart p).2.1 := htruth.2.1
  have hlo : 0 < lo := lt_min (exp_pos _) (half_pos hkt)
  have hhi : 0 < hi := lt_of_lt_of_le (by linarith only [hkt]) (le_max_left _ _)
  have hR : 0 < R := lt_of_lt_of_le (by positivity) (le_max_left _ _)
  refine ⟨lo,hi,R,hlo,hhi,hR,?_,?_⟩
  · have hR' : |(chart p).2.2| ≤ R :=
      (le_add_of_nonneg_right zero_le_one).trans (le_max_left _ _)
    exact ⟨⟨htruth.1.1.le,htruth.1.2.le⟩,
      ⟨(min_le_right _ _).trans (by linarith only [hkt]),
        (le_add_of_nonneg_right zero_le_one).trans (le_max_left _ _)⟩,
      abs_le.mp hR'⟩
  have ht : (fun y ↦ completedLogDensity y (chart p)) = fun y ↦ logDensity y p :=
    funext (completed_chart hp)
  refine excludes_of_mean_bound sample (C := meanGap sample completedLogDensity (chart p))
    (t := fun y ↦ completedLogDensity y (chart p)) (g := fun _ ↦ l-1)
    (by rw [ht]; exact GB2LogLaw.measurable_logDensity _ _ _ _)
    (by rw [ht]; exact integrable_logDensity hp p) measurable_const
    (integrable_const _) (by rw [ht]; simp [l]) H hH ?_
  intro n ω hw c hc
  obtain ⟨hn,hr1,hr2,habs⟩ := hgood n ω hw
  have hk : 0 < c.2.1 := hc.1.2.1
  have hbound := mean_completed_upper sample hn ω hc.1
  have hspread := mean_spread_lower sample ω c.2.2 hr1 hr2
  have hmean : empiricalMean sample (fun y ↦ completedLogDensity y c) n ω ≤ l-1 := by
    by_cases hs : c.2.1 ≤ lo
    · have he := log_le_log hk (hs.trans (min_le_left _ _))
      rw [log_exp] at he
      linarith [mul_nonneg hk.le (hr.le.trans hspread)]
    by_cases hlarge : hi ≤ c.2.1
    · have he := log_le_sub_one_of_pos (mul_pos hk (half_pos hr))
      rw [log_mul hk.ne' (half_pos hr).ne'] at he
      have hcut : (-log (r/2)-l)/(r/2) ≤ c.2.1 :=
        (le_max_right _ _).trans ((le_max_right _ _).trans hlarge)
      have hcut' := (div_le_iff₀ (half_pos hr)).mp hcut
      have hg := mul_le_mul_of_nonneg_left hspread hk.le
      linarith
    have hmode : R ≤ |c.2.2| := by
      by_contra! h
      apply hc.2
      exact ⟨⟨hc.1.1.1.le,hc.1.1.2.le⟩,
        ⟨(lt_of_not_ge hs).le,(lt_of_not_ge hlarge).le⟩,abs_le.mp h.le⟩
    have hD := mean_spread_mode sample hn ω c.2.2 habs
    have hcut : M+1+max 1 ((log hi-l+1)/lo) ≤ |c.2.2| :=
      (le_max_right _ _).trans hmode
    have hD1 : 1 ≤ empiricalMean sample (spreadLoss c.2.2) n ω :=
      (le_max_left _ _).trans (by linarith)
    have hD2 : (log hi-l+1)/lo ≤ empiricalMean sample (spreadLoss c.2.2) n ω :=
      (le_max_right _ _).trans (by linarith)
    have hD3 := (div_le_iff₀ hlo).mp hD2
    have hmul := mul_le_mul_of_nonneg_right (lt_of_not_ge hs).le (by linarith : 0 ≤ empiricalMean sample (spreadLoss c.2.2) n ω)
    have hlog := log_le_log hk (lt_of_not_ge hlarge).le
    linarith
  rw [empiricalMean_const_eq sample hn ω]
  unfold meanGap
  linarith

theorem compact_chart_excludes [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {K A : Set Chart}
    (hK : IsCompact K) (hKD : K ⊆ UnivariateML.BPJoint.completedDomain)
    (ht : chart p ∈ K) (hA : IsCompact A) (hAK : A ⊆ K) (htA : chart p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap sample completedLogDensity (chart p)) A δ := by
  let := law_isProbabilityMeasure hp
  obtain ⟨M,hM⟩ := hK.bddAbove_image (continuous_fst.comp continuous_snd).continuousOn
  have hMpos : 0 < M := (hKD ht).2.1.trans_le (hM (mem_image_of_mem _ ht))
  have he : (fun y ↦ completedLogDensity y (chart p)) = fun y ↦ logDensity y p :=
    funext (completed_chart hp)
  apply BetaPrimeCommon.compact_excludes_of_rootRatio sample hA hAK ht htA
    (fun c hc ↦ (completed_continuous_observation (hKD hc)).measurable)
    (by rw [he]; exact integrable_logDensity hp p)
    (fun y ↦ (completedLogDensity_continuousOn y).mono hKD)
    (M := log M) (fun y c hc ↦ (completed_upper (hKD hc) y).trans
      (log_le_log (hKD hc).2.1 (hM (mem_image_of_mem _ hc))))
  · simp_rw [completed_chart hp]
    exact GB2LogLaw.integrable_inverse_root _ one_pos hp.1 hp.2.1
  · intro c hc
    simp_rw [completed_chart hp]
    exact ratio_normalized hp (hKD hc)
  · exact fun c hc hne ↦ completed_ne_ae hp (hKD hc) hne

theorem continuousOn_chart : ContinuousOn chart domain := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousOn (s := domain)
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousOn (s := domain)
  have h2 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousOn (s := domain)
  have hs (p : Parameter) (hp : p ∈ domain) : p 0+p 1 ≠ 0 := (add_pos hp.1 hp.2.1).ne'
  exact (h0.div (h0.add h1) hs).prodMk
    (((h0.mul h1).div (h0.add h1) hs).prodMk
      ((h2.log (fun p hp ↦ hp.2.2.ne')).add
        ((h0.div h1 (fun p hp ↦ hp.2.1.ne')).log
          (fun p hp ↦ (div_pos hp.1 hp.2.1).ne'))))

theorem meanGap_eq_chart {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (sample : IIDSample P (law p)) (n : ℕ) (ω : Ω) :
    meanGap sample logDensity p n ω q =
      meanGap sample completedLogDensity (chart p) n ω (chart q) := by
  unfold meanGap
  simp_rw [completed_chart hp,completed_chart hq]

theorem confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ p ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap sample logDensity p) (domain \ K) δ := by
  obtain ⟨lo,hi,R,hlo,hhi,hR,ht,δ,hδ,hE⟩ := chart_confine hp sample
  let C := completedBox lo hi R
  let r₀ := (chart p).1/2
  let r₁ := (1+(chart p).1)/2
  have hp' := chart_mem hp
  have hr : 0 < (chart p).1 := hp'.1.1
  have hr' : (chart p).1 < 1 := hp'.1.2
  have hr₀ : 0 < r₀ := half_pos hr
  have hr₁ : r₁ < 1 := by dsimp [r₁]; linarith
  let A := C ∩ {c : Chart | c.1 ≤ r₀ ∨ r₁ ≤ c.1}
  have hC := completedBox_compact lo hi R
  have hA : IsCompact A := hC.inter_right
    ((isClosed_le continuous_fst continuous_const).union (isClosed_le continuous_const continuous_fst))
  have htA : chart p ∉ A := by
    intro h
    rcases h.2 with h | h
    · change (chart p).1 ≤ r₀ at h
      dsimp [r₀] at h
      linarith
    · change r₁ ≤ (chart p).1 at h
      dsimp [r₁] at h
      linarith
  obtain ⟨d,hd,hF⟩ := compact_chart_excludes hp sample hC
    (completedBox_subset hlo) ht hA inter_subset_left htA
  let D : Set Chart := Icc r₀ r₁ ×ˢ (Icc lo hi ×ˢ Icc (-R) R)
  have hD : IsCompact D := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hDi : D ⊆ UnivariateML.BPJoint.domain :=
    fun c hc ↦ ⟨⟨hr₀.trans_le hc.1.1,hc.1.2.trans_lt hr₁⟩,
      hlo.trans_le hc.2.1.1,mem_univ _⟩
  have hK : IsCompact (unchart '' D) := hD.image_of_continuousOn (continuousOn_unchart.mono hDi)
  have htD : chart p ∈ D := by
    exact ⟨⟨by dsimp [r₀]; linarith,by dsimp [r₁]; linarith⟩,ht.2⟩
  refine ⟨unchart '' D,hK,?_,⟨chart p,htD,unchart_chart hp⟩,
    min δ d,lt_min hδ hd,?_⟩
  · rintro q ⟨c,hc,rfl⟩
    exact unchart_mem (hDi hc)
  · obtain ⟨G,hG,hbound⟩ := hE.union hF
    refine ⟨G,hG,?_⟩
    intro n ω hw q hq
    rw [meanGap_eq_chart hp hq.1]
    apply hbound n ω hw (chart q)
    by_cases h : chart q ∈ C
    · apply Or.inr
      refine ⟨h,?_⟩
      change (chart q).1 ≤ r₀ ∨ r₁ ≤ (chart q).1
      by_contra! hh
      apply hq.2
      exact ⟨chart q,⟨⟨hh.1.le,hh.2.le⟩,h.2⟩,unchart_chart hq.1⟩
    · exact Or.inl ⟨chart_mem hq.1,h⟩

theorem compact_excludes [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {K A : Set Parameter}
    (hK : IsCompact K) (hKD : K ⊆ domain) (ht : p ∈ K) (hA : IsCompact A)
    (hAK : A ⊆ K) (htA : p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p) A δ := by
  have hKc := hK.image_of_continuousOn (continuousOn_chart.mono hKD)
  have hAc := hA.image_of_continuousOn (continuousOn_chart.mono (hAK.trans hKD))
  have hKcD : chart '' K ⊆ UnivariateML.BPJoint.completedDomain := by
    rintro c ⟨q,hq,rfl⟩
    have h := chart_mem (hKD hq)
    exact ⟨⟨h.1.1.le,h.1.2.le⟩,h.2⟩
  have htAc : chart p ∉ chart '' A := by
    rintro ⟨q,hq,he⟩
    apply htA
    have hh := congrArg unchart he
    rw [unchart_chart (hKD (hAK hq)),unchart_chart hp] at hh
    exact hh ▸ hq
  obtain ⟨δ,hδ,G,hG,hE⟩ := compact_chart_excludes hp sample hKc hKcD
    (mem_image_of_mem _ ht) hAc (image_mono hAK) htAc
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n ω hw q hq
  rw [meanGap_eq_chart hp (hKD (hAK hq))]
  exact hE n ω hw _ (mem_image_of_mem _ hq)

theorem consistent_near [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  obtain ⟨K,hK,hKD,ht,hE⟩ := confine hp sample
  apply consistent_of_positive_excludes m hE _ hs hfit
  intro ε hε
  apply compact_excludes hp sample hK hKD ht
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist p p at hh
  rw [dist_self] at hh
  exact hε.not_ge hh

theorem consistent [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) : Consistent P m.estimate p := by
  apply consistent_near hp sample m (slack := fun _ _ ↦ 0)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [hε.not_ge])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨hf.1,?_⟩
  have h := hf.2 hp
  unfold sampleLogLikelihood at h
  unfold meanGap empiricalMean
  simpa [smul_eq_mul,sub_nonpos] using
    mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)

end
end Asymptotics.BetaPrime
