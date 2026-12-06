module

public import Asymptotics.Families.GB2LocalDerivatives
public import Asymptotics.Families.GammaRatioSeam
public import Asymptotics.Families.BetaPrimeCommon
public import Asymptotics.ExpFamily.DataTransform
import all Asymptotics.Families.GammaRatioSeam
import all UnivariateML.Family.GBTGB2
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal ContDiff

namespace Asymptotics.GB2GammaCompletion
noncomputable section
open GB2

/-- Power, bounded lower shape, log-mode, inverse upper shape. -/
abbrev Chart := ℝ×ℝ×ℝ×ℝ
def domain : Set Chart := {z | 0<z.1 ∧ 0<z.2.1 ∧ 0≤z.2.2.2}
def gammaParam (z : Chart) : TrGamma.Parameter :=
  !₂[z.2.1,z.1,exp (z.2.2.1-log z.2.1/z.1)]
def finiteParam (z : Chart) : Parameter :=
  !₂[z.1,z.2.1,(z.2.2.2)⁻¹,exp (z.2.2.1-log (z.2.1*z.2.2.2)/z.1)]
def Y (z : Chart) (y : ℝ) := z.2.1*exp (z.1*(y-z.2.2.1))
def baseLog (y : ℝ) (z : Chart) :=
  log z.1-log (Gamma z.2.1)+z.2.1*(log z.2.1+z.1*(y-z.2.2.1))-Y z y
def L (y : ℝ) (z : Chart) :=
  baseLog y z+GammaRatioSeam.ratioExt z.2.1 z.2.2.2+
    GammaRatioSeam.kernelExt z.2.1 (Y z y) z.2.2.2

theorem gamma_mem {z : Chart} (hz : z∈domain) : gammaParam z∈TrGamma.domain :=
  ⟨hz.2.1,hz.1,exp_pos _⟩

theorem finite_mem {z : Chart} (hz : z∈domain) (ht : 0<z.2.2.2) :
    finiteParam z∈GB2.domain := ⟨hz.1,hz.2.1,inv_pos.mpr ht,exp_pos _⟩

theorem baseLog_eq {z : Chart} (hz : z∈domain) (y : ℝ) :
    baseLog y z=TrGamma.logDensity y (gammaParam z) := by
  unfold baseLog TrGamma.logDensity UnivariateML.TransformedGamma.loss gammaParam Y
  change _=log z.1-log (Gamma z.2.1)-
    (exp (z.1*(y-log (exp (z.2.2.1-log z.2.1/z.1))))-
      z.2.1*(z.1*(y-log (exp (z.2.2.1-log z.2.1/z.1)))))
  rw [log_exp,show z.1*(y-(z.2.2.1-log z.2.1/z.1))=
      log z.2.1+z.1*(y-z.2.2.1) by field_simp [hz.1.ne']; ring,
    exp_add,exp_log hz.2.1]
  ring

theorem face_eq {z : Chart} (hz : z∈domain) (ht : z.2.2.2=0) (y : ℝ) :
    L y z=TrGamma.logDensity y (gammaParam z) := by
  unfold L
  rw [ht,GammaRatioSeam.ratioExt_zero,GammaRatioSeam.kernelExt_zero,add_zero,add_zero,
    baseLog_eq hz]

theorem finite_eq {z : Chart} (hz : z∈domain) (ht : 0<z.2.2.2) (y : ℝ) :
    L y z=GB2.logDensity y (finiteParam z) := by
  let a := z.1
  let p := z.2.1
  let m := z.2.2.1
  let t := z.2.2.2
  have ha : 0<a := hz.1
  have hp : 0<p := hz.2.1
  have ht' : 0<t := ht
  have hy : 0<Y z y := by unfold Y; exact mul_pos hp (exp_pos _)
  unfold L
  rw [GammaRatioSeam.ratioExt_identity hp ht',GammaRatioSeam.kernelExt_identity hy ht']
  change baseLog y z+(log (Gamma (t⁻¹+p))-log (Gamma t⁻¹)-p*log t⁻¹)+
    (-(t⁻¹+p)*log (1+t*Y z y)+Y z y)=_
  unfold GB2.logDensity
  rw [GB2LogLaw.logDensity_eq]
  change _=log a-UnivariateML.Beta.logBeta (p,t⁻¹)+
    p*(a*(y-log (exp (m-log (p*t)/a))))-
      (p+t⁻¹)*log (1+exp (a*(y-log (exp (m-log (p*t)/a)))))
  rw [log_exp,show a*(y-(m-log (p*t)/a))=log (p*t)+a*(y-m) by field_simp [ha.ne']; ring,
    exp_add,exp_log (mul_pos hp ht'),log_mul hp.ne' ht'.ne',log_inv]
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
  rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos (inv_pos.mpr ht'))).ne'
    (Gamma_pos_of_pos (add_pos hp (inv_pos.mpr ht'))).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos (inv_pos.mpr ht')).ne',
    add_comm p t⁻¹]
  unfold baseLog Y
  rw [show p*t*exp (a*(y-m))=t*(p*exp (a*(y-m))) by ring]
  ring

theorem continuousOn_L (y : ℝ) : ContinuousOn (L y) domain := by
  intro z hz
  have ha : 0<z.1 := hz.1
  have hp : 0<z.2.1 := hz.2.1
  have ht : 0≤z.2.2.2 := hz.2.2
  have hY : 0<Y z y := mul_pos hp (exp_pos _)
  have hcY : Continuous (fun z : Chart ↦ Y z y) := by unfold Y; fun_prop
  have hG : ContinuousAt (fun z : Chart ↦ Gamma z.2.1) z :=
    (hasDerivAt_Gamma_of_pos hp).continuousAt.comp (x:=z) (f:=fun w : Chart ↦ w.2.1)
      (by fun_prop)
  have hb : ContinuousAt (baseLog y) z := by
    unfold baseLog
    fun_prop (disch := first | exact hG | exact ha.ne' | exact hp.ne' | exact (Gamma_pos_of_pos hp).ne')
  have hr := (GammaRatioSeam.contDiffAt_ratioExt (z.2.1,z.2.2.2)
    (by positivity : 0<1+z.2.1*z.2.2.2)).continuousAt
  have hk := (GammaRatioSeam.contDiffAt_kernelExt (z.2.1,Y z y,z.2.2.2)
    (by positivity : 0<1+z.2.2.2*Y z y)).continuousAt
  unfold L
  exact (hb.add (hr.comp (x:=z) (f:=fun z : Chart ↦ (z.2.1,z.2.2.2)) (by fun_prop))).add
    (hk.comp (x:=z) (f:=fun z : Chart ↦ (z.2.1,Y z y,z.2.2.2)) (by fun_prop))
    |>.continuousWithinAt

theorem continuous_observation {z : Chart} (hz : z∈domain) : Continuous (fun y ↦ L y z) := by
  rcases hz.2.2.eq_or_lt with ht|ht
  · simp_rw [face_eq hz ht.symm]
    exact TrGamma.continuous_logDensity _
  · simp_rw [finite_eq hz ht]
    exact GB2LogLaw.continuous_logDensity _ _ _ _

theorem normalized {z : Chart} (hz : z∈domain) :
    (∫⁻ y, ENNReal.ofReal (exp (L y z)))=1 := by
  rcases hz.2.2.eq_or_lt with ht|ht
  · simp_rw [face_eq hz ht.symm]
    have h := (TrGamma.law_isProbabilityMeasure (gamma_mem hz)).measure_univ
    rw [TrGamma.law_eq_withDensity (gamma_mem hz),withDensity_apply _ MeasurableSet.univ,
      Measure.restrict_univ] at h
    exact h
  · simp_rw [finite_eq hz ht]
    exact GB2LogLaw.density_normalized _ hz.1 hz.2.1 (inv_pos.mpr ht)

theorem log_upper {z : Chart} (hz : z∈domain) (y : ℝ) : L y z≤log (z.1*z.2.1) := by
  rcases hz.2.2.eq_or_lt with ht|ht
  · let f (s : ℝ) := L y (z.1,z.2.1,z.2.2.1,s)
    have hf : ContinuousWithinAt f (Ici 0) 0 := by
      have hc : Continuous (fun s : ℝ ↦ (z.1,z.2.1,z.2.2.1,s)) := by fun_prop
      have hmaps : MapsTo (fun s : ℝ ↦ (z.1,z.2.1,z.2.2.1,s)) (Ici 0) domain :=
        fun s hs ↦ ⟨hz.1,hz.2.1,hs⟩
      exact ((continuousOn_L y).comp hc.continuousOn hmaps) 0 (by simp)
    have hlim : Tendsto f (𝓝[>] (0:ℝ)) (𝓝 (f 0)) :=
      hf.mono (Ioi_subset_Ici_self)
    have hle : ∀ᶠ s in 𝓝[>] (0:ℝ),f s≤log (z.1*z.2.1) := by
      filter_upwards [self_mem_nhdsWithin] with s hs
      have hz' : (z.1,z.2.1,z.2.2.1,s)∈domain := ⟨hz.1,hz.2.1,hs.le⟩
      unfold f
      rw [finite_eq hz' hs]
      exact (GB2.logDensity_le_tail_rates (finite_mem hz' hs) y).1
    have hh := le_of_tendsto hlim hle
    have he : (z.1,z.2.1,z.2.2.1,0)=z := by rw [ht]
    simpa only [f,he] using hh
  · rw [finite_eq hz ht]
    exact (GB2.logDensity_le_tail_rates (finite_mem hz ht) y).1

theorem face_distinct {p : Parameter} (hp : p∈GB2.domain)
    {z : Chart} (hz : z∈domain) (ht : z.2.2.2=0) :
    ¬ (fun y ↦ L y z)=fun y ↦ GB2.logDensity y p := by
  intro he
  have he' : (fun y ↦ baseLog y z)=fun y ↦ GB2.logDensity y p := by
    funext y
    have hh := congrFun he y
    unfold L at hh
    rw [ht,GammaRatioSeam.ratioExt_zero,GammaRatioSeam.kernelExt_zero,add_zero,add_zero] at hh
    exact hh
  let y := z.2.2.1+log (1+(p 0*p 2+1)/(z.1*z.2.1))/z.1
  have heY : Y z y=z.2.1*(1+(p 0*p 2+1)/(z.1*z.2.1)) := by
    unfold Y y
    have h : 0<1+(p 0*p 2+1)/(z.1*z.2.1) := by
      have h1 := hp.1; have h2 := hp.2.2.1
      have ha := hz.1; have hb := hz.2.1
      positivity
    rw [show z.1*(z.2.2.1+log (1+(p 0*p 2+1)/(z.1*z.2.1))/z.1-z.2.2.1)=
      log (1+(p 0*p 2+1)/(z.1*z.2.1)) by field_simp [hz.1.ne']; ring,exp_log h]
  have hd : HasDerivAt (fun y ↦ baseLog y z) (z.2.1*z.1-z.1*Y z y) y := by
    have h := (((hasDerivAt_id y).sub_const z.2.2.1).const_mul z.1)
    have hA := ((h.const_add (log z.2.1)).const_mul z.2.1).const_add (log z.1-log (Gamma z.2.1))
    have hB := h.exp.const_mul z.2.1
    convert hA.sub hB using 1
    · rfl
    · unfold Y
      simp [id_eq]
      ring
  rw [he'] at hd
  have hh := hd.unique (GB2.hasDerivAt_observation y p)
  unfold GB2.obsDerivative at hh
  rw [heY] at hh
  have hEq : z.2.1*z.1-z.1*(z.2.1*(1+(p 0*p 2+1)/(z.1*z.2.1)))=-(p 0*p 2+1) := by
    field_simp [hz.1.ne',hz.2.1.ne']
    ring
  rw [hEq] at hh
  have h := mul_le_mul_of_nonneg_left (sigmoid_le_one (p 0*(y-log (p 3))))
    (mul_pos hp.1 (add_pos hp.2.1 hp.2.2.1)).le
  nlinarith only [hh,h]

def box (a A b B M T : ℝ) : Set Chart :=
  Icc a A ×ˢ (Icc b B ×ˢ (Icc (-M) M ×ˢ Icc 0 T))

def comparison (p : Parameter) (y : ℝ) (z : Chart) : ℝ :=
  if z=(0,0,0,0) then GB2.logDensity y p else L y z

theorem box_compact (a A b B M T : ℝ) : IsCompact (box a A b B M T) :=
  isCompact_Icc.prod (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))

theorem box_subset {a A b B M T : ℝ} (ha : 0<a) (hb : 0<b) :
    box a A b B M T⊆domain :=
  fun _ hz ↦ ⟨ha.trans_le hz.1.1,hb.trans_le hz.2.1.1,hz.2.2.2.1⟩

theorem box_zero_notMem {a A b B M T : ℝ} (ha : 0<a) :
    (0,0,0,0)∉box a A b B M T := by
  intro h
  exact ha.not_ge h.1.1

theorem comparison_truth (p : Parameter) (y : ℝ) :
    comparison p y (0,0,0,0)=GB2.logDensity y p := by simp [comparison]

theorem comparison_eq {a A b B M T : ℝ} (ha : 0<a) {z : Chart}
    (hz : z∈box a A b B M T) (p : Parameter) (y : ℝ) : comparison p y z=L y z := by
  have hne : z≠(0,0,0,0) := by
    intro h
    exact box_zero_notMem ha (h ▸ hz)
  simp [comparison,hne]

theorem comparison_ratio {p : Parameter} (hp : p∈GB2.domain) {z : Chart}
    (hm : Continuous (fun y ↦ comparison p y z))
    (hn : (∫⁻ y,ENNReal.ofReal (exp (comparison p y z)))=1) :
    Integrable (fun y ↦ exp (comparison p y z-comparison p y (0,0,0,0))) (law p) ∧
      (∫ y,exp (comparison p y z-comparison p y (0,0,0,0)) ∂law p)=1 := by
  let g (y : ℝ) := exp (comparison p y z-GB2.logDensity y p)
  have hmeas : Measurable g := (continuous_exp.comp (hm.sub (GB2LogLaw.continuous_logDensity _ _ _ _))).measurable
  have hlin : (∫⁻ y,ENNReal.ofReal (g y) ∂law p)=1 := by
    unfold law GB2LogLaw.law
    rw [lintegral_withDensity_eq_lintegral_mul _ (GB2LogLaw.measurable_logDensity _ _ _ _).exp.ennreal_ofReal
      hmeas.ennreal_ofReal,← hn]
    apply lintegral_congr
    intro y
    rw [Pi.mul_apply,← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
    congr 2
    unfold GB2.logDensity
    ring
  have hi : Integrable g (law p) := (lintegral_ofReal_ne_top_iff_integrable
    hmeas.aestronglyMeasurable (ae_of_all _ fun y ↦ (exp_pos _).le)).mp (hlin ▸ ENNReal.one_ne_top)
  have hmean : (∫ y,g y ∂law p)=1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun y ↦ (exp_pos _).le)
      hmeas.aestronglyMeasurable,hlin,ENNReal.toReal_one]
  simpa only [comparison_truth] using And.intro hi hmean

/-- Uniform negative population separation on the whole trimmed gamma
collar, including inverse upper shape zero. Cross log-likelihood
integrability is not a hypothesis. -/
theorem compact_collar_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈GB2.domain)
    (s : IIDSample P (law p)) {a A b B M T : ℝ}
    (ha : 0<a) (hb : 0<b) (hA : 0<A) (hB : 0<B)
    (hT : T<(p 2)⁻¹) :
    ∃ δ>0,Excludes P (meanGap s (comparison p) (0,0,0,0)) (box a A b B M T) δ := by
  let := law_isProbabilityMeasure hp
  let C := box a A b B M T
  let K := ({(0,0,0,0)} : Set Chart)∪C
  have hC : IsCompact C := box_compact _ _ _ _ _ _
  have hCD : C⊆domain := box_subset ha hb
  have h0 : (0,0,0,0)∉C := box_zero_notMem ha
  have ht (y : ℝ) : comparison p y (0,0,0,0)=GB2.logDensity y p := comparison_truth _ _
  have hcont (z : Chart) (hz : z∈K) : Continuous (fun y ↦ comparison p y z) := by
    rcases hz with hz|hz
    · have he : z=(0,0,0,0) := hz
      rw [he]
      simp_rw [comparison_truth]
      exact GB2LogLaw.continuous_logDensity _ _ _ _
    · simp_rw [comparison_eq ha hz]
      exact continuous_observation (hCD hz)
  refine BetaPrimeCommon.compact_excludes_of_rootRatio s hC (subset_union_right : C⊆K)
    (Or.inl rfl) h0 (fun z hz ↦ (hcont z hz).measurable) ?_ ?_
    (M:=max (log (p 0*p 1)) (log (A*B))) ?_ ?_ ?_ ?_
  · simp_rw [ht]
    exact integrable_logDensity hp hp
  · intro y
    apply ContinuousOn.union_of_isClosed _ _ isClosed_singleton hC.isClosed
    · exact continuousOn_singleton _ _
    · exact ((continuousOn_L y).mono hCD).congr (fun z hz ↦ comparison_eq ha hz p y)
  · intro y z hz
    rcases hz with hz|hz
    · have he : z=(0,0,0,0) := hz
      rw [he,ht]
      exact (logDensity_le_tail_rates hp y).1.trans (le_max_left _ _)
    · rw [comparison_eq ha hz]
      exact (log_upper (hCD hz) y).trans
        ((log_le_log (mul_pos (hCD hz).1 (hCD hz).2.1)
          (mul_le_mul hz.1.2 hz.2.1.2 (hCD hz).2.1.le hA.le)).trans (le_max_right _ _))
  · simp_rw [ht]
    exact GB2LogLaw.integrable_inverse_root _ hp.1 hp.2.1 hp.2.2.1
  · intro z hz
    apply comparison_ratio hp (hcont z hz)
    rcases hz with hz|hz
    · have he : z=(0,0,0,0) := hz
      rw [he]
      simp_rw [comparison_truth]
      exact GB2LogLaw.density_normalized _ hp.1 hp.2.1 hp.2.2.1
    · simp_rw [comparison_eq ha hz]
      exact normalized (hCD hz)
  · intro z hz hne hh
    have hzC : z∈C := hz.resolve_left (fun h ↦ hne h)
    have he := Measure.eq_of_ae_eq ((GB2LogLaw.law_volume_ac _ _ _ _).ae_eq hh)
      (hcont z hz) (hcont _ (Or.inl rfl))
    have he' : (fun y ↦ L y z)=fun y ↦ GB2.logDensity y p := by
      funext y
      have h := congrFun he y
      rw [comparison_eq ha hzC,ht] at h
      exact h
    rcases (hCD hzC).2.2.eq_or_lt with ht'|ht'
    · exact face_distinct hp (hCD hzC) ht'.symm he'
    · simp_rw [finite_eq (hCD hzC) ht'] at he'
      have hpz := GB2.identifiable (finite_mem (hCD hzC) ht') hp he'
      have heq : (z.2.2.2)⁻¹=p 2 := congrArg (fun p : Parameter ↦ p 2) hpz
      have hInv : z.2.2.2=(p 2)⁻¹ := by rw [← heq,inv_inv]
      exact (hzC.2.2.2.2.trans_lt hT).ne hInv

def encode (p : Parameter) : Chart :=
  (p 0,p 1,log (p 3)+log (p 1/p 2)/p 0,(p 2)⁻¹)

theorem encode_mem {p : Parameter} (hp : p∈GB2.domain) : encode p∈domain :=
  ⟨hp.1,hp.2.1,(inv_pos.mpr hp.2.2.1).le⟩

theorem finite_encode {p : Parameter} (hp : p∈GB2.domain) : finiteParam (encode p)=p := by
  ext i
  fin_cases i
  · rfl
  · rfl
  · change ((p 2)⁻¹)⁻¹=p 2
    rw [inv_inv]
  · change exp (log (p 3)+log (p 1/p 2)/p 0-log (p 1*(p 2)⁻¹)/p 0)=p 3
    rw [← div_eq_mul_inv,add_sub_cancel_right,exp_log hp.2.2.2]

theorem excludes_gamma_collar {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈GB2.domain)
    (s : IIDSample P (law p)) {a A b B M T : ℝ}
    (ha : 0<a) (hb : 0<b) (hA : 0<A) (hB : 0<B) (hT : T<(p 2)⁻¹) :
    ∃ δ>0,Excludes P (meanGap s GB2.logDensity p)
      {q∈GB2.domain | encode q∈box a A b B M T} δ := by
  obtain ⟨δ,hδ,G,hG,hgood⟩ := compact_collar_exclusion hp s (M:=M) ha hb hA hB hT
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  have h := hgood n w hw (encode q) hq.2
  have he (y : ℝ) : comparison p y (encode q)=GB2.logDensity y q := by
    rw [comparison_eq ha hq.2,finite_eq (encode_mem hq.1) (inv_pos.mpr hq.1.2.2.1),finite_encode hq.1]
  unfold meanGap at h ⊢
  simpa only [comparison_truth,he] using h

def reflect (p : Parameter) : Parameter := !₂[p 0,p 2,p 1,(p 3)⁻¹]

theorem reflect_mem {p : Parameter} (hp : p∈GB2.domain) :
    reflect p∈GB2.domain := ⟨hp.1,hp.2.2.1,hp.2.1,inv_pos.mpr hp.2.2.2⟩

theorem reflect_logDensity (p : Parameter) (y : ℝ) :
    GB2.logDensity (-y) (reflect p)=GB2.logDensity y p := by
  unfold GB2.logDensity reflect
  change GB2LogLaw.logDensity (log (p 3)⁻¹) (p 0) (p 2) (p 1) (-y)=_
  rw [log_inv]
  exact UnivariateML.GBTGB2.logDensity_reflect _ _ _ _ _

theorem reflect_encode {p : Parameter} (hp : p∈GB2.domain) :
    encode (reflect p)=(p 0,p 2,-(encode p).2.2.1,(p 1)⁻¹) := by
  unfold encode reflect
  congr 1
  apply Prod.ext
  · rfl
  · apply Prod.ext
    · change log (p 3)⁻¹+log (p 2/p 1)/p 0=-(log (p 3)+log (p 1/p 2)/p 0)
      rw [log_inv,log_div hp.2.2.1.ne' hp.2.1.ne',log_div hp.2.1.ne' hp.2.2.1.ne']
      ring
    · rfl

theorem reflect_law (p : Parameter) :
    (law p).map (fun y : ℝ ↦ -y)=law (reflect p) := by
  ext S hS
  rw [law,GB2LogLaw.law,Measure.map_apply measurable_neg hS,
    withDensity_apply _ (measurable_neg hS),law,GB2LogLaw.law,withDensity_apply _ hS]
  have h := Measure.measurePreserving_neg (volume : Measure ℝ)
  rw [← h.map_eq,setLIntegral_map hS
    ((GB2LogLaw.measurable_logDensity _ _ _ _).exp.ennreal_ofReal) measurable_neg,h.map_eq]
  apply lintegral_congr
  intro y
  change ENNReal.ofReal (exp (GB2.logDensity y p))=
    ENNReal.ofReal (exp (GB2.logDensity (-y) (reflect p)))
  rw [reflect_logDensity]

def reflectedSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : Parameter} (s : IIDSample P (law p)) :
    IIDSample P (law (reflect p)) where
  obs i := fun w ↦ -s.obs i w
  independent := s.independent.comp (fun _ y ↦ -y) (fun _ ↦ measurable_neg)
  law i := by
    have h := (s.mapObservations (e:=fun y : ℝ ↦ -y) measurable_neg).law i
    change HasLaw ((fun y : ℝ ↦ -y) ∘ s.obs i) ((law p).map (fun y : ℝ ↦ -y)) P at h
    rw [reflect_law p] at h
    exact h

theorem reflected_gap {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p q : Parameter} (s : IIDSample P (law p)) (n : ℕ) (w : Ω) :
    meanGap (reflectedSample s) GB2.logDensity (reflect p) n w (reflect q)=
      meanGap s GB2.logDensity p n w q := by
  unfold meanGap empiricalMean
  simp only [reflectedSample,reflect_logDensity]

theorem excludes_reflected_gamma_collar {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈GB2.domain)
    (s : IIDSample P (law p)) {a A b B M T : ℝ}
    (ha : 0<a) (hb : 0<b) (hA : 0<A) (hB : 0<B) (hT : T<(p 1)⁻¹) :
    ∃ δ>0,Excludes P (meanGap s GB2.logDensity p)
      {q∈GB2.domain | encode (reflect q)∈box a A b B M T} δ := by
  obtain ⟨δ,hδ,G,hG,hgood⟩ :=
    excludes_gamma_collar (reflect_mem hp) (reflectedSample s) (M:=M) ha hb hA hB hT
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  exact (reflected_gap s n w) ▸ hgood n w hw (reflect q) ⟨reflect_mem hq.1,hq.2⟩

end
end Asymptotics.GB2GammaCompletion
end
