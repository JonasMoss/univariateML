module

public import Asymptotics.Families.GB2GammaCompletion
public import Asymptotics.Families.GB2DoubleParetoEnvelope
public import Asymptotics.Families.TrGammaSmallPower
public import Asymptotics.Families.GammaFaceLimit
import all UnivariateML.Family.GBTGB2
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GB2GammaTruth
noncomputable section
open GB2GammaCompletion

theorem inverse_root_integrable {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) :
    Integrable (fun y ↦ exp (-TrGamma.logDensity y p/2)) (TrGamma.law p) := by
  let q : TrGamma.Parameter := !₂[p 0/2,p 1,exp (log (p 2)+log 2/p 1)]
  have hq : q∈TrGamma.domain := ⟨half_pos hp.1,hp.2.1,exp_pos _⟩
  let C := (log (p 1)-log (Gamma (p 0)))/2-
    (log (p 1)-log (Gamma (p 0/2)))+p 0*log 2/2
  have he (y : ℝ) : TrGamma.logDensity y p-TrGamma.logDensity y p/2 =
      C+TrGamma.logDensity y q := by
    unfold TrGamma.logDensity UnivariateML.TransformedGamma.loss C q
    change _ = _ + (log (p 1)-log (Gamma (p 0/2))-
      (exp (p 1*(y-log (exp (log (p 2)+log 2/p 1))))-
        p 0/2*(p 1*(y-log (exp (log (p 2)+log 2/p 1)))))) 
    rw [log_exp,show p 1*(y-(log (p 2)+log 2/p 1))=
      p 1*(y-log (p 2))-log 2 by field_simp [hp.2.1.ne']; ring,exp_sub,exp_log (by norm_num : (0:ℝ)<2)]
    ring
  have hmeas := ((TrGamma.measurable_logDensity p).neg.div_const 2).exp
  apply (lintegral_ofReal_ne_top_iff_integrable hmeas.aestronglyMeasurable
    (ae_of_all _ fun y ↦ (exp_pos _).le)).mp
  rw [TrGamma.law_eq_withDensity hp,lintegral_withDensity_eq_lintegral_mul _
    (TrGamma.measurable_logDensity p).exp.ennreal_ofReal hmeas.ennreal_ofReal]
  have hnorm : (∫⁻ y,ENNReal.ofReal (exp (TrGamma.logDensity y q)))=1 := by
    have h := (TrGamma.law_isProbabilityMeasure hq).measure_univ
    rw [TrGamma.law_eq_withDensity hq,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
    exact h
  have hh (y : ℝ) : ENNReal.ofReal (exp (TrGamma.logDensity y p))*
      ENNReal.ofReal (exp (-TrGamma.logDensity y p/2))=
      ENNReal.ofReal (exp C)*ENNReal.ofReal (exp (TrGamma.logDensity y q)) := by
    rw [← ENNReal.ofReal_mul (exp_pos _).le,← exp_add,show
      TrGamma.logDensity y p+ -TrGamma.logDensity y p/2=
        TrGamma.logDensity y p-TrGamma.logDensity y p/2 by ring,he,exp_add,ENNReal.ofReal_mul (exp_pos _).le]
  change (∫⁻ y,ENNReal.ofReal (exp (TrGamma.logDensity y p))*ENNReal.ofReal (exp (-TrGamma.logDensity y p/2)))≠⊤
  simp_rw [hh]
  rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top,hnorm,mul_one]
  exact ENNReal.ofReal_ne_top

theorem normalized_ratio {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {F : ℝ→ℝ} (hF : Measurable F) (hn : (∫⁻ y,ENNReal.ofReal (exp (F y)))=1) :
    Integrable (fun y ↦ exp (F y-TrGamma.logDensity y p)) (TrGamma.law p) ∧
      (∫ y,exp (F y-TrGamma.logDensity y p) ∂TrGamma.law p)=1 := by
  let g (y : ℝ) := exp (F y-TrGamma.logDensity y p)
  have hm : Measurable g := (hF.sub (TrGamma.measurable_logDensity p)).exp
  have hl : (∫⁻ y,ENNReal.ofReal (g y) ∂TrGamma.law p)=1 := by
    rw [TrGamma.law_eq_withDensity hp,lintegral_withDensity_eq_lintegral_mul _
      (TrGamma.measurable_logDensity p).exp.ennreal_ofReal hm.ennreal_ofReal,← hn]
    apply lintegral_congr
    intro y
    rw [Pi.mul_apply,← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
    congr 2
    ring
  have hi : Integrable g (TrGamma.law p) := (lintegral_ofReal_ne_top_iff_integrable
    hm.aestronglyMeasurable (ae_of_all _ fun y ↦ (exp_pos _).le)).mp (hl ▸ ENNReal.one_ne_top)
  have hmean : (∫ y,g y ∂TrGamma.law p)=1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
      hm.aestronglyMeasurable,hl,ENNReal.toReal_one]
  exact ⟨hi,hmean⟩

theorem truth_normalized {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) :
    (∫⁻ y,ENNReal.ofReal (exp (TrGamma.logDensity y p)))=1 := by
  have h := (TrGamma.law_isProbabilityMeasure hp).measure_univ
  rw [TrGamma.law_eq_withDensity hp,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  exact h

theorem truth_deriv (p : TrGamma.Parameter) (y : ℝ) :
    HasDerivAt (fun y ↦ TrGamma.logDensity y p)
      (p 1*(p 0-exp (p 1*(y-log (p 2))))) y := by
  have h := (((hasDerivAt_id y).sub_const (log (p 2))).const_mul (p 1))
  have h' := (h.exp.sub (h.const_mul (p 0))).const_sub (log (p 1)-log (Gamma (p 0)))
  convert h' using 1
  · rfl
  · simp [id_eq]; ring

/-- A positive-power gamma law has unbounded negative observation score
on its right tail, unlike any strictly interior GB2 law. -/
theorem finite_distinct {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {q : GB2.Parameter} (hq : q∈GB2.domain) :
    ¬ (fun y ↦ GB2.logDensity y q)=fun y ↦ TrGamma.logDensity y p := by
  intro he
  let y := log (p 2)+log (p 0+(q 0*q 2+1)/p 1)/p 1
  have hy : 0<p 0+(q 0*q 2+1)/p 1 := by
    have := hp.1; have := hp.2.1; have := hq.1; have := hq.2.2.1
    positivity
  have hd := GB2.hasDerivAt_observation y q
  rw [he] at hd
  have hh := hd.unique (truth_deriv p y)
  have harg : p 1*(y-log (p 2))=log (p 0+(q 0*q 2+1)/p 1) := by
    unfold y; field_simp [hp.2.1.ne']; ring
  rw [harg,exp_log hy] at hh
  have hE : p 1*(p 0-(p 0+(q 0*q 2+1)/p 1))=-(q 0*q 2+1) := by field_simp [hp.2.1.ne']; ring
  rw [hE] at hh
  unfold GB2.obsDerivative at hh
  have h := mul_le_mul_of_nonneg_left (sigmoid_le_one (q 0*(y-log (q 3))))
    (mul_pos hq.1 (add_pos hq.2.1 hq.2.2.1)).le
  nlinarith only [hh,h]

theorem reflected_gamma_distinct {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {q : TrGamma.Parameter} (hq : q∈TrGamma.domain) :
    ¬ (fun y ↦ TrGamma.logDensity (-y) q)=fun y ↦ TrGamma.logDensity y p := by
  intro he
  let y := log (p 2)+log (p 0+(q 0*q 1+1)/p 1)/p 1
  have hy : 0<p 0+(q 0*q 1+1)/p 1 := by
    have := hp.1; have := hp.2.1; have := hq.1; have := hq.2.1
    positivity
  have hd := (truth_deriv q (-y)).comp y (hasDerivAt_id y).neg
  have hd' : HasDerivAt (fun y ↦ TrGamma.logDensity (-y) q)
      (-(q 1*(q 0-exp (q 1*(-y-log (q 2)))))) y := by
    convert hd using 1 <;> first | rfl | (simp [Function.comp_def] <;> ring)
  rw [he] at hd'
  have hh := hd'.unique (truth_deriv p y)
  have harg : p 1*(y-log (p 2))=log (p 0+(q 0*q 1+1)/p 1) := by
    unfold y; field_simp [hp.2.1.ne']; ring
  rw [harg,exp_log hy] at hh
  have hE : p 1*(p 0-(p 0+(q 0*q 1+1)/p 1))=-(q 0*q 1+1) := by field_simp [hp.2.1.ne']; ring
  rw [hE] at hh
  nlinarith only [hh,mul_pos hq.2.1 (exp_pos (q 1*(-y-log (q 2))))]

theorem reflected_finite_distinct {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {q : GB2.Parameter} (hq : q∈GB2.domain) :
    ¬ (fun y ↦ GB2.logDensity (-y) q)=fun y ↦ TrGamma.logDensity y p := by
  intro he
  apply finite_distinct hp (reflect_mem hq)
  funext y
  have hh := reflect_logDensity q (-y)
  rw [neg_neg] at hh
  rw [hh]
  exact congrFun he y

theorem dp_distinct {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {P Q : ℝ} (hP : 0<P) (hQ : 0<Q) (v : ℝ) :
    ¬ (fun y ↦ GB2DoubleParetoEnvelope.limitLog P Q v y)=fun y ↦ TrGamma.logDensity y p := by
  intro he
  let y := v+1
  have hd (x : ℝ) (hx : v<x) :
      HasDerivAt (fun x ↦ GB2DoubleParetoEnvelope.limitLog P Q v x) (-Q) x := by
    have h := (((hasDerivAt_id x).sub_const v).const_mul Q).const_sub (log (P*Q/(P+Q)))
    rw [mul_one] at h
    apply h.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hx] with z hz
    change v<z at hz
    simp only [id_eq,GB2DoubleParetoEnvelope.limitLog]
    rw [max_eq_right (by linarith : v-z≤0),max_eq_left (by linarith : 0≤z-v),mul_zero,sub_zero]
  have h1 := hd y (by dsimp [y]; linarith)
  have h2 := hd (y+1) (by dsimp [y]; linarith)
  rw [he] at h1 h2
  have h3 := h1.unique (truth_deriv p y)
  have h4 := h2.unique (truth_deriv p (y+1))
  have heq : exp (p 1*(y-log (p 2)))=exp (p 1*(y+1-log (p 2))) := by
    apply mul_left_cancel₀ hp.2.1.ne'
    nlinarith only [h3,h4]
  have h := exp_injective heq
  nlinarith only [h,hp.2.1]

/-- Generic compact comparison against gamma truth, requiring only a
constant density cap and normalized, distinct candidate laws. -/
def genericComparison (p : TrGamma.Parameter) (F : ℝ→Chart→ℝ) (y : ℝ) (z : Chart) : ℝ :=
  if z=(0,0,0,0) then TrGamma.logDensity y p else F y z

theorem genericComparison_truth (p : TrGamma.Parameter) (F : ℝ→Chart→ℝ) (y : ℝ) :
    genericComparison p F y (0,0,0,0)=TrGamma.logDensity y p := by simp [genericComparison]

theorem genericComparison_eq {F : ℝ→Chart→ℝ} {z : Chart} (hz : z≠(0,0,0,0))
    (p : TrGamma.Parameter) (y : ℝ) : genericComparison p F y z=F y z := by simp [genericComparison,hz]

theorem compact_comparison {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (s : IIDSample P (TrGamma.law p))
    {F : ℝ→Chart→ℝ} {C : Set Chart} (hC : IsCompact C) (h0 : (0,0,0,0)∉C)
    (hcont : ∀ z∈C, Continuous (fun y ↦ F y z))
    (hc : ∀ y,ContinuousOn (F y) C) {B : ℝ} (hB : ∀ y z,z∈C → F y z≤B)
    (hnorm : ∀ z∈C,(∫⁻ y,ENNReal.ofReal (exp (F y z)))=1)
    (hne : ∀ z∈C, ¬ (fun y ↦ F y z)=fun y ↦ TrGamma.logDensity y p) :
    ∃ δ>0,Excludes P (meanGap s (genericComparison p F) (0,0,0,0)) C δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  let K := ({(0,0,0,0)}:Set Chart)∪C
  have hz0 (z : Chart) (hz : z∈C) : z≠(0,0,0,0) := fun h ↦ h0 (h ▸ hz)
  have ht (y : ℝ) := genericComparison_truth p F y
  have hco (z : Chart) (hz : z∈K) : Continuous (fun y ↦ genericComparison p F y z) := by
    rcases hz with hz|hz
    · have he : z=(0,0,0,0) := hz
      rw [he]; simp_rw [ht]; exact TrGamma.continuous_logDensity _
    · simp_rw [genericComparison_eq (hz0 z hz)]; exact hcont z hz
  refine BetaPrimeCommon.compact_excludes_of_rootRatio s hC (subset_union_right : C⊆K)
    (Or.inl rfl) h0 (fun z hz ↦ (hco z hz).measurable) ?_ ?_
    (M:=max (TrGamma.peak p) B) ?_ ?_ ?_ ?_
  · simp_rw [ht]; exact TrGamma.integrable_logDensity_truth hp
  · intro y
    apply ContinuousOn.union_of_isClosed _ _ isClosed_singleton hC.isClosed
    · exact continuousOn_singleton _ _
    · exact (hc y).congr (fun z hz ↦ genericComparison_eq (hz0 z hz) p y)
  · intro y z hz
    rcases hz with hz|hz
    · have he : z=(0,0,0,0) := hz
      rw [he,ht]
      exact (TrGamma.logDensity_le_peak hp y).trans (le_max_left _ _)
    · rw [genericComparison_eq (hz0 z hz)]
      exact (hB y z hz).trans (le_max_right _ _)
  · simp_rw [ht]; exact inverse_root_integrable hp
  · intro z hz
    simp_rw [ht]
    apply normalized_ratio hp (hco z hz).measurable
    rcases hz with hz|hz
    · have he : z=(0,0,0,0) := hz
      rw [he]; simp_rw [ht]; exact truth_normalized hp
    · simp_rw [genericComparison_eq (hz0 z hz)]; exact hnorm z hz
  · intro z hz hz' he
    have hzC : z∈C := hz.resolve_left (fun h ↦ hz' h)
    have hh := Measure.eq_of_ae_eq ((TrGamma.law_volume_ac hp).ae_eq he)
      (hco z hz) (hco _ (Or.inl rfl))
    apply hne z hzC
    funext y
    have h := congrFun hh y
    rw [genericComparison_eq (hz0 z hzC),ht] at h
    exact h

def dpBox (c M B : ℝ) : Set Chart :=
  Icc c M ×ˢ (Icc c M ×ˢ (Icc (-B) B ×ˢ ({0}:Set ℝ)))
def dpLog (y : ℝ) (z : Chart) :=
  GB2DoubleParetoEnvelope.limitLog z.1 z.2.1 z.2.2.1 y

theorem dp_compact_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {c M B : ℝ} (hc : 0<c) :
    ∃ δ>0,Excludes P (meanGap s (genericComparison p dpLog) (0,0,0,0)) (dpBox c M B) δ := by
  apply compact_comparison hp s (F:=dpLog) (C:=dpBox c M B)
    (isCompact_Icc.prod (isCompact_Icc.prod (isCompact_Icc.prod isCompact_singleton)))
  · intro hz
    exact hc.not_ge hz.1.1
  · intro z hz
    exact GB2DoubleParetoEnvelope.continuous_limit _ _ _
  · intro y
    intro z hz
    have h1 : 0<z.1 := hc.trans_le hz.1.1
    have h2 : 0<z.2.1 := hc.trans_le hz.2.1.1
    apply ContinuousAt.continuousWithinAt
    unfold dpLog GB2DoubleParetoEnvelope.limitLog
    fun_prop (disch := first | exact (add_pos h1 h2).ne' | exact (div_pos (mul_pos h1 h2) (add_pos h1 h2)).ne')
  · intro y z hz
    exact (GB2DoubleParetoEnvelope.limit_upper_log_rate (hc.trans_le hz.1.1)
      (hc.trans_le hz.2.1.1) _ _).trans (log_le_log (hc.trans_le hz.1.1) hz.1.2)
  · intro z hz
    exact GB2DoubleParetoEnvelope.limit_normalized (hc.trans_le hz.1.1)
      (hc.trans_le hz.2.1.1) _
  · intro z hz
    exact dp_distinct hp (hc.trans_le hz.1.1) (hc.trans_le hz.2.1.1) _

theorem reflected_normalized {z : Chart} (hz : z∈GB2GammaCompletion.domain) :
    (∫⁻ y,ENNReal.ofReal (exp (L (-y) z)))=1 := by
  have h := Measure.measurePreserving_neg (volume : Measure ℝ)
  have he : (∫⁻ y,ENNReal.ofReal (exp (L y z)) ∂(volume:Measure ℝ).map (fun y : ℝ ↦ -y))=
      ∫⁻ y,ENNReal.ofReal (exp (L (-y) z)) :=
    lintegral_map ((continuous_observation hz).measurable.exp.ennreal_ofReal) measurable_neg
  rw [h.map_eq,normalized hz] at he
  exact he.symm

theorem reflected_distinct {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {z : Chart} (hz : z∈GB2GammaCompletion.domain) :
    ¬ (fun y ↦ L (-y) z)=fun y ↦ TrGamma.logDensity y p := by
  rcases hz.2.2.eq_or_lt with ht|ht
  · simp_rw [face_eq hz ht.symm]
    exact reflected_gamma_distinct hp (gamma_mem hz)
  · simp_rw [finite_eq hz ht]
    exact reflected_finite_distinct hp (finite_mem hz ht)

theorem reflected_compact_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {a A b B M T : ℝ}
    (ha : 0<a) (hb : 0<b) (hA : 0<A) :
    ∃ δ>0,Excludes P (meanGap s (genericComparison p (fun y z ↦ L (-y) z)) (0,0,0,0))
      (box a A b B M T) δ := by
  have hsub := box_subset (A:=A) (B:=B) (M:=M) (T:=T) ha hb
  apply compact_comparison hp s (box_compact _ _ _ _ _ _) (box_zero_notMem ha)
  · intro z hz
    exact (continuous_observation (hsub hz)).comp continuous_neg
  · intro y
    exact (continuousOn_L (-y)).mono hsub
  · intro y z hz
    exact (log_upper (hsub hz) (-y)).trans
      (log_le_log (mul_pos (hsub hz).1 (hsub hz).2.1)
        (mul_le_mul hz.1.2 hz.2.1.2 (hsub hz).2.1.le hA.le))
  · intro z hz
    exact reflected_normalized (hsub hz)
  · intro z hz
    exact reflected_distinct hp (hsub hz)

theorem excludes_reflected_gamma {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {a A b B M T : ℝ}
    (ha : 0<a) (hb : 0<b) (hA : 0<A) :
    ∃ δ>0,Excludes P (fun n w q ↦ empiricalMean s (fun y ↦ TrGamma.logDensity y p) n w-
      empiricalMean s (fun y ↦ GB2.logDensity y q) n w)
      {q∈GB2.domain | encode (reflect q)∈box a A b B M T} δ := by
  obtain ⟨δ,hδ,G,hG,hgood⟩ := reflected_compact_exclusion hp s (T:=T) (M:=M) (B:=B) ha hb hA
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  let z := encode (reflect q)
  have hz : z∈box a A b B M T := hq.2
  have h := hgood n w hw z hz
  have hz0 : z≠(0,0,0,0) := fun he ↦ box_zero_notMem ha (he ▸ hz)
  have he (y : ℝ) : genericComparison p (fun y z ↦ L (-y) z) y z=GB2.logDensity y q := by
    rw [genericComparison_eq hz0]
    change L (-y) (encode (reflect q))=_
    rw [finite_eq (encode_mem (reflect_mem hq.1))
      (inv_pos.mpr (reflect_mem hq.1).2.2.1),finite_encode (reflect_mem hq.1),reflect_logDensity]
  unfold meanGap at h
  simpa only [genericComparison_truth,he] using h


end
end Asymptotics.GB2GammaTruth
end
