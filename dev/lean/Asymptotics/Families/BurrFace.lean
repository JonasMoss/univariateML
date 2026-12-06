module

public import Asymptotics.Families.BurrConfine
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.NormNum

set_option linter.style.header false

public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.Burr

@[expose] noncomputable def weibullLog (c m y : ℝ) : ℝ :=
  log c+c*(y-m)-exp (c*(y-m))

theorem continuous_weibullLog (c m : ℝ) : Continuous (weibullLog c m) := by
  unfold weibullLog
  fun_prop

theorem weibull_integral_one {c : ℝ} (hc : 0 < c) (m : ℝ) :
    (∫⁻ y : ℝ, ENNReal.ofReal (exp (weibullLog c m y))) = 1 := by
  let q : Chart := (1,c,m)
  have hq : q ∈ domain := ⟨zero_lt_one,hc,mem_univ _⟩
  have h := lintegral_image_eq_lintegral_abs_deriv_mul (s := univ)
    MeasurableSet.univ (fun y _ ↦ (powerChart_deriv q y).hasDerivWithinAt)
    (powerChart_injective hq).injOn (exponentialPDF 1)
  rw [image_univ,powerChart_range hq,Measure.restrict_univ] at h
  have he : (∫⁻ y : ℝ, ENNReal.ofReal (exp (weibullLog c m y))) =
      ∫⁻ y : ℝ, ENNReal.ofReal |q.2.1*powerChart q y| * exponentialPDF 1 (powerChart q y) := by
    apply lintegral_congr
    intro y
    have hu : 0 < powerChart q y := exp_pos _
    rw [abs_of_pos (mul_pos hc hu),exponentialPDF_of_nonneg hu.le,one_mul,one_mul,
      ← ENNReal.ofReal_mul (mul_pos hc hu).le]
    congr 1
    unfold weibullLog powerChart z q
    rw [exp_sub,exp_add,exp_log hc]
    simp [div_eq_mul_inv,exp_neg]
  rw [he,← h,← lintegral_exponentialPDF_eq_one zero_lt_one,← lintegral_indicator measurableSet_Ioi]
  apply lintegral_congr_ae
  filter_upwards [(volume : Measure ℝ).ae_ne 0] with y hy
  rcases lt_or_gt_of_ne hy with hy|hy
  · simp [show y ∉ Ioi (0:ℝ) from not_lt.mpr hy.le,exponentialPDF_of_neg hy]
  · simp [show y ∈ Ioi (0:ℝ) from hy]

/-- Strict population separation is available even for a candidate whose
untruncated log likelihood has no finite negative moment. -/
theorem truncated_gap {p : Chart} (hp : p ∈ domain) {L : ℝ → ℝ}
    (hL : Continuous L) (hN : (∫⁻ y : ℝ, ENNReal.ofReal (exp (L y))) = 1)
    (hne : ∃ y, L y ≠ logDensity y p) :
    Integrable (fun y ↦ max (L y) (logDensity y p-2)) (law p) ∧
      (∫ y, max (L y) (logDensity y p-2) ∂law p) < ∫ y, logDensity y p ∂law p := by
  let := law_probability hp
  let d := fun y ↦ L y-logDensity y p
  let r := fun y ↦ exp (d y)
  let t := fun y ↦ max (d y) (-2)
  have hd : Continuous d := hL.sub (continuous_logDensity p)
  have hr : Continuous r := continuous_exp.comp hd
  have ht : Continuous t := hd.max continuous_const
  have hlin : (∫⁻ y, ENNReal.ofReal (r y) ∂law p) = 1 := by
    rw [law,lintegral_withDensity_eq_lintegral_mul _ (measurable_logDensity p).exp.ennreal_ofReal
      hr.measurable.ennreal_ofReal]
    rw [← hN]
    apply lintegral_congr
    intro y
    rw [Pi.mul_apply,← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
    congr 2
    unfold d
    ring
  have hri : Integrable r (law p) := (lintegral_ofReal_ne_top_iff_integrable
    hr.aestronglyMeasurable (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp (hlin ▸ ENNReal.one_ne_top)
  have hrmean : (∫ y, r y ∂law p) = 1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
      hr.aestronglyMeasurable,hlin,ENNReal.toReal_one]
  have hle (y : ℝ) : t y ≤ r y-1 := by
    apply max_le
    · linarith [add_one_le_exp (d y)]
    · linarith [exp_pos (d y)]
  have hti : Integrable t (law p) := by
    refine ((integrable_const (2:ℝ)).add hri).mono' ht.aestronglyMeasurable ?_
    exact ae_of_all _ fun y ↦ by
      change |t y| ≤ 2+r y; rw [abs_le]
      have hl : -2 ≤ t y := le_max_right _ _
      constructor <;> linarith [hle y,show 0 < r y from exp_pos _]
  let F := fun y ↦ r y-1-t y
  have hF : Continuous F := (hr.sub continuous_const).sub ht
  have hFi : Integrable F (law p) := (hri.sub (integrable_const _)).sub hti
  obtain ⟨y,hy⟩ := hne
  have hdne : d y ≠ 0 := sub_ne_zero.mpr hy
  have hpos : 0 < F y := by
    unfold F t
    rcases le_total (d y) (-2) with h|h
    · rw [max_eq_right h]
      linarith [exp_pos (d y)]
    · rw [max_eq_left h]
      linarith [add_one_lt_exp hdne]
  have ho : IsOpen (F ⁻¹' Ioi 0) := isOpen_Ioi.preimage hF
  obtain ⟨e,he,heb⟩ := Metric.isOpen_iff.mp ho y hpos
  have hsub : Ioo (y-e) (y+e) ⊆ Function.support F := by
    intro x hx
    have hb : x ∈ Metric.ball y e := by rw [Metric.mem_ball,Real.dist_eq,abs_lt];constructor <;> linarith [hx.1,hx.2]
    exact (show 0 < F x from heb hb).ne'
  have hmass := (law_interval_pos p (show y-e < y+e by linarith)).trans_le (measure_mono hsub)
  have hI := (integral_pos_iff_support_of_nonneg (fun y ↦ sub_nonneg.mpr (hle y)) hFi).mpr hmass
  change 0 < ∫ y, r y-1-t y ∂law p at hI
  rw [integral_sub (f := fun y ↦ r y-1) (hri.sub (integrable_const _)) hti,
    integral_sub hri (integrable_const _),hrmean,integral_const] at hI
  simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul] at hI
  have heq (y : ℝ) : max (L y) (logDensity y p-2) = logDensity y p+t y := by
    unfold t d
    rcases le_total (L y) (logDensity y p-2) with h|h
    · rw [max_eq_right h,max_eq_right (by linarith)]
      ring
    · rw [max_eq_left h,max_eq_left (by linarith)]
      ring
  simp_rw [heq]
  refine ⟨(integrable_logDensity hp hp).add hti,?_⟩
  rw [integral_add (integrable_logDensity hp hp) hti]
  linarith

theorem hasDerivAt_logDensity_observation {p : Chart} (_hp : p ∈ domain) (y : ℝ) :
    HasDerivAt (fun x ↦ logDensity x p)
      (p.2.1-(p.1+1)*p.2.1*(exp (z y p)/(1+exp (z y p)))) y := by
  have hz := ((hasDerivAt_id y).sub_const p.2.2).const_mul p.2.1
  have hsp := (hz.exp.const_add 1).log (by positivity)
  unfold logDensity z
  convert ((hz.const_add (log p.1+log p.2.1)).sub (hsp.const_mul (p.1+1))) using 1
  · rfl
  · simp only [id_eq, mul_one];ring

theorem weibull_distinct {p : Chart} (hp : p ∈ domain) {c : ℝ} (hc : 0 < c) (m : ℝ) :
    ∃ y, weibullLog c m y ≠ logDensity y p := by
  by_contra! he
  have hk : 0 < p.1 := hp.1
  have hc' : 0 < p.2.1 := hp.2.1
  let y := m+log (2+p.1*p.2.1/c)/c
  have hpos : 0 < 2+p.1*p.2.1/c := by positivity
  have hexp : exp (c*(y-m)) = 2+p.1*p.2.1/c := by
    unfold y
    rw [show c*(m+log (2+p.1*p.2.1/c)/c-m)=log (2+p.1*p.2.1/c) by field_simp;ring,
      exp_log hpos]
  have hder : HasDerivAt (weibullLog c m) (c-c*exp (c*(y-m))) y := by
    have h := ((hasDerivAt_id y).sub_const m).const_mul c
    unfold weibullLog
    convert (h.const_add (log c)).sub h.exp using 1
    · rfl
    · simp [id_eq,mul_comm]
  have hd := hasDerivAt_logDensity_observation hp y
  rw [← funext he] at hd
  have h := hder.unique hd
  rw [hexp] at h
  have hb : exp (z y p)/(1+exp (z y p)) ≤ 1 :=
    (div_le_iff₀ (by positivity)).mpr (by linarith)
  have hm := mul_le_mul_of_nonneg_left hb (show 0 ≤ (p.1+1)*p.2.1 by positivity)
  have he' : c*(p.1*p.2.1/c) = p.1*p.2.1 := by field_simp
  nlinarith only [h,hm,he',hc]

@[expose] noncomputable def compactify (q : Chart) : Chart :=
  (q.1⁻¹,q.2.1,shiftedLocation q)

private noncomputable def logRatio (v : ℝ) : ℝ :=
  if v = 0 then 1 else log (1+v)/v

private theorem continuousAt_logRatio_zero : ContinuousAt logRatio 0 := by
  rw [continuousAt_iff_punctured_nhds]
  rw [show logRatio 0 = 1 by simp [logRatio]]
  have hd : HasDerivAt (fun v : ℝ ↦ log (1+v)) 1 0 := by
    simpa using (((hasDerivAt_id (0:ℝ)).const_add 1).log (by norm_num))
  have h := hd.tendsto_slope_zero
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin (s := ({0}:Set ℝ)ᶜ)] with v hv
  have hv' : v ≠ 0 := hv
  simp [logRatio,hv',smul_eq_mul,div_eq_mul_inv,mul_comm]

private noncomputable def extendedLog (y : ℝ) (q : Chart) : ℝ :=
  let w := q.2.1*(y-q.2.2)
  log q.2.1+w-(1+q.1)*exp w*logRatio (q.1*exp w)

private theorem extendedLog_eq {q : Chart} (hq : q ∈ domain) (y : ℝ) :
    extendedLog y (compactify q) = logDensity y q := by
  have hk : 0 < q.1 := hq.1
  have hc : 0 < q.2.1 := hq.2.1
  have hw := shiftedLocation_eq hq y
  unfold extendedLog compactify
  dsimp only
  rw [← hw]
  have he : q.1⁻¹*exp (z y q+log q.1) = exp (z y q) := by
    rw [exp_add,exp_log hk]
    field_simp
  rw [he]
  unfold logRatio
  rw [ite_eq_right (exp_ne_zero _),exp_add,exp_log hk]
  unfold logDensity UnivariateML.BurrHeld.softplus
  field_simp
  ring

private theorem extendedLog_face (c m y : ℝ) :
    extendedLog y (0,c,m) = weibullLog c m y := by
  simp [extendedLog,logRatio,weibullLog]

private theorem extendedLog_continuousAt {c : ℝ} (hc : 0 < c) (m y : ℝ) :
    ContinuousAt (extendedLog y) (0,c,m) := by
  let w : Chart → ℝ := fun q ↦ q.2.1*(y-q.2.2)
  have hw : Continuous w := by unfold w;fun_prop
  have harg : Continuous (fun q : Chart ↦ q.1*exp (w q)) := by fun_prop
  have hr : ContinuousAt (fun q : Chart ↦ logRatio (q.1*exp (w q))) (0,c,m) := by
    have he : (fun q : Chart ↦ q.1*exp (w q)) (0,c,m) = 0 := by simp
    have hh : ContinuousAt logRatio ((fun q : Chart ↦ q.1*exp (w q)) (0,c,m)) := by rw [he]; exact continuousAt_logRatio_zero
    exact ContinuousAt.comp (f := fun q : Chart ↦ q.1*exp (w q)) (x := (0,c,m)) hh harg.continuousAt
  have hc' : ContinuousAt (fun q : Chart ↦ log q.2.1) (0,c,m) :=
    ((continuous_fst.comp continuous_snd).continuousAt.log hc.ne')
  exact (hc'.add hw.continuousAt).sub
    (((continuous_const.add continuous_fst).continuousAt.mul
      (continuous_exp.comp hw).continuousAt).mul hr)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Chart}

/-- Exclude the remaining Weibull face uniformly on bounded stable
power and location ranges. -/
theorem excludes_weibull_face (s : IIDSample P (law p)) (hp : p ∈ domain)
    {lo hi B : ℝ} (hlo : 0 < lo) (_hhi : 0 < hi) (_hB : 0 < B) :
    ∃ K > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | K ≤ q.1 ∧ 2 ≤ q.1 ∧ q.2.1 ∈ Icc lo hi ∧ |shiftedLocation q| ≤ B} δ := by
  classical
  let := law_probability hp
  let S : Set Chart := {q ∈ domain | 2 ≤ q.1 ∧ q.2.1 ∈ Icc lo hi ∧ |shiftedLocation q| ≤ B}
  let T : Set (ℝ × ℝ) := Icc lo hi ×ˢ Icc (-B) B
  let A : Set Chart := {0} ×ˢ T
  have hT : IsCompact T := isCompact_Icc.prod isCompact_Icc
  have hA : IsCompact A := isCompact_singleton.prod hT
  have hlocal (a : A) : ∃ (U : Set Chart) (g : ℝ → ℝ), IsOpen U ∧ a.val ∈ U ∧
      Measurable g ∧ Integrable g (law p) ∧
      (∀ᵐ y ∂law p, ∀ q ∈ S ∩ compactify ⁻¹' U, logDensity y q ≤ g y) ∧
      (∫ y,g y ∂law p) < ∫ y,logDensity y p ∂law p := by
    let c := a.val.2.1
    let m := a.val.2.2
    have hc : 0 < c := hlo.trans_le a.prop.2.1.1
    have ha : a.val = (0,c,m) := Prod.ext a.prop.1 rfl
    let L := weibullLog c m
    let floor := fun y ↦ max (L y) (logDensity y p-2)
    have hf : Measurable floor := (continuous_weibullLog c m).measurable.max
      ((measurable_logDensity p).sub_const _)
    obtain ⟨hfi,hgap⟩ := truncated_gap hp (continuous_weibullLog c m)
      (weibull_integral_one hc m) (weibull_distinct hp hc m)
    apply exists_integrable_neighborhood_envelope (z := a.val) (domain := S)
      (embed := compactify) (L := logDensity) (floor := floor) (upper := fun _ ↦ log hi-1)
      (fun q _ ↦ measurable_logDensity q)
      (fun y ↦ (continuousOn_logDensity y).mono (fun q hq ↦ hq.1))
      hf hfi (integrable_const _) ?_ ?_ hgap
    · exact ae_of_all _ fun y q hq ↦ (logDensity_upper y hq.1).trans
        (sub_le_sub_right (log_le_log hq.1.2.1 hq.2.2.1.2) _)
    · apply ae_of_all
      intro y ε hε
      have hC := extendedLog_continuousAt hc m y
      rw [← ha] at hC
      have ht : extendedLog y a.val < floor y+ε := by
        rw [ha,extendedLog_face]
        exact (le_max_left _ _).trans_lt (lt_add_of_pos_right _ hε)
      refine ⟨(extendedLog y) ⁻¹' Iio (floor y+ε),
        hC (Iio_mem_nhds ht),?_⟩
      intro q hq
      have hhh : extendedLog y (compactify q) < floor y+ε := hq.2
      rw [extendedLog_eq hq.1.1] at hhh
      exact hhh.le
  choose U g hU ha hgm hgi hgb hgap using hlocal
  obtain ⟨F,hF⟩ := hA.elim_finite_subcover U hU (fun a ha' ↦ mem_iUnion.mpr ⟨⟨a,ha'⟩,ha _⟩)
  let V := ⋃ a ∈ F, U a
  have hV : IsOpen V := isOpen_iUnion fun a ↦ isOpen_iUnion fun _ ↦ hU a
  have hAV : A ⊆ V := hF
  obtain ⟨W,W',hW,hW',h0,hT',hWV⟩ :=
    generalized_tube_lemma (s := ({0}:Set ℝ)) (t := T) isCompact_singleton hT hV hAV
  have h0' : (0:ℝ) ∈ W := h0 (mem_singleton _)
  obtain ⟨e,he,heb⟩ := Metric.isOpen_iff.mp hW 0 h0'
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F (fun a ↦ S ∩ compactify ⁻¹' U a)
    (fun a _ ↦ excludes_of_envelope s (measurable_logDensity p) (integrable_logDensity hp hp)
      (hgm a) (hgi a) (hgb a) (hgap a))
  let K := max 2 (2/e)
  have hK : 0 < K := (show (0:ℝ)<2 by norm_num).trans_le (le_max_left _ _)
  refine ⟨K,hK,δ,hδ,hE.mono ?_ le_rfl⟩
  intro q hq
  have hqS : q ∈ S := ⟨hq.1,hq.2.2⟩
  have hk : 0 < q.1 := hq.1.1
  have hle : 2/e ≤ q.1 := (le_max_right _ _).trans hq.2.1
  have hball : q.1⁻¹ ∈ Metric.ball (0:ℝ) e := by
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (inv_pos.mpr hk)]
    have h := (div_le_iff₀ he).mp hle
    rw [← one_div]
    apply (div_lt_iff₀ hk).mpr
    linarith
  have hpair : compactify q ∈ W ×ˢ W' := ⟨heb hball,hT' ⟨hq.2.2.2.1,abs_le.mp hq.2.2.2.2⟩⟩
  have hv := hWV hpair
  obtain ⟨a,ha'⟩ := mem_iUnion.mp hv
  obtain ⟨haF,haU⟩ := mem_iUnion.mp ha'
  exact mem_iUnion.mpr ⟨a,mem_iUnion.mpr ⟨haF, hqS,haU⟩⟩

/-- All escapes of the full Burr domain, in the log-data chart. -/
theorem confines (s : IIDSample P (law p)) (hp : p ∈ domain) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ domain ∧ ∃ δ > 0,
      Excludes P (meanGap s logDensity p) (domain \ K) δ := by
  obtain ⟨K₁,hK₁,hK₁d,d₁,hd₁,h₁⟩ := confines_low_shape s hp
  obtain ⟨lo,hi,B,hlo,hhi,hB,d₂,hd₂,h₂⟩ := confines_shifted s hp
  obtain ⟨U,hU,d₃,hd₃,h₃⟩ := excludes_weibull_face s hp hlo hhi hB
  let A : Set Chart := Icc 2 U ×ˢ (Icc lo hi ×ˢ Icc (-B) B)
  let f : Chart → Chart := fun q ↦ (q.1,q.2.1,q.2.2+log q.1/q.2.1)
  have hf : ContinuousOn f A := by
    intro q hq
    have hk : 0 < q.1 := (show (0:ℝ)<2 by norm_num).trans_le hq.1.1
    have hc : 0 < q.2.1 := hlo.trans_le hq.2.1.1
    apply ContinuousAt.continuousWithinAt
    unfold f
    fun_prop (disch := positivity)
  let K := K₁ ∪ f '' A
  have hK : IsCompact K := hK₁.union
    ((isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).image_of_continuousOn hf)
  have hKd : K ⊆ domain := by
    rintro q (hq|⟨a,ha,rfl⟩)
    · exact hK₁d hq
    · exact ⟨(show (0:ℝ)<2 by norm_num).trans_le ha.1.1,hlo.trans_le ha.2.1.1,mem_univ _⟩
  refine ⟨K,hK,hKd,min (min d₁ d₂) d₃,lt_min (lt_min hd₁ hd₂) hd₃,
    ((h₁.union h₂).union h₃).mono ?_ le_rfl⟩
  intro q hq
  by_cases hk : q.1 ≤ 2
  · exact Or.inl (Or.inl ⟨⟨hq.1,hk⟩,fun h ↦ hq.2 (Or.inl h)⟩)
  have hk' := (le_of_not_ge hk)
  by_cases hs : q.2.1 ∈ Icc lo hi ∧ |shiftedLocation q| ≤ B
  · by_cases hU' : U ≤ q.1
    · exact Or.inr ⟨hq.1,hU',hk',hs⟩
    · exfalso
      apply hq.2
      right
      refine ⟨(q.1,q.2.1,shiftedLocation q),⟨⟨hk',le_of_not_ge hU'⟩,hs.1,abs_le.mp hs.2⟩,?_⟩
      unfold f shiftedLocation
      simp
  · exact Or.inl (Or.inr ⟨hq.1,hk',hs⟩)

private theorem z_tendsto_atTop {q : Chart} (hq : q ∈ domain) :
    Tendsto (fun y ↦ z y q) atTop atTop := by
  unfold z
  apply tendsto_atTop.mpr
  intro b
  filter_upwards [eventually_ge_atTop (b/q.2.1+q.2.2)] with y hy
  have hc : 0 < q.2.1 := hq.2.1
  have h := (div_le_iff₀ hc).mp (show b/q.2.1 ≤ y-q.2.2 by linarith)
  linarith

private theorem z_tendsto_atBot {q : Chart} (hq : q ∈ domain) :
    Tendsto (fun y ↦ z y q) atBot atBot := by
  unfold z
  apply tendsto_atBot.mpr
  intro b
  filter_upwards [eventually_le_atBot (b/q.2.1+q.2.2)] with y hy
  have hc : 0 < q.2.1 := hq.2.1
  have h := (le_div_iff₀ hc).mp (show y-q.2.2 ≤ b/q.2.1 by linarith)
  linarith

private theorem obsDeriv_left {q : Chart} (hq : q ∈ domain) :
    Tendsto (fun y ↦ deriv (fun x ↦ logDensity x q) y) atBot (𝓝 q.2.1) := by
  simp_rw [(hasDerivAt_logDensity_observation hq _).deriv]
  have h := tendsto_exp_atBot.comp (z_tendsto_atBot hq)
  have h' := h.div (tendsto_const_nhds.add h) (by norm_num : (1:ℝ)+0 ≠ 0)
  have hh := (tendsto_const_nhds (x := q.2.1)).sub (h'.const_mul ((q.1+1)*q.2.1))
  simpa using hh

private theorem obsDeriv_right {q : Chart} (hq : q ∈ domain) :
    Tendsto (fun y ↦ deriv (fun x ↦ logDensity x q) y) atTop (𝓝 (-q.1*q.2.1)) := by
  simp_rw [(hasDerivAt_logDensity_observation hq _).deriv]
  have he (y : ℝ) : exp (z y q)/(1+exp (z y q)) = 1/(1+exp (-z y q)) := by
    rw [exp_neg]
    field_simp
    ring
  simp_rw [he]
  have h := tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp (z_tendsto_atTop hq))
  have h' := (tendsto_const_nhds (x := (1:ℝ))).div (tendsto_const_nhds.add h)
    (by norm_num : (1:ℝ)+0 ≠ 0)
  have hh := (tendsto_const_nhds (x := q.2.1)).sub (h'.const_mul ((q.1+1)*q.2.1))
  convert hh using 2 <;> simp <;> ring

theorem identifiable {q : Chart} (hp : p ∈ domain) (hq : q ∈ domain)
    (he : ∀ y, logDensity y q = logDensity y p) : q = p := by
  have h : (fun y ↦ logDensity y q) = fun y ↦ logDensity y p := funext he
  have hl := obsDeriv_left hq
  have hr := obsDeriv_right hq
  rw [h] at hl hr
  have hc := tendsto_nhds_unique hl (obsDeriv_left hp)
  have hkprod := tendsto_nhds_unique hr (obsDeriv_right hp)
  have hcp : 0 < p.2.1 := hp.2.1
  have hk : q.1 = p.1 := by
    rw [hc] at hkprod
    exact neg_injective (mul_right_cancel₀ hcp.ne' hkprod)
  have hd := congrFun (congrArg deriv h) 0
  rw [(hasDerivAt_logDensity_observation hq 0).deriv,
    (hasDerivAt_logDensity_observation hp 0).deriv,hc,hk] at hd
  have hpos : 0 < (p.1+1)*p.2.1 := mul_pos (by have h : 0 < p.1 := hp.1;linarith) hcp
  have hs : exp (z 0 q)/(1+exp (z 0 q)) = exp (z 0 p)/(1+exp (z 0 p)) :=
    mul_left_cancel₀ hpos.ne' (by linarith only [hd])
  have hu : 0 < 1+exp (z 0 q) := by positivity
  have hv : 0 < 1+exp (z 0 p) := by positivity
  have hh := (div_eq_div_iff hu.ne' hv.ne').mp hs
  have hz : z 0 q = z 0 p := exp_injective (by nlinarith only [hh])
  unfold z at hz
  rw [hc] at hz
  have hm := mul_left_cancel₀ hcp.ne' hz
  exact Prod.ext hk (Prod.ext hc (by linarith))

theorem expected_gap {q : Chart} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q ≠ p) :
    (∫ y,logDensity y q ∂law p) < ∫ y, logDensity y p ∂law p := by
  let := law_probability hq
  have hN : (∫⁻ y : ℝ, ENNReal.ofReal (exp (logDensity y q))) = 1 := by
    have h : law q univ = 1 := measure_univ
    rwa [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  have hne' : ∃ y, logDensity y q ≠ logDensity y p := by
    by_contra! h
    exact hne (identifiable hp hq h)
  obtain ⟨hi,hg⟩ := truncated_gap hp (continuous_logDensity q) hN hne'
  exact (integral_mono (integrable_logDensity hp hq) hi (fun _ ↦ le_max_left _ _)).trans_lt hg

/-- Uniform compact separation in the unrestricted chart. -/
theorem compact_separation (s : IIDSample P (law p)) (hp : p ∈ domain)
    {A : Set Chart} (hA : IsCompact A) (hAd : A ⊆ domain) (hpA : p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) A δ := by
  let := law_probability hp
  apply compact_excludes_of_continuous s (K := domain) hA hAd hpA
    (measurable_logDensity p) (integrable_logDensity hp hp)
    (fun q _ ↦ measurable_logDensity q) (fun q hq ↦ integrable_logDensity hp hq)
    continuousOn_logDensity ?_ (fun q hq hn ↦ expected_gap hp hq hn)
  intro q hq
  let W : Set Chart := {r | r.2.1 < q.2.1+1}
  have hW : IsOpen W := isOpen_lt (continuous_fst.comp continuous_snd) continuous_const
  refine ⟨W,fun _ ↦ log (q.2.1+1)-1,hW,by change q.2.1 < q.2.1+1;linarith,
    integrable_const _,?_⟩
  exact ae_of_all _ fun y r hr ↦ (logDensity_upper y hr.1).trans
    (sub_le_sub_right (log_le_log hr.1.2.1 hr.2.le) _)

end Asymptotics.Burr

end
