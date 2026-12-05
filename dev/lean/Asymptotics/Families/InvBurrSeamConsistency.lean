module
public import Asymptotics.Families.InvBurrWeibullFace
public import Asymptotics.Families.BurrFace
public import Asymptotics.Families.BurrTransfer
import all UnivariateML.Family.ShapeFacesInverseBurr
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Held.Consistency
public import Asymptotics.Held.CoordinateGeneral
import all Asymptotics.Families.BurrModel
import all Asymptotics.Families.GammaFaceScore
import all Asymptotics.Families.TrGamma
import Mathlib.Tactic.FinCases

set_option linter.style.header false
@[expose] public section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal InnerProductSpace Matrix
open Matrix RealInnerProductSpace
namespace Asymptotics.InvBurrWeibullFace
noncomputable section

theorem law_interval_pos {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {a b : ℝ} (hab : a<b) : 0<TrGamma.law p (Ioo a b) := by
  rw [TrGamma.law_eq_withDensity hp]
  refine bot_lt_iff_ne_bot.mpr ?_
  intro hz
  have hm := (TrGamma.measurable_logDensity p).exp.ennreal_ofReal
  have h := (withDensity_apply_eq_zero hm).mp hz
  have he : {x | ENNReal.ofReal (exp (TrGamma.logDensity x p)) ≠ 0} ∩ Ioo a b = Ioo a b := by
    ext x
    simp [exp_pos]
  rw [he] at h
  exact (isOpen_Ioo.measure_pos (μ := (volume : Measure ℝ)) (nonempty_Ioo.mpr hab)).ne' h

theorem truncated_gap {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) {L : ℝ → ℝ}
    (hL : Continuous L) (hN : (∫⁻ y : ℝ, ENNReal.ofReal (exp (L y))) = 1)
    (hne : ∃ y, L y ≠ TrGamma.logDensity y p) :
    Integrable (fun y ↦ max (L y) (TrGamma.logDensity y p-2)) (TrGamma.law p) ∧
      (∫ y, max (L y) (TrGamma.logDensity y p-2) ∂TrGamma.law p) < ∫ y, TrGamma.logDensity y p ∂TrGamma.law p := by
  let := TrGamma.law_isProbabilityMeasure hp
  let d := fun y ↦ L y-TrGamma.logDensity y p
  let r := fun y ↦ exp (d y)
  let t := fun y ↦ max (d y) (-2)
  have hd : Continuous d := hL.sub (TrGamma.continuous_logDensity p)
  have hr : Continuous r := continuous_exp.comp hd
  have ht : Continuous t := hd.max continuous_const
  have hlin : (∫⁻ y, ENNReal.ofReal (r y) ∂TrGamma.law p) = 1 := by
    rw [TrGamma.law_eq_withDensity hp,lintegral_withDensity_eq_lintegral_mul _ (TrGamma.measurable_logDensity p).exp.ennreal_ofReal
      hr.measurable.ennreal_ofReal]
    rw [← hN]
    apply lintegral_congr
    intro y
    rw [Pi.mul_apply,← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
    congr 2
    unfold d
    ring
  have hri : Integrable r (TrGamma.law p) := (lintegral_ofReal_ne_top_iff_integrable
    hr.aestronglyMeasurable (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp (hlin ▸ ENNReal.one_ne_top)
  have hrmean : (∫ y, r y ∂TrGamma.law p) = 1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
      hr.aestronglyMeasurable,hlin,ENNReal.toReal_one]
  have hle (y : ℝ) : t y ≤ r y-1 := by
    apply max_le
    · linarith [add_one_le_exp (d y)]
    · linarith [exp_pos (d y)]
  have hti : Integrable t (TrGamma.law p) := by
    refine ((integrable_const (2:ℝ)).add hri).mono' ht.aestronglyMeasurable ?_
    exact ae_of_all _ fun y ↦ by
      change |t y| ≤ 2+r y; rw [abs_le]
      have hl : -2 ≤ t y := le_max_right _ _
      constructor <;> linarith [hle y,show 0 < r y from exp_pos _]
  let F := fun y ↦ r y-1-t y
  have hF : Continuous F := (hr.sub continuous_const).sub ht
  have hFi : Integrable F (TrGamma.law p) := (hri.sub (integrable_const _)).sub hti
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
  have hmass := (law_interval_pos hp (show y-e < y+e by linarith)).trans_le (measure_mono hsub)
  have hI := (integral_pos_iff_support_of_nonneg (fun y ↦ sub_nonneg.mpr (hle y)) hFi).mpr hmass
  change 0 < ∫ y, r y-1-t y ∂TrGamma.law p at hI
  rw [integral_sub (f := fun y ↦ r y-1) (hri.sub (integrable_const _)) hti,
    integral_sub hri (integrable_const _),hrmean,integral_const] at hI
  simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul] at hI
  have heq (y : ℝ) : max (L y) (TrGamma.logDensity y p-2) = TrGamma.logDensity y p+t y := by
    unfold t d
    rcases le_total (L y) (TrGamma.logDensity y p-2) with h|h
    · rw [max_eq_right h,max_eq_right (by linarith)]
      ring
    · rw [max_eq_left h,max_eq_left (by linarith)]
      ring
  simp_rw [heq]
  refine ⟨(TrGamma.integrable_logDensity hp hp).add hti,?_⟩
  rw [integral_add (TrGamma.integrable_logDensity hp hp) hti]
  linarith


theorem weibull_eq {p : TrGamma.Parameter} (h : p 0=1) (y : ℝ) :
    TrGamma.logDensity y p = Burr.weibullLog (p 1) (log (p 2)) y := by
  unfold TrGamma.logDensity UnivariateML.TransformedGamma.loss Burr.weibullLog
  change log (p 1)-log (Gamma (p 0))-(exp (p 1*(y-log (p 2)))-p 0*(p 1*(y-log (p 2))))=_
  rw [h,Gamma_one,log_one]
  ring

theorem candidate_integrable {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {q : V} (hq : q∈domain) :
    Integrable (fun y ↦ GammaFace.logDensity y q) (TrGamma.law p) := by
  by_cases ht : q 3=0
  · simp_rw [GammaFace.logDensity_face _ _ ht]
    exact TrGamma.integrable_logDensity hp hq.1.1
  · simp_rw [logDensity_interior hq (lt_of_le_of_ne hq.1.2 (Ne.symm ht))]
    let := TrGamma.law_isProbabilityMeasure hp
    let r := toBurr q
    change Integrable (fun y ↦ Burr.logDensity y r) (TrGamma.law p)
    have hy : Integrable (fun y : ℝ ↦ y) (TrGamma.law p) :=
      integrable_of_mem_interior_integrableExpSet
        (TrGamma.expSet_interior hp (by simpa using hp.1 : 0<p 0 + 0/p 1))
    have hz : Integrable (fun y ↦ Burr.z y r) (TrGamma.law p) :=
      ((hy.sub (integrable_const _)).const_mul _)
    have hi : Integrable (fun y ↦ UnivariateML.BurrHeld.softplus (Burr.z y r)) (TrGamma.law p) := by
      refine ((integrable_const (log 2)).add hz.norm).mono'
        (by apply Measurable.aestronglyMeasurable; unfold UnivariateML.BurrHeld.softplus Burr.z; fun_prop) ?_
      filter_upwards with y
      have h := Burr.softplus_bound (Burr.z y r)
      change ‖UnivariateML.BurrHeld.softplus (Burr.z y r)‖ ≤ log 2+‖Burr.z y r‖
      simpa [Real.norm_eq_abs,abs_of_nonneg h.1] using h.2
    exact ((integrable_const _).add hz).sub (hi.const_mul _)

theorem candidate_normalized {q : V} (hq : q∈domain) :
    (∫⁻ y, ENNReal.ofReal (exp (GammaFace.logDensity y q))) = 1 := by
  by_cases ht : q 3=0
  · simp_rw [GammaFace.logDensity_face _ _ ht]
    simp_rw [weibull_eq (show GammaFace.nuisance q 0=1 from hq.2)]
    exact Burr.weibull_integral_one hq.1.1.2.1 (log (q 2))
  · simp_rw [GammaFace.logDensity_interior hq.1 (lt_of_le_of_ne hq.1.2 (Ne.symm ht))]
    exact GB2LogLaw.density_normalized _ hq.1.1.2.1 hq.1.1.1
      (inv_pos.mpr (lt_of_le_of_ne hq.1.2 (Ne.symm ht)))

theorem candidate_distinct {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    {q : V} (hq : q∈domain) (hne : q≠GammaFace.truth p) :
    ∃ y, GammaFace.logDensity y q ≠ TrGamma.logDensity y p := by
  by_cases ht : q 3=0
  · by_contra! he
    have hn := TrGamma.logDensity_identifiable hp hq.1.1
      (funext fun y ↦ by simpa [GammaFace.logDensity_face _ _ ht] using (he y).symm)
    apply hne
    ext i
    fin_cases i
    · exact congrArg (fun z : TrGamma.Parameter ↦ z 0) hn.symm
    · exact congrArg (fun z : TrGamma.Parameter ↦ z 1) hn.symm
    · exact congrArg (fun z : TrGamma.Parameter ↦ z 2) hn.symm
    · exact ht
  · simp_rw [logDensity_interior hq (lt_of_le_of_ne hq.1.2 (Ne.symm ht)),weibull_eq h]
    obtain ⟨y,hy⟩ := Burr.weibull_distinct (toBurr_mem hq (lt_of_le_of_ne hq.1.2 (Ne.symm ht))) hp.2.1 (log (p 2))
    exact ⟨y,Ne.symm hy⟩

theorem candidate_continuous (q : V) (hq : q∈domain) :
    Continuous (fun y ↦ GammaFace.logDensity y q) := by
  by_cases ht : q 3=0
  · simp_rw [GammaFace.logDensity_face _ _ ht]
    exact TrGamma.continuous_logDensity _
  · simp_rw [logDensity_interior hq (lt_of_le_of_ne hq.1.2 (Ne.symm ht))]
    exact Burr.continuous_logDensity _

theorem candidate_upper (y : ℝ) {q : V} (hq : q∈domain) :
    GammaFace.logDensity y q ≤ log (q 1)-1 := by
  by_cases ht : q 3=0
  · rw [GammaFace.logDensity_face _ _ ht,weibull_eq (show GammaFace.nuisance q 0=1 from hq.2)]
    unfold Burr.weibullLog
    change log (q 1)+q 1*(y-log (q 2))-exp (q 1*(y-log (q 2)))≤_
    linarith [add_one_le_exp (q 1*(y-log (q 2)))]
  · rw [logDensity_interior hq (lt_of_le_of_ne hq.1.2 (Ne.symm ht))]
    exact Burr.logDensity_upper y (toBurr_mem hq (lt_of_le_of_ne hq.1.2 (Ne.symm ht)))

theorem expected_gap {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    {q : V} (hq : q∈domain) (hne : q≠GammaFace.truth p) :
    (∫ y, GammaFace.logDensity y q ∂TrGamma.law p) <
      ∫ y, GammaFace.logDensity y (GammaFace.truth p) ∂TrGamma.law p := by
  have ht (y : ℝ) : GammaFace.logDensity y (GammaFace.truth p)=TrGamma.logDensity y p := by
    rw [GammaFace.logDensity_face _ _ rfl]
    rfl
  simp_rw [ht]
  obtain ⟨hi,hg⟩ := truncated_gap hp (candidate_continuous q hq) (candidate_normalized hq)
    (candidate_distinct hp h hq hne)
  exact (integral_mono (candidate_integrable hp hq) hi (fun _ ↦ le_max_left _ _)).trans_lt hg

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compact_separation {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) {A : Set V} (hA : IsCompact A)
    (hAd : A⊆domain) (htA : GammaFace.truth p∉A) :
    ∃ δ>0, Excludes P (meanGap s GammaFace.logDensity (GammaFace.truth p)) A δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  have ht := truth_mem hp h
  apply compact_excludes_of_continuous s (K:=domain) hA hAd htA
    (candidate_continuous _ ht).measurable (candidate_integrable hp ht)
    (fun q hq ↦ (candidate_continuous q hq).measurable)
    (fun q hq ↦ candidate_integrable hp hq)
    (fun y q hq ↦ (GammaFace.contDiffAt_logDensity y hq.1).continuousAt.continuousWithinAt)
    ?_ (fun q hq hn ↦ expected_gap hp h hq hn)
  intro q hq
  let W : Set V := {r | r 1<q 1+1}
  have hW : IsOpen W := isOpen_lt (PiLp.continuous_apply 2 _ 1) continuous_const
  refine ⟨W,fun _ ↦ log (q 1+1)-1,hW,by change q 1<q 1+1; linarith,integrable_const _,?_⟩
  exact ae_of_all _ fun y r hr ↦ (candidate_upper y hr.1).trans
    (sub_le_sub_right (log_le_log hr.1.1.1.2.1 hr.2.le) _)

theorem truth_log (p : TrGamma.Parameter) (y : ℝ) :
    GammaFace.logDensity y (GammaFace.truth p)=TrGamma.logDensity y p := by
  rw [GammaFace.logDensity_face _ _ rfl]
  rfl

theorem confines {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) :
    ∃ K : Set V, IsCompact K ∧ K⊆domain ∧ ∃ δ>0,
      Excludes P (meanGap s GammaFace.logDensity (GammaFace.truth p)) (domain\K) δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  obtain ⟨K₀,hK₀,hK₀d,d₀,hd₀,h₀⟩ := BurrSeamConfine.confines_low_shape s
    (fun _ _ ↦ law_interval_pos hp) (TrGamma.measurable_logDensity p) (TrGamma.integrable_logDensity_truth hp)
  obtain ⟨lo,hi,B,hlo,hhi,hB,d₁,hd₁,h₁⟩ := BurrSeamConfine.confines_shifted s
    (fun _ _ ↦ law_interval_pos hp) (TrGamma.measurable_logDensity p) (TrGamma.integrable_logDensity_truth hp)
  let A : Set Burr.Chart := Icc lo hi ×ˢ (Icc (-B) B ×ˢ Icc 0 (1/2))
  let f : Burr.Chart → V := fun r ↦ !₂[1,r.1,exp r.2.1,r.2.2]
  have hf : Continuous f := by unfold f; fun_prop
  have hg : ContinuousOn fromBurr K₀ := by
    intro r hr
    have hr' := hK₀d hr
    have hk : 0<r.1 := hr'.1
    have hc : 0<r.2.1 := hr'.2.1
    apply ContinuousAt.continuousWithinAt
    unfold fromBurr
    fun_prop (disch := positivity)
  let K := fromBurr '' K₀ ∪ f '' A
  have hK : IsCompact K := (hK₀.image_of_continuousOn hg).union
    ((isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).image hf)
  have hKd : K⊆domain := by
    rintro q (⟨r,hr,rfl⟩|⟨r,hr,rfl⟩)
    · exact fromBurr_mem (hK₀d hr)
    · exact ⟨⟨⟨zero_lt_one,hlo.trans_le hr.1.1,exp_pos _⟩,hr.2.2.1⟩,rfl⟩
  obtain ⟨G,hG,hgood⟩ := h₀.union h₁
  refine ⟨K,hK,hKd,min d₀ d₁/2,half_pos (lt_min hd₀ hd₁),G,hG,?_⟩
  intro n w hw q hq
  have hinterior (r : V) (hr : r∈domain\K) (ht : 0<r 3) :
      min d₀ d₁ < meanGap s GammaFace.logDensity (GammaFace.truth p) n w r := by
    let b := toBurr r
    have hb := toBurr_mem hr.1 ht
    have he := fromBurr_toBurr hr.1 ht
    have hs : b∈({q∈Burr.domain | q.1≤2}\K₀) ∪
          {q∈Burr.domain | 2≤q.1 ∧ ¬(q.2.1∈Icc lo hi ∧ |Burr.shiftedLocation q|≤B)} := by
      by_cases hk : b.1≤2
      · left
        refine ⟨⟨hb,hk⟩,?_⟩
        intro hmem
        exact hr.2 (Or.inl ⟨b,hmem,he⟩)
      · right
        refine ⟨hb,le_of_not_ge hk,?_⟩
        intro hs
        apply hr.2
        right
        refine ⟨(b.2.1,Burr.shiftedLocation b,b.1⁻¹),⟨hs.1,abs_le.mp hs.2,?_⟩,?_⟩
        · refine ⟨inv_nonneg.mpr hb.1.le,?_⟩
          simpa only [one_div] using inv_anti₀ (by norm_num : (0:ℝ)<2) (le_of_not_ge hk)
        · exact he
    have hh := hgood n w hw b hs
    simp only [meanGap,truth_log]
    simp_rw [logDensity_interior hr.1 ht]
    exact hh
  by_cases ht : 0<q 3
  · exact (half_lt_self (lt_min hd₀ hd₁)).trans (hinterior q hq ht)
  have hz : q 3=0 := le_antisymm (le_of_not_gt ht) hq.1.1.2
  let r : ℝ → V := fun t ↦ !₂[q 0,q 1,q 2,t]
  have hr0 : r 0=q := by
    ext i
    fin_cases i <;> simp [r,hz]
  have hc : Continuous r := by unfold r; fun_prop
  have hn : ∀ᶠ t in 𝓝[>] (0:ℝ), r t∈domain\K := by
    have hne : ∀ᶠ t in 𝓝 (0:ℝ), r t∈Kᶜ :=
      hc.continuousAt (hK.isClosed.isOpen_compl.mem_nhds (by simpa [hr0] using hq.2))
    filter_upwards [hne.filter_mono nhdsWithin_le_nhds,self_mem_nhdsWithin] with t htK ht
    exact ⟨⟨⟨⟨hq.1.1.1.1,hq.1.1.1.2.1,hq.1.1.1.2.2⟩,ht.le⟩,hq.1.2⟩,htK⟩
  have hgcont : ContinuousAt (fun v : V ↦ meanGap s GammaFace.logDensity (GammaFace.truth p) n w v) q := by
    unfold meanGap empiricalMean
    apply continuousAt_const.sub
    simp only [smul_eq_mul]
    apply continuousAt_const.mul
    have hc₀ (i : ℕ) : ContinuousAt (GammaFace.logDensity (s.obs i w)) q :=
      (GammaFace.contDiffAt_logDensity (s.obs i w) hq.1.1).continuousAt
    fun_prop
  have hlim : Tendsto (fun t ↦ meanGap s GammaFace.logDensity (GammaFace.truth p) n w (r t))
      (𝓝[>] (0:ℝ)) (𝓝 (meanGap s GammaFace.logDensity (GammaFace.truth p) n w q)) := by
    rw [← hr0] at hgcont ⊢
    exact (hgcont.comp hc.continuousAt).continuousWithinAt
  have hle : min d₀ d₁ ≤ meanGap s GammaFace.logDensity (GammaFace.truth p) n w q := by
    apply ge_of_tendsto hlim
    filter_upwards [hn,self_mem_nhdsWithin] with t hrt ht
    exact (hinterior (r t) hrt ht).le
  exact (half_lt_self (lt_min hd₀ hd₁)).trans_le hle

theorem consistent {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s GammaFace.logDensity domain m) :
    Consistent P m.estimate (GammaFace.truth p) := by
  obtain ⟨K,hK,hKd,δ,hδ,hconf⟩ := confines hp h s
  apply consistent_of_positive_excludes m (K := K) (domain := domain)
    (C := meanGap s GammaFace.logDensity (GammaFace.truth p)) (slack := fun _ _ ↦ 0)
    ⟨δ,hδ,hconf⟩ ?_ ?_ ?_
  · intro ε hε
    let A := K ∩ {q | ε ≤ dist q (GammaFace.truth p)}
    have hA : IsCompact A := hK.inter_right
      (isClosed_le continuous_const (continuous_id.dist continuous_const))
    have hpA : GammaFace.truth p ∉ A := by
      intro hhA
      have hh := hhA.2
      change ε ≤ dist (GammaFace.truth p) (GammaFace.truth p) at hh
      rw [dist_self] at hh
      exact (not_le_of_gt hε) hh
    exact compact_separation hp h s hA (inter_subset_left.trans hKd) hpA
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hg
    apply hw
    refine ⟨hg.1,?_⟩
    have hh := hg.2 (truth_mem hp h)
    change sampleLogLikelihood s GammaFace.logDensity n w (GammaFace.truth p) ≤
      sampleLogLikelihood s GammaFace.logDensity n w (m.estimate n w) at hh
    unfold meanGap empiricalMean
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hh (by positivity : 0 ≤ (n:ℝ)⁻¹))

open Face FaceHessianCommon

abbrev U := EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def e : Fin 3 ↪ Fin 4 := Fin.succEmb 3
def A : U →L[ℝ] V := Held.includeCoordinates e
def chart (p : TrGamma.Parameter) (z : U) : V := GammaFace.truth p+A z
def L (p : TrGamma.Parameter) (y : ℝ) (z : U) : ℝ :=
  GammaFace.logDensity y (chart p z)
def M (p : TrGamma.Parameter) := Held.information A (GammaFace.information p)
def G (p : TrGamma.Parameter) (y : ℝ) : U := A.adjoint (GammaFace.faceScore y p)
def fitDomain (p : TrGamma.Parameter) : Set U := chart p ⁻¹' domain
def nullDomain (p : TrGamma.Parameter) : Set U := fitDomain p ∩ coordinateNull 2

theorem A_isometry : Isometry A := Held.includeCoordinates_isometry e
theorem chart_zero (p : TrGamma.Parameter) : chart p 0=GammaFace.truth p := by simp [chart]
theorem chart_isometry (p : TrGamma.Parameter) : Isometry (chart p) := by
  intro x y
  rw [chart,chart,edist_add_left]
  exact A_isometry x y
theorem chart_first (p : TrGamma.Parameter) (z : U) : chart p z 0=p 0 := by
  unfold chart A
  rw [PiLp.add_apply,Held.includeCoordinates_held e z (by
    rintro ⟨i,hi⟩
    fin_cases i <;> simp [e,Fin.succEmb] at hi),add_zero]
  rfl
theorem chart_free (p : TrGamma.Parameter) (z : U) (i : Fin 3) :
    chart p z (e i)=GammaFace.truth p (e i)+z i := by
  unfold chart A
  rw [PiLp.add_apply,Held.includeCoordinates_free]
theorem fit_iff {p : TrGamma.Parameter} (h : p 0=1) (z : U) :
    z∈fitDomain p ↔ 0<p 1+z 0 ∧ 0<p 2+z 1 ∧ 0≤z 2 := by
  have h1 := chart_free p z 0
  have h2 := chart_free p z 1
  have h3 := chart_free p z 2
  change chart p z 1=p 1+z 0 at h1
  change chart p z 2=p 2+z 1 at h2
  change chart p z 3=0+z 2 at h3
  change ((0<chart p z 0 ∧ 0<chart p z 1 ∧ 0<chart p z 2) ∧
    (0≤chart p z 3)) ∧ chart p z 0=1 ↔ _
  rw [chart_first,h,h1,h2,h3,zero_add]
  simp
  tauto

theorem fit_convex {p : TrGamma.Parameter} (h : p 0=1) : Convex ℝ (fitDomain p) := by
  apply convex_domain.affine_preimage (AffineMap.mk (chart p) A.toLinearMap ?_)
  intro x y
  simp [chart,add_assoc,add_left_comm,add_comm]
theorem null_convex {p : TrGamma.Parameter} (h : p 0=1) : Convex ℝ (nullDomain p) :=
  (fit_convex h).inter (coordinateNull_convex 2)
theorem fit_truth {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1) :
    (0:U)∈fitDomain p := by
  change chart p 0∈domain
  rw [chart_zero]
  exact truth_mem hp h
theorem null_truth {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1) :
    (0:U)∈nullDomain p := ⟨fit_truth hp h,by rfl⟩
theorem null_subset (p : TrGamma.Parameter) : nullDomain p⊆fitDomain p := inter_subset_left

theorem M_eq_submatrix (p : TrGamma.Parameter) : M p=(GammaFace.information p).submatrix e e :=
  Held.includeCoordinates_information e _
theorem scoreMoments {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) :
    ScoreMoments (TrGamma.law p) (G p) (M p) :=
  Held.scoreMoments_restrict (GammaFace.scoreMoments hp) A A_isometry.injective

theorem chart_consistent {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    {D : Set U} (hD : D⊆fitDomain p) (ht : (0:U)∈D)
    (s : IIDSample P (TrGamma.law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) : Consistent P m.estimate 0 := by
  obtain ⟨K,hK,hKd,d,hd,hconf⟩ := confines hp h s
  apply consistent_of_positive_excludes m (K:=chart p ⁻¹' K) (domain:=D)
    (C:=meanGap s (L p) 0) (slack:=fun _ _ ↦ 0)
  · refine ⟨d,hd,?_⟩
    have hE := Held.excludes_preimage hconf (chart p)
    have he : (fun n ω t ↦ meanGap s GammaFace.logDensity (GammaFace.truth p) n ω (chart p t)) =
        meanGap s (L p) 0 := by
      funext n w t
      simp [meanGap,L,chart_zero]
    rw [he] at hE
    exact hE.mono (fun z hz ↦ ⟨hD hz.1,hz.2⟩) le_rfl
  · intro ε hε
    let B := K∩{v | ε≤dist v (GammaFace.truth p)}
    have hB : IsCompact B := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
    have htB : GammaFace.truth p∉B := by
      intro hmem
      have hh := hmem.2
      change ε≤dist (GammaFace.truth p) (GammaFace.truth p) at hh
      simpa using hε.not_ge (by simpa using hh)
    obtain ⟨d,hd,hE⟩ := compact_separation hp h s hB (inter_subset_left.trans hKd) htB
    refine ⟨d,hd,?_⟩
    have hh := Held.excludes_preimage hE (chart p)
    have he : (fun n ω t ↦ meanGap s GammaFace.logDensity (GammaFace.truth p) n ω (chart p t)) =
        meanGap s (L p) 0 := by funext n w t; simp [meanGap,L,chart_zero]
    rw [he] at hh
    apply hh.mono ?_ le_rfl
    intro z hz
    refine ⟨hz.1,?_⟩
    change ε≤dist (chart p z) (GammaFace.truth p)
    rw [← chart_zero p,(chart_isometry p).dist_eq]
    exact hz.2
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hw hmax
    apply hw
    exact ⟨hmax.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hmax.2 ht) (by positivity))⟩

theorem A_norm (z : U) : ‖A z‖=‖z‖ := by
  simpa [dist_eq_norm] using A_isometry.dist_eq z 0

def chartInfo {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) : Information (op (M p)) where
  symmetric x y := by
    rw [M,Held.information_operator]
    simp only [ContinuousLinearMap.comp_apply,ContinuousLinearMap.adjoint_inner_left]
    exact (GammaFace.positiveInformation hp).symmetric (A x) (A y)
  curvature := (GammaFace.positiveInformation hp).curvature
  positive := (GammaFace.positiveInformation hp).positive
  lower z := by
    rw [M,Held.information_quadratic,← A_norm z]
    exact (GammaFace.positiveInformation hp).lower (A z)

set_option maxHeartbeats 800000 in
theorem sample_measurable {p : TrGamma.Parameter} (s : IIDSample P (TrGamma.law p)) {f : Ω→U}
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s (L p) n ω (f ω)) P := by
  have hc : Continuous (chart p) := by unfold chart; fun_prop
  have hf' : AEMeasurable (fun w ↦ chart p (f w)) P := hc.measurable.comp_aemeasurable hf
  change AEMeasurable (fun ω ↦ ∑ i ∈ Finset.range n,
    GammaFace.logDensity (s.obs i ω) (chart p (f ω))) P
  apply Finset.aemeasurable_fun_sum
  intro i hi
  exact GammaFace.aemeasurable_logDensity (s.law i).aemeasurable hf'


set_option maxHeartbeats 800000 in
theorem chart_expansions {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {D : Set U} (hD : D⊆fitDomain p) :
    UniformExpansion P (localDomain D 0) (contrast s (L p) 0)
      (op (M p)) (normalizedScore s (G p)) ∧
    RelativeExpansion P (localDomain D 0) (contrast s (L p) 0)
      (op (M p)) (normalizedScore s (G p)) (chartInfo hp).curvature := by
  have H := GammaFace.joint_expansions hp s (D:=GammaFace.domain) Subset.rfl
  have hchart (n : ℕ) (h : U) : chart p (localMap 0 n h)=localMap (GammaFace.truth p) n (A h) := by
    simp [chart,localMap_apply,map_smul]
  have hpD (n : ℕ) (z : U) (hz : z∈localDomain D 0 n) :
      A z∈localDomain GammaFace.domain (GammaFace.truth p) n := by
    change localMap (GammaFace.truth p) n (A z)∈GammaFace.domain
    rw [← hchart]
    exact (hD hz).1
  have hcontrast (n : ℕ) (ω : Ω) (z : U) : contrast s (L p) 0 n ω z =
      contrast s GammaFace.logDensity (GammaFace.truth p) n ω (A z) := by
    simp only [contrast,sampleLogLikelihood,L,chart_zero,hchart]
  have hscore (n : ℕ) (ω : Ω) : normalizedScore s (G p) n ω =
      A.adjoint (normalizedScore s (fun y ↦ GammaFace.faceScore y p) n ω) := by
    simp [normalizedScore,G,map_sum,map_smul]
  have hcriterion (n : ℕ) (ω : Ω) (z : U) :
      criterion (op (M p)) (normalizedScore s (G p) n ω) z =
      criterion (op (GammaFace.information p)) (normalizedScore s (fun y ↦ GammaFace.faceScore y p) n ω) (A z) := by
    rw [criterion,criterion,M,Held.information_quadratic,hscore,ContinuousLinearMap.adjoint_inner_left]
  constructor
  · intro R ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (H.1 R ε hε)
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω
    rintro ⟨z,hz,hR,he⟩
    refine ⟨A z,hpD n z hz,by rwa [A_norm],?_⟩
    rwa [hcontrast,hcriterion] at he
  · obtain ⟨r,hr,hrel⟩ := H.2
    refine ⟨r,hr,?_⟩
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hrel
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω
    rintro ⟨z,hz,hpos,hR,he⟩
    refine ⟨A z,hpD n z hz,by rwa [A_norm],by rwa [A_norm],?_⟩
    rw [A_norm,← hcontrast,← hcriterion]
    exact he

theorem fit_tangent {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1) :
    tangent (fitDomain p) 0 = {z : U | 0≤⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ} := by
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  have hlocal (z : U) (hz : 0≤z 2) : ∀ᶠ n in atTop, z∈localDomain (fitDomain p) 0 n := by
    have h0 : 0<p 1 := hp.2.1
    have h1 : 0<p 2 := hp.2.2
    filter_upwards [hscale.eventually (eventually_gt_atTop (|z 0|/p 1)),
      hscale.eventually (eventually_gt_atTop (|z 1|/p 2))] with n hn₀ hn₁
    change localMap 0 n z∈fitDomain p
    rw [fit_iff h]
    simp only [localMap_apply,zero_add,PiLp.smul_apply,smul_eq_mul]
    have h₀ := (div_lt_iff₀ h0).mp hn₀
    have h₁ := (div_lt_iff₀ h1).mp hn₁
    have hs := Face.scale_pos n
    refine ⟨?_,?_,mul_nonneg (inv_nonneg.mpr hs.le) hz⟩
    · rw [inv_mul_eq_div]
      have hh : -p 1<z 0/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [neg_abs_le (z 0)])
      linarith
    · rw [inv_mul_eq_div]
      have hh : -p 2<z 1/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [neg_abs_le (z 1)])
      linarith
  have he : {z : U | 0≤⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ} = coordinateDomain 2 := by
    ext z
    change 0≤⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ ↔ 0≤z 2
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  apply Subset.antisymm
  · unfold tangent
    apply closure_minimal _ (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2))
    intro z hz
    obtain ⟨n,hn⟩ := mem_iUnion.mp hz
    change localMap 0 n z∈fitDomain p at hn
    rw [fit_iff h] at hn
    change 0≤z 2
    have hh := hn.2.2
    simp only [localMap_apply,zero_add,PiLp.smul_apply,smul_eq_mul] at hh
    exact nonneg_of_mul_nonneg_right hh (inv_pos.mpr (Face.scale_pos n))
  · intro z hz
    obtain ⟨n,hn⟩ := (hlocal z hz).exists
    exact local_subset_tangent _ _ n hn

theorem null_tangent {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1) :
    tangent (nullDomain p) 0 = {z : U | ⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ=0} := by
  have he : {z : U | ⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ=0} = coordinateNull 2 := by
    ext z
    change ⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ=0 ↔ z 2=0
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  apply Subset.antisymm
  · unfold tangent
    apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 _ 2) continuous_const)
    intro z hz
    obtain ⟨n,hn⟩ := mem_iUnion.mp hz
    have hh : localMap 0 n z 2=0 := hn.2
    simp only [localMap_apply,zero_add,PiLp.smul_apply,smul_eq_mul] at hh
    exact (mul_eq_zero.mp hh).resolve_left (inv_ne_zero (Face.scale_pos n).ne')
  · intro z hz
    have ht : z∈tangent (fitDomain p) 0 := by
      rw [fit_tangent hp h]
      change 0≤⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ
      rw [EuclideanSpace.basisFun_inner,show z 2=0 from hz]
    -- Recover the point by a sufficiently large feasible dilation.
    have hscale : Tendsto Face.scale atTop atTop := by
      refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact (Face.scale_eq hn).symm
    obtain ⟨n,hn₀,hn₁⟩ := ((hscale.eventually (eventually_gt_atTop (|z 0|/p 1))).and
      (hscale.eventually (eventually_gt_atTop (|z 1|/p 2)))).exists
    apply local_subset_tangent _ _ n
    change localMap 0 n z∈nullDomain p
    have hs := Face.scale_pos n
    have h₀ := (div_lt_iff₀ hp.2.1).mp hn₀
    have h₁ := (div_lt_iff₀ hp.2.2).mp hn₁
    refine ⟨?_,?_⟩
    · rw [fit_iff h]
      simp only [localMap_apply,zero_add,PiLp.smul_apply,smul_eq_mul,show z 2=0 from hz,mul_zero,le_refl,and_true]
      constructor
      · rw [inv_mul_eq_div]
        have hh : -p 1<z 0/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [neg_abs_le (z 0)])
        linarith
      · rw [inv_mul_eq_div]
        have hh : -p 2<z 1/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [neg_abs_le (z 1)])
        linarith
    · change localMap 0 n z 2=0
      simp [localMap_apply,PiLp.smul_apply,show z 2=0 from hz]

set_option maxHeartbeats 800000 in
theorem mle_limit_restricted {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    {D : Set U} (hD : D⊆fitDomain p) (hd : Convex ℝ D) (ht : (0:U)∈D)
    (s : IIDSample P (TrGamma.law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    let I := chartInfo hp
    let b := argmax (C:=tangent D 0) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M p) : U → U)) (fun _ ↦ P) (multivariateGaussian 0 (M p)⁻¹) := by
  have hc := chart_consistent hp h hD ht s m hm
  have H := chart_expansions hp s hD
  have hh := Face.local_mle_limit hd ht (chartInfo hp)
    (score_clt (g:=fun y (_:U) ↦ G p y) (p:=0) (scoreMoments hp) s)
    H.1 H.2 m hm hc
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s aemeasurable_const n))
  exact ⟨hc,hh.1⟩

theorem mle_limit_face {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) (fitDomain p) m) :
    let I := chartInfo hp
    let b := argmax (C:=tangent (fitDomain p) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hp h)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M p) : U → U)) (fun _ ↦ P) (multivariateGaussian 0 (M p)⁻¹) :=
  mle_limit_restricted hp h Subset.rfl (fit_convex h) (fit_truth hp h) s m hm

set_option maxHeartbeats 800000 in
theorem profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) (fitDomain p) m)
    (hf : MaximizesInProbability s (L p) (nullDomain p) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  let J := M p
  let S := scoreMoments hp
  let I := chartInfo hp
  let v := EuclideanSpace.basisFun (Fin 3) ℝ 2
  have hv : v ≠ 0 := by
    intro he
    have hh := congrArg (fun q : U ↦ q 2) he
    simp [v,EuclideanSpace.basisFun_apply] at hh
  have hD := (mle_limit_face hp h s m hm).2
  have hF := (mle_limit_restricted hp h (null_subset p) (null_convex h) (null_truth hp h) s f hf).2
  have hl := Face.likelihood_ratio_limit (fit_convex h) (null_convex h) (fit_truth hp h) (null_truth hp h) I
    (score_clt (g:=fun k (_:U) ↦ G p k) (p:=0) S s) (chart_expansions hp s Subset.rfl).1
    (chart_expansions hp s (null_subset p)).1 m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s (f.measurable_estimate n).aemeasurable n))
  let w := op J⁻¹ v
  have hmid (x : U) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp S.posDef.isUnit),map_one]
    rfl
  have hpos : 0 < ⟪v,w⟫_ℝ := by
    change 0 < ⟪v,op J⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr S.posDef).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr S.posDef).posSemidef hpos
  have hLaw := halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ (fit_convex h) (fit_truth hp h)) (tangent_convex _ _ (null_convex h) (null_truth hp h))
    (zero_mem_tangent _ _ (fit_truth hp h)) (zero_mem_tangent _ _ (null_truth hp h))
    I (fit_tangent hp h) (null_tangent hp h)
    (fun z : U ↦ (rfl : op J z=op J z)) (hmid v) hpos hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:U) J⁻¹).map
      (fun z ↦ 2 * (criterion (op J) (op J z)
        (argmax (C:=tangent (nullDomain p) 0) isClosed_closure (zero_mem_tangent _ _ (null_truth hp h)) I (op J z)) -
        criterion (op J) (op J z)
        (argmax (C:=tangent (fitDomain p) 0) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp h)) I (op J z)))) = chiBarLaw := by
    unfold chiBarLaw
    convert hLaw.map_eq using 1
    simp only [J]
    congr 1
  simp only [J] at he
  simpa only [Measure.map_id,he] using hl.tendsto


open LogLocScale
def physical (q : V) : ℝ×ℝ×ℝ :=
  ((q 3)⁻¹,q 1,exp (-(toBurr q).2.2))

def inverseLog (x : Positive) (q : V) : ℝ :=
  GammaFace.logDensity ((dataEquiv true).symm x) q-log (x:ℝ)

theorem inverseLog_interior {q : V} (hq : q∈domain) (ht : 0<q 3) (x : Positive) :
    inverseLog x q=UnivariateML.ShapeFacesInverseBurr.logDensity
      (physical q).1 (physical q).2.1 (physical q).2.2 x := by
  rw [inverseLog,logDensity_interior hq ht,symm_dataEquiv]
  have hx : 0<(x:ℝ) := x.property
  unfold physical Burr.logDensity Burr.z UnivariateML.BurrHeld.softplus
    UnivariateML.ShapeFacesInverseBurr.logDensity
  simp only [sign,if_true,neg_one_mul]
  rw [Real.rpow_def_of_pos (div_pos (exp_pos _) hx),
    log_div (exp_pos _).ne' hx.ne',log_exp]
  have h1 : (toBurr q).1=(q 3)⁻¹ := rfl
  have h2 : (toBurr q).2.1=q 1 := rfl
  rw [h1,h2]
  ring_nf

theorem inverseLog_face {q : V} (hq : q∈domain) (ht : q 3=0) (x : Positive) :
    inverseLog x q = log (q 1)-log (x:ℝ)+
      q 1*log ((q 2)⁻¹/(x:ℝ))-((q 2)⁻¹/(x:ℝ))^(q 1) := by
  rw [inverseLog,GammaFace.logDensity_face _ _ ht,
    weibull_eq (show GammaFace.nuisance q 0=1 from hq.2),symm_dataEquiv]
  have hx : 0<(x:ℝ) := x.property
  have hq₂ : 0<q 2 := hq.1.1.2.2
  rw [Real.rpow_def_of_pos (div_pos (inv_pos.mpr hq₂) hx),
    log_div (inv_pos.mpr hq₂).ne' hx.ne',log_inv]
  unfold Burr.weibullLog
  change log (q 1)+q 1*(sign true*log (x:ℝ)-log (q 2))-
    exp (q 1*(sign true*log (x:ℝ)-log (q 2)))-log (x:ℝ)=_
  simp [sign]
  ring_nf

def inverseLaw (p : TrGamma.Parameter) : Measure Positive :=
  (TrGamma.law p).map (dataEquiv true)
def inverseL (p : TrGamma.Parameter) (x : Positive) (z : U) : ℝ :=
  inverseLog x (chart p z)

theorem inverseLaw_back (p : TrGamma.Parameter) : (inverseLaw p).map (dataEquiv true).symm=TrGamma.law p := by
  rw [inverseLaw,Measure.map_map (dataEquiv true).symm.measurable (dataEquiv true).measurable]
  simp

def reflectedSample {p : TrGamma.Parameter} (s : IIDSample P (inverseLaw p)) :
    IIDSample P (TrGamma.law p) where
  obs i := (dataEquiv true).symm ∘ s.obs i
  independent := (s.mapObservations (dataEquiv true).symm.measurable).independent
  law i := by
    rw [← inverseLaw_back p]
    exact (s.mapObservations (dataEquiv true).symm.measurable).law i

theorem reflectedSample_obs {p : TrGamma.Parameter} (s : IIDSample P (inverseLaw p)) (i : ℕ) (w : Ω) :
    (reflectedSample s).obs i w=(dataEquiv true).symm (s.obs i w) := rfl

theorem inverse_max {p : TrGamma.Parameter} (s : IIDSample P (inverseLaw p))
    {D : Set U} (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (inverseL p) D m) :
    MaximizesInProbability (reflectedSample s) (L p) D m := by
  have hh := (s.maximizesInProbability_mapObservations_iff (dataEquiv true).symm
    (L:=inverseL p) (K:=L p) (D:=D) (c:=fun y ↦ log ((dataEquiv true y):ℝ)) (by
      intro x z hz
      unfold inverseL inverseLog L
      rw [MeasurableEquiv.apply_symm_apply,sub_add_cancel]) m).mpr hm
  exact hh

theorem inverse_mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (inverseLaw p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (inverseL p) (fitDomain p) m) :
    let I := chartInfo hp
    let b := argmax (C:=tangent (fitDomain p) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hp h)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M p) : U → U)) (fun _ ↦ P) (multivariateGaussian 0 (M p)⁻¹) :=
  mle_limit_face hp h (reflectedSample s) m (inverse_max s m hm)

theorem inverse_profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (inverseLaw p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (inverseL p) (fitDomain p) m)
    (hf : MaximizesInProbability s (inverseL p) (nullDomain p) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (inverseL p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (inverseL p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have hl := profile_lr hp h (reflectedSample s) m f (inverse_max s m hm) (inverse_max s f hf)
  have he (n : ℕ) (w : Ω) (z : U) : sampleLogLikelihood s (inverseL p) n w z =
      sampleLogLikelihood (reflectedSample s) (L p) n w z -
        ∑ i∈Finset.range n, log (s.obs i w:ℝ) := by
    simp only [sampleLogLikelihood,inverseL,inverseLog,L,reflectedSample_obs,Finset.sum_sub_distrib]
  simp_rw [he,sub_sub_sub_cancel_right]
  exact hl

theorem chart_covers {p : TrGamma.Parameter} (h : p 0=1) {q : V} (hq : q∈domain) :
    ∃ z∈fitDomain p, chart p z=q := by
  let z : U := !₂[q 1-p 1,q 2-p 2,q 3]
  have he : chart p z=q := by
    ext i
    fin_cases i
    · change chart p z 0=q 0
      rw [chart_first,h,hq.2]
    · have hh := chart_free p z 0
      change chart p z 1=p 1+(q 1-p 1) at hh
      change chart p z 1=q 1
      exact hh.trans (by ring)
    · have hh := chart_free p z 1
      change chart p z 2=p 2+(q 2-p 2) at hh
      change chart p z 2=q 2
      exact hh.trans (by ring)
    · have hh := chart_free p z 2
      change chart p z 3=0+q 3 at hh
      simpa using hh
  exact ⟨z,by change chart p z∈domain; rwa [he],he⟩

theorem physical_covers {p : TrGamma.Parameter} (h : p 0=1)
    {k c s : ℝ} (hk : 0<k) (hc : 0<c) (hs : 0<s) :
    ∃ z∈fitDomain p, 0<chart p z 3 ∧ physical (chart p z)=(k,c,s) := by
  let b : Burr.Chart := (k,c,-log s)
  have hb : b∈Burr.domain := ⟨hk,hc,mem_univ _⟩
  obtain ⟨z,hz,he⟩ := chart_covers h (fromBurr_mem hb)
  refine ⟨z,hz,?_,?_⟩
  · rw [he]; exact inv_pos.mpr hk
  · rw [he]
    unfold physical
    rw [toBurr_fromBurr hb]
    change ((k⁻¹)⁻¹,c,exp (-(-log s)))=(k,c,s)
    rw [inv_inv,neg_neg,exp_log hs]

end
end Asymptotics.InvBurrWeibullFace
end
