module
public import Asymptotics.Families.Twopiece4GedGlobalPoisson
public import Asymptotics.Families.Twopiece3FreeUniformTight
public import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import all UnivariateML.Family.TwoPieceGED

set_option linter.style.header false
set_option linter.unusedSectionVars false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4GedHeldArgmax
open Twopiece4GedProfilePath Twopiece4GedPathLaw Twopiece4GedGlobalPoisson Twopiece4UniformSoftmin
open Threshold UnivariateML.TwoPieceGED

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ ρ : ℝ}

def fitEvent (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω ℝ) (n : ℕ) (w : Ω) : Prop :=
  ∀ hn : 0<n, m.estimate n w∈Icc (0:ℝ) n ∧
    IsMaxOn (criterion hn (sampleMarks s n w)) (Icc (0:ℝ) n) (m.estimate n w)

theorem fit_tight (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    BoundedInProbability P m.estimate := by
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hprob⟩ := Twopiece3FreeUniformRate.reciprocal_shape_tight hρ s e he
  refine ⟨B,hB.le,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hprob,hfit.eventually (Iio_mem_nhds he)] with n hn hN hF
  let A := {w | ∃ m b v : ℝ,0<b ∧ 1≤v ∧ v≤(n:ℝ)/B ∧
    0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ)}
  let F := {w | ¬fitEvent s m n w}
  have hsub : ∀ᵐ w ∂P,w∈{w | B<‖m.estimate n w‖} → w∈A∪F := by
    filter_upwards [Twopiece2HeldUniformDepth.observations_ae hρ s] with w hw hb
    by_cases hf : fitEvent s m n w
    · left
      let τ := m.estimate n w
      have ht := (hf hn).1
      have hτ : B<τ := by simpa [τ,Real.norm_eq_abs,abs_of_nonneg ht.1] using hb
      have htp : 0<τ := hB.trans hτ
      let x : Fin n→ℝ := fun i ↦ s.obs i w
      have hx : ∀ i,x i≠μ := by
        intro i hi
        have hh := (hw i.val).1
        change 0 < |x i-μ|/ρ at hh
        rw [hi,sub_self,abs_zero,zero_div] at hh
        exact hh.false
      let v := (n:ℝ)/τ
      have hv : 1≤v := (le_div_iff₀ htp).2 (by simpa using ht.2)
      have hvB : v≤(n:ℝ)/B := div_le_div_of_nonneg_left (Nat.cast_nonneg n) hB hτ.le
      have hvp : 0<v := zero_lt_one.trans_le hv
      obtain ⟨hb',hp,hmax⟩ := freeSdProfile_scales hn hvp (x:=x) (μ:=μ) ⟨⟨0,hn⟩,hx ⟨0,hn⟩⟩
      have hg := (hf hn).2 (show (0:ℝ)∈Icc 0 (n:ℝ) from ⟨le_rfl,Nat.cast_nonneg n⟩)
      change criterion hn (sampleMarks s n w) 0≤criterion hn (sampleMarks s n w) τ at hg
      have hz : 0≤criterion hn (sampleMarks s n w) 0 := by
        rw [criterion_zero]
        obtain ⟨i,hi⟩ := first_witness hn (sampleMarks s n w)
        rw [hi]
        change 0≤ -(n:ℝ)*log (|x i-μ|/ρ)
        have hr := hw i.val
        change 0 < |x i-μ|/ρ ∧ |x i-μ|/ρ<1 at hr
        exact mul_nonneg_of_nonpos_of_nonpos (neg_nonpos.mpr (Nat.cast_nonneg n)) (log_nonpos hr.1.le hr.2.le)
      have hprof := hz.trans hg
      change 0≤criterion hn (Twopiece4GedMarkProfile.mark x μ ρ) τ at hprof
      rw [actual_profile hn x hρ htp hx,hp] at hprof
      exact ⟨μ,bestKernelScale x v μ,v,hb',hv,hvB,hprof⟩
    · exact Or.inr hf
  have hh : P (A∪F)<e+e := (measure_union_le _ _).trans_lt (ENNReal.add_lt_add hN hF)
  have heq : e+e=min η 1 := by rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact (measure_mono_ae (s:={w | B<‖m.estimate n w‖}) (t:=A∪F) hsub).trans_lt (hh.trans_le (heq ▸ min_le_left _ _))

/-- Window selection agrees with the actual fitted shape whenever the
fit lies inside the window. Elsewhere choose a measurable maximizer. -/
noncomputable def windowShape (R : ℝ) (hR : 0<R)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (m : EstimatorSequence Ω ℝ)
    (n : ℕ) (w : Ω) : ↑(Icc (0:ℝ) R) := by
  classical
  exact if h : m.estimate n w∈Icc (0:ℝ) R then ⟨m.estimate n w,h⟩
    else selector R hR (samplePath R s n w)

theorem windowShape_measurable (R : ℝ) (hR : 0<R)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (m : EstimatorSequence Ω ℝ) (n : ℕ) :
    AEMeasurable (windowShape R hR s m n) P := by
  classical
  have h : AEMeasurable (fun w ↦ (windowShape R hR s m n w:ℝ)) P := by
    let A := m.estimate n ⁻¹' Icc (0:ℝ) R
    have hA : MeasurableSet A := (m.measurable_estimate n) measurableSet_Icc
    rw [show (fun w ↦ (windowShape R hR s m n w:ℝ))=
        A.piecewise (m.estimate n) (fun w ↦ (selector R hR (samplePath R s n w):ℝ)) by
      ext w; by_cases hw : m.estimate n w∈Icc (0:ℝ) R <;> simp [windowShape,hw,A,piecewise]]
    exact ((m.measurable_estimate n).aestronglyMeasurable.restrict.piecewise hA.nullMeasurableSet
      (measurable_subtype_coe.comp_aemeasurable ((selector_measurable R hR).comp_aemeasurable
        ((path_measurable R n).comp_aemeasurable (sampleMarks_measurable s n)))).aestronglyMeasurable.restrict).aemeasurable

  exact h.subtype_mk

theorem windowShape_max (R : ℝ) (hR : 0<R)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (m : EstimatorSequence Ω ℝ)
    {n : ℕ} (hn : 0<n) (hnR : R≤n) (w : Ω) (hf : fitEvent s m n w) :
    IsMaxOn (samplePath R s n w) univ (windowShape R hR s m n w) := by
  classical
  by_cases hw : m.estimate n w∈Icc (0:ℝ) R
  · rw [windowShape,dite_eq_left hw]
    intro t _
    change path R n (sampleMarks s n w) t≤path R n (sampleMarks s n w) ⟨m.estimate n w,hw⟩
    rw [path_eval hn,path_eval hn]
    exact (hf hn).2 ⟨t.property.1,t.property.2.trans hnR⟩
  · rw [windowShape,dite_eq_right hw]
    exact selector_max R hR _

theorem windowShape_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (windowShape R hR s m) atTop
      (fun z ↦ selector R hR (poissonPath R hR z)) (fun _ ↦ P) law := by
  apply RateupArgmax.compact_argmax_limit _ _ _ _
    (windowShape_measurable R hR s m)
    ((selector_measurable R hR).comp (poissonPath_measurable R hR)).aemeasurable
    (sample_path_limit hρ s hR)
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ),tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop R)] with n hn hR'
    exact measure_mono (fun w hw hf ↦ hw (windowShape_max R hR s m hn hR' w hf))
  · filter_upwards [poissonPath_unique R hR] with z hz t ht
    exact hz t _ ht (selector_max R hR _)


/-- Bounded mark for applying the existing compact argmax theorem to
the pair (shape, attained profile value). -/
noncomputable def encode (v : ℝ) : ↑(Icc (-1:ℝ) 1) :=
  ⟨v/(1+|v|),by
    have hp : 0<1+|v| := by positivity
    have h : |v/(1+|v|)|<1 := by
      rw [abs_div,abs_of_pos hp]
      exact (div_lt_one hp).2 (by linarith)
    exact ⟨(abs_lt.mp h).1.le,(abs_lt.mp h).2.le⟩⟩

theorem encode_continuous : Continuous encode := by
  unfold encode
  have hc : Continuous (fun v : ℝ ↦ v/(1+|v|)) := continuous_id.div
    (continuous_const.add continuous_abs) (fun v ↦ (show 0<1+|v| by positivity).ne')
  exact hc.subtype_mk _

noncomputable def decode (v : ℝ) := v/(1-|v|)

theorem encode_abs (v : ℝ) : |(encode v:ℝ)|<1 := by
  change |v/(1+|v|)|<1
  rw [abs_div,abs_of_pos (show 0<1+|v| by positivity)]
  exact (div_lt_one (by positivity)).2 (by linarith)

theorem decode_encode (v : ℝ) : decode (encode v)=v := by
  have hp : 0<1+|v| := by positivity
  change (v/(1+|v|))/(1-|v/(1+|v|)|)=v
  rw [abs_div,abs_of_pos hp]
  have he : 1-|v|/(1+|v|)=1/(1+|v|) := by field_simp [hp.ne']; ring
  rw [he]
  field_simp [hp.ne']

theorem decode_measurable : Measurable decode := by unfold decode; fun_prop

theorem decode_continuousAt {v : ℝ} (hv : |v|<1) : ContinuousAt decode v :=
  continuousAt_id.div (continuousAt_const.sub continuous_abs.continuousAt) (by linarith : 1-|v|≠0)

section CompactMark
variable {R : ℝ}
local notation "T" => Icc (0:ℝ) R
local notation "J" => Icc (-1:ℝ) 1

noncomputable def augment (f : C(T,ℝ)) : C(T×J,ℝ) :=
  ⟨fun q ↦ f q.1-((q.2:ℝ)-(encode (f q.1):ℝ))^2,by
    have h : Continuous (fun q : T×J ↦ f q.1) := f.continuous.comp continuous_fst
    exact h.sub (((continuous_subtype_val.comp continuous_snd).sub
      (continuous_subtype_val.comp (encode_continuous.comp h))).pow 2)⟩

theorem augment_continuous : Continuous (augment (R:=R)) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  have h : Continuous (fun z : C(T,ℝ)×(T×J) ↦ z.1 z.2.1) :=
    continuous_eval.comp (continuous_fst.prodMk (continuous_fst.comp continuous_snd))
  exact h.sub (((continuous_subtype_val.comp (continuous_snd.comp continuous_snd)).sub
    (continuous_subtype_val.comp (encode_continuous.comp h))).pow 2)

theorem augment_max (f : C(T,ℝ)) (a : T) (ha : IsMaxOn f univ a) :
    IsMaxOn (augment f) univ (a,encode (f a)) := by
  intro p _
  change f p.1-((p.2:ℝ)-(encode (f p.1):ℝ))^2≤f a-((encode (f a):ℝ)-(encode (f a):ℝ))^2
  have h := ha (mem_univ p.1)
  change f p.1≤f a at h
  nlinarith [sq_nonneg ((p.2:ℝ)-(encode (f p.1):ℝ))]

theorem augment_unique (f : C(T,ℝ)) (a : T) (ha : IsMaxOn f univ a)
    (hu : ∀ t : T,IsMaxOn f univ t→t=a) (q : T×J) (hq : IsMaxOn (augment f) univ q) :
    q=(a,encode (f a)) := by
  have h := hq (mem_univ (a,encode (f a)))
  change f a-((encode (f a):ℝ)-(encode (f a):ℝ))^2≤
    f q.1-((q.2:ℝ)-(encode (f q.1):ℝ))^2 at h
  have h1 := ha (mem_univ q.1)
  change f q.1≤f a at h1
  have he : f q.1=f a := by nlinarith [sq_nonneg ((q.2:ℝ)-(encode (f q.1):ℝ))]
  have hm : IsMaxOn f univ q.1 := fun t ht ↦ he ▸ ha ht
  have hq1 := hu q.1 hm
  have hq2 : q.2=encode (f a) := by
    apply Subtype.ext
    rw [he] at h
    nlinarith
  exact Prod.ext hq1 hq2

noncomputable def windowFitTuple (R : ℝ) (hR : 0<R)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (m : EstimatorSequence Ω ℝ)
    (n : ℕ) (w : Ω) :=
  ((windowShape R hR s m n w:ℝ),
    (eulerMascheroniConstant-1)*(windowShape R hR s m n w:ℝ)-
      (samplePath R s n w) (windowShape R hR s m n w))

theorem windowFitTuple_measurable (R : ℝ) (hR : 0<R)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (m : EstimatorSequence Ω ℝ) (n : ℕ) :
    AEMeasurable (windowFitTuple R hR s m n) P := by
  have ha := windowShape_measurable R hR s m n
  have hf := (path_measurable R n).comp_aemeasurable (sampleMarks_measurable s n)
  have hv := measurable_subtype_coe.comp_aemeasurable ha
  exact hv.prodMk ((aemeasurable_const.mul hv).sub
    (continuous_eval.measurable.comp_aemeasurable (hf.prodMk ha)))

/-- The compact argmax theorem applied once to the marked criterion;
its second coordinate recovers the attained unprofiled width. -/
theorem windowFitTuple_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hR : 0<R) :
    TendstoInDistribution (windowFitTuple R hR s m) atTop (windowStat R) (fun _ ↦ P) law := by
  let F := samplePath R s
  let G := poissonPath R hR
  let a := windowShape R hR s m
  let b (z : Z) := selector R hR (G z)
  let A (n : ℕ) (w : Ω) : T×J := (a n w,encode (F n w (a n w)))
  let B (z : Z) : T×J := (b z,encode (G z (b z)))
  have hF := sample_path_limit hρ s hR
  have ha n := windowShape_measurable R hR s m n
  have hb : Measurable b := (selector_measurable R hR).comp (poissonPath_measurable R hR)
  have hA (n : ℕ) : AEMeasurable (A n) P := (ha n).prodMk
    (encode_continuous.measurable.comp_aemeasurable
      (continuous_eval.measurable.comp_aemeasurable ((hF.forall_aemeasurable n).prodMk (ha n))))
  have hB : AEMeasurable B law := (hb.prodMk (encode_continuous.measurable.comp
    (continuous_eval.measurable.comp ((poissonPath_measurable R hR).prodMk hb)))).aemeasurable
  have hmax : Tendsto (fun n ↦ P {w | ¬IsMaxOn (augment (F n w)) univ (A n w)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ),tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop R)] with n hn hR'
    exact measure_mono (fun w hw hf ↦ hw (augment_max (F n w) (a n w) (windowShape_max R hR s m hn hR' w hf)))
  have hu : ∀ᵐ z ∂law,∀ t : T×J,IsMaxOn (augment (G z)) univ t→t=B z := by
    filter_upwards [poissonPath_unique R hR] with z hz t ht
    exact augment_unique (G z) (b z) (selector_max R hR _) (fun u hu ↦ hz u _ hu (selector_max R hR _)) t ht
  have h := RateupArgmax.compact_argmax_limit _ _ A B hA hB
    (hF.continuous_comp augment_continuous) hmax hu
  let D (q : T×J) := ((q.1:ℝ),(eulerMascheroniConstant-1)*(q.1:ℝ)-decode q.2)
  have hD : Measurable D := measurable_subtype_coe.comp measurable_fst |>.prodMk
    ((measurable_const.mul (measurable_subtype_coe.comp measurable_fst)).sub
      (decode_measurable.comp (measurable_subtype_coe.comp measurable_snd)))
  have hcont : ∀ᵐ z ∂law,ContinuousAt D (B z) := by
    apply ae_of_all
    intro z
    have h1 : Continuous (fun q : T×J ↦ (q.1:ℝ)) := continuous_subtype_val.comp continuous_fst
    have h2 : Continuous (fun q : T×J ↦ (q.2:ℝ)) := continuous_subtype_val.comp continuous_snd
    have hd : ContinuousAt (fun q : T×J ↦ decode q.2) (B z) :=
      (decode_continuousAt (encode_abs (G z (b z)))).comp' (f:=fun q : T×J ↦ (q.2:ℝ)) (x:=B z) h2.continuousAt
    exact h1.continuousAt.prodMk ((h1.continuousAt.const_mul _).sub hd)
  apply (h.comp_of_ae_continuousAt_eval hD hcont).congr
  · intro n
    apply ae_of_all
    intro w
    simp [D,A,windowFitTuple,decode_encode,F,a]
  · apply ae_of_all
    intro z
    simp [D,B,b,G,windowStat,hR,windowTuple,decode_encode]

end CompactMark


/-- Globally fitted profile tuple; its second coefficient has only
the first-order gamma correction instead of the exact one. -/
noncomputable def fittedTuple (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω ℝ) (n : ℕ) (w : Ω) : ℝ×ℝ := by
  classical
  exact if hn : 0<n then windowFitTuple n (Nat.cast_pos.mpr hn) s m n w else (0,0)

theorem fittedTuple_measurable (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω ℝ) (n : ℕ) :
    AEMeasurable (fittedTuple s m n) P := by
  by_cases hn : 0<n
  · rw [show fittedTuple s m n=windowFitTuple n (Nat.cast_pos.mpr hn) s m n by
      funext w; simp [fittedTuple,hn]]
    exact windowFitTuple_measurable _ _ s m n
  · rw [show fittedTuple s m n=fun _ ↦ (0,0) by funext w; simp [fittedTuple,hn]]
    exact aemeasurable_const

/-- Existing window transfer theorem closes the actual two-coordinate
profile experiment (including the global Poisson maximizer). -/
theorem fittedTuple_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fittedTuple s m) atTop globalTuple (fun _ ↦ P) law := by
  let Y (R : ℝ) (n : ℕ) (w : Ω) : ℝ×ℝ := by
    classical
    exact if hR : 0<R then windowFitTuple R hR s m n w else (0,0)
  let Q (R : ℝ) : ProbabilityMeasure (ℝ×ℝ) :=
    ⟨law.map (windowStat R),(Measure.isProbabilityMeasure_map_iff (windowStat_measurable R).aemeasurable).2 inferInstance⟩
  let L : ProbabilityMeasure (ℝ×ℝ) :=
    ⟨law.map globalTuple,(Measure.isProbabilityMeasure_map_iff globalTuple_aemeasurable).2 inferInstance⟩
  have hY (R : ℝ) (hR : 0<R) : TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure (ℝ×ℝ)) := by
    have h := windowFitTuple_limit hρ s m hfit hR
    have hEq : Y R=windowFitTuple R hR s m := by funext n w; simp [Y,hR]
    rw [hEq]
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    simp only [Measure.map_id,Q,ProbabilityMeasure.coe_mk]
    exact h.tendsto
  have hQL : Tendsto Q atTop (𝓝 L) := windowStat_limit.tendsto
  have happrox : ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,
      P {w | fittedTuple s m n w≠Y R n w}≤ENNReal.ofReal ε := by
    intro ε hε
    let η := ENNReal.ofReal ε/2
    have hη : 0<η := ENNReal.div_pos (ENNReal.ofReal_pos.mpr hε).ne' (by norm_num)
    obtain ⟨B,hB,hprob⟩ := fit_tight hρ s m hfit η hη
    filter_upwards [eventually_gt_atTop B] with R hR
    have hRp : 0<R := hB.trans_lt hR
    filter_upwards [eventually_gt_atTop (0:ℕ),hprob,hfit.eventually (Iio_mem_nhds hη)] with n hn htail hnF
    let F := {w | ¬fitEvent s m n w}
    let A := {w | B<‖m.estimate n w‖}
    have hsub : {w | fittedTuple s m n w≠Y R n w}⊆A∪F := by
      intro w hw
      by_contra! hbad
      have hfitw : fitEvent s m n w := not_not.mp (fun h ↦ hbad (Or.inr h))
      have ht := (hfitw hn).1
      have hR' : m.estimate n w≤R := by
        have hh : ‖m.estimate n w‖≤B := le_of_not_gt fun h ↦ hbad (Or.inl h)
        rw [Real.norm_eq_abs,abs_of_nonneg ht.1] at hh
        exact hh.trans hR.le
      have he : m.estimate n w∈Icc (0:ℝ) R := ⟨ht.1,hR'⟩
      apply hw
      simp only [fittedTuple,hn,dite_eq_left,Y,hRp,windowFitTuple,windowShape,ht,he,Subtype.coe_mk]
      rw [samplePath,samplePath,path_eval hn,path_eval hn]
    have hh : P (A∪F)<η+η := (measure_union_le _ _).trans_lt (ENNReal.add_lt_add htail hnF)
    have he : η+η=ENNReal.ofReal ε := by rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
    exact (measure_mono hsub).trans (hh.le.trans_eq he)
  have h := RateupMarkedArgmax.window_transfer (fittedTuple s m) (fittedTuple_measurable s m)
    Y Q L hY hQL happrox
  refine ⟨h.forall_aemeasurable,globalTuple_aemeasurable,?_⟩
  simpa only [Measure.map_id,L,ProbabilityMeasure.coe_mk] using h.tendsto

#print axioms fittedTuple_limit
#print axioms windowFitTuple_limit
#print axioms fit_tight
#print axioms windowShape_limit
end Asymptotics.Twopiece4GedHeldArgmax
