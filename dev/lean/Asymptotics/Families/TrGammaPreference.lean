module

public import Asymptotics.Families.LeftGammaSelect
public import Asymptotics.Basic.ExtendedArgmax
import all Asymptotics.Families.Gamma

set_option linter.style.header false

/-! # Positive-width preference for the transformed-gamma profile

A measurable optimization on the strictly positive widths detects a
finite maximizer even in an exact tie with the sharp endpoint. The
comparison is over the entire profile domain. Compact confinement is
only used to ensure that a closed maximizer exists with high probability.

## Deviations

The sample is in exponential coordinates. The rule need only maximize
when a closed optimum is attained. A separate likelihood identity is
needed to translate positive width into physical finite attainment.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.TrGammaPreference
open LeftGammaRace LeftGammaSelect Twopiece4GedProfilePath

variable {a : ℝ} {n : ℕ}

theorem profile_continuous (hn : 0 < n) (ha : 0 < a) :
    ContinuousOn (Function.uncurry (profiled hn a)) (univ ×ˢ profileDomain) := by
  let D := (univ : Set (Fin n → ℝ)) ×ˢ profileDomain
  let marks := fun z : (Fin n → ℝ) × (ℝ × ℝ) ↦ rawMarks a z.1
  let c := fun z : (Fin n → ℝ) × (ℝ × ℝ) ↦ z.2.1/a
  let r := fun z : (Fin n → ℝ) × (ℝ × ℝ) ↦ c z * z.2.2
  have hm : Continuous marks := by
    apply continuous_pi
    intro i
    exact continuous_const.mul ((continuous_apply i).comp continuous_fst)
  have hc : Continuous c := continuous_snd.fst.div_const _
  have hr : Continuous r := hc.mul continuous_snd.snd
  have hγ : ContinuousOn (fun z ↦ gammaTerm n (r z)) D := by
    unfold gammaTerm
    apply ContinuousOn.const_mul
    apply (show ContinuousOn (log ∘ Gamma) (Ioi 0) from fun t ht ↦
      (Asymptotics.Gamma.analyticAt_logGamma ht).continuousAt.continuousWithinAt).comp
      ((hr.div_const (n : ℝ)).const_add 1).continuousOn
    intro z hz
    exact add_pos_of_pos_of_nonneg one_pos (div_nonneg
      (mul_nonneg (div_pos hz.2.1 ha).le hz.2.2) (Nat.cast_nonneg _))
  have hs : ContinuousOn (fun z : (Fin n → ℝ) × (ℝ × ℝ) ↦
      ∑ i : Fin n, (log z.2.1 - z.2.1*z.1 i)) D := by
    apply continuousOn_finsetSum
    intro i _
    exact ((continuous_snd.fst.continuousOn (s := D)).log (fun _ h ↦ ne_of_gt h.2.1)).sub
      (continuous_snd.fst.mul ((continuous_apply i).comp continuous_fst)).continuousOn
  have hlog : ContinuousOn (fun z ↦ z.2.2 * log (normalizedSum hn (marks z) z.2.2)) D := by
    apply ((normalizedLog_continuous hn).comp (hm.prodMk continuous_snd.snd)).continuousOn.congr
    intro z hz
    simp only [Function.comp_apply, max_eq_right (show 0 ≤ z.2.2 from hz.2.2)]
  have h := hs.add (((((hc.mul ((first_continuous hn).comp hm)).continuousOn.add hγ).add
    (continuous_mul_log.comp hr).continuousOn).sub hr.continuousOn).sub (hc.continuousOn.mul hlog))
  unfold Function.uncurry profiled localCriterion
  simp_rw [mul_assoc (_ / a) _ (log (normalizedSum hn _ _))]
  exact h

def preferred (sharp : Bool) (q : ℝ × ℝ) : Prop :=
  if sharp then q.2 = 0 else 0 < q.2

private theorem candidate (hn : 0 < n) (ha : 0 < a)
    {S : Set (ℝ × ℝ)} (hS : IsLocallyClosed S) (hne : S.Nonempty) (hd : S ⊆ profileDomain) :
    ∃ f : (Fin n → ℝ) → ℝ × ℝ, Measurable f ∧
      Measurable (fun d ↦ profiled hn a d (f d)) ∧
      ∀ d, f d ∈ S ∧ ((∃ q ∈ S, IsMaxOn (profiled hn a d) profileDomain q) →
        IsMaxOn (profiled hn a d) profileDomain (f d)) := by
  let := hS.locallyCompactSpace
  have hσ : IsSigmaCompact S := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  let F (d : Fin n → ℝ) (q : ℝ × ℝ) := (profiled hn a d q : EReal)
  have hu : UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ profileDomain) :=
    (continuous_coe_real_ereal.comp_continuousOn (profile_continuous hn ha)).upperSemicontinuousOn
  obtain ⟨f,hf,hm⟩ := exists_measurable_argmax_when_attained hσ hne (F := F)
    (fun _ hk _ _ ↦ hu.mono (prod_mono Subset.rfl (hk.trans hd)))
  refine ⟨f,hf,?_,fun d ↦ ⟨(hm d).1,?_⟩⟩
  · exact (profile_continuous hn ha).domRestrict.measurable.comp
      ((measurable_id.prodMk hf).subtype_mk (h := fun d ↦ ⟨trivial,hd (hm d).1⟩))
  · rintro ⟨q,hq,hw⟩
    have h : IsMaxOn (F d) S q := fun _ hy ↦ EReal.coe_le_coe (hw (hd hy))
    exact fun _ hy ↦ (hw hy).trans (EReal.coe_le_coe_iff.mp ((hm d).2 ⟨q,hq,h⟩ hq))

theorem selector (sharp : Bool) (hn : 0 < n) (ha : 0 < a) :
    ∃ f : (Fin n → ℝ) → ℝ × ℝ, Measurable f ∧
      ∀ d, (∃ q ∈ profileDomain, IsMaxOn (profiled hn a d) profileDomain q) →
        f d ∈ profileDomain ∧ IsMaxOn (profiled hn a d) profileDomain (f d) ∧
        ((∃ q ∈ profileDomain, preferred sharp q ∧ IsMaxOn (profiled hn a d) profileDomain q) ↔
          preferred sharp (f d)) := by
  classical
  have hd : IsLocallyClosed profileDomain :=
    ((isOpen_lt (continuous_const (y := (0 : ℝ))) continuous_fst).isLocallyClosed).inter
      (isClosed_le continuous_const continuous_snd).isLocallyClosed
  let S := {q ∈ profileDomain | preferred sharp q}
  have hs : IsLocallyClosed S := by
    change IsLocallyClosed (profileDomain ∩ {q | preferred sharp q})
    apply hd.inter
    cases sharp
    · exact (isOpen_lt continuous_const continuous_snd).isLocallyClosed
    · exact (isClosed_eq continuous_snd continuous_const).isLocallyClosed
  have hne : S.Nonempty := by
    cases sharp
    · exact ⟨(1,1),⟨one_pos,zero_le_one⟩,one_pos⟩
    · exact ⟨(1,0),⟨one_pos,le_rfl⟩,rfl⟩
  obtain ⟨f,hf,hfv,hfit⟩ := candidate hn ha hd ⟨(1,0),one_pos,le_rfl⟩ Subset.rfl
  obtain ⟨g,hg,hgv,hwin⟩ := candidate hn ha hs hne
    (fun _ h ↦ h.1)
  let W := {d | profiled hn a d (f d) ≤ profiled hn a d (g d)}
  refine ⟨W.piecewise g f, Measurable.piecewise (measurableSet_le hfv hgv) hg hf, ?_⟩
  intro d hex
  have hm := (hfit d).2 hex
  by_cases h : d ∈ W
  · rw [piecewise_eq_of_mem _ _ _ h]
    have hw : IsMaxOn (profiled hn a d) profileDomain (g d) := fun _ hy ↦ (hm hy).trans h
    exact ⟨(hwin d).1.1,hw,iff_of_true ⟨_,(hwin d).1.1,(hwin d).1.2,hw⟩ (hwin d).1.2⟩
  · rw [piecewise_eq_of_notMem _ _ _ h]
    refine ⟨(hfit d).1,hm,?_,fun he ↦ ⟨_,(hfit d).1,he,hm⟩⟩
    rintro ⟨q,hq,he,hqmax⟩
    exact (h ((hwin d).2 ⟨q,⟨hq,he⟩,hqmax⟩ (hfit d).1)).elim

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def attainable (sharp : Bool) (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) : Prop :=
  ∃ hn : 0 < n, ∃ q ∈ profileDomain, preferred sharp q ∧
    IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i.val w)) profileDomain q

theorem exists_prefer_branch (sharp : Bool) (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω (ℝ × ℝ),
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬ (attainable sharp s n w ↔ preferred sharp (m.estimate n w))})
        atTop (𝓝 0) := by
  classical
  obtain ⟨e,he⟩ := exists_closed_fit ha s
  let d (n : ℕ) (w : Ω) : Fin n → ℝ := fun i ↦ s.obs i.val w
  have hd (n : ℕ) : AEMeasurable (d n) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable
  let m : EstimatorSequence Ω (ℝ × ℝ) :=
    ⟨fun n w ↦ if hn : 0 < n then (selector sharp hn ha).choose ((hd n).mk (d n) w) else (a,0),
      fun n ↦ by
        split
        · exact (selector sharp ‹0 < n› ha).choose_spec.1.comp (hd n).measurable_mk
        · exact measurable_const⟩
  have good (n : ℕ) (hn : 0 < n) : ∀ᵐ w ∂P, fitEvent s e n w →
      fitEvent s m n w ∧ (attainable sharp s n w ↔ preferred sharp (m.estimate n w)) := by
    filter_upwards [(hd n).ae_eq_mk] with w hw h
    have heq : m.estimate n w = (selector sharp hn ha).choose (d n w) := by
      simp only [m, dite_eq_left hn, ← hw]
    obtain ⟨hp,hmax,hi⟩ := (selector sharp hn ha).choose_spec.2 (d n w)
      ⟨e.estimate n w,h hn⟩
    refine ⟨fun _ ↦ by rw [heq]; exact ⟨hp,hmax⟩, ?_⟩
    rw [heq, ← hi]
    exact ⟨fun ⟨_,h⟩ ↦ h,fun h ↦ ⟨hn,h⟩⟩
  refine ⟨m,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop 0] with n hn
    apply measure_mono_ae
    filter_upwards [good n hn] with w hw h h'
    exact h (hw h').1
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop 0] with n hn
    apply measure_mono_ae
    filter_upwards [good n hn] with w hw h h'
    exact h (hw h').2

def finite (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) : Prop :=
  ∃ hn : 0 < n, ∃ q ∈ profileDomain, 0 < q.2 ∧
    IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i.val w)) profileDomain q

def hard (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) : Prop :=
  ∃ hn : 0 < n, ∃ q ∈ profileDomain, q.2 = 0 ∧
    IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i.val w)) profileDomain q

theorem exists_prefer (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω (ℝ × ℝ),
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬ (finite s n w ↔ 0 < (m.estimate n w).2)}) atTop (𝓝 0) :=
  exists_prefer_branch false ha s

theorem exists_prefer_hard (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω (ℝ × ℝ),
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬ (hard s n w ↔ (m.estimate n w).2 = 0)}) atTop (𝓝 0) :=
  exists_prefer_branch true ha s

end Asymptotics.TrGammaPreference
end
