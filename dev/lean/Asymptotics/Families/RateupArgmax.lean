module

public import Asymptotics.Basic.Limit
public import Mathlib.Topology.Maps.Proper.Basic
public import Mathlib.Topology.ContinuousMap.Compact

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.RateupArgmax

variable {T : Type*} [MetricSpace T] [CompactSpace T]

/-- The set of continuous criteria that possess a maximizer in a
specified closed subset of a compact index space is closed in the
compact-open topology. -/
theorem isClosed_has_maximizer (C : Set T) (hC : IsClosed C) :
    IsClosed {f : C(T,ℝ) | ∃ t ∈ C, IsMaxOn f univ t} := by
  let G : Set (C(T,ℝ) × T) := {q | q.2∈C ∧ IsMaxOn q.1 univ q.2}
  have hG : IsClosed G := by
    have he : G = Prod.snd ⁻¹' C ∩ ⋂ t : T, {q : C(T,ℝ) × T | q.1 t≤q.1 q.2} := by
      ext q
      simp [G,isMaxOn_iff]
    rw [he]
    exact (hC.preimage continuous_snd).inter (isClosed_iInter fun t ↦
      isClosed_le ((continuous_eval_const t).comp continuous_fst) continuous_eval)
  have he : {f : C(T,ℝ) | ∃ t∈C, IsMaxOn f univ t} = Prod.fst '' G := by
    ext f
    constructor
    · rintro ⟨t,ht,hm⟩
      exact ⟨(f,t),⟨ht,hm⟩,rfl⟩
    · rintro ⟨⟨f,t⟩,⟨ht,hm⟩,rfl⟩
      exact ⟨t,ht,hm⟩
  rw [he]
  exact isClosedMap_fst_of_compactSpace G hG

variable [MeasurableSpace T] [BorelSpace T]
    [MeasurableSpace C(T,ℝ)] [BorelSpace C(T,ℝ)]
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]

/-- Compact argmax continuous mapping via Portmanteau. The selected
finite-sample maximizer can be arbitrary, and may even fail to maximize
on an event whose probability vanishes. Uniqueness is only needed for
the limiting criterion. -/
theorem compact_argmax_limit (F : ℕ → Ω → C(T,ℝ)) (G : Ω' → C(T,ℝ))
    (a : ℕ → Ω → T) (b : Ω' → T)
    (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hF : TendstoInDistribution F atTop G (fun _ ↦ P) Q)
    (hmax : Tendsto (fun n ↦ P {w | ¬ IsMaxOn (F n w) univ (a n w)}) atTop (𝓝 0))
    (huniq : ∀ᵐ w ∂Q, ∀ t : T, IsMaxOn (G w) univ t → t=b w) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q := by
  refine ⟨ha,hb,?_⟩
  apply tendsto_of_forall_isClosed_limsup_le'
  intro C hC
  let A : Set C(T,ℝ) := {f | ∃ t∈C, IsMaxOn f univ t}
  have hA : IsClosed A := isClosed_has_maximizer C hC
  have h := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hF.tendsto hA
  have hlim : (Q.map G) A ≤ (Q.map b) C := by
    rw [Measure.map_apply_of_aemeasurable hF.aemeasurable_limit hA.measurableSet,
      Measure.map_apply_of_aemeasurable hb hC.measurableSet]
    apply measure_mono_ae
    filter_upwards [huniq] with w hw
    rintro ⟨t,ht,hm⟩
    change b w ∈ C
    rwa [← hw t hm]
  have hineq (n : ℕ) : (P.map (a n)) C ≤ (P.map (F n)) A+
      P {w | ¬ IsMaxOn (F n w) univ (a n w)} := by
    rw [Measure.map_apply_of_aemeasurable (ha n) hC.measurableSet,
      Measure.map_apply_of_aemeasurable (hF.forall_aemeasurable n) hA.measurableSet]
    refine (measure_mono (t:=F n ⁻¹' A ∪ {w | ¬ IsMaxOn (F n w) univ (a n w)}) ?_).trans
      (measure_union_le _ _)
    intro w hw
    by_cases hh : IsMaxOn (F n w) univ (a n w)
    · exact Or.inl ⟨a n w,hw,hh⟩
    · exact Or.inr hh
  have H := limsup_le_limsup (f:=atTop) (Eventually.of_forall hineq)
  change _ ≤ limsup ((fun n ↦ (P.map (F n)) A)+(fun n ↦ P {w | ¬ IsMaxOn (F n w) univ (a n w)})) atTop at H
  rw [ENNReal.limsup_add_of_right_tendsto_zero hmax] at H
  exact H.trans (h.trans hlim)

end Asymptotics.RateupArgmax
end
