module

public import Asymptotics.Families.GB2CubicRefit
public import Asymptotics.Families.GB2CubicPositive

set_option linter.style.header false

/-! # Simultaneous strict improvement over sharp fits

With probability tending to one a single positive width improves
every sharp likelihood in a shrinking neighborhood. The width can
depend on the observations but is the same for all joins and rates.
In particular the profiled smooth maximum beats the refitted sharp
maximum in any such compact search.

## Deviations

No claim about an unrestricted sharp optimizer is made without
localizing it. The probability statements bound the outer measure
of the failure event.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B T : ℝ}

theorem common_width (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0))
    (hd0 : ∀ n, 0 ≤ d n) :
    Tendsto (fun n ↦ P {ω | ¬ ∃ u ∈ Ioc 0 (step n*T),
      ∀ m L R, Nearby A B (step n*T*d n) m L R → 0 < gain s n ω m L R u})
      atTop (𝓝 0) := by
  obtain ⟨Q, hm, hL⟩ := likelihood_limit hA hB hT s
  let Z (f : Paths) := f + driftPath A B T
  let F (k : ℕ) := {f : Paths | ∀ t, f t ≤ radius k}
  have hc (k) : IsClosed (F k) := by
    simp only [F, ofPred_forall]
    exact isClosed_iInter fun t ↦ isClosed_le (continuous_eval_const t) continuous_const
  have ht : Tendsto (fun k ↦ ((Q : Measure Paths).map Z) (F k)) atTop (𝓝 0) := by
    let G k := (F k)ᶜ
    have hz : Measurable Z := (continuous_id.add continuous_const).measurable
    have hq : ∀ᵐ f ∂(Q : Measure Paths).map Z, ∀ᶠ k in atTop, f ∈ G k := by
      apply ae_map_iff hz.aemeasurable (by
        simp only [eventually_atTop, ofPred_exists, ofPred_forall]
        exact MeasurableSet.iUnion fun _ ↦ MeasurableSet.iInter fun k ↦
          MeasurableSet.iInter fun _ ↦ (hc k).measurableSet.compl) |>.mpr
      filter_upwards [hm.gain hA hB hT] with f hf
      obtain ⟨p,hp⟩ := hf
      filter_upwards [radius_limit.eventually (gt_mem_nhds hp)] with k hk
      exact fun h ↦ hk.not_ge (h p)
    simpa only [G, compl_compl] using tendsto_measure_compl_of_ae_eventually
      (fun k ↦ (hc k).measurableSet.compl) hq
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨k, hk⟩ := (ht.eventually (gt_mem_nhds hη)).exists
  let L := likelihood hA hB hT s
  let E (n : ℕ) := errors s n (step n*T) (step n*T*d n) (radius k)
  have he : Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) :=
    uniform_gain hA hB hT s hd hd0 (radius_pos k)
  have hb : limsup ((fun n ↦ (P.map (L n)) (F k)) + (fun n ↦ P (E n))) atTop < η := by
    rw [ENNReal.limsup_add_of_right_tendsto_zero he]
    exact (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hL.tendsto (hc k)).trans_lt hk
  filter_upwards [eventually_lt_of_limsup_lt hb (by isBoundedDefault)] with n hn
  change (P.map (L n)) (F k) + P (E n) < η at hn
  rw [Measure.map_apply_of_aemeasurable (hL.forall_aemeasurable n) (hc k).measurableSet] at hn
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hn
  intro ω hω
  by_cases h : ω ∈ E n
  · exact Or.inr h
  left
  intro p
  by_contra! hp
  change radius k < likelihood hA hB hT s n ω p at hp
  rw [gain_path hA hB hT] at hp
  let u := step n * width T p
  have hu : u ∈ Icc 0 (step n*T) :=
    ⟨scaled_width hT n p, mul_le_mul_of_nonneg_left (width_bounds hT p).2 (step_nonneg _)⟩
  have hu' : 0 < u := hu.1.lt_of_ne fun h0 ↦ by
    change radius k < gain s n ω 0 A B u at hp
    rw [← h0, gain_zero] at hp
    exact (radius_pos k).not_ge hp.le
  refine hω ⟨u, ⟨hu',hu.2⟩, ?_⟩
  intro m L R hm
  have hx : |gain s n ω m L R u - gain s n ω 0 A B u| < radius k :=
    lt_of_not_ge fun h' ↦ h ⟨m,L,R,u,hm,hu,h'⟩
  change radius k < gain s n ω 0 A B u at hp
  linarith only [(abs_lt.mp hx).1,hp]

theorem beat_refitted (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) {K : ℕ → Search} (hK : LocalSearch K A B T) :
    Tendsto (fun n ↦ P {ω | ∀ u ∈ Ioc 0 (step n*T),
      maximum (K n) n (data s ω) u ≤ maximum (K n) n (data s ω) 0}) atTop (𝓝 0) := by
  obtain ⟨d, hd, hd0, hk⟩ := hK
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (common_width hA hB hT s hd hd0) (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hk] with n hn
  apply measure_mono
  rintro ω hw ⟨u,hu,h⟩
  obtain ⟨p,hp,ep,_⟩ := attained (K n) n (data s ω) (le_refl 0)
  obtain ⟨q,_,eq,hq⟩ := attained (K n) n (data s ω) hu.1.le
  have hh := hw u hu
  rw [eq,ep] at hh
  have he := (hq p hp).trans hh
  rw [joint_gain] at he
  exact (h _ _ _ (hn p hp)).not_ge (by linarith)

end Asymptotics.GB2Cubic
end
