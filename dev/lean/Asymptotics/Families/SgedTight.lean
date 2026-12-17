module

public import Asymptotics.Families.SgedTightRace
public import Asymptotics.Families.SgedApprox

set_option linter.style.header false

/-! # Tightness of the all-free SGED maximizers at uniform truth

The exact uniform and both half-GED components are included. Interior
approximations to either half-GED preserve strict improvement, so the
closed bound on the displacements and temperature passes to that face.
The skew fraction is already in a compact interval.

## Deviations

The law here is the unit uniform on the marked coupling. The simultaneous
bound uses outer probabilities and does not require a measurable
maximizing selector.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment Threshold

variable {n : ℕ} {w : Path} {x : Trial} {A B : ℝ}

theorem finite_bound (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n)
    (hb : obs (1 / 2) (1 / 2) n w ∉ outside B n)
    (hx : x ∈ domain w n) (ht : 0 < x.2.2) (hv : 0 < score w n x) :
    ‖(x.1, x.2.2)‖ ≤ B := by
  obtain ⟨y,hy,hv',he⟩ := approx hw hf hx ht
  apply le_of_tendsto (hy.fst_nhds.prodMk_nhds hy.snd_nhds.snd_nhds).norm
  filter_upwards [he,hv'.eventually (lt_mem_nhds hv)] with j hj h
  exact interior_bound ((Nat.zero_le _).trans_lt (hf true)) hb hj.1 hj.2.1 (hj.2.2.symm ▸ ht) h

theorem closed_bound (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n)
    (ha : w ∈ GedLocal.anchored false n A) (hb : obs (1 / 2) (1 / 2) n w ∉ outside B n)
    (hx : x ∈ domain w n) (hm : IsMaxOn (score w n) (domain w n) x) :
    ‖x‖ ≤ max (max A B) 1 := by
  have hn := (Nat.zero_le _).trans_lt (hf true)
  have hv := score_pos hn ha hm
  have h : ‖(x.1, x.2.2)‖ ≤ max A B := by
    rcases hx.2.1.1.eq_or_lt with ht|ht
    · exact (uniform_bound hn ha hx ht.symm hv).trans (le_max_left _ _)
    · exact (finite_bound hw hf hb hx ht hv).trans (le_max_right _ _)
  rw [Prod.norm_def, max_le_iff] at h
  rw [Prod.norm_def, Prod.norm_def x.2, Real.norm_eq_abs, abs_of_nonneg hx.1.1]
  exact max_le (le_max_of_le_left h.1)
    (max_le (le_max_of_le_right hx.1.2) (le_max_of_le_left h.2))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Λ : Type*} [MeasurableSpace Λ] {μ : Measure Λ} [IsProbabilityMeasure μ]
  {W : Ω → Path}

private theorem both (hW : MeasurePreserving W P law) :
    Tendsto (fun n ↦ P {ω | ¬ ∀ b, BhattSigns.first (W ω).1 b < n}) atTop (𝓝 0) := by
  let G (n : ℕ) : Set Ω := {ω | ∀ b, BhattSigns.first (W ω).1 b < n}
  have hm (n : ℕ) : MeasurableSet (G n) := by
    simp only [G, ofPred_forall]
    exact MeasurableSet.iInter fun b ↦ measurableSet_lt
      ((BhattSigns.first_measurable b).comp hW.measurable.fst) measurable_const
  apply tendsto_measure_compl_of_ae_eventually hm
  exact Eventually.of_forall fun ω ↦ eventually_all.mpr fun _ ↦ eventually_gt_atTop _

/-- A common compact set for all maximizing trials, regardless of ties. -/
theorem localization (s : IIDSample μ (uniformLaw 0 1)) (hW : MeasurePreserving W P law)
    (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ K : Set Trial, IsCompact K ∧ ∀ᶠ n in atTop,
      P {ω | ∃ x ∈ domain (W ω) n, IsMaxOn (score (W ω) n) (domain (W ω) n) x ∧ x ∉ K} < η := by
  have hδ := ENNReal.half_pos hη.ne'
  have he := ENNReal.half_pos hδ.ne'
  obtain ⟨A,_,ha⟩ := GedLocal.anchored_tight hW false _ he
  obtain ⟨B,_,hb⟩ := outside_tight s hW _ he
  let K : Set Trial := Metric.closedBall 0 (max (max A B) 1)
  refine ⟨K,isCompact_closedBall _ _,?_⟩
  filter_upwards [ha,hb,(both hW).eventually (gt_mem_nhds hδ)] with n hA hB hf
  have hlt := ENNReal.add_lt_add (ENNReal.add_lt_add hA hB) hf
  rw [ENNReal.add_halves, ENNReal.add_halves] at hlt
  refine lt_of_le_of_lt (measure_mono_ae ?_)
    ((measure_union_le _ _).trans_lt ((add_le_add_left (measure_union_le _ _) _).trans_lt hlt))
  filter_upwards [hW.quasiMeasurePreserving.ae good_ae] with ω hw
  rintro ⟨x,hx,hm,hout⟩
  by_contra h
  have ha' := not_not.mp fun he ↦ h (Or.inl (Or.inl he))
  have hb' := fun he ↦ h (Or.inl (Or.inr he))
  have hf' := not_not.mp fun he ↦ h (Or.inr he)
  apply hout
  rw [show K = Metric.closedBall 0 (max (max A B) 1) from rfl, Metric.mem_closedBall,
    dist_zero_right]
  exact closed_bound hw hf' ha' hb' hx hm

theorem tight (s : IIDSample μ (uniformLaw 0 1)) (hW : MeasurePreserving W P law)
    (z : ℕ → Ω → Trial)
    (hz : Tendsto (fun n ↦ P {ω | ¬ (z n ω ∈ domain (W ω) n ∧
      IsMaxOn (score (W ω) n) (domain (W ω) n) (z n ω))}) atTop (𝓝 0)) :
    ∀ η : ℝ≥0∞, 0 < η → ∃ K : Set Trial, IsCompact K ∧
      ∀ᶠ n in atTop, P {ω | ¬ (z n ω ∈ K ∧ z n ω ∈ domain (W ω) n ∧
        IsMaxOn (score (W ω) n) (domain (W ω) n) (z n ω))} < η := by
  intro η hη
  have hδ := ENNReal.half_pos hη.ne'
  obtain ⟨K,hk,h⟩ := localization s hW _ hδ
  refine ⟨K,hk,?_⟩
  filter_upwards [h,hz.eventually (gt_mem_nhds hδ)] with n hn hn'
  have hlt := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hlt
  refine lt_of_le_of_lt (measure_mono ?_) ((measure_union_le _ _).trans_lt hlt)
  intro ω hω
  by_contra hc
  have hg := not_not.mp fun hg ↦ hc (Or.inr hg)
  exact hω ⟨not_not.mp fun hnot ↦ hc (Or.inl ⟨z n ω,hg.1,hg.2,hnot⟩),hg⟩

end Asymptotics.SgedFree
