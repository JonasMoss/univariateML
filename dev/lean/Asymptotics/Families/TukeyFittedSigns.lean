module

public import Asymptotics.Families.TukeySliceMaximizer
public import Asymptotics.Families.TukeySliceSigns
public import Asymptotics.Families.TukeySliceExpansion

set_option linter.style.header false

/-! # Score conditions at an exact global Tukey fit

The event of simultaneous localization allows us to distinguish a genuinely
active lower bound from an interior truth near that same bound. With location
held, there is no lower shape constraint.

## Deviations

The variational inequality requires an exact maximizer on an event with
probability tending to one. Approximate maximization does not imply it.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin k)

variable (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (hl : p 2 < 1 / 2)
  (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
  (hm : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m)

noncomputable def fittedScore (n : ℕ) (ω : Ω) : E :=
  normalizedScore s (freeScore e (slice e p (m.estimate n ω))) n ω

omit [IsProbabilityMeasure P] in
private theorem fittedScore_eq (n : ℕ) (ω : Ω) :
    fittedScore e s m n ω = (Held.includeCoordinates e).adjoint
      ((Real.sqrt (n : ℝ))⁻¹ • ∑ i : Fin n, gradient (slice e p (m.estimate n ω)) (s.obs i ω)) := by
  rw [fittedScore, normalized_freeScore, normalizedScore,
    Fin.sum_univ_eq_sum_range (fun i ↦ gradient (slice e p (m.estimate n ω)) (s.obs i ω))]

include hp hl hm

theorem fit_event :
    ∃ K > 0, Tendsto (fun n ↦ P {ω | ¬ (SmoothWindow p
      (trialDomain e ∩ range (slice e p)) (K * logWindow n) (fun i : Fin n ↦ s.obs i ω) ∧
      Maximizer (trialDomain e ∩ range (slice e p)) (fun i : Fin n ↦ s.obs i ω)
        (slice e p (m.estimate n ω)))}) atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := slice_smooth_window e hp hl s
  have h := hw.add (slice_maximizes e s m hm)
  rw [zero_add] at h
  refine ⟨K,hK,tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards with n
  apply le_trans _ (measure_union_le _ _)
  exact measure_mono fun _ he ↦ Classical.byContradiction fun h' ↦
    he ⟨not_not.mp (not_or.mp h').1, not_not.mp (not_or.mp h').2⟩

theorem fitted_interior (hint : 0 ∈ range e → 2 ∈ range e → -1 < p 2) :
    Tendsto (fun n ↦ P {ω | fittedScore e s m n ω ≠ 0}) atTop (𝓝 0) := by
  obtain ⟨K,_,hw⟩ := fit_event e hp hl s m hm
  have ht : Tendsto (fun n ↦ K * logWindow n) atTop (𝓝 0) := by
    simpa using logWindow_tendsto.const_mul K
  have hp' : p ∈ trialDomain e ∩ range (slice e p) :=
    ⟨hp,Held.freeTruth e p,by simp [slice,Held.chart]⟩
  have he : ∀ᶠ n in atTop, 0 ∈ range e → 2 ∈ range e → K * logWindow n < p 2 + 1 := by
    by_cases h : 0 ∈ range e ∧ 2 ∈ range e
    · have hpos : 0 < p 2 + 1 := by linarith [hint h.1 h.2]
      exact (ht.eventually (gt_mem_nhds hpos)).mono fun _ hh _ _ ↦ hh
    exact Eventually.of_forall fun _ h₁ h₂ ↦ (h ⟨h₁,h₂⟩).elim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hw
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [he] with n hn
  apply measure_mono
  rintro ω hfail ⟨ha,hfit⟩
  apply hfail
  rw [fittedScore_eq]
  apply ha.interior_score hp hfit (by positivity)
  intro h₁ h₂
  have hdist := (ha.max_inside hp' hfit).trans (hn h₁ h₂)
  have hcoord := lt_of_le_of_lt (PiLp.norm_apply_le _ 2) hdist
  rw [PiLp.sub_apply,Real.norm_eq_abs] at hcoord
  linarith [(abs_lt.mp hcoord).1]

theorem fitted_bound (hmu : 0 ∈ range e) (hb : p 2 = -1) (j : Fin k) (hj : e j = 2) :
    let x := rootNError m.estimate (Held.freeTruth e p)
    let v : E := EuclideanSpace.single j 1
    Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪v,x n ω⟫_ℝ ∧
      ∀ y : E, 0 ≤ ⟪v,y⟫_ℝ → ⟪fittedScore e s m n ω, y - x n ω⟫_ℝ ≤ 0)}) atTop (𝓝 0) := by
  obtain ⟨K,_,hw⟩ := fit_event e hp hl s m hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hw
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards with n
  apply measure_mono
  rintro ω hfail ⟨ha,hfit⟩
  apply hfail
  simp only [fittedScore_eq,rootNError]
  exact ha.bound_score hp hfit (by positivity) (by positivity) hmu hb j hj

end Asymptotics.TukeyLambdaRegular.Seam
