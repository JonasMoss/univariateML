module

public import Asymptotics.Families.NIGIGHeldDecision
public import Asymptotics.Basic.SelectionPriority
import Mathlib.Tactic

set_option linter.style.header false

/-! # Branch probabilities with the positive-rate IG threshold held

The inward signal of the three-coordinate likelihood distinguishes ordinary
attainment from escape to the inverse Gaussian. Each branch wins with
limiting probability one half. Reflection and translation transfer the
decision and the selected chart coordinates to the raw sample.

## Deviations

The location is fixed at the true threshold. The statements cover all
measurable rules with the indicated branch specifications and do not
assert uniqueness within the selected branch.
-/

public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments
open NIGLevySelect (Finite IGWin Rule measurable_finite measurable_ig)
open NIGIGSelect (data data_measurable)
open NIGIGOrientation (sample)
open Face (highProbability highProbability_iff highProbability_atTop)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t σ μ : ℝ} {ν : Measure ℝ}

section Oriented

variable (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
include hh ht

omit [IsProbabilityMeasure P] in
private theorem supported :
    ∀ᶠ i in highProbability P, ∀ j, 0 < data s i.1 i.2 j := by
  have h : ∀ᵐ ω ∂P, ∀ j, 0 < s.obs j ω := ae_all_iff.mpr fun j ↦
    ((s.law j).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
      (positive_side hh ht)
  rw [highProbability_iff]
  exact tendsto_const_nhds.congr fun n ↦
    (ae_iff.mp (h.mono fun _ hw (j : Fin n) ↦ hw j.val)).symm

theorem exact_decision :
    ∀ᶠ i in highProbability P,
      (Finite true 0 (data s i.1 i.2) ↔ 0 < signal s i.1 i.2) ∧
      (IGWin true 0 (data s i.1 i.2) ↔ signal s i.1 i.2 < 0) ∧ signal s i.1 i.2 ≠ 0 := by
  refine of_exact hh ht s one_pos ?_ (fun _ _ h ↦ ⟨h.1,h.2.1,h.2.2.1⟩)
  intro n
  have hz : AEMeasurable (signal s n) P :=
    (NIGNoiseDecision.continuous_inward _ _).measurable.comp_aemeasurable
      (((held_scoreMoments hh ht).clt s).forall_aemeasurable n)
  have hf : NullMeasurableSet {ω | Finite true 0 (data s n ω)} P :=
    (data_measurable s n).nullMeasurable (measurable_finite true 0 n)
  have hi : NullMeasurableSet {ω | IGWin true 0 (data s n ω)} P :=
    (data_measurable s n).nullMeasurable (measurable_ig true 0 n)
  have h₁ : NullMeasurableSet {ω | 0 < signal s n ω} P := hz.nullMeasurable measurableSet_Ioi
  have h₂ : NullMeasurableSet {ω | signal s n ω < 0} P := hz.nullMeasurable measurableSet_Iio
  have h₀ : NullMeasurableSet {ω | signal s n ω ≠ 0} P :=
    (hz.nullMeasurable (measurableSet_singleton 0)).compl
  simp only [iff_iff_implies_and_implies,imp_iff_not_or,ofPred_or,ofPred_and]
  exact ((hf.compl.union h₁).inter (h₁.compl.union hf)).inter
    (((hi.compl.union h₂).inter (h₂.compl.union hi)).inter h₀)

theorem finite_probability_oriented :
    Tendsto (fun n ↦ P {ω | Finite true 0 (data s n ω)}) atTop (𝓝 (1/2)) := by
  let G (n : ℕ) := {ω | Finite true 0 (data s n ω) ↔ 0 < signal s n ω}
  exact SelectionPriority.transfer (G := G)
    ((exact_decision hh ht s).mono fun _ h ↦ h.1) (fun _ _ h ↦ h)
    (NIGNoiseDecision.ig_held hh ht s).2

theorem ig_probability_oriented :
    Tendsto (fun n ↦ P {ω | IGWin true 0 (data s n ω)}) atTop (𝓝 (1/2)) := by
  have hn : Tendsto (fun n ↦ P {ω | Finite true 0 (data s n ω)}ᶜ) atTop (𝓝 (1/2)) := by
    have hm (n : ℕ) : NullMeasurableSet {ω | Finite true 0 (data s n ω)} P :=
      (data_measurable s n).nullMeasurable (measurable_finite true 0 n)
    simp_rw [prob_compl_eq_one_sub₀ (hm _)]
    simpa only [ENNReal.sub_half ENNReal.one_ne_top] using
      (ENNReal.Tendsto.sub (tendsto_const_nhds (x := (1 : ENNReal)))
        (finite_probability_oriented hh ht s) (Or.inr (by simp)))
  let G (n : ℕ) := {ω | IGWin true 0 (data s n ω) ↔ ¬ Finite true 0 (data s n ω)}
  refine SelectionPriority.transfer (G := G) ?_ (fun _ _ h ↦ h) hn
  change ∀ᶠ i in highProbability P, i.2 ∈ G i.1
  apply (exact_decision hh ht s).mono
  intro i hi
  change IGWin true 0 (data s i.1 i.2) ↔ ¬Finite true 0 (data s i.1 i.2)
  rw [hi.1,hi.2.1,not_lt]
  exact ⟨le_of_lt,fun hz ↦ lt_of_le_of_ne hz hi.2.2⟩

theorem choose_success (m : Rule true 0) :
    ∀ᶠ i in highProbability P, Win (data s i.1 i.2) (choose m (data s i.1 i.2)) := by
  filter_upwards [exact_decision hh ht s,supported hh ht s,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hd hy hn
  refine choose_win m _ hn hy ?_
  rw [hd.1,hd.2.1]
  exact (lt_or_gt_of_ne hd.2.2).symm

end Oriented

section Raw

variable (he : σ = 1 ∨ σ = -1) (hh : 0 < h) (ht : 0 < t)
  (hl : HasLaw (fun x : ℝ ↦ σ * (x - μ)) (law h t) ν) (s : IIDSample P ν)
include he hh ht hl
omit [IsProbabilityMeasure P] in
/-- Every supported IG winner uses the true orientation. A single
observation suffices because the threshold is known. -/
theorem raw_ig_orientation :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ ε H T u : ℝ, (ε = 1 ∨ ε = -1) →
      NIGLevySelect.RawIG true μ (data s n ω) ε H T u → ε = σ := by
  have h : ∀ᵐ ω ∂P, 0 < σ * (s.obs 0 ω - μ) :=
    (((sample hl s).law 0).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
      (positive_side hh ht)
  filter_upwards [h] with ω hx n hn ε H T u hε hw
  have hy := hw.2.2.2.1 ⟨0,hn⟩
  rw [hw.2.2.1 rfl] at hy
  change 0 < ε * (s.obs 0 ω - μ) at hy
  rcases he with rfl | rfl <;> rcases hε with rfl | rfl <;> first | rfl | linarith

theorem raw_exact_decision :
    ∀ᶠ i in highProbability P,
      (Finite true μ (data s i.1 i.2) ↔ 0 < signal (sample hl s) i.1 i.2) ∧
      (IGWin true μ (data s i.1 i.2) ↔ signal (sample hl s) i.1 i.2 < 0) ∧
      signal (sample hl s) i.1 i.2 ≠ 0 := by
  filter_upwards [exact_decision hh ht (sample hl s)] with i hi
  exact ⟨(NIGLevySelect.finite_iff he true μ _).symm.trans hi.1,
    (NIGLevySelect.ig_iff he true μ _).symm.trans hi.2.1,hi.2.2⟩

theorem finite_probability :
    Tendsto (fun n ↦ P {ω | Finite true μ (data s n ω)}) atTop (𝓝 (1/2)) := by
  refine (finite_probability_oriented hh ht (sample hl s)).congr fun n ↦ ?_
  exact congrArg P (Set.ext fun _ ↦ NIGLevySelect.finite_iff he true μ _)

theorem ig_probability :
    Tendsto (fun n ↦ P {ω | IGWin true μ (data s n ω)}) atTop (𝓝 (1/2)) := by
  refine (ig_probability_oriented hh ht (sample hl s)).congr fun n ↦ ?_
  exact congrArg P (Set.ext fun _ ↦ NIGLevySelect.ig_iff he true μ _)

theorem rawChoose_success (m : Rule true μ) :
    ∀ᶠ i in highProbability P,
      Win (data (sample hl s) i.1 i.2) (rawChoose m σ (data s i.1 i.2)) := by
  filter_upwards [raw_exact_decision he hh ht hl s,supported hh ht (sample hl s),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hd hy hn
  refine rawChoose_win m he (data s i.1 i.2) hn hy ?_
  rw [hd.1, hd.2.1]
  exact (lt_or_gt_of_ne hd.2.2).symm

end Raw

end Asymptotics.NIGIGHeld
