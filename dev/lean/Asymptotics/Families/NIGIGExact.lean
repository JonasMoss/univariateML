module

public import Asymptotics.Families.NIGIGDecision
public import Asymptotics.Families.NIGIGSelectorOrientation
public import Asymptotics.Families.NIGIGOpposite
public import Asymptotics.Families.NIGIGConditional
public import Asymptotics.Basic.SelectionPriority
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact branch probabilities on raw observations

The two candidate families are ordinary four-coefficient NIG and the
positive-rate IG face with arbitrary orientation and threshold. The
event is defined by comparison to every finite trial, independent of
the true parameters. Every winning IG has the correct orientation with
probability tending to one.

## Deviations

The IG truth has strictly positive rate. The conclusion separates
the two branches but allows multiple winners within one branch.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGLaw NIGContinuationIGScoreMoments Face
open NIGIGApprox NIGDistinctEscape NIGSecondIGTrace
open NIGIGOrientation (sample orient)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {h t ε μ : ℝ}

omit [IsProbabilityMeasure P] in
theorem right_data (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (H T u : ℝ) :
    RawIG (data s n ω) 1 H T u ↔ TopIG s n ω H T u := by
  rw [right_iff]
  simp only [TopIG,data_ll,data_ig]
  simp [data,Fin.forall_iff]

omit [IsProbabilityMeasure P] in
theorem orientation (s : IIDSample P (law h t)) {n : ℕ} (hn : 0 < n) {ω : Ω}
    (he : ∀ p, Close s n ω p → 0 ≤ p.2.1) {σ H T u : ℝ} (hs : σ = 1 ∨ σ = -1)
    (hw : RawIG (data s n ω) σ H T u) : σ = 1 := by
  rcases hs with e | rfl
  · exact e
  obtain ⟨hh,ht,hx,hb⟩ := hw
  simp only [neg_one_mul,neg_sub,sub_pos] at hx hb
  exfalso
  apply no_opposite s hn he hh ht (fun i hi ↦ hx ⟨i,hi⟩)
  intro p hp
  rw [← data_ll, ← Fin.sum_univ_eq_sum_range
    (fun i ↦ log (UnivariateML.NIGFaces.igDensity H T (u - s.obs i ω))) n]
  exact hb p hp

def Exact {n : ℕ} (y : Fin n → ℝ) (ε z : ℝ) : Prop :=
  (Finite y ↔ 0 < z) ∧ (IGWin y ↔ z < 0) ∧ z ≠ 0 ∧
    ∀ σ H T u, (σ = 1 ∨ σ = -1) → RawIG y σ H T u → σ = ε

variable (he : ε = 1 ∨ ε = -1) (hh : 0 < h) (ht : 0 < t)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h t) ν) (s : IIDSample P ν)
include he hh ht hl

theorem exact_decision : ∀ᶠ i in highProbability P,
    Exact (data s i.1 i.2) ε (signal (sample hl s) i.1 i.2) := by
  let x := sample hl s
  have hz := ((scoreMoments hh ht).clt x).continuous_comp
    (NIGNoiseDecision.continuous_inward (information h t) 3)
  apply highProbability_of_away hz (NIGNoiseDecision.signs x (scoreMoments hh ht) 3).1
  intro a ha
  filter_upwards [decision hh ht x,uniform hh ht x one_pos,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hd hu hn hg
  let y := data s i.1 i.2
  have ho {σ H T u : ℝ} := @orientation Ω _ P h t x i.1 hn i.2 (fun p hp ↦ (hu p hp).1)
    σ H T u
  refine ⟨(finite_iff he μ y).symm.trans hd.1, (ig_iff he μ y).symm.trans
    (Iff.trans ?_ hd.2),abs_pos.mp (ha.trans_le hg),?_⟩
  · constructor
    · rintro ⟨σ,H,T,u,hs,hw⟩
      have hσ := ho hs hw
      rw [hσ] at hw
      exact ⟨H,T,u,(right_iff _ _ _ _).mp hw⟩
    · exact fun hf ↦ (igWin_iff _).mpr (.inl hf)
  intro σ H T u hs hw
  have hs' : ε * σ = 1 ∨ ε * σ = -1 := by
    rcases he with rfl | rfl <;> rcases hs with rfl | rfl <;> norm_num
  have hσ := ho hs' ((rawIG_iff he μ y σ H T u).mpr hw)
  rcases he with rfl | rfl <;> linarith

theorem finite_probability :
    Tendsto (fun n ↦ P {ω | Finite (data s n ω)}) atTop (𝓝 (1/2)) :=
  probability hh ht (sample hl s) _ (fun n ↦
    (data_measurable s n).nullMeasurable (measurable_finite n))
    ((exact_decision he hh ht hl s).mono fun _ h ↦ h.1)

theorem ig_probability :
    Tendsto (fun n ↦ P {ω | IGWin (data s n ω)}) atTop (𝓝 (1/2)) := by
  have hn : Tendsto (fun n ↦ P {ω | Finite (data s n ω)}ᶜ) atTop (𝓝 (1/2)) := by
    have hm (n : ℕ) : NullMeasurableSet {ω | Finite (data s n ω)} P :=
      (data_measurable s n).nullMeasurable (measurable_finite n)
    simp_rw [prob_compl_eq_one_sub₀ (hm _)]
    simpa only [ENNReal.sub_half ENNReal.one_ne_top] using
      (ENNReal.Tendsto.sub (tendsto_const_nhds (x := (1 : ENNReal)))
        (finite_probability he hh ht hl s) (Or.inr (by simp)))
  refine SelectionPriority.transfer (G := fun n ↦
    {ω | Exact (data s n ω) ε (signal (sample hl s) n ω)})
    (exact_decision he hh ht hl s) ?_ hn
  intro n ω hw
  change IGWin _ ↔ ¬Finite _
  rw [hw.1,hw.2.1,not_lt]
  exact ⟨le_of_lt,fun hz ↦ lt_of_le_of_ne hz hw.2.2.1⟩

end Asymptotics.NIGIGSelect
