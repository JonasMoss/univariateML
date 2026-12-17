module

public import Asymptotics.Basic.SigmaCompactSelection
public import Asymptotics.Families.NIGIGApprox
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable exact NIG and translated IG choices

The finite parameters and supported face parameters each have an open
joint domain in sample and parameter. There the winning graph is closed
relative to that domain, by comparison with all ordinary finite trials.
Both existence events are Borel and both have measurable witnesses.

## Deviations

The inverse Gaussian is right oriented with positive rate. Each rule
only promises a maximizer on its own attainment event. No uniqueness or
asymptotic selection probability is asserted.
-/

@[expose] public section
open Set Real Topology Filter MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGIGSelect
open NIGDistinctEscape SigmaCompactSelection

variable {n : ℕ}

def Finite (y : Fin n → ℝ) : Prop :=
  ∃ p ∈ feasible, ∀ q ∈ feasible, finLogLikelihood nigLog y q ≤ finLogLikelihood nigLog y p

def FaceWin (y : Fin n → ℝ) : Prop :=
  ∃ H T u : ℝ, 0 < H ∧ 0 < T ∧ (∀ i, u < y i) ∧ ∀ p ∈ feasible,
    finLogLikelihood nigLog y p ≤ ∑ i, log (igDensity H T (y i - u))

private theorem trial_continuous (q : feasible) :
    Continuous (fun y : Fin n → ℝ ↦ finLogLikelihood nigLog y q.val) := by
  unfold finLogLikelihood nigLog
  exact continuous_finsetSum _ fun i _ ↦
    ((observationDensity_continuous q.property).comp (continuous_apply i)).log
      (fun _ ↦ (observationDensity_pos q.property _).ne')

private def finiteGraph (n : ℕ) : Set ((Fin n → ℝ) × Param) :=
  {z | z.2 ∈ feasible ∧ ∀ q ∈ feasible,
    finLogLikelihood nigLog z.1 q ≤ finLogLikelihood nigLog z.1 z.2}

private theorem finite_sigma (n : ℕ) : IsSigmaCompact (finiteGraph n) := by
  let D : Set ((Fin n → ℝ) × Param) := {z | z.2 ∈ feasible}
  have ho : IsOpen D := by
    simp only [D, feasible, ofPred_and]
    exact (isOpen_lt continuous_const (by fun_prop)).inter (isOpen_lt (by fun_prop) (by fun_prop))
  have hc : ContinuousOn (fun z ↦ finLogLikelihood nigLog z.1 z.2) D := by
    unfold finLogLikelihood nigLog
    refine continuousOn_finsetSum _ fun i _ ↦ ContinuousOn.log ?_
      (fun z hz ↦ (observationDensity_pos hz _).ne')
    intro z hz
    exact bounded_shape_face ((abs_nonneg _).trans hz.2.le) hz.1
      (continuous_snd.fst.continuousWithinAt) (continuous_snd.snd.fst.continuousWithinAt)
      (continuous_snd.snd.snd.fst.continuousWithinAt)
      (((continuous_apply i).comp continuous_fst).sub
        continuous_snd.snd.snd.snd).continuousWithinAt
      (eventually_mem_nhdsWithin.mono fun z hz ↦ (abs_nonneg _).trans hz.2.le)
  have h := dominance ho hc (fun q : feasible ↦ fun z ↦ finLogLikelihood nigLog z.1 q.val)
    (fun q ↦ ((trial_continuous q).comp continuous_fst).continuousOn)
  simpa only [finiteGraph, D, mem_ofPred_eq, Subtype.forall] using h

theorem measurable_finite (n : ℕ) : MeasurableSet {y : Fin n → ℝ | Finite y} :=
  measurable_projection (finite_sigma n)

theorem finite_rule (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧ ∀ y, Finite y →
      f y ∈ feasible ∧ ∀ q ∈ feasible,
        finLogLikelihood nigLog y q ≤ finLogLikelihood nigLog y (f y) :=
  selector (finite_sigma n)

private abbrev FaceData (n : ℕ) := (Fin n → ℝ) × ℝ × ℝ × ℝ

private def faceDomain (n : ℕ) : Set (FaceData n) :=
  {z | 0 < z.2.1 ∧ 0 < z.2.2.1 ∧ ∀ i, z.2.2.2 < z.1 i}

private def faceGraph (n : ℕ) : Set (FaceData n) :=
  {z | z ∈ faceDomain n ∧ ∀ q ∈ feasible,
    finLogLikelihood nigLog z.1 q ≤ ∑ i, log (igDensity z.2.1 z.2.2.1 (z.1 i - z.2.2.2))}

private theorem face_sigma (n : ℕ) : IsSigmaCompact (faceGraph n) := by
  have ho : IsOpen (faceDomain n) := by
    unfold faceDomain
    simp only [ofPred_and, ofPred_forall]
    refine (isOpen_lt continuous_const (by fun_prop)).inter
      ((isOpen_lt continuous_const (by fun_prop)).inter ?_)
    exact isOpen_iInter_of_finite fun i ↦ isOpen_lt (by fun_prop) (by fun_prop)
  have hc : ContinuousOn (fun z : FaceData n ↦
      ∑ i, log (igDensity z.2.1 z.2.2.1 (z.1 i - z.2.2.2))) (faceDomain n) := by
    refine continuousOn_finsetSum _ fun i _ ↦ ?_
    intro z hz
    have hH := hz.1
    have hx := sub_pos.mpr (hz.2.2 i)
    have ht : ContinuousAt (fun w : FaceData n ↦ log (√(w.2.1/(2*π*(w.1 i - w.2.2.2)^3)) *
        exp (√(2*w.2.1*w.2.2.1)-w.2.1/(2*(w.1 i-w.2.2.2))-w.2.2.1*(w.1 i-w.2.2.2)))) z := by
      fun_prop (disch := positivity)
    exact ht.continuousWithinAt.congr (fun w hw ↦ by
      simp only [igDensity, ite_eq_left (sub_pos.mpr (hw.2.2 i))]) (by
      simp only [igDensity, ite_eq_left hx])
  have h := dominance ho hc (fun q : feasible ↦ fun z ↦ finLogLikelihood nigLog z.1 q.val)
    (fun q ↦ ((trial_continuous q).comp continuous_fst).continuousOn)
  simpa only [faceGraph, Subtype.forall] using h

private theorem face_iff (y : Fin n → ℝ) :
    FaceWin y ↔ ∃ a, (y, a) ∈ faceGraph n := by
  simp only [FaceWin, faceGraph, faceDomain, mem_ofPred_eq, Prod.exists, and_assoc]

theorem measurable_face (n : ℕ) : MeasurableSet {y : Fin n → ℝ | FaceWin y} := by
  simp_rw [face_iff]
  exact measurable_projection (face_sigma n)

theorem face_rule (n : ℕ) :
    ∃ f : (Fin n → ℝ) → ℝ × ℝ × ℝ, Measurable f ∧ ∀ y, FaceWin y →
      0 < (f y).1 ∧ 0 < (f y).2.1 ∧ (∀ i, (f y).2.2 < y i) ∧ ∀ p ∈ feasible,
        finLogLikelihood nigLog y p ≤
          ∑ i, log (igDensity (f y).1 (f y).2.1 (y i - (f y).2.2)) := by
  obtain ⟨f, hf, hw⟩ := selector (face_sigma n)
  refine ⟨f, hf, fun y hy ↦ ?_⟩
  obtain ⟨⟨hh, ht, hu⟩, hm⟩ := hw y ((face_iff y).mp hy)
  exact ⟨hh, ht, hu, hm⟩

end Asymptotics.NIGIGSelect
