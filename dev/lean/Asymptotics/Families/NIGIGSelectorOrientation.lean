module

public import Asymptotics.Families.NIGIGSelector
public import Asymptotics.Families.NIGIGOrientation
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global NIG and inverse Gaussian witnesses on raw observations

The full finite comparison is invariant under translation and reflection.
The sign and threshold of an inverse Gaussian winner transform with the
data. A single measurable rule searches both orientations without using
the true sampling parameters.

## Deviations

The IG rule only promises a winner when some positive-rate IG attains
the finite supremum. It takes the right orientation first if both win.
-/

@[expose] public section
open Set Real MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGIGSelect
open NIGDistinctEscape NIGIGOrientation

variable {n : ℕ} {ε : ℝ}

def RawFinite (y : Fin n → ℝ) (p : Param) : Prop :=
  p ∈ feasible ∧ ∀ q ∈ feasible, finLogLikelihood nigLog y q ≤ finLogLikelihood nigLog y p

def RawIG (y : Fin n → ℝ) (σ H T u : ℝ) : Prop :=
  0 < H ∧ 0 < T ∧ (∀ i, 0 < σ * (y i - u)) ∧ ∀ p ∈ feasible,
    finLogLikelihood nigLog y p ≤ ∑ i, log (igDensity H T (σ * (y i - u)))

def IGWin (y : Fin n → ℝ) : Prop :=
  ∃ σ H T u, (σ = 1 ∨ σ = -1) ∧ RawIG y σ H T u

section Transport
variable (he : ε = 1 ∨ ε = -1) (μ : ℝ) (y : Fin n → ℝ)
include he

private theorem bound_iff (b : ℝ) :
    (∀ p ∈ feasible, finLogLikelihood nigLog (fun i ↦ ε * (y i - μ)) p ≤ b) ↔
      ∀ p ∈ feasible, finLogLikelihood nigLog y p ≤ b := by
  have e (p : Param) : finLogLikelihood nigLog (fun i ↦ ε * (y i - μ)) (orient ε μ p) =
      finLogLikelihood nigLog y p := by simp only [finLogLikelihood, log_eq he]
  constructor
  · intro h p hp
    rw [← e]
    exact h _ ((feasible_iff he μ p).mpr hp)
  · intro h p hp
    rw [← orient_restore he μ p, e]
    apply h
    rwa [← feasible_iff he μ, orient_restore he]

theorem rawFinite_iff (p : Param) :
    RawFinite (fun i ↦ ε * (y i - μ)) (orient ε μ p) ↔ RawFinite y p := by
  rw [RawFinite, RawFinite, feasible_iff he, bound_iff he]
  simp only [finLogLikelihood, log_eq he]

theorem finite_iff :
    Finite (fun i ↦ ε * (y i - μ)) ↔ Finite y := by
  constructor
  · rintro ⟨p, hp⟩
    refine ⟨restore ε μ p, (rawFinite_iff he μ y _).mp ?_⟩
    rwa [orient_restore he]
  · rintro ⟨p, hp⟩
    exact ⟨orient ε μ p, (rawFinite_iff he μ y _).mpr hp⟩

theorem rawIG_iff (σ H T u : ℝ) :
    RawIG (fun i ↦ ε * (y i - μ)) (ε * σ) H T (ε * (u - μ)) ↔ RawIG y σ H T u := by
  have e (x : ℝ) : ε * σ * (ε * (x - μ) - ε * (u - μ)) = σ * (x - u) := by
    rcases he with rfl | rfl <;> ring
  simp only [RawIG, bound_iff he, e]

theorem ig_iff : IGWin (fun i ↦ ε * (y i - μ)) ↔ IGWin y := by
  constructor
  · rintro ⟨σ, H, T, u, hs, hw⟩
    refine ⟨ε * σ, H, T, μ + ε * u, ?_, (rawIG_iff he μ y _ _ _ _).mp ?_⟩
    · rcases he with rfl | rfl <;> rcases hs with rfl | rfl <;> norm_num
    · rcases he with rfl | rfl <;> simpa using hw
  · rintro ⟨σ, H, T, u, hs, hw⟩
    refine ⟨_, _, _, _, ?_, (rawIG_iff he μ y σ H T u).mpr hw⟩
    rcases he with rfl | rfl <;> rcases hs with rfl | rfl <;> norm_num

end Transport

theorem right_iff (y : Fin n → ℝ) (H T u : ℝ) :
    RawIG y 1 H T u ↔ 0 < H ∧ 0 < T ∧ (∀ i, u < y i) ∧ ∀ p ∈ feasible,
      finLogLikelihood nigLog y p ≤ ∑ i, log (igDensity H T (y i - u)) := by
  simp only [RawIG, one_mul, sub_pos]

theorem left_iff (y : Fin n → ℝ) (H T u : ℝ) :
    RawIG (fun i ↦ -y i) 1 H T u ↔ RawIG y (-1) H T (-u) := by
  simpa using rawIG_iff (ε := -1) (.inr rfl) 0 y (-1) H T (-u)

theorem igWin_iff (y : Fin n → ℝ) :
    IGWin y ↔ FaceWin y ∨ FaceWin (fun i ↦ -y i) := by
  constructor
  · rintro ⟨σ, H, T, u, rfl | rfl, hw⟩
    · exact .inl ⟨H, T, u, (right_iff y H T u).mp hw⟩
    · refine .inr ⟨H, T, -u, (right_iff _ _ _ _).mp ((left_iff y H T (-u)).mpr ?_)⟩
      rwa [neg_neg]
  · rintro (⟨H, T, u, hw⟩ | ⟨H, T, u, hw⟩)
    · exact ⟨1, H, T, u, .inl rfl, (right_iff _ _ _ _).mpr hw⟩
    · exact ⟨-1, H, T, -u, .inr rfl, (left_iff y H T u).mp ((right_iff _ _ _ _).mpr hw)⟩

theorem measurable_ig (n : ℕ) : MeasurableSet {y : Fin n → ℝ | IGWin y} := by
  simp only [igWin_iff, ofPred_or]
  exact (measurable_face n).union ((measurable_face n).preimage measurable_id.neg)

theorem ig_rule (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧ ∀ y, IGWin y →
      ((f y).1 = 1 ∨ (f y).1 = -1) ∧ RawIG y (f y).1 (f y).2.1 (f y).2.2.1 (f y).2.2.2 := by
  classical
  obtain ⟨g, hg, hw⟩ := face_rule n
  let f (y : Fin n → ℝ) : Param := if FaceWin y then (1, g y) else
    (-1, (g (-y)).1, (g (-y)).2.1, -(g (-y)).2.2)
  have hf : Measurable f := by
    unfold f
    exact Measurable.ite (measurable_face n) (measurable_const.prodMk hg)
      (measurable_const.prodMk ((hg.comp measurable_id.neg).fst.prodMk
        ((hg.comp measurable_id.neg).snd.fst.prodMk (hg.comp measurable_id.neg).snd.snd.neg)))
  refine ⟨f, hf, fun y hy ↦ ?_⟩
  by_cases h : FaceWin y
  · simp only [f, ite_eq_left h]
    exact ⟨.inl trivial, (right_iff _ _ _ _).mpr (hw y h)⟩
  · simp only [f, ite_eq_right h]
    have hh : FaceWin (-y) := ((igWin_iff y).mp hy).resolve_left h
    exact ⟨.inr trivial, (left_iff y _ _ _).mp ((right_iff _ _ _ _).mpr (hw (-y) hh))⟩

end Asymptotics.NIGIGSelect
