module

public import Asymptotics.Families.NIGIGHeldRate
public import Asymptotics.Families.NIGIGHeldQuadratic
public import Asymptotics.Families.NIGIGHeldRule
public import Asymptotics.Families.NIGIGHeldRestricted
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing both held-location winners to local trials

An ordinary winner beats the true IG value by approximation through
finite models. A supported IG winner satisfies the same comparison.
The restricted winner only needs to dominate zero-noise trials. All
three possibilities therefore lie in the common root-n window.

## Deviations

The observations are positive distances from the fixed threshold.
The sample must be nonconstant, and confinement is a hypothesis.
The result applies to every maximizing choice, including ties.
-/

@[expose] public section
open Real Set MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGIGExpansion NIGIGApprox NIGSecondIGTrace
open NIGDistinctEscape (nigLog)
open NIGIGSelect (data data_ll)
open NIGLevyFit (trials)

def target (face : Bool) {n : ℕ} (y : Fin n → ℝ) (c : Param) : Prop :=
  if face then c = ((restrictedFit y).1, (restrictedFit y).2, 0, 0) else Win y c

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h t : ℝ}

theorem candidate (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {n : ℕ} {ω : Ω} {R : ℝ} (hy : ∀ i, 0 < s.obs i ω)
    (hc : ∃ i j : Fin n, data s n ω i ≠ data s n ω j) (hb : Bounded s n ω R)
    {face : Bool} {c : Param} (hw : target face (data s n ω) c) :
    let v := √(n : ℝ) • shift h t c
    v 2 = 0 ∧ ‖v‖ ≤ R ∧ allowed face (lower v) ∧
      ∀ H T r : ℝ, 0 < H → 0 < T → 0 ≤ r → r * T < 1 → (face = true → r = 0) →
        (∑ i ∈ Finset.range n, logModel H T 0 r (s.obs i ω)) ≤ logLik (data s n ω) c := by
  have face_eq (H T : ℝ) : logLik (data s n ω) (H, T, 0, 0) =
      ∑ i ∈ Finset.range n, log (igDensity H T (s.obs i ω)) := by
    rw [logLik_face]
    exact Fin.sum_univ_eq_sum_range (fun i ↦ log (igDensity H T (s.obs i ω))) n
  have bound {B : ℝ} (hp : ∀ p ∈ trials true 0, finLogLikelihood nigLog (data s n ω) p ≤ B)
      (H T r : ℝ) (hH : 0 < H) (hT : 0 < T) (hr : 0 ≤ r) (hrt : r * T < 1) :
      (∑ i ∈ Finset.range n, logModel H T 0 r (s.obs i ω)) ≤ B := by
    apply likelihood_le hH hT hr hrt (fun i ↦ s.obs i ω) (fun i _ ↦ hy i)
    intro p hp'
    simpa only [data_ll, sampleLogLikelihood] using hp p hp'
  have truth {B : ℝ} (hp : ∀ p ∈ trials true 0, finLogLikelihood nigLog (data s n ω) p ≤ B) :
      base s n ω ≤ B := by
    simpa only [base, logModel, ↓reduceIte, sub_zero] using
      bound hp h t 0 hh ht le_rfl (by simp)
  have noise (H T : ℝ) (b : Bool) :
      (√(n : ℝ) • shift h t (H,T,0,0)) 2 = 0 ∧
      allowed b (lower (√(n : ℝ) • shift h t (H,T,0,0))) := by
    simp [allowed, lower, shift]
  cases face
  · change Win _ _ at hw
    rcases hw with ⟨p, hp, rfl⟩ | ⟨H, T, u, hi, rfl⟩
    · obtain ⟨hβ, hR⟩ := hb.1 p hp.1 (by rw [← data_ll]; exact truth hp.2)
      have hloc : shift h t (chart p) 2 = 0 := hp.1.2 rfl
      refine ⟨by rw [PiLp.smul_apply, hloc, smul_zero], hR, ⟨?_, by simp⟩, ?_⟩
      · exact mul_nonneg (sqrt_nonneg _) (chart_pos hp.1.1).le
      · intro H T r hH hT hr hrt _
        rw [logLik_chart _ hp.1.1 hβ]
        exact bound hp.2 H T r hH hT hr hrt
    · have hu : u = 0 := hi.2.2.1 rfl
      subst u
      have hbest : ∀ p ∈ trials true 0,
          finLogLikelihood nigLog (data s n ω) p ≤ logLik (data s n ω) (H,T,0,0) := by
        simpa only [logLik_face, one_mul, sub_zero] using hi.2.2.2.2
      have hR := hb.2 H T hi.1 hi.2.1 (by rw [← face_eq]; exact truth hbest)
      exact ⟨(noise H T false).1, hR, (noise H T false).2,
        fun A B r hA hB hr hrt _ ↦ bound hbest A B r hA hB hr hrt⟩
  · let y := data s n ω
    change c = ((restrictedFit y).1, (restrictedFit y).2, 0, 0) at hw
    subst c
    obtain ⟨hH, hT, hmax⟩ := restrictedFit_spec (y := y) (fun i ↦ hy i) hc
    have hbest (H T : ℝ) (h₁ : 0 < H) (h₂ : 0 < T) :
        logLik y (H,T,0,0) ≤ logLik y ((restrictedFit y).1, (restrictedFit y).2, 0, 0) := by
      rw [logLik_face, logLik_face]
      exact hmax H T h₁ h₂
    have hR := hb.2 _ _ hH hT (by
      rw [← face_eq, ← logLik_truth]
      exact hbest h t hh ht)
    refine ⟨(noise _ _ true).1, hR, (noise _ _ true).2, ?_⟩
    intro H T r h₁ h₂ _ _ hr
    rw [hr rfl]
    simpa only [y, face_eq, logModel, ↓reduceIte, sub_zero] using hbest H T h₁ h₂

end Asymptotics.NIGIGHeld
