module

public import Asymptotics.Families.EdgeLimitWindow
public import Asymptotics.Families.EdgeFullReport
import Mathlib.MeasureTheory.Constructions.Polish.Basic

set_option linter.style.header false

/-! # The first arrival and the optimized gain on compact windows

At a covered winner the regular coordinate contributes the squared
Gaussian score divided by twice the information. The edge criterion can
be evaluated measurably from the reported join and width alone, since
the penalty is zero for the hard branch.

## Deviations

The infinite winner is assumed unique almost surely. The reports include
the first arrival itself on the event that it lies inside the window.
-/

@[expose] public section

open MeasureTheory Filter Set
open scoped ENNReal

namespace Asymptotics.ThinEdge

local notation "W" => (ℕ → ℝ) × EuclideanSpace ℝ (Fin 1)

noncomputable def fullResult (loss : ℝ → ℝ) (a : (ℕ → ℝ) → Option (ℝ × ℝ))
    (I : ℝ) (p : W) : (ℝ × ℝ × ℝ × ℝ) × ℝ × ℝ :=
  (edgeResult a I p, clock p.1 0, criterion loss (clock p.1) (a p.1) + (p.2 0) ^ 2 / (2 * I))

variable {L : ℝ → ℝ → ℝ} {c v I : ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem Family.fullResult_meas (h : Family L c v) (hmeas : Measurable (edgeResult a I)) :
    Measurable (fullResult (L v) a I) := by
  have hc (i : ℕ) : Measurable (fun p : W ↦ clock p.1 i) := by unfold clock; fun_prop
  let D (p : W) := (edgeResult a I p).1
  let A (p : W) := (edgeResult a I p).2.1
  have hD : Measurable D := hmeas.fst
  have hA : Measurable A := hmeas.snd.fst
  have he (p : W) : criterion (L v) (clock p.1) (a p.1) = D p - A p -
      ∑' i, L v (max ((D p - clock p.1 i) / A p) 0) := by
    unfold D A edgeResult
    cases a p.1 with
    | none => simp [criterion, edgeJoin, edgeWidth, h.zero v h.shape]
    | some x => rfl
  have hg : Measurable (fun p : W ↦ criterion (L v) (clock p.1) (a p.1)) := by
    simp_rw [he]
    refine (hD.sub hA).sub (Measurable.tsum fun i ↦ ?_)
    exact h.cont.measurable.comp (((hD.sub (hc i)).div hA).max measurable_const)
  exact hmeas.prodMk ((hc 0).prodMk (hg.add (by fun_prop)))

theorem Family.full_window (h : Family L c v) (hI : 0 < I)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w)
    (hmeas : Measurable (edgeResult a I)) {ε : ℝ≥0∞} (hε : 0 < ε) :
    ∃ (B₀ : ℝ) (h₀ : 0 < B₀), ∃ δ₀ > 0,
      ∀ {B δ : ℝ} (hB : B₀ ≤ B) (hd : 0 < δ) (_ : δ ≤ δ₀) (hdB : δ ≤ B),
        let q := boxTrials h.peak (h₀.trans_le hB) hd hdB
        limitLaw I {p | ¬ ∀ t, IsMaxOn (q.arrivalPath h (clock p.1) I p.2).2 univ t →
          q.fullReport (q.arrivalPath h (clock p.1) I p.2, t) = fullResult (L v) a I p} ≤ ε :=
  h.limit_window_data hw hmeas hε
    (fun q p ↦ ∀ t, IsMaxOn (q.arrivalPath h (clock p.1) I p.2).2 univ t →
      q.fullReport (q.arrivalPath h (clock p.1) I p.2, t) = fullResult (L v) a I p)
    (fun q p hm ht hp hc hi hu ↦ q.arrival_fullReport h hm ht hp hc hI p.2 hi hu)

end Asymptotics.ThinEdge

end
