module

public import Asymptotics.Families.EdgeMoment
public import Asymptotics.Basic.ClosedWindow

set_option linter.style.header false

/-! # A vanishing regular coordinate on compact edge windows

For each edge trial there is a feasible competitor with the same join
and width whose scaled log broad width is small. A global winner beats
each such competitor. These comparisons survive weak convergence because
the trial space is compact.

## Deviations

This is a necessary condition on a window covering the sample winner.
It need not characterize the exact set of sample optimizers.
-/

@[expose] public section

open MeasureTheory Filter Topology Set Real
namespace Asymptotics.ThinEdge

def SmallScale (b : ℕ → ℝ → ℝ → ℝ) (e : ℕ → ℝ) : Prop :=
  ∀ B : ℝ, 0 < B → ∀ᶠ n : ℕ in atTop, ∀ D A : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B →
    ∃ r : ℝ, |r| ≤ e n ∧ |r| ≤ B ∧ exp (r / sqrt n) = b n D A

variable {T : Type*} [MetricSpace T] [CompactSpace T] {c : ℝ}
local notation "U" => unitInterval

def Trials.momentWin (q : Trials T c) (e : ℝ) (z : ℝ × C(T ⊕ U, ℝ)) (t : T ⊕ U) : Prop :=
  |(q.report (z.1,t)).2.2.1| ≤ e ∧ ∀ u, ∃ w,
    (q.report (z.1,w)).1 = (q.report (z.1,u)).1 ∧
    (q.report (z.1,w)).2.1 = (q.report (z.1,u)).2.1 ∧
    |(q.report (z.1,w)).2.2.1| ≤ e ∧ z.2 w ≤ z.2 t

local notation "W" => ((ℝ × C(T ⊕ U, ℝ)) × ℝ) × (T ⊕ U)

theorem Trials.momentWin_closed (q : Trials T c) :
    IsClosed {z : W | q.momentWin z.1.2 z.1.1 z.2} := by
  unfold momentWin
  rw [ofPred_and, ofPred_forall]
  refine (isClosed_le (q.report_cont.comp
    (continuous_fst.fst.fst.prodMk continuous_snd)).snd.snd.fst.abs continuous_fst.snd).inter
      (isClosed_iInter fun u ↦ ?_)
  let S := {p : W × (T ⊕ U) |
    (q.report (p.1.1.1.1, p.2)).1 = (q.report (p.1.1.1.1, u)).1 ∧
    (q.report (p.1.1.1.1, p.2)).2.1 = (q.report (p.1.1.1.1, u)).2.1 ∧
    |(q.report (p.1.1.1.1, p.2)).2.2.1| ≤ p.1.1.2 ∧
    p.1.1.1.2 p.2 ≤ p.1.1.1.2 p.1.2}
  have hs : IsClosed S := by
    have hw : Continuous (fun p : W × (T ⊕ U) ↦ q.report (p.1.1.1.1, p.2)) :=
      q.report_cont.comp (continuous_fst.fst.fst.fst.prodMk continuous_snd)
    have hu : Continuous (fun p : W × (T ⊕ U) ↦ q.report (p.1.1.1.1, u)) :=
      q.report_cont.comp (continuous_fst.fst.fst.fst.prodMk continuous_const)
    unfold S
    rw [ofPred_and, ofPred_and, ofPred_and]
    exact (isClosed_eq hw.fst hu.fst).inter ((isClosed_eq hw.snd.fst hu.snd.fst).inter
      ((isClosed_le hw.snd.snd.fst.abs continuous_fst.fst.snd).inter
        (isClosed_le (continuous_eval.comp (continuous_fst.fst.fst.snd.prodMk continuous_snd))
          (continuous_eval.comp (continuous_fst.fst.fst.snd.prodMk continuous_fst.snd)))))
  convert! isClosedMap_fst_of_compactSpace S hs using 1
  ext z
  constructor
  · rintro ⟨w, hw⟩
    exact ⟨(z,w), hw, rfl⟩
  · rintro ⟨⟨z, w⟩, hw, rfl⟩
    exact ⟨w, hw⟩

end Asymptotics.ThinEdge
