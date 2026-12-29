module

public import Asymptotics.Families.FKMLContactGapBothTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-! # Right-contact FKML limits with both shapes free, issue #142

The two shape coordinates are ordered by contact, then opposite endpoint.
-/

@[expose] public section
noncomputable section
open Filter Real MeasureTheory ProbabilityTheory Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

variable {Ω Ω' : Type*}

def rightBothStat (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let q := Q n w
  ((n:ℝ)*(2-(q.1.1+q.1.2/q.2.2)),profileRate t n*(t*(1-q.1.1+q.1.2/q.2.1)-1),
    √(n:ℝ)*(q.1.1-1),√(n:ℝ)*(q.1.2-1),√(n:ℝ)*(q.2.2-1),√(n:ℝ)*(q.2.1-t))

def orientBoth (z : ℝ × ℝ × ℝ × ℝ × ℝ × ℝ) :=
  (z.1,z.2.1,-z.2.2.1,z.2.2.2.1,z.2.2.2.2.1,z.2.2.2.2.2)

theorem orientBoth_continuous : Continuous orientBoth := by
  unfold orientBoth
  fun_prop

theorem orient_both_limit [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
    {t : ℝ} {Q : ℕ → Ω → Chart} {Z : Ω' → ℝ × ℝ × ℝ × ℝ × ℝ × ℝ}
    (h : TendstoInDistribution (bothStat t (FKMLTransition.reflected Q))
      atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (rightBothStat t Q) atTop (orientBoth ∘ Z) (fun _ ↦ P) ν := by
  refine (h.continuous_comp orientBoth_continuous).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [Function.comp_apply,orientBoth,rightBothStat,bothStat,edge,bothShift,
    FKMLTransition.reflected,FKMLTransition.reflectChart]
  ring_nf
  simp

end Asymptotics.FKMLContact
