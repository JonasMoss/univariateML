module

public import Asymptotics.Families.FKMLContactLeftNoiseLimit
public import Asymptotics.Families.FKMLContactClearance
import Mathlib.Tactic

set_option linter.style.header false

/-! # Reflecting paired FKML contact profile limits, issue #142 -/

@[expose] public section
noncomputable section
open Filter MeasureTheory ProbabilityTheory Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

variable {Ω Ω' : Type*}

def rightPairStat (L : Bool) (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let q := Q n w
  let r := profileRate t n
  ((n:ℝ)*(2-(q.1.1+q.1.2/q.2.2)),r*(if L then q.1.1-1 else q.1.2-1),r*(q.2.2-1))

def orientPair (L : Bool) (z : ℝ × ℝ × ℝ) :=
  (z.1,if L then -z.2.1 else z.2.1,z.2.2)

theorem orientPair_continuous (L : Bool) : Continuous (orientPair L) := by
  unfold orientPair
  cases L <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop

theorem orient_pair_limit [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
    {L : Bool} {t : ℝ} {Q : ℕ → Ω → Chart} {Z : Ω' → ℝ × ℝ × ℝ}
    (h : TendstoInDistribution (fun n w ↦
      let q := FKMLTransition.reflected Q n w
      let r := profileRate t n
      ((n:ℝ)*edge q,r*(if L then q.1.1-1 else q.1.2-1),r*(q.2.1-1)))
      atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (rightPairStat L t Q) atTop (orientPair L ∘ Z) (fun _ ↦ P) ν := by
  refine (h.continuous_comp (orientPair_continuous L)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  cases L <;> simp [Function.comp_apply,orientPair,rightPairStat,edge,
    FKMLTransition.reflected,FKMLTransition.reflectChart] <;> ring_nf <;> simp

end Asymptotics.FKMLContact
