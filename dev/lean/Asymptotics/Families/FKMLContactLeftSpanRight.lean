module

public import Asymptotics.Families.FKMLContactLeftNoiseLimit
public import Asymptotics.Families.FKMLContactProfilePath
import Mathlib.Tactic

set_option linter.style.header false

/-! # Reflecting the FKML contact span limit, issue #142 -/

@[expose] public section
noncomputable section
open Filter Real MeasureTheory ProbabilityTheory Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

variable {Ω Ω' : Type*}

def rightSpanStat (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let q := Q n w
  ((n:ℝ)*(2-(q.1.1+q.1.2/q.2.2)),profileRate t n*(t*(1-q.1.1)+(q.1.2-1)),
    √(n:ℝ)*(q.1.1-1),√(n:ℝ)*(q.1.2-1),√(n:ℝ)*(q.2.2-1))

def orientSpan (z : ℝ × ℝ × ℝ × ℝ × ℝ) :=
  (z.1,z.2.1,-z.2.2.1,z.2.2.2.1,z.2.2.2.2)

theorem orientSpan_continuous : Continuous orientSpan := by
  unfold orientSpan
  fun_prop

theorem orient_span_limit [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
    {t : ℝ} {Q : ℕ → Ω → Chart} {Z : Ω' → ℝ × ℝ × ℝ × ℝ × ℝ}
    (h : TendstoInDistribution (fun n w ↦
      let q := FKMLTransition.reflected Q n w
      ((n:ℝ)*edge q,profileRate t n*shift t q,√(n:ℝ)*(q.1.1-1),
        √(n:ℝ)*(q.1.2-1),√(n:ℝ)*(q.2.1-1)))
      atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (rightSpanStat t Q) atTop (orientSpan ∘ Z) (fun _ ↦ P) ν := by
  refine (h.continuous_comp orientSpan_continuous).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [Function.comp_apply,orientSpan,rightSpanStat,edge,shift,
    FKMLTransition.reflected,FKMLTransition.reflectChart]
  ring_nf
  simp

end Asymptotics.FKMLContact
