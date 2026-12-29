module

public import Asymptotics.Families.FKMLContactGapVector
public import Asymptotics.Families.FKMLContactSliceMax
import Mathlib.Tactic

set_option linter.style.header false

/-! # The fitted FKML coordinates on the regular contact slice, issue #142 -/

@[expose] public section
noncomputable section
open Real MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLContact.Vector

def fitCoord (t : ℝ) (q : Chart) : V := !₂[q.1.2-1,q.2.1-1,q.2.2-t]

theorem fitCoord_measurable (t : ℝ) : Measurable (fitCoord t) := by
  change Measurable (WithLp.toLp 2 ∘ fun q : Chart ↦ ![q.1.2-1,q.2.1-1,q.2.2-t])
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i <;> simp <;> fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)

def fitFluct (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  √(n:ℝ) • fitCoord t (slice s t n w (Q n w))

theorem fitFluct_measurable (t : ℝ) {Q : ℕ → Ω → Chart}
    (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) : AEMeasurable (fitFluct s t Q n) P := by
  refine (aemeasurable_const (b:=√(n:ℝ))).smul
    ((fitCoord_measurable t).comp_aemeasurable (f:=fun w ↦ slice s t n w (Q n w)) ?_)
  have hq := hm n
  have hmin := aemeasurable_sampleMin (leftGaps s 1 t) n
  unfold slice trial
  fun_prop

end Asymptotics.FKMLContact.Vector
