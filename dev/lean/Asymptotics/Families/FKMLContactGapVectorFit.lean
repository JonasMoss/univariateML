module

public import Asymptotics.Families.FKMLContactGapVector
public import Asymptotics.Families.FKMLContactSliceMax
public import Asymptotics.Families.FKMLContactProfilePath
import Mathlib.Tactic

set_option linter.style.header false

/-! # The fitted FKML coordinates on the regular contact slice, issues #142 and #164

## Deviations
Only masks with a free physical coefficient use the retreated slice.
-/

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

def active (f : Free) : Bool := f.loc || f.scale

def anchor (t : ℝ) (f : Free) (n : ℕ) (w : Ω) :=
  if active f then fixedEdge s t n w else 0

def witness (t : ℝ) (f : Free) (n : ℕ) (w : Ω) (q : Chart) :=
  if active f then slice s t n w q else q

def localFit (t : ℝ) (f : Free) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  √(n:ℝ) • fitCoord t (witness s t f n w (Q n w))

theorem localFit_measurable (t : ℝ) (f : Free) {Q : ℕ → Ω → Chart}
    (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) : AEMeasurable (localFit s t f Q n) P := by
  cases ha : active f
  · simp only [localFit,witness,ha,Bool.false_eq_true,ite_false]
    exact (aemeasurable_const (b:=√(n:ℝ))).smul ((fitCoord_measurable t).comp_aemeasurable (hm n))
  simpa only [localFit,witness,ha,ite_true,fitFluct] using fitFluct_measurable s t hm n

end Asymptotics.FKMLContact.Vector
