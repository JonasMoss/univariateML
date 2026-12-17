module

public import Asymptotics.Families.NIGIGSelectedLaw
public import Asymptotics.Basic.ConditionalDecision
import Mathlib.Tactic

set_option linter.style.header false

/-! # Conditional estimator laws on the two NIG branches

Condition on the observed ordinary fit decision or its complement.
The same conditioning in the limit uses the sign of the unrestricted
Gaussian noise coordinate. The score and likelihood gain remain in
the report with the scaled fit.

## Deviations

The input is the joint limit with a binary decision at positive-rate
inverse Gaussian truth. The conditional limit is given in normalized
test-integral form. The interpretation of the two events comes from
the choice of decision in the joint limit.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGApprox Face
open NIGNoiseDecision (inward fit)

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

/-- Use true for the ordinary fit and false for its complement. -/
def branch {α : Type*} (ordinary : Bool) (S : Set α) := if ordinary then S else Sᶜ

variable {s : IIDSample P (law h t)} {A : ℕ → Ω → Prop} {X : ℕ → Ω → V}

theorem Limit.nullMeasurable (hl : Limit s A X) (n : ℕ) :
    NullMeasurableSet {ω | A n ω} P := by
  classical
  unfold Limit at hl
  have he : {ω | A n ω} = {ω | 0 < (if A n ω then (1 : ℝ) else 0)} := by
    ext ω
    by_cases h : A n ω <;> simp [h]
  rw [he]
  exact nullMeasurableSet_lt aemeasurable_const (hl.forall_aemeasurable n).snd.snd.snd

theorem Limit.branch_probability (hl : Limit s A X) (hh : 0 < h) (ht : 0 < t)
    (ordinary : Bool) :
    Tendsto (fun n ↦ P (branch ordinary {ω | A n ω})) atTop (𝓝 (1/2)) := by
  classical
  have hp : Tendsto (fun n ↦ P {ω | A n ω}) atTop (𝓝 (1/2)) := by
    rw [← (NIGNoiseDecision.signs s (scoreMoments hh ht) 3).2]
    unfold Limit at hl
    apply BinaryDecision.indicator_tendsto
    exact hl.continuous_comp continuous_snd.snd.snd
  cases ordinary
  · simp only [branch,Bool.false_eq_true,↓reduceIte,prob_compl_eq_one_sub₀ (hl.nullMeasurable _)]
    simpa only [ENNReal.sub_half ENNReal.one_ne_top] using
      (ENNReal.Tendsto.sub (tendsto_const_nhds (x := (1 : ℝ≥0∞))) hp (Or.inr (by simp)))
  · exact hp

open Classical in
theorem Limit.conditional (hl : Limit s A X) (hh : 0 < h) (ht : 0 < t)
    (ordinary : Bool) (f : BoundedContinuousFunction (V × V × ℝ × ℝ) ℝ) :
    let J := information h t
    let Q := multivariateGaussian 0 J
    let D := fun n ↦ branch ordinary {ω | A n ω}
    let B := branch ordinary {z | 0 < inward J 3 z}
    Tendsto (fun n ↦ (∫ ω in D n, f (normalizedScore s (score h t) n ω,
      X n ω,2 * gain s n ω,if A n ω then 1 else 0) ∂P) / P.real (D n)) atTop
      (𝓝 ((∫ z in B, f (z,fit J 3 z,-2 * criterion (op J) z (fit J 3 z),
        if 0 < inward J 3 z then 1 else 0) ∂Q) / Q.real B)) := by
  intro J Q D B
  let g := fun w : V × V × ℝ × ℝ ↦ if ordinary then w.2.2.2 else 1 - w.2.2.2
  have hg : Continuous g := by
    cases ordinary <;> simp only [g,Bool.false_eq_true,↓reduceIte] <;> fun_prop
  have hb : MeasurableSet {z | 0 < inward J 3 z} :=
    measurableSet_lt measurable_const (NIGNoiseDecision.continuous_inward J 3).measurable
  have hp : Q B = 1/2 := by
    have hu := (NIGNoiseDecision.signs s (scoreMoments hh ht) 3).2
    cases ordinary
    · simp only [B,branch,Bool.false_eq_true,↓reduceIte,prob_compl_eq_one_sub hb]
      rw [show Q {z | 0 < inward J 3 z} = 1/2 from hu,ENNReal.sub_half ENNReal.one_ne_top]
    · exact hu
  have hm := hl.nullMeasurable
  unfold Limit at hl
  refine BinaryDecision.conditional₀ hl D B g hg ?_ ?_ ?_ ?_
    (by rw [hp]; exact ENNReal.div_pos_iff.mpr ⟨one_ne_zero, by simp⟩) f
  · intro n ω
    cases ordinary <;> by_cases h : A n ω <;> simp [D,g,branch,h]
  · intro z
    cases ordinary <;> by_cases h : 0 < inward J 3 z <;> simp [B,g,branch,J] at h ⊢ <;> simp [h]
  · intro n
    cases ordinary
    · exact (hm n).compl
    · exact hm n
  · cases ordinary
    · exact hb.compl.nullMeasurableSet
    · exact hb.nullMeasurableSet

end Asymptotics.NIGIGSelect
