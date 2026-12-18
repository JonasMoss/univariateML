module

public import Asymptotics.Families.TukeyAliasBinding
import all Asymptotics.Families.TukeyAliasScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Physical meaning of both reported Tukey clearances

## Deviations

All spatial coordinates use the true halfwidth as unit. With a
held center both slots report the clearance at the binding side.
The displacement identity requires a nonempty sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

omit [IsProbabilityMeasure P] in
theorem minimum_eq (U : IIDSample P (uniformLaw 0 1)) (held right : Bool)
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    let a := 2 * sampleMin U n ω
    let b := 2 * (1 - sampleMax U n ω)
    width held * sampleMin (distances U held right) n ω =
      if right then group held b a else group held a b := by
  intro a b
  have hl (x : ℝ) : x < a ↔ ∀ i < n, x < 2 * U.obs i ω := by
    have he (z : ℝ) : x < 2*z ↔ x/2 < z := by constructor <;> intro <;> linarith
    simp only [a, he, lt_sampleMin_iff U hn]
  have hr (x : ℝ) : x < b ↔ ∀ i < n, x < 2 * (1-U.obs i ω) := by
    have he (z : ℝ) : x < 2*(1-z) ↔ z < 1-x/2 := by constructor <;> intro <;> linarith
    simp only [b, he, sampleMax_lt_iff U hn]
  have hw : 0 < width held := by cases held <;> norm_num [width]
  refine eq_of_forall_lt_iff fun x ↦ ?_
  rw [← div_lt_iff₀' hw, lt_sampleMin_iff _ hn]
  change (∀ i < n, x / width held < distance held right (U.obs i ω)) ↔ _
  have hf (z : ℝ) : x < 1 - |2*z-1| ↔ x < 2*z ∧ x < 2*(1-z) := by
    rw [lt_sub_comm, abs_lt]
    constructor <;> rintro ⟨h,h'⟩ <;> constructor <;> linarith
  have he (z : ℝ) : x/2 < z ↔ x < 2*z := by constructor <;> intro <;> linarith
  cases held <;> cases right <;>
    simp only [group, distance, width, Bool.false_eq_true, ite_false, ite_true,
      div_one, lt_min_iff, hf, hl x, hr x, he, forall_and]
  tauto

variable (hσ : 0 < σ) (hl : l = 1 ∨ l = 2) (X : IIDSample P (boundedQuantileLaw μ σ l))
    (e : Fin k ↪ Fin 3) (q : ℕ → Ω → V)

def gap (n : ℕ) (ω : Ω) (right : Bool) :=
  let U := unitSample hσ hl X
  let z := q n ω
  clearanceAt (tied e) right ((z 0-μ)/(σ/l)) (z 1/z 2/(σ/l))
    (sampleMin (distances U (tied e) right) n ω)

def fitted (n : ℕ) (ω : Ω) : Fit :=
  ⟨q n ω 2, twiceGain hσ hl X e q n ω, q n ω 1 / q n ω 2 / (σ/l),
    gap hσ hl X e q n ω false, gap hσ hl X e q n ω true⟩

def fittedReport (n : ℕ) (ω : Ω) :=
  report (tied e) (input (unitSample hσ hl X) n ω) (√(n:ℝ)) (fitted hσ hl X e q n ω)

omit [IsProbabilityMeasure P] in
theorem displacements {n : ℕ} (hn : 0 < n) (ω : Ω) :
    let m := (q n ω 0 - μ)/(σ/l)
    let r := q n ω 1 / q n ω 2 / (σ/l)
    (fittedReport hσ hl X e q n ω).2.2.2.2.1 =
      (n * offset (tied e) false m r, n * offset (tied e) true m r) := by
  intro m r
  let U := unitSample hσ hl X
  have hg (right) : gap hσ hl X e q n ω right =
      (if right then group (tied e) (2*(1-sampleMax U n ω)) (2*sampleMin U n ω)
       else group (tied e) (2*sampleMin U n ω) (2*(1-sampleMax U n ω))) +
        offset (tied e) right m r := by
    unfold gap clearanceAt
    exact congrArg (· + offset (tied e) right m r) (minimum_eq U _ right hn ω)
  simp only [fittedReport, report, fitted, input, hg, Real.sq_sqrt (Nat.cast_nonneg n),
    Bool.false_eq_true, ite_false, ite_true]
  unfold U
  have hh (x y : ℝ) :
      n * group (tied e) (2*x) (2*y) = group (tied e) (2*(n*x)) (2*(n*y)) := by
    unfold group
    split
    · rw [mul_min_of_nonneg _ _ (Nat.cast_nonneg n)]
      congr 1 <;> ring
    ring
  rw [mul_add, mul_add, hh, hh]
  simp only [add_sub_cancel_left]

omit [IsProbabilityMeasure P] in
theorem gap_measurable (hm : ∀ n, Measurable (q n)) (n : ℕ) (right : Bool) :
    AEMeasurable (fun ω ↦ gap hσ hl X e q n ω right) P := by
  let U := unitSample hσ hl X
  let g (z : V × ℝ) := clearanceAt (tied e) right ((z.1 0-μ)/(σ/l))
    (z.1 1/z.1 2/(σ/l)) z.2
  have hg : Measurable g := by
    unfold g clearanceAt offset
    cases tied e <;> cases right <;>
      simp only [Bool.false_eq_true, ite_false, ite_true] <;> fun_prop
  exact hg.comp_aemeasurable ((hm n).aemeasurable.prodMk
    (aemeasurable_sampleMin (distances U (tied e) right) n))

theorem fitted_measurable (hm : ∀ n, Measurable (q n)) (n : ℕ) :
    AEMeasurable (fittedReport hσ hl X e q n) P := by
  let g (z : (Input × ℝ × ℝ × ℝ) × ℝ × ℝ) : Report :=
    (z.1.1, z.1.2.1, z.1.2.2.1, z.1.2.2.2,
      ((√(n:ℝ))^2 * z.2.1 - group (tied e) z.1.1.1.1 z.1.1.1.2,
       (√(n:ℝ))^2 * z.2.2 - group (tied e) z.1.1.1.2 z.1.1.1.1),
      ((√(n:ℝ))^3 * z.2.1, (√(n:ℝ))^3 * z.2.2))
  have hg : Continuous g := by
    unfold g group
    cases tied e <;> simp only [Bool.false_eq_true, ite_false, ite_true] <;> fun_prop
  exact hg.measurable.comp_aemeasurable ((report_measurable hσ hl X e hm n).prodMk
    ((gap_measurable hσ hl X e q hm n false).prodMk (gap_measurable hσ hl X e q hm n true)))

end Asymptotics.TukeyLambdaRegular.Alias
end
end
