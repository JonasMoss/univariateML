module

public import Asymptotics.Basic.LindebergReplace
import all Asymptotics.Basic.LindebergReplace

set_option linter.style.header false

/-! # One-sided replacement of independent summands

A test with signed second-order coefficients permits a one-sided
comparison without charging the full covariance discrepancy. The
conditional step reuses the translation identities for bounded tests.

## Deviations

The deterministic translation estimate is a hypothesis. Independence
is imposed between pairs of rows and the one-step errors may be signed.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace
noncomputable section

variable {Ω I : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

section Hybrid
variable {E : Type*} [MeasurableSpace E] [AddCommMonoid E] [MeasurableAdd₂ E]
    {F : E → ℝ} {Z X Y : Ω → E}

theorem replace_one_le (hf : Measurable F) (hb : ∀ x, |F x| ≤ 1)
    (hz : Measurable Z) (hx : Measurable X) (hy : Measurable Y)
    (hi : IndepFun Z X P) (hj : IndepFun Z Y P) {e : ℝ}
    (h : ∀ z, (∫ ω, F (z + X ω) ∂P) - ∫ ω, F (z + Y ω) ∂P ≤ e) :
    (∫ ω, F (Z ω + X ω) ∂P) - ∫ ω, F (Z ω + Y ω) ∂P ≤ e := by
  rw [condition_sum hf hb hz hx hi, condition_sum hf hb hz hy hj,
    ← integral_sub (translated_integrable hf hb hx) (translated_integrable hf hb hy)]
  have hZ : IsProbabilityMeasure (P.map Z) :=
    (Measure.isProbabilityMeasure_map_iff hz.aemeasurable).mpr inferInstance
  exact (integral_mono ((translated_integrable hf hb hx).sub (translated_integrable hf hb hy))
    (integrable_const e) h).trans (by simp)

/-- A one-sided expectation bound uniform in the translation persists after
replacing all rows. The accumulated error is the sum of the signed bounds. -/
theorem replace_sum_le [Fintype I] (hf : Measurable F) (hb : ∀ x, |F x| ≤ 1)
    {A B : I → Ω → E} (ha : ∀ i, Measurable (A i)) (hb' : ∀ i, Measurable (B i))
    (hi : iIndepFun (fun i ω ↦ (A i ω, B i ω)) P) {e : I → ℝ}
    (h : ∀ i z, (∫ ω, F (z + A i ω) ∂P) - ∫ ω, F (z + B i ω) ∂P ≤ e i) :
    (∫ ω, F (∑ i, A i ω) ∂P) - ∫ ω, F (∑ i, B i ω) ∂P ≤ ∑ i, e i := by
  classical
  let M (s : Finset I) (i : I) := if i ∈ s then A i else B i
  have hm (s : Finset I) (i : I) : Measurable (M s i) := by
    unfold M
    split
    · exact ha i
    exact hb' i
  have hind (s : Finset I) : iIndepFun (M s) P := by
    let g (i : I) : E × E → E := if i ∈ s then Prod.fst else Prod.snd
    have hg (i : I) : Measurable (g i) := by
      unfold g
      split
      · exact measurable_fst
      exact measurable_snd
    convert hi.comp g hg using 1
    funext i ω
    by_cases h : i ∈ s <;> simp [M,g,h]
  let v (s : Finset I) := ∫ ω, F ((∑ j, M s j) ω) ∂P
  have step (i : I) (s : Finset I) (his : i ∉ s) : v (insert i s) - v s ≤ e i := by
    let t := Finset.univ.erase i
    have ht : i ∉ t := Finset.notMem_erase _ _
    have he : ∑ j ∈ t, M (insert i s) j = ∑ j ∈ t, M s j := by
      apply Finset.sum_congr rfl
      intro j hj
      simp [M, (Finset.mem_erase.mp hj).1]
    have h1 := (hind (insert i s)).indepFun_finsetSum_of_notMem (hm _) ht
    have h2 := (hind s).indepFun_finsetSum_of_notMem (hm _) ht
    have hx : M (insert i s) i = A i := ite_eq_left (Finset.mem_insert_self _ _)
    have hy : M s i = B i := ite_eq_right his
    rw [he, hx] at h1
    rw [hy] at h2
    have hz : Measurable (∑ j ∈ t, M s j) := by
      simp only [show (∑ j ∈ t, M s j) = fun ω ↦ ∑ j ∈ t, M s j ω from
        funext fun _ ↦ Finset.sum_apply _ _ _]
      exact Finset.measurable_sum _ (fun j _ ↦ hm s j)
    unfold v
    rw [← Finset.sum_erase_add Finset.univ (M (insert i s)) (Finset.mem_univ i),
      ← Finset.sum_erase_add Finset.univ (M s) (Finset.mem_univ i), hx, hy, he]
    exact replace_one_le hf hb hz (ha i) (hb' i) h1 h2 (h i)
  have many (s : Finset I) : v s - v ∅ ≤ ∑ i ∈ s, e i := by
    induction s using Finset.induction_on with
    | empty => simp
    | @insert i s his ih =>
      rw [Finset.sum_insert his]
      rw [← sub_add_sub_cancel _ (v s)]
      exact add_le_add (step i s his) ih
  simpa [v, M, Finset.sum_apply] using many Finset.univ

end Hybrid

end
end Asymptotics.LindebergReplace
end
