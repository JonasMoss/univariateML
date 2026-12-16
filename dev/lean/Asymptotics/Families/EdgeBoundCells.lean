module

public import Asymptotics.Families.EdgeBoundResult

set_option linter.style.header false

/-! # Joint frequencies of width and shape contact

Each width event has the same limiting probability jointly with either
shape decision. A continuous product of the two flags, complementing
them as needed, extracts each cell of the table.

## Deviations

The result assumes joint convergence including both exact decisions.
It gives limiting probabilities under a fixed truth. It makes no claim
of independence for a finite sample.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set
open scoped ENNReal
namespace Asymptotics.ThinEdge

private noncomputable def cellScore (i j : Bool) (x : FreeReport × ℝ) :=
  (if i then x.1.1.2.2.2 else 1 - x.1.1.2.2.2) * (if j then x.2 else 1 - x.2)

private theorem score_cont (i j : Bool) : Continuous (cellScore i j) := by
  unfold cellScore
  cases i <;> cases j <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop

private theorem score_eq (i j : Bool) (p q : Prop) [Decidable p] [Decidable q]
    (x : FreeReport × ℝ)
    (hp : x.1.1.2.2.2 = if p then 1 else 0) (hq : x.2 = if q then 1 else 0) :
    cellScore i j x = if (p ↔ i = true) ∧ (q ↔ j = true) then 1 else 0 := by
  unfold cellScore
  rw [hp, hq]
  cases i <;> cases j <;> by_cases h : p <;> by_cases g : q <;> norm_num [h, g]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c : ℝ}
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {J : Matrix (Fin 2) (Fin 2) ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

private theorem sign_cell
    (hhalf : freeLaw J {p | freeOpt J p.2 1 ≤ 0} = 1 / 2) (j : Bool) :
    multivariateGaussian 0 J {z | freeOpt J z 1 ≤ 0 ↔ j = true} = 1 / 2 := by
  let S := {z | freeOpt J z 1 ≤ 0}
  have he : multivariateGaussian 0 J S = 1 / 2 := by
    rw [show {p : FreeNoise | freeOpt J p.2 1 ≤ 0} = univ ×ˢ S by ext; simp [S]] at hhalf
    simpa only [freeLaw, Measure.prod_prod, measure_univ, one_mul] using hhalf
  cases j
  · have hm : MeasurableSet S :=
      measurableSet_le (by unfold freeOpt; fun_prop) measurable_const
    rw [show {z | freeOpt J z 1 ≤ 0 ↔ false = true} = Sᶜ by ext; simp [S],
      prob_compl_eq_one_sub hm, he, ENNReal.sub_half ENNReal.one_ne_top]
  · simpa only [iff_true] using he

theorem bound_cells {s : IIDSample P ν}
    (hhalf : freeLaw J {p | freeOpt J p.2 1 ≤ 0} = 1 / 2)
    (ht : TendstoInDistribution (boundSample s L N φ v c D A r) atTop
      (boundResult (L v) a J) (fun _ ↦ P) (freeLaw J)) (i j : Bool) :
    Tendsto (fun n ↦ P {ω | (A n ω = 0 ↔ i = true) ∧
      (jointTrial v n (r n ω) 1 = v ↔ j = true)}) atTop
      (𝓝 (spacingLaw {w | edgeWidth (a w) = 0 ↔ i = true} * (1 / 2))) := by
  have hx := ht.continuous_comp (score_cont i j)
  let g := cellScore i j ∘ boundResult (L v) a J
  have hg (p : FreeNoise) : g p = if (edgeWidth (a p.1) = 0 ↔ i = true) ∧
      (freeOpt J p.2 1 ≤ 0 ↔ j = true) then 1 else 0 :=
    score_eq i j _ _ (boundResult (L v) a J p) rfl rfl
  have hnull : (freeLaw J).map g (frontier (Ioi (1/2 : ℝ))) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable hx.aemeasurable_limit
      (measurableSet_singleton _)]
    rw [← measure_empty (μ := freeLaw J)]
    apply congrArg (freeLaw J)
    ext p
    simp only [mem_preimage, mem_singleton_iff, notMem_empty, iff_false]
    change ¬ g p = 1 / 2
    rw [hg]
    split <;> norm_num
  have hp := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hx.tendsto hnull
  simp only [ProbabilityMeasure.coe_mk] at hp
  have he (p : Prop) [Decidable p] : (1 : ℝ) / 2 < (if p then (1 : ℝ) else 0) ↔ p := by
    by_cases h : p <;> norm_num [h]
  have eq : g ⁻¹' Ioi (1/2 : ℝ) = {w | edgeWidth (a w) = 0 ↔ i = true} ×ˢ
      {z | freeOpt J z 1 ≤ 0 ↔ j = true} := by
    ext p
    simp only [mem_preimage, mem_Ioi, hg, he, mem_prod, mem_ofPred_eq]
  rw [Measure.map_apply_of_aemeasurable hx.aemeasurable_limit measurableSet_Ioi, eq,
    freeLaw, Measure.prod_prod, sign_cell hhalf] at hp
  apply hp.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [Measure.map_apply_of_aemeasurable (hx.forall_aemeasurable n) measurableSet_Ioi]
  apply congrArg P
  ext ω
  have hn' : Real.sqrt n ≠ 0 := by positivity
  simp only [mem_preimage, Function.comp_apply, mem_Ioi, mem_ofPred_eq]
  rw [score_eq i j (A n ω = 0) (r n ω 1 = 0) _ rfl rfl, he]
  simp [jointTrial_one, div_eq_zero_iff, hn']

end Asymptotics.ThinEdge
