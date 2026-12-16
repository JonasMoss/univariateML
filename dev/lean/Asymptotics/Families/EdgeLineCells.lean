module

public import Asymptotics.Families.EdgeLineLimit
public import Asymptotics.Families.EdgeBoundCompare
import all Asymptotics.Families.EdgeBoundCells

set_option linter.style.header false

/-! # Edge comparison and joint contact probabilities with one moment held

The edge law uses the Poisson spacings alone. At a true shape bound
the independent directional score splits each width decision equally
between exact shape contact and a strictly interior shape.

## Deviations

Both conclusions assume the joint estimator limit including the
indicators. The independence assertion concerns limiting frequencies.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ} {q : JointParam}
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {J : Matrix (Fin 2) (Fin 2) ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

private theorem line_sign_cell
    (hhalf : freeLaw J {p | ⟪p.2, q⟫ ≤ 0} = 1 / 2) (j : Bool) :
    multivariateGaussian 0 J {z | ⟪z, q⟫ ≤ 0 ↔ j = true} = 1 / 2 := by
  let S := {z : JointParam | ⟪z, q⟫ ≤ 0}
  have he : multivariateGaussian 0 J S = 1 / 2 := by
    rw [show {p : FreeNoise | ⟪p.2, q⟫ ≤ 0} = univ ×ˢ S by ext; simp [S]] at hhalf
    simpa only [freeLaw, Measure.prod_prod, measure_univ, one_mul] using hhalf
  cases j
  · have hm : MeasurableSet S :=
      measurableSet_le (measurable_id.inner measurable_const) measurable_const
    rw [show {z : JointParam | ⟪z, q⟫ ≤ 0 ↔ false = true} = Sᶜ by ext; simp [S],
      prob_compl_eq_one_sub hm, he, ENNReal.sub_half ENNReal.one_ne_top]
  · simpa only [iff_true] using he

theorem line_edge {s : IIDSample P ν} (ha : Measurable a)
    (ht : TendstoInDistribution (lineSample s L N φ v c m D A r) atTop
      (lineResult (L v) v m q a J) (fun _ ↦ P) (freeLaw J)) :
    EdgeMarginal s c D A a := by
  have he := ht.continuous_comp
    (continuous_fst.fst.fst.prodMk (continuous_fst.fst.snd.fst.prodMk
      (continuous_fst.fst.snd.snd.snd.prodMk continuous_fst.snd.fst)))
  exact EdgeMarginal.of_limit (EdgeMarginal.drop_noise (Q := multivariateGaussian 0 J) ha he)

theorem line_cells {s : IIDSample P ν} (hJ : J.PosDef) (hq : q 1 = 1)
    (ht : TendstoInDistribution (lineSample s L N φ v c v D A r) atTop
      (lineResult (L v) v v q a J) (fun _ ↦ P) (freeLaw J)) (i j : Bool) :
    Tendsto (fun n ↦ P {ω | (A n ω = 0 ↔ i = true) ∧
      (jointTrial v n (r n ω) 1 = v ↔ j = true)}) atTop
      (𝓝 (spacingLaw {w | edgeWidth (a w) = 0 ↔ i = true} * (1 / 2))) := by
  have hx := ht.continuous_comp (score_cont i j)
  let g := cellScore i j ∘ lineResult (L v) v v q a J
  have hg (p : FreeNoise) : g p = if (edgeWidth (a p.1) = 0 ↔ i = true) ∧
      (⟪p.2, q⟫ ≤ 0 ↔ j = true) then 1 else 0 :=
    score_eq i j (edgeWidth (a p.1) = 0) (⟪p.2, q⟫ ≤ 0) (lineResult (L v) v v q a J p)
      rfl (by simp [lineResult])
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
      {z | ⟪z, q⟫ ≤ 0 ↔ j = true} := by
    ext p
    simp only [mem_preimage, mem_Ioi, hg, he, mem_prod, mem_ofPred_eq]
  rw [Measure.map_apply_of_aemeasurable hx.aemeasurable_limit measurableSet_Ioi, eq,
    freeLaw, Measure.prod_prod, line_sign_cell (line_sign_law hJ hq).2] at hp
  apply hp.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [Measure.map_apply_of_aemeasurable (hx.forall_aemeasurable n) measurableSet_Ioi]
  apply congrArg P
  ext ω
  have hn' : Real.sqrt n ≠ 0 := by positivity
  simp only [mem_preimage, Function.comp_apply, mem_Ioi, mem_ofPred_eq]
  rw [score_eq i j (A n ω = 0) (r n ω 1 = 0) _ rfl (by simp [lineSample]), he]
  simp [jointTrial_one, div_eq_zero_iff, hn']

end Asymptotics.ThinEdge
