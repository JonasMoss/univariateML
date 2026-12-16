module

public import Asymptotics.Families.EdgeLineOpt

set_option linter.style.header false

/-! # Exact shape contact along a regular tangent ray

The projected score has variance equal to the information in the
tangent direction. Its sign has no ties and both halves have equal
probability. Convergence of the contact indicator transfers the
nonpositive half to the frequency of exact contact.

## Deviations

The frequency theorem requires convergence of the indicator itself.
Weak convergence of the scalar displacement alone would allow small
positive displacements to contribute to the limiting atom at zero.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set RealInnerProductSpace
namespace Asymptotics.ThinEdge

variable {J : Matrix (Fin 2) (Fin 2) ℝ} {q : JointParam}

theorem line_score_law (hJ : J.PosDef) (q : JointParam) :
    HasLaw (fun p : FreeNoise ↦ ⟪p.2, q⟫)
      (gaussianReal 0 (lineInfo J q).toNNReal) (freeLaw J) := by
  have ho : HasLaw Prod.snd (multivariateGaussian 0 J) (freeLaw J) :=
    ⟨measurable_snd.aemeasurable, by
      rw [freeLaw, Measure.map_snd_prod, measure_univ, one_smul]⟩
  rw [show (fun p : FreeNoise ↦ ⟪p.2, q⟫) = (fun p ↦ ⟪q, p.2⟫)
    from funext fun _ ↦ real_inner_comm _ _, lineInfo, real_inner_comm]
  exact (Face.gaussian_information_coordinate hJ.posSemidef q).comp ho

theorem line_sign_law (hJ : J.PosDef) (hq : q 1 = 1) :
    (∀ᵐ p ∂freeLaw J, ⟪p.2, q⟫ ≠ 0) ∧ freeLaw J {p | ⟪p.2, q⟫ ≤ 0} = 1 / 2 := by
  have hv := (Real.toNNReal_pos.mpr (lineInfo_pos hJ hq)).ne'
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  have hg := line_score_law hJ q
  constructor
  · have h0 : gaussianReal 0 (lineInfo J q).toNNReal {0} = 0 := measure_singleton _
    rw [← hg.map_eq, Measure.map_apply_of_aemeasurable hg.aemeasurable
      (measurableSet_singleton _)] at h0
    rw [ae_iff]
    simp only [ne_eq, not_not]
    exact h0
  · have he := Face.gaussian_half_nonpositive _ hv
    rw [← hg.map_eq, Measure.map_apply_of_aemeasurable hg.aemeasurable measurableSet_Iic] at he
    exact he

theorem line_frequency {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {t : ℕ → Ω → ℝ} (hJ : J.PosDef) (hq : q 1 = 1)
    (ht : TendstoInDistribution (fun n ω ↦ if t n ω = 0 then (1 : ℝ) else 0)
      atTop (fun p ↦ if ⟪p.2, q⟫ ≤ 0 then (1 : ℝ) else 0) (fun _ ↦ P) (freeLaw J)) :
    Tendsto (fun n ↦ P {ω | t n ω = 0}) atTop (𝓝 (1 / 2)) := by
  have hnull : (freeLaw J).map (fun p ↦ if ⟪p.2, q⟫ ≤ 0 then (1 : ℝ) else 0)
      (frontier (Ioi (1/2 : ℝ))) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable ht.aemeasurable_limit
      (measurableSet_singleton _)]
    rw [← measure_empty (μ := freeLaw J)]
    apply congrArg (freeLaw J)
    ext p
    simp only [mem_preimage, mem_singleton_iff, notMem_empty, iff_false]
    split <;> norm_num
  have hp := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' ht.tendsto hnull
  simp only [ProbabilityMeasure.coe_mk] at hp
  have he (p : Prop) [Decidable p] : (1 : ℝ) / 2 < (if p then (1 : ℝ) else 0) ↔ p := by
    by_cases h : p <;> norm_num [h]
  have eq : (fun p : FreeNoise ↦ if ⟪p.2, q⟫ ≤ 0 then (1 : ℝ) else 0) ⁻¹'
      Ioi (1/2 : ℝ) = {p | ⟪p.2, q⟫ ≤ 0} := Set.ext fun _ ↦ he _
  rw [Measure.map_apply_of_aemeasurable ht.aemeasurable_limit measurableSet_Ioi,
    eq, (line_sign_law hJ hq).2] at hp
  refine hp.congr' (Eventually.of_forall fun n ↦ ?_)
  rw [Measure.map_apply_of_aemeasurable (ht.forall_aemeasurable n) measurableSet_Ioi]
  exact congrArg P (Set.ext fun _ ↦ he _)

end Asymptotics.ThinEdge
