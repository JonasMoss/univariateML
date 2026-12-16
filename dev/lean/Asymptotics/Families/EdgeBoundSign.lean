module

public import Asymptotics.Families.EdgeBoundFit
public import Asymptotics.Families.EdgeInteriorResult
public import Asymptotics.Basic.InverseInformationLaw

set_option linter.style.header false

/-! # The probability of exact contact at the lower shape bound

The unrestricted normal step in shape has a strictly positive variance.
The sign is therefore almost surely strict and the nonpositive half
has mass one half. Convergence of the exact contact flag transfers this
probability to the original fitted shape.

## Deviations

The frequency theorem assumes convergence of the flag itself. Convergence
of the fitted shape alone would not suffice at the atom of the projected law.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set RealInnerProductSpace
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}

theorem bound_sign_law (hs : ScoreMoments ν f J) (s : IIDSample P ν) :
    (∀ᵐ p ∂freeLaw J, freeOpt J p.2 1 ≠ 0) ∧
    freeLaw J {p | freeOpt J p.2 1 ≤ 0} = 1 / 2 := by
  have ho := (hs.inverse_information_law s).comp
    (show HasLaw Prod.snd (multivariateGaussian 0 J) (freeLaw J) from
      ⟨measurable_snd.aemeasurable, by
        rw [freeLaw, Measure.map_snd_prod, measure_univ, one_smul]⟩)
  let variance := ⟪shapeAxis, freeOpt J shapeAxis⟫.toNNReal
  have hv : variance ≠ 0 :=
    (Real.toNNReal_pos.mpr (inverse_information_pos hs.posDef shapeAxis_ne_zero)).ne'
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  have hg : HasLaw (fun p : FreeNoise ↦ freeOpt J p.2 1)
      (gaussianReal 0 variance) (freeLaw J) := by
    have hg := (Face.gaussian_information_coordinate
      (Matrix.posDef_inv_iff.mpr hs.posDef).posSemidef shapeAxis).comp ho
    simpa only [Function.comp_def, variance, freeOpt, shapeAxis_inner] using hg
  constructor
  · have h0 : gaussianReal 0 variance {0} = 0 := measure_singleton _
    rw [← hg.map_eq, Measure.map_apply_of_aemeasurable hg.aemeasurable
      (measurableSet_singleton _)] at h0
    rw [ae_iff]
    simp only [ne_eq, not_not]
    exact h0
  · have he := Face.gaussian_half_nonpositive variance hv
    rw [← hg.map_eq, Measure.map_apply_of_aemeasurable hg.aemeasurable measurableSet_Iic] at he
    exact he

theorem bound_frequency {r : ℕ → Ω → JointParam}
    (hs : ScoreMoments ν f J) (s : IIDSample P ν)
    (ht : TendstoInDistribution (fun n ω ↦ if r n ω 1 = 0 then (1 : ℝ) else 0)
      atTop (fun p ↦ if freeOpt J p.2 1 ≤ 0 then (1 : ℝ) else 0) (fun _ ↦ P) (freeLaw J))
    (v : ℝ) :
    Tendsto (fun n ↦ P {ω | jointTrial v n (r n ω) 1 = v}) atTop (𝓝 (1 / 2)) := by
  have hnull : (freeLaw J).map (fun p ↦ if freeOpt J p.2 1 ≤ 0 then (1 : ℝ) else 0)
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
  have eq : (fun p : FreeNoise ↦ if freeOpt J p.2 1 ≤ 0 then (1 : ℝ) else 0) ⁻¹'
      Ioi (1/2 : ℝ) = {p | freeOpt J p.2 1 ≤ 0} := Set.ext fun _ ↦ he _
  rw [Measure.map_apply_of_aemeasurable ht.aemeasurable_limit measurableSet_Ioi,
    eq, (bound_sign_law hs s).2] at hp
  apply hp.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [Measure.map_apply_of_aemeasurable (ht.forall_aemeasurable n) measurableSet_Ioi]
  apply congrArg P
  ext ω
  have hn' : Real.sqrt n ≠ 0 := by positivity
  refine (he _).trans ?_
  simp [jointTrial_one, div_eq_zero_iff, hn']

end Asymptotics.ThinEdge
