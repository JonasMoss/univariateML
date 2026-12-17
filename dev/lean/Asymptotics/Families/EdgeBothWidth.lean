module

public import Asymptotics.Families.EdgeBothFamilies
import Mathlib.Analysis.Calculus.DSlope

set_option linter.style.header false

/-! # Joint physical widths and oriented skew in the interior

A continuous divided difference of the exponential converts the log broad
width to its physical scale. The square root of the narrow-to-broad ratio
is the reciprocal skew on a right half and skew on a left half.

## Deviations

The data use unit broad scale at truth. A zero ratio includes hard contact.
This conversion assumes the both-moment interior limit.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

private noncomputable def physicalMap (p : BothReport × ℝ) :=
  let x := p.1.2.2 0
  (p.1, x * dslope exp 0 (x * p.2), sqrt (p.1.1.2.1 / exp (x * p.2)))

private theorem physicalMap_cont : Continuous physicalMap := by
  have h : Continuous (dslope exp 0) := by
    rw [continuous_iff_continuousAt]
    intro x
    rcases eq_or_ne x 0 with rfl | hx
    · exact continuousAt_dslope_same.mpr (differentiableAt_exp)
    · exact (continuousAt_dslope_of_ne hx).mpr continuous_exp.continuousAt
  unfold physicalMap
  dsimp only
  fun_prop (disch := intro; positivity)

private theorem physicalMap_apply {x : ℝ} {n : ℕ} (hx : n = 0 → x = 0)
    (p : BothReport) (he : p.2.2 0 = n * x) :
    physicalMap (p, (n : ℝ)⁻¹) =
      (p, (n : ℝ) * (exp x - 1), sqrt (p.1.2.1 / exp x)) := by
  have h₁ : (n : ℝ) * x * (n : ℝ)⁻¹ = x := by
    rcases eq_or_ne n 0 with h | h
    · simp [hx h]
    field_simp
  have h₂ := sub_smul_dslope exp 0 x
  rw [sub_zero, smul_eq_mul, exp_zero] at h₂
  simp only [physicalMap, he, h₁, mul_assoc, h₂]

theorem both_width_and_skew {s : IIDSample P ν}
    (ht : TendstoInDistribution (bothSample s L N φ v c D A r) atTop
      (bothResult (L v) c G a) (fun _ ↦ P) spacingLaw) :
    TendstoInDistribution (fun (n : ℕ) ω ↦
      let b := exp (jointTrial v n (r n ω) 0)
      (bothSample s L N φ v c D A r n ω, (n : ℝ) * (b - 1), sqrt (A n ω / b)))
      atTop (fun w ↦ let p := bothResult (L v) c G a w; (p, p.2.2 0, sqrt (edgeWidth (a w))))
      (fun _ ↦ P) spacingLaw := by
  have hsmall : TendstoInMeasure P (fun (n : ℕ) _ ↦ (n : ℝ)⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_natCast_atTop_atTop.inv_tendsto_atTop)
  have hh := ht.continuous_comp_prodMk_of_tendstoInMeasure_const physicalMap_cont hsmall
    (fun _ ↦ aemeasurable_const)
  refine hh.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun w ↦ ?_)
  · apply physicalMap_apply (x := jointTrial v n (r n ω) 0)
    · intro hn
      simp [jointTrial_zero, hn]
    · simp [bothSample, jointPoint]
  · simp [physicalMap, bothResult, edgeOnly, dslope_same, Real.deriv_exp]

end Asymptotics.ThinEdge
