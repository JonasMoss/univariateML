module

public import Asymptotics.Families.HalfTMinFiniteProjection
public import Asymptotics.Face.ExactSelection
public import Asymptotics.Basic.PathwiseTransfer
import all Asymptotics.Threshold.JumpReduction
import Mathlib.Analysis.Calculus.DSlope

set_option linter.style.header false

/-!
# The joint finite half-t limit and exact Cauchy selection

The sample minimum has its exponential limit independently of the
two scores evaluated there. A joint score approximation therefore
transfers the projected nuisance pair at once. The efficient score
has positive variance with either scale mask, so the exact upper
boundary sign can be recovered off an arbitrarily small strip.

## Deviations

This module takes the approximation at a selected fit as input.
Likelihood localization and the KKT expansion have separate proofs.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.HalfTMin
open Threshold

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {μ σ ν : ℝ} {hold : Bool}

/-- Approximation at the fitted minimum and exact boundary sign away from zero. -/
def finiteApprox (hold : Bool) (s : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω V) : Prop :=
  ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ P {ω | ¬ ((m.estimate n ω) 0 = sampleMin s n ω ∧
    dist (sqrt n * ((m.estimate n ω) 1 - log σ), sqrt n * ((m.estimate n ω) 2 - ν⁻¹))
      (projected hold (decide (ν = 1)) (finiteInfo μ σ ν) (finiteSampleScore s n ω)) ≤ ε ∧
    (ν = 1 → ε < |efficient hold (finiteInfo μ σ ν) (finiteSampleScore s n ω)| →
      ((m.estimate n ω) 2 = 1 ↔ 0 ≤ efficient hold (finiteInfo μ σ ν) (finiteSampleScore s n ω))))})
    atTop (𝓝 0)

noncomputable def finiteScaled (μ σ ν : ℝ) (n : ℕ) (p : V) : ℝ × ℝ × ℝ :=
  (n * (p 0 - μ), sqrt n * (p 1 - log σ), sqrt n * (p 2 - ν⁻¹))

noncomputable def finiteTarget (hold : Bool) (μ σ ν : ℝ) (p : ℝ × E) : ℝ × ℝ × ℝ :=
  (p.1, projected hold (decide (ν = 1)) (finiteInfo μ σ ν) p.2)

theorem finite_rate_pos (hσ : 0 < σ) (hν : 1 ≤ ν) (μ : ℝ) :
    0 < htDensity μ σ ν μ := by
  have : 0 < ν := by linarith
  unfold htDensity
  positivity

/-- Joint law of the endpoint, log scale and reciprocal shape. -/
theorem finite_projected_limit (hσ : 0 < σ) (hν : 1 ≤ ν) {hold : Bool}
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω V)
    (hm : finiteApprox hold s m) :
    let := isProbabilityMeasure_expMeasure (finite_rate_pos hσ hν μ)
    TendstoInDistribution (fun n ω ↦ finiteScaled μ σ ν n (m.estimate n ω)) atTop
      (finiteTarget hold μ σ ν) (fun _ ↦ P)
      ((expMeasure (htDensity μ σ ν μ)).prod (multivariateGaussian 0 (finiteInfo μ σ ν))) := by
  let := isProbabilityMeasure_expMeasure (finite_rate_pos hσ hν μ)
  have hc : Continuous (finiteTarget hold μ σ ν) :=
    continuous_fst.prodMk ((continuous_projected _ _ _).comp continuous_snd)
  apply limit_of_sub_tendstoInMeasure ((finite_nuisance_joint hσ hν s).continuous_comp hc)
  · intro n
    have h : Continuous (finiteScaled μ σ ν n) := by unfold finiteScaled; fun_prop
    exact h.measurable.comp_aemeasurable
      (m.measurable_estimate n).aemeasurable
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hm _ (half_pos hε))
    (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hbad hgood
  obtain ⟨he,h,_⟩ := hgood
  rw [dist_eq_norm] at h
  simp only [mem_ofPred_eq, finiteScaled, finiteTarget, Function.comp_apply, sub_zero, he,
    Prod.norm_def, Prod.fst_sub, Prod.snd_sub, sub_self, norm_zero] at hbad h
  exact (not_lt.mpr hbad) (max_lt hε (h.trans_lt (half_lt_self hε)))

/-- Using the negative efficient score makes the active decision a lower half-line. -/
theorem negative_efficient_limit (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (hold : Bool) :
    ∃ v : ℝ≥0, v ≠ 0 ∧ TendstoInDistribution
      (fun n ω ↦ -efficient hold (finiteInfo μ σ ν) (finiteSampleScore s n ω))
      atTop id (fun _ ↦ P) (gaussianReal 0 v) := by
  let I := finiteInfo μ σ ν
  let w : E := WithLp.toLp 2 ![slope hold I, -1]
  have hw : w ≠ 0 := by
    intro h
    have he := congrArg (fun p : E ↦ p 1) h
    norm_num [w] at he
  refine ⟨⟪w, op I w⟫.toNNReal, ?_, ?_⟩
  · apply ne_of_gt
    apply Real.toNNReal_pos.mpr
    rw [Matrix.inner_toEuclideanCLM]
    exact (finite_info_pos hσ (by linarith : 0 < ν) μ).dotProduct_mulVec_pos
      (show WithLp.ofLp w ≠ 0 from fun h ↦ hw (WithLp.ofLp_injective 2 h))
  · refine (finite_projection_limit hσ hν s w).congr
      (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp [w, I, efficient, PiLp.inner_apply, Fin.sum_univ_two]
    ring

theorem finite_decision (hσ : 0 < σ) (hν : ν = 1) {hold : Bool}
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω V)
    (hm : finiteApprox hold s m) :
    Tendsto (fun n ↦ P {ω | ¬ ((m.estimate n ω) 2 = 1 ↔
      0 ≤ efficient hold (finiteInfo μ σ ν) (finiteSampleScore s n ω))}) atTop (𝓝 0) := by
  obtain ⟨v,hv,ht⟩ := negative_efficient_limit hσ hν.ge s hold
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  have hh := Face.ExactSelection.sign_bridge (B := fun n ↦ {ω | (m.estimate n ω) 2 = 1})
    ht (measure_singleton _)
  simp only [mem_ofPred_eq, abs_neg, neg_nonpos] at hh
  apply hh
  intro ε hε
  refine ⟨fun n ↦ {ω | ε < |efficient hold (finiteInfo μ σ ν) (finiteSampleScore s n ω)| →
    ((m.estimate n ω) 2 = 1 ↔ 0 ≤ efficient hold (finiteInfo μ σ ν) (finiteSampleScore s n ω))},
    ?_, fun _ _ h ↦ h⟩
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hm ε hε)
    (fun _ ↦ bot_le) (fun _ ↦ measure_mono fun _ h k ↦ h (k.2.2 hν))

theorem finite_floor_probability (hσ : 0 < σ) (hν : ν = 1) {hold : Bool}
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω V)
    (hm : finiteApprox hold s m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 1}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨v,hv,ht⟩ := negative_efficient_limit hσ hν.ge s hold
  apply Face.ExactSelection.gaussian_probability (B := fun n ↦ {ω | (m.estimate n ω) 2 = 1})
    hv ht
  simpa only [mem_ofPred_eq, neg_nonpos] using finite_decision hσ hν s m hm

#print axioms finite_projected_limit
#print axioms finite_decision
#print axioms finite_floor_probability

end Asymptotics.HalfTMin
