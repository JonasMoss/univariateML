module

public import Asymptotics.Threshold.UniformScore
public import Asymptotics.Families.TukeyUniformShapeScore
public import Asymptotics.Families.TukeyPrincipalAlias
public import Asymptotics.Face.Halfspace
import all Asymptotics.Families.TukeyUniformShapeScore
import all Asymptotics.Families.TukeyHeldLocationJump
import all UnivariateML.Family.AE1TukeyLambda
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false

/-!
# Uniform Tukey aliases and the independent shape score

## Deviations

The shape coordinate increases in the direction of decreasing lambda.
Information is specified by its positive score integral.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def score (u : ℝ) := -shapeScore u

def information := ∫ u in (0:ℝ)..1, (shapeScore u)^2

theorem info_pos : 0 < information := score_information_pos

theorem score_measurable : Measurable score := by
  unfold score shapeScore
  fun_prop

theorem moments :
    MemLp score 2 (uniformLaw 0 1) ∧ (∫ u, score u ∂uniformLaw 0 1) = 0 ∧
      Var[score; uniformLaw 0 1] = information := by
  have hu : uniformLaw 0 1 = volume.restrict (Ioc (0 : ℝ) 1) := by
    simp [uniformLaw, restrict_Ioo_eq_restrict_Ioc]
  have hm : (∫ u, score u ∂uniformLaw 0 1) = 0 := by
    rw [hu]
    unfold score
    rw [integral_neg, ← intervalIntegral.integral_of_le zero_le_one, score_centered, neg_zero]
  refine ⟨?_, hm, ?_⟩
  · apply (memLp_two_iff_integrable_sq score_measurable.aestronglyMeasurable).mpr
    rw [hu, ← IntegrableOn, ← intervalIntegrable_iff_integrableOn_Ioc_of_le zero_le_one]
    simpa only [score, neg_sq] using score_square_integrable
  · rw [variance_eq_integral score_measurable.aemeasurable, hm, hu, information,
      intervalIntegral.integral_of_le zero_le_one]
    simp only [sub_zero, score, neg_sq]

def normal := gaussianReal 0 information.toNNReal
instance : IsProbabilityMeasure normal := by unfold normal; infer_instance
instance : NullSingletonClass normal :=
  nullSingletonClass_gaussianReal (Real.toNNReal_pos.mpr info_pos).ne'

theorem clt (s : IIDSample P (uniformLaw 0 1)) :
    TendstoInDistribution (normalizedScore s score) atTop id (fun _ ↦ P) normal := by
  let X : ℕ → Ω → ℝ := fun i ω ↦ score (s.obs i ω)
  have hm : (∫ ω, X 0 ω ∂P) = 0 :=
    ((s.law 0).integral_comp moments.1.aestronglyMeasurable).trans moments.2.1
  have hv : Var[X 0; P] = information := by
    change Var[score ∘ s.obs 0; P] = _
    rw [← variance_map score_measurable.aemeasurable (s.law 0).aemeasurable,
      (s.law 0).map_eq, moments.2.2]
  have hG : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[X 0; P].toNNReal) normal :=
    ⟨measurable_id.aemeasurable, by simp [hv, normal]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp moments.1)
    (s.independent.comp (fun _ ↦ score) (fun _ ↦ score_measurable))
    (fun i ↦ (s.identDistrib i 0).comp score_measurable)
  change TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ *
    (∑ k ∈ Finset.range n, X k ω - (n:ℝ) * (∫ ω, X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hm] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore, X, smul_eq_mul]

theorem score_half (s : IIDSample P (uniformLaw 0 1)) :
    Tendsto (fun n ↦ P {ω | normalizedScore s score n ω ≤ 0}) atTop (𝓝 (1 / 2)) :=
  Face.gaussian_sign_probability (Real.toNNReal_pos.mpr info_pos).ne' (clt s)

abbrev Input := (ℝ × ℝ) × ℝ

def source : Measure Input := ((expMeasure 1).prod (expMeasure 1)).prod normal
instance : IsProbabilityMeasure source := by
  let := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 from one_pos)
  unfold source
  infer_instance

/-- The data are uniform quantile levels on (0,1). The gaps are in units of the true halfwidth. -/
def input (s : IIDSample P (uniformLaw 0 1)) (n : ℕ) (ω : Ω) : Input :=
  ((2 * ((n:ℝ) * sampleMin s n ω), 2 * ((n:ℝ) * (1 - sampleMax s n ω))),
    normalizedScore s score n ω)

def scaleGaps (z : Input) : Input := ((2 * z.1.1, 2 * z.1.2), z.2)

theorem joint (s : IIDSample P (uniformLaw 0 1)) :
    TendstoInDistribution (input s) atTop scaleGaps (fun _ ↦ P) source := by
  have h : TendstoInDistribution (fun (n : ℕ) ω ↦
      (((n:ℝ) * sampleMin s n ω, (n:ℝ) * (1 - sampleMax s n ω)), normalizedScore s score n ω))
      atTop id (fun _ ↦ P) source := by
    simpa only [source, sub_zero, div_one] using
      (uniform_joint_score zero_lt_one s score_measurable moments.1 (clt s))
  exact h.continuous_comp (g := scaleGaps) (by unfold scaleGaps; fun_prop)

variable {μ σ l : ℝ}

theorem unit_law (hs : 0 < σ) (hl : l = 1 ∨ l = 2) (μ : ℝ) :
    (boundedQuantileLaw μ σ l).map (fun x ↦ (1 + (x - μ)/(σ/l))/2) = uniformLaw 0 1 := by
  have hL : 0 < l := by rcases hl with rfl | rfl <;> norm_num
  unfold boundedQuantileLaw
  rw [Measure.map_map (by fun_prop)
    (((UnivariateML.LocScaleTukeyLambda.quantile_continuous hL).const_mul σ).const_add μ
      |>.measurable)]
  convert Measure.map_id (μ := uniformLaw 0 1) using 2
  funext u
  rw [Function.comp_apply, UnivariateML.AE1TukeyLambda.uniform_quantile u hl]
  simp only [id_eq]
  field_simp
  ring

/-- Map observations generated at either uniform representation to unit quantile levels.
The principal scale is σ/l, also when the generating shape equals two. -/
def unitSample (hs : 0 < σ) (hl : l = 1 ∨ l = 2)
    (s : IIDSample P (boundedQuantileLaw μ σ l)) : IIDSample P (uniformLaw 0 1) := by
  let g (x : ℝ) := (1 + (x - μ)/(σ/l))/2
  have hg : Measurable g := by unfold g; fun_prop
  have he : (boundedQuantileLaw μ σ l).map g = uniformLaw 0 1 := unit_law hs hl μ
  exact { obs := fun i ω ↦ g (s.obs i ω)
          independent := s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)
          law := fun i ↦ by
            rw [← he]
            exact (show HasLaw g ((boundedQuantileLaw μ σ l).map g) (boundedQuantileLaw μ σ l)
              from ⟨hg.aemeasurable, rfl⟩).comp (s.law i) }

end Asymptotics.TukeyLambdaRegular.Alias
end
end
