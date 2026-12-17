module

public import Asymptotics.Families.NIGLevyModel
public import Asymptotics.Families.NIGLevyLoss
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Information projection in the common Lévy chart

The curvature bound uses the free-coordinate information. The score
normal to the active face is also the ambient noise component of the
loss gradient, because both restrictions preserve that axis.

## Deviations

These identities concern the quadratic likelihood approximation.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
namespace Asymptotics.NIGLevyExpansion.Geometry
open NIGContinuationIGLaw NIGNoiseDecision Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h : ℝ} {held : Bool} {d : ℕ}
  (g : Geometry held h d) (s : IIDSample P (law h 0))
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem score_eq (n : ℕ) (ω : Ω) :
    normalizedScore s g.S n ω =
      g.lift.adjoint (normalizedScore s (NIGLevyScore.score h) n ω) := by
  simp only [normalizedScore,g.scores,map_smul,map_sum]

theorem loss_eq (n : ℕ) (ω : Ω) (v : EuclideanSpace ℝ (Fin d)) :
    loss s n ω (g.lift v) = criterion (op g.J) (normalizedScore s g.S n ω) v := by
  rw [loss,criterion,criterion,g.score_eq,
    ← ContinuousLinearMap.adjoint_inner_left,← ContinuousLinearMap.adjoint_inner_left,g.info]

theorem projected_spec (n : ℕ) (ω : Ω) :
    (held = true → g.projected s n ω 1 = 0) ∧
    g.projected s n ω 2 = max 0 (g.signal s n ω) := by
  refine ⟨(g.range_iff _).mp ⟨_,rfl⟩,?_⟩
  rw [projected,g.noise]
  exact (solution g.mom.posDef g.i _).2.2.2.2.1

theorem growth (n : ℕ) (ω : Ω) (v : V) (hm : held = true → v 1 = 0) (hv : 0 ≤ v 2) :
    (matrixInformation g.mom.posDef).curvature / 2 * ‖v - g.projected s n ω‖^2 ≤
      loss s n ω v - loss s n ω (g.projected s n ω) := by
  obtain ⟨u,rfl⟩ := (g.range_iff _).mpr hm
  rw [g.noise] at hv
  rw [projected,g.loss_eq,g.loss_eq,← map_sub,
    g.iso.norm_map_of_map_zero (map_zero _)]
  have hc : Convex ℝ {x : EuclideanSpace ℝ (Fin d) | 0 ≤ x g.i} := by
    intro a ha b hb r t hr ht _
    exact add_nonneg (mul_nonneg hr ha) (mul_nonneg ht hb)
  have hp := solution g.mom.posDef g.i (normalizedScore s g.S n ω)
  exact Face.growth hc (matrixInformation g.mom.posDef) hp.1 hv hp.2.1

theorem normal (n : ℕ) (ω : Ω) :
    (op (NIGLevyScore.information h) (g.projected s n ω) -
      normalizedScore s (NIGLevyScore.score h) n ω) 2 =
      max 0 (-g.signal s n ω) / g.J⁻¹ g.i g.i := by
  have he (x : V) : x 2 = g.lift.adjoint x g.i := by
    have hi := ContinuousLinearMap.adjoint_inner_left g.lift (EuclideanSpace.single g.i 1) x
    rw [g.axis] at hi
    simpa [EuclideanSpace.inner_single_right] using hi.symm
  rw [he, map_sub,projected,g.info,← g.score_eq]
  let v : EuclideanSpace ℝ (Fin d) := EuclideanSpace.single g.i 1
  have hinv (u : EuclideanSpace ℝ (Fin d)) : op g.J (op g.J⁻¹ u) = u := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv g.J ((Matrix.isUnit_iff_isUnit_det _).mp g.mom.posDef.isUnit),map_one]
    rfl
  have hd : op g.J⁻¹ v g.i = g.J⁻¹ g.i g.i := by
    rw [Matrix.ofLp_toEuclideanCLM]
    change (g.J⁻¹ *ᵥ Pi.single g.i 1) g.i = _
    rw [Matrix.mulVec_single_one]
    rfl
  have hi (x : EuclideanSpace ℝ (Fin d)) : ⟪v,x⟫ = x g.i := by
    simp [v,EuclideanSpace.inner_single_left]
  change (op g.J (project v (op g.J⁻¹ v) _) - _) g.i = _
  rw [project,hi,hi,hd,map_add,map_smul,hinv,hinv,add_sub_cancel_left,
    PiLp.smul_apply,smul_eq_mul,show v g.i = 1 by simp [v],mul_one]
  rfl

variable [IsProbabilityMeasure P]

theorem projected_meas (n : ℕ) : AEMeasurable (g.projected s n) P :=
  (g.lift.continuous.comp (continuous_fit g.J g.i)).measurable.comp_aemeasurable
    ((g.mom.clt s).forall_aemeasurable n)

theorem tight : BoundedInProbability P (g.projected s) := by
  have ht := boundedInProbability_of_limit ((g.mom.clt s).continuous_comp
    (g.lift.continuous.comp (continuous_fit g.J g.i)))
  exact ht
end Asymptotics.NIGLevyExpansion.Geometry
