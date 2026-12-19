module

public import Asymptotics.Families.SkewTSymTaylorEnvelope
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Uniform Taylor estimate in reciprocal degrees of freedom

The marginal slope is identified by the right derivative of the actual
log likelihood on the skew-normal face. The expansion is uniform over
nearby finite skew-normal base points, including varying slant.

## Deviations

Location and scale are localized around zero and one. Only feasible
nonnegative reciprocal degrees of freedom are used.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section
open Twopiece3NormalDirect Supp3STDirectLip SkewStudentNormalCDF
open SkewTFace StudentConditionalTail Face.Lines
local notation "p₀" => Singular.SkewNormal.truth

private theorem axis_line (q : N) (t : ℝ) : truth q + t • axis = shapeLine q t := by
  ext i
  fin_cases i <;> simp [truth, axis, shapeLine]

theorem reciprocal_taylor :
    ∃ C ≥ (0 : ℝ), ∃ k : ℕ, ∃ δ > 0, ∀ q ∈ Metric.closedBall p₀ δ,
      ∀ t ∈ Icc (0 : ℝ) δ, ∀ x : ℝ,
      |ell x (truth q + t • axis) - ell x (truth q) -
        t * shapeScore (q 2) (SkewNormalInterior.z x q)| ≤ C * (1 + x ^ 2) ^ k * t ^ 2 := by
  have hp : p₀ ∈ Singular.SkewNormal.directDomain := Singular.SkewNormal.direct_truth_mem
  obtain ⟨ρ, hρ, C, hc, k, H⟩ := axis_taylor hp
  let F (r : N × ℝ) := truth r.1 + r.2 • axis
  have hf : Continuous F := by unfold F truth; fun_prop
  have hz : F (p₀, 0) = truth p₀ := by simp [F]
  have hm : ∀ᶠ r in 𝓝 (p₀, (0 : ℝ)),
      F r ∈ Metric.closedBall (truth p₀) (localRadius p₀) := by
    apply hf.continuousAt.tendsto
    rw [hz]
    exact Metric.closedBall_mem_nhds _ (radius_pos hp)
  obtain ⟨ε, he, hh⟩ := Metric.mem_nhds_iff.mp hm
  let δ := min (ε / 2) ρ
  have hδ : 0 < δ := lt_min (_root_.half_pos he) hρ
  refine ⟨C, hc, k, δ, hδ, fun q hq t ht x ↦ ?_⟩
  have hr (u : ℝ) (hu : u ∈ Icc (0 : ℝ) δ) :
      truth q + u • axis ∈ lineBox p₀ ∧ (truth q + u • axis) 3 ≤ ρ := by
    have hb : (q, u) ∈ Metric.ball (p₀, (0 : ℝ)) ε := by
      rw [Metric.mem_ball, Prod.dist_eq, Real.dist_eq, sub_zero, abs_of_nonneg hu.1]
      exact (max_le (Metric.mem_closedBall.mp hq) hu.2).trans_lt
        ((min_le_left _ _).trans_lt (by linarith))
    have h := hh hb
    have heq : (truth q + u • axis) 3 = u := by rw [axis_line]; rfl
    exact ⟨⟨local_feasible hp h (hu.1.trans heq.ge), h⟩,
      heq.le.trans (hu.2.trans (min_le_right _ _))⟩
  have h₀ : truth q ∈ lineBox p₀ ∧ (truth q) 3 ≤ ρ := by
    simpa using hr 0 ⟨le_rfl, hδ.le⟩
  have hd : q ∈ Singular.SkewNormal.directDomain := h₀.1.1.1
  apply H _ h₀.1 h₀.2 δ hδ hr x _ _ t ht
  simp_rw [axis_line]
  exact direct_shape_derivative hd x

end
end Asymptotics.SkewTSym
end
