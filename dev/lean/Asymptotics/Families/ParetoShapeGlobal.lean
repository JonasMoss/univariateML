module

public import Asymptotics.Families.ParetoJointGlobal
public import Asymptotics.Families.ParetoShapeBounds

set_option linter.style.header false

/-!
# Global joint Pareto fits with free upper shape

Among upper shapes on a compact slice, the smallest gives the heaviest
right tail. Factoring out the beta normalizer reduces domination to the
fixed-shape envelope. In the pure upper-shape direction the curvature is
the negative of the corresponding information entry. With the exterior
bound these are the inputs of the generic global theorems: attainment,
consistency, uniqueness with probability tending to one and regular
efficiency.

## Deviations

Only the threshold and upper shape are free. The exponent exceeds one for
consistency and two for the joint Gaussian law. Maximization is required
on events of probability tending to one.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.ParetoShapeGlobal

open EndpointCurvature ParetoClanMoving
open ParetoJointTransfer (region jointVector Inputs)

local notation "Z" => ℝ × ℝ

variable {p : GB2.Parameter}

private theorem beta_continuous (hp : p ∈ GB2.domain) :
    ContinuousOn (fun b : ℝ ↦ UnivariateML.Beta.logBeta (p 1, b)) (Ioi 0) :=
  GB2.continuousOn_logBeta.comp
    (ParetoJointTransfer.Free.params_continuous .shape p).continuousOn
    (fun _ hb ↦ ParetoJointTransfer.Free.params_mem .shape hp hb)

/-- Removing the beta normalizer leaves a decreasing function of upper shape. -/
theorem density_le_smaller_shape (p : GB2.Parameter)
    {a b c : ℝ} (hab : a ≤ b) (hc : c ≤ UnivariateML.Beta.logBeta (p 1, b)) (x t : ℝ) :
    D x (t, params p b) ≤ exp (UnivariateML.Beta.logBeta (p 1, a) - c) *
      D x (t, params p a) := by
  change density t (p 3) (p 0) (p 1) b x ≤ _ * density t (p 3) (p 0) (p 1) a x
  by_cases hx : t < x
  · rw [density, density, ite_eq_left hx, ite_eq_left hx, ← exp_add,
      GB2LogLaw.logDensity_eq, GB2LogLaw.logDensity_eq]
    have hl : 0 ≤ log (1 + exp (p 0 * (log (x - t) - log (p 3)))) :=
      Real.log_nonneg (le_add_of_nonneg_right (exp_pos _).le)
    apply Real.exp_le_exp.mpr
    linarith only [hc, mul_le_mul_of_nonneg_right hab hl]
  · simp [density, hx]

theorem compact_envelope (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (hne : K.Nonempty) :
    ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (z.1, params p z.2) ≤ G x := by
  obtain ⟨a, haK, hmin⟩ := hK.exists_isMinOn hne continuous_snd.continuousOn
  have hβ : ContinuousOn (fun z : ℝ × ℝ ↦ UnivariateML.Beta.logBeta (p 1, z.2)) K :=
    (beta_continuous hp).comp continuous_snd.continuousOn (fun _ hz ↦ hKD hz)
  obtain ⟨c, hc⟩ := hK.bddBelow_image hβ
  have hp' : params p a.2 ∈ GB2.domain := ⟨hp.1, hp.2.1, hKD haK, hp.2.2.2⟩
  obtain ⟨G, hm, hn, hi, hG⟩ :=
    ParetoThresholdGlobal.compact_envelope hp' ha (hK.image continuous_fst)
  let C := exp (UnivariateML.Beta.logBeta (p 1, a.2) - c)
  have hC : 0 ≤ C := (exp_pos _).le
  refine ⟨fun x ↦ C * G x, hm.const_mul _, fun x ↦ mul_nonneg hC (hn x), hi.const_mul _, ?_⟩
  intro x z hz
  exact (density_le_smaller_shape p (hmin hz) (hc ⟨z, hz, rfl⟩) x z.1).trans
    (mul_le_mul_of_nonneg_left (hG x z.1 ⟨z, hz, rfl⟩) hC)

private theorem shape_negative (hp : p ∈ GB2.domain)
    {w : Z} (hw : w ∈ Metric.sphere (0 : Z) 1) (hzero : w.1 = 0)
    (_hi : Integrable (fun x ↦ ParetoJointCurvature.curv .shape p x (0, p 2) w)
      (law 0 (p 3) (p 0) (p 1) (p 2))) :
    (∫ x, ParetoJointCurvature.curv .shape p x (0, p 2) w ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0 := by
  let := GB2.law_isProbabilityMeasure hp
  have hw2 : w.2 ≠ 0 := by
    intro he
    have : w = 0 := Prod.ext hzero he
    simp [this] at hw
  have h : ∀ y : ℝ, ParetoJointCurvature.curv .shape p (0 + exp y) (0, p 2) w =
      GB2.hessianMatrix y p 2 2 * w.2 ^ 2 := by
    intro y
    simp [ParetoJointCurvature.curv, ParetoJointTransfer.Free.pick, paretoH, normal, hzero,
      GB2.hessianMatrix, add_comm (p 2) (p 1)]
  rw [law_eq_map, integral_map (by fun_prop)
    (ParetoJointCurvature.curv_measurable .shape p _ w).aestronglyMeasurable]
  simp_rw [h]
  rw [integral_mul_const]
  change (∫ y, GB2.hessianMatrix y p 2 2 ∂GB2.law p) * w.2 ^ 2 < 0
  rw [ParetoClanJoint.nuisance_entry_mean hp]
  exact mul_neg_of_neg_of_pos (neg_neg_of_pos (GB2.scoreMoments hp).posDef.diag_pos)
    (sq_pos_of_ne_zero hw2)

/-- The exterior box, upper-shape envelope and pure-shape curvature. -/
theorem inputs : Inputs .shape where
  box hp ha := ⟨1 / 2, half_pos one_pos, exterior_box hp ha⟩
  envelope hp ha := compact_envelope hp ha
  curvature hp := shape_negative hp

/-- Threshold and upper shape in the full joint information matrix. -/
abbrev jointCoords : Fin 2 ↪ Fin 5 := ParetoJointTransfer.Free.jointCoords .shape

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem regular_limit (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p 2))
      ((ParetoClanJoint.information p).submatrix jointCoords jointCoords) :=
  inputs.regular_limit hp ha t s m hm

/-- One event of asymptotically full probability gives both existence and
uniqueness over the entire open shape half-plane. -/
theorem global_unique (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region ∧
      IsMaxOn (extendedTotal s (criterion p) n ω) region q}) atTop (𝓝 0) :=
  inputs.global_unique hp ha t s

end Asymptotics.ParetoShapeGlobal
end
