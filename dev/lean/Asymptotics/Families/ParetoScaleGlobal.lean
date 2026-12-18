module

public import Asymptotics.Families.ParetoJointGlobal
public import Asymptotics.Families.ParetoScaleBounds

set_option linter.style.header false

/-!
# Global joint Pareto fits with fixed shapes

The density at a smaller scale is dominated by a fixed multiple of the
density at a larger one, which gives the compact envelope. In the pure
scale direction the mean curvature is a centered score term minus a
strictly positive term. With the exterior bound these are the inputs of
the generic global theorems: attainment, consistency, uniqueness with
probability tending to one and regular efficiency.

## Deviations

Only the threshold and scale are free. The exponent exceeds one for
consistency and two for the joint Gaussian law. Maximization is required
on events of probability tending to one.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.ParetoScaleGlobal

open EndpointCurvature ParetoClanMoving
open ParetoJointTransfer (region jointVector Inputs)

local notation "Z" => ℝ × ℝ

variable {p : GB2.Parameter}

/-- A smaller scale costs at most the lower-exponent power of the
scale ratio. The denominator is monotone in the opposite direction. -/
theorem density_le_larger_scale (hp : p ∈ GB2.domain)
    {a b c : ℝ} (ha : 0 < a) (hab : a ≤ b) (hbc : b ≤ c) (x t : ℝ) :
    D x (t, params p b) ≤ exp (p 1 * p 0 * (log c - log a)) * D x (t, params p c) := by
  change density t b (p 0) (p 1) (p 2) x ≤ _ * density t c (p 0) (p 1) (p 2) x
  by_cases hx : t < x
  · rw [density, density, ite_eq_left hx, ite_eq_left hx, ← exp_add,
      GB2LogLaw.logDensity_eq, GB2LogLaw.logDensity_eq]
    have hlog := Real.log_le_log (ha.trans_le hab) hbc
    have hden := Real.log_le_log (by positivity : 0 < 1 + exp (p 0 * (log (x-t) - log c)))
      (add_le_add_right (Real.exp_le_exp.mpr
        (mul_le_mul_of_nonneg_left (sub_le_sub_left hlog _) hp.1.le)) 1)
    apply Real.exp_le_exp.mpr
    linarith [mul_le_mul_of_nonneg_left hden (add_pos hp.2.1 hp.2.2.1).le,
      mul_le_mul_of_nonneg_left (Real.log_le_log ha hab) (mul_pos hp.2.1 hp.1).le]
  · simp [density, hx]

theorem compact_envelope (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (hne : K.Nonempty) :
    ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (z.1, params p z.2) ≤ G x := by
  obtain ⟨a, haK, hmin⟩ := hK.exists_isMinOn hne continuous_snd.continuousOn
  obtain ⟨c, hcK, hmax⟩ := hK.exists_isMaxOn hne continuous_snd.continuousOn
  have hp' : params p c.2 ∈ GB2.domain := ⟨hp.1, hp.2.1, hp.2.2.1, hKD hcK⟩
  obtain ⟨G, hm, hn, hi, hG⟩ :=
    ParetoThresholdGlobal.compact_envelope hp' ha (hK.image continuous_fst)
  let C := exp (p 1 * p 0 * (log c.2 - log a.2))
  have hC : 0 ≤ C := (exp_pos _).le
  refine ⟨fun x ↦ C * G x, hm.const_mul _, fun x ↦ mul_nonneg hC (hn x), hi.const_mul _, ?_⟩
  intro x z hz
  exact (density_le_larger_scale hp (hKD haK) (hmin hz) (hmax hz) x z.1).trans
    (mul_le_mul_of_nonneg_left (hG x z.1 ⟨z, hz, rfl⟩) hC)

private theorem scale_negative (hp : p ∈ GB2.domain)
    {w : Z} (hw : w ∈ Metric.sphere (0 : Z) 1) (hzero : w.1 = 0)
    (hi : Integrable (fun x ↦ ParetoJointCurvature.curv .scale p x (0, p 3) w)
      (law 0 (p 3) (p 0) (p 1) (p 2))) :
    (∫ x, ParetoJointCurvature.curv .scale p x (0, p 3) w ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0 := by
  let := GB2.law_isProbabilityMeasure hp
  have hw2 : w.2 ≠ 0 := by
    intro he
    have : w = 0 := Prod.ext hzero he
    simp [this] at hw
  have hcm := ParetoJointCurvature.curv_measurable .scale p (0, p 3) w
  rw [law_eq_map, integrable_map_measure hcm.aestronglyMeasurable (by fun_prop)] at hi
  rw [law_eq_map, integral_map (by fun_prop) hcm.aestronglyMeasurable]
  let H (y : ℝ) := ParetoJointCurvature.curv .scale p (0 + exp y) (0, p 3) w
  let B (y : ℝ) := GB2.score y p 3 * (-(w.2 ^ 2) / p 3)
  have hm := GB2.scoreMoments hp
  have hsi : Integrable (fun y ↦ GB2.score y p 3) (GB2.law p) := by
    simpa [EuclideanSpace.inner_single_right] using
      (hm.square_integrable (EuclideanSpace.single 3 1)).integrable (by norm_num)
  have hs0 : (∫ y, GB2.score y p 3 ∂GB2.law p) = 0 := by
    simpa [EuclideanSpace.inner_single_right] using hm.centered (EuclideanSpace.single 3 1)
  have hB : Integrable B (GB2.law p) := hsi.mul_const _
  have hH : Integrable H (GB2.law p) := hi
  have hb (y : ℝ) : 0 < B y - H y := by
    let r := sigmoid (p 0 * (y - log (p 3)))
    have he : B y - H y =
        (p 1 + p 2) * r * (1 - r) * (p 0 * (w.2 / p 3)) ^ 2 := by
      simp [B, H, ParetoJointCurvature.curv, ParetoJointTransfer.Free.pick, paretoH, GB2.score,
        hzero, r]
      ring
    rw [he]
    exact mul_pos (mul_pos (mul_pos (add_pos hp.2.1 hp.2.2.1) (sigmoid_pos _))
      (sub_pos.mpr (sigmoid_lt_one _)))
      (sq_pos_of_ne_zero (mul_ne_zero hp.1.ne' (div_ne_zero hw2 hp.2.2.2.ne')))
  have hpos : 0 < ∫ y, B y - H y ∂GB2.law p := by
    rw [integral_pos_iff_support_of_nonneg (fun y ↦ (hb y).le) (hB.sub hH),
      show Function.support (fun y ↦ B y - H y) = univ from
        Set.eq_univ_of_forall (fun y ↦ (hb y).ne'), measure_univ]
    exact one_pos
  rw [integral_sub hB hH] at hpos
  apply (sub_pos.mp hpos).trans_eq
  simp only [B, integral_mul_const, hs0, zero_mul]

/-- The exterior box, scale envelope and pure-scale curvature. -/
theorem inputs : Inputs .scale where
  box := fun {p} hp ha ↦ ⟨tailPower p / (2 * (tailPower p + 1)),
    by have := tail_pos hp; positivity, exterior_box hp ha⟩
  envelope hp ha := compact_envelope hp ha
  curvature hp := scale_negative hp

/-- Threshold and scale in the full joint information matrix. -/
abbrev jointCoords : Fin 2 ↪ Fin 5 := ParetoJointTransfer.Free.jointCoords .scale

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem regular_limit (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p 3))
      ((ParetoClanJoint.information p).submatrix jointCoords jointCoords) :=
  inputs.regular_limit hp ha t s m hm

/-- One event of asymptotically full probability gives both existence and
uniqueness over the entire open scale half-plane. -/
theorem global_unique (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region ∧
      IsMaxOn (extendedTotal s (criterion p) n ω) region q}) atTop (𝓝 0) :=
  inputs.global_unique hp ha t s

end Asymptotics.ParetoScaleGlobal
end
