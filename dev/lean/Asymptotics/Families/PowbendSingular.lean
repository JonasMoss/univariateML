module

public import Asymptotics.Families.PowbendThreshold

set_option linter.style.header false

/-!
# Joint power-bend limit at zero cutoff with infinite rank variance

The fitted cutoff is negligible at root n, as is its contribution to the
scaled exponent score. The exponent therefore has the same first-order
Gaussian law as in a zeta fit with cutoff fixed at zero.

## Deviations

Both coordinates are free. The true cutoff is zero and the exponent lies
in (1, 3]. The root-n law is degenerate in the cutoff coordinate. No
nondegenerate cutoff law or limiting contact probability is asserted.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

namespace Control

variable (c : Control s)

private theorem absorb {η R : ℝ} (hη : 0 < η) (hR : 0 ≤ R) :
    ∃ γ : ℝ, 0 < γ ∧ γ < η ∧ ∀ z u : ℝ, |z| ≤ R →
      |z + I s * u| ≤ γ * (c.K + |u|) → |u - (-z / I s)| < η := by
  have hi := I_pos c.shape
  have hk := c.K_nonneg
  let B := 2 * (R + c.K) / I s
  have hB : 0 ≤ B := by unfold B; positivity
  let a := η * I s / (c.K + B + 1)
  have ha : 0 < a := by unfold a; positivity
  obtain ⟨γ, hγ, hlt⟩ := exists_between (show 0 < min (min 1 (I s / 2)) (min η a)
    from by positivity)
  obtain ⟨⟨hγ1, hγ2⟩, hγη, hγa⟩ := (lt_min_iff.mp hlt).imp lt_min_iff.mp lt_min_iff.mp
  refine ⟨γ, hγ, hγη, ?_⟩
  intro z u hz hu
  have hu' : |u| ≤ B := by
    have h := abs_sub (z + I s * u) z
    rw [add_sub_cancel_left, abs_mul, abs_of_pos hi] at h
    unfold B
    rw [le_div_iff₀ hi]
    linarith only [h, hz, hu, mul_le_mul_of_nonneg_right hγ1.le hk,
      mul_le_mul_of_nonneg_right hγ2.le (abs_nonneg u)]
  rw [show u - (-z / I s) = (z + I s * u) / I s by field_simp; ring,
    abs_div, abs_of_pos hi, div_lt_iff₀ hi]
  exact hu.trans_lt ((mul_le_mul_of_nonneg_left
    (show c.K + |u| ≤ c.K + B + 1 by linarith) hγ.le).trans_lt
    ((lt_div_iff₀ (by positivity : 0 < c.K + B + 1)).mp hγa))

/-- The exponent score at a maximizer gives a local linear equation.
Its error has two terms, one from cutoff drift and one from the
derivative of the zero-cutoff mean. -/
theorem scaled_error {z γ : ℝ} (hq : c.a ≤ q) (ht : 0 ≤ t) (ht' : t ≤ 1)
    (hz : z = sqrt (n : ℝ) * (M q t - M s 0))
    (he : sqrt (n : ℝ) * t ^ c.β ≤ γ)
    (hl : |M q 0 - M s 0 + I s * (q - s)| ≤ γ * |q - s|) :
    |z + I s * (sqrt (n : ℝ) * (q - s))| ≤ γ * (c.K + |sqrt (n : ℝ) * (q - s)|) := by
  rw [hz, show sqrt (n : ℝ) * (M q t - M s 0) + I s * (sqrt (n : ℝ) * (q - s)) =
    sqrt (n : ℝ) * ((M q t - M q 0) + (M q 0 - M s 0 + I s * (q - s))) by ring,
    abs_mul, abs_mul (sqrt _), abs_of_nonneg (sqrt_nonneg _)]
  have h := (abs_add_le (M q t - M q 0) (M q 0 - M s 0 + I s * (q - s))).trans
    (add_le_add (c.bound hq ht ht') hl)
  linarith only [mul_le_mul_of_nonneg_left h (sqrt_nonneg (n : ℝ)),
    mul_le_mul_of_nonneg_left he c.K_nonneg]

end Control

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P (law (s, 0))) (m : EstimatorSequence Ω Param)

omit [IsProbabilityMeasure P] in
theorem score_at_max {ω : Ω} (hn : 0 < n) (hq : 1 < q) (ht : 0 ≤ t)
    (hm : IsMaxOn (logLik (data sample n ω)) domain (q, t)) :
    score sample n ω = sqrt (n : ℝ) * (M q t - M s 0) := by
  apply mul_left_cancel₀ (by positivity : sqrt (n : ℝ) ≠ 0)
  rw [score_eq sample hn, ← score_zero hq ht _ hm, ← mul_assoc, ← sq, sq_sqrt (Nat.cast_nonneg n)]
  ring

def proxy (s z : ℝ) : Param := (-z / I s, 0)

theorem continuous_proxy (s : ℝ) : Continuous (proxy s) := by unfold proxy; fun_prop

theorem approximation (c : Control s) (hm : MaximizesInProbability sample logMass domain m) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate (s, 0) n ω - proxy s (score sample n ω))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro η hη
  apply localized sample m c hm
  intro R hR
  obtain ⟨γ, hγ, hγη, hbound⟩ := c.absorb hη hR
  obtain ⟨δ, hδ, hd⟩ := Metric.eventually_nhds_iff.mp
    ((eventually_gt_nhds c.upper).and (linearize c.shape hγ))
  refine ⟨δ, hδ, γ, hγ, ?_⟩
  intro n hn ω hq hw hw' hmax hz he
  obtain ⟨ha, hl⟩ := hd (show dist (m.estimate n ω).1 s < δ by rwa [Real.dist_eq])
  have hscore := score_at_max sample hn (c.base.trans ha) hw hmax
  have hshape := hbound _ _ hz (c.scaled_error ha.le hw hw' hscore he hl)
  have hcut := (scaled_le c hw hw' he).trans_lt hγη
  change ¬ η ≤ ‖rootNError m.estimate (s, 0) n ω - proxy s (score sample n ω) - 0‖
  apply not_le.mpr
  rw [sub_zero, Prod.norm_def, max_lt_iff]
  constructor
  · exact hshape
  · change ‖sqrt (n : ℝ) * ((m.estimate n ω).2 - 0) - 0‖ < η
    rw [sub_zero, sub_zero, Real.norm_of_nonneg (mul_nonneg (sqrt_nonneg _) hw)]
    exact hcut

/-- Joint root-n law in the public coordinates. The exponent has variance
1 / I(s), where I(s) is the positive variance of log rank. -/
theorem joint_limit (hs : 1 < s) (hu : s ≤ 3)
    (hm : MaximizesInProbability sample logMass domain m) :
    TendstoInDistribution (rootNError m.estimate (s, 0)) atTop (proxy s)
      (fun _ ↦ P) (gaussianReal 0 (I s).toNNReal) := by
  obtain ⟨c⟩ := has_control hs hu
  apply limit_of_sub_tendstoInMeasure
    ((log_clt sample hs).continuous_comp (continuous_proxy s)) _ (approximation sample m c hm)
  intro n
  have h : Measurable (fun _ : Ω ↦ sqrt (n : ℝ)) := measurable_const
  exact (h.smul ((m.measurable_estimate n).sub measurable_const)).aemeasurable

/-- There is a measurable sequence to which the joint limit applies,
including when the observations are only almost everywhere measurable. -/
theorem exists_joint (hs : 1 < s) (hu : s ≤ 3) :
    ∃ m : EstimatorSequence Ω Param, MaximizesInProbability sample logMass domain m ∧
      Consistent P m.estimate (s, 0) ∧
      TendstoInDistribution (rootNError m.estimate (s, 0)) atTop (proxy s)
        (fun _ ↦ P) (gaussianReal 0 (I s).toNNReal) := by
  obtain ⟨u, _, _, hm, hc⟩ := exists_estimator sample (Boundary.valid hs le_rfl)
    isClosed_univ convex_univ (mem_univ _)
  rw [inter_univ] at hm
  exact ⟨u, hm, hc, joint_limit sample u hs hu hm⟩

end
end Asymptotics.Powbend.Singular

end
