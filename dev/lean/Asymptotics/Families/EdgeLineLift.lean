module

public import Asymptotics.Families.EdgeLineApprox

set_option linter.style.header false

/-! # Lifting bounded edge and shape trials to a moment chart

The log scale determined by the chart is uniformly within a shrinking
tolerance of the tangent equation in scaled coordinates. The same
bound applies in reverse to all feasible bounded trials.

## Deviations

The tolerance is shared by all fixed bounded windows. The sample size
at which a window is covered can depend on its radius. Shape feasibility
at the lower bound is imposed separately.
-/

public section

open Real Filter Topology
namespace Asymptotics.ThinEdge

variable {v c B : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

/-- Any local property eventually holds on every fixed mixed-rate window. -/
theorem line_window {P : (ℝ × ℝ) × JointParam → Prop} (hc : 0 < c) (B : ℝ)
    (hp : ∀ᶠ p in 𝓝 ((0, 0), (jointPoint v).truth), P p) :
    ∀ᶠ n : ℕ in atTop, ∀ D A : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B → ∀ w : JointParam,
      ‖w‖ ≤ B → P ((D / (n * c), A / n), jointTrial v n w) := by
  obtain ⟨δ, hd, hg⟩ := Metric.eventually_nhds_iff.mp hp
  have hD : Tendsto (fun n : ℕ ↦ B / (n * c)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_natCast_atTop_atTop.atTop_mul_const hc)
  have hA : Tendsto (fun n : ℕ ↦ B / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have hw : Tendsto (fun n : ℕ ↦ B / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [hD.eventually (gt_mem_nhds hd), hA.eventually (gt_mem_nhds hd),
    hw.eventually (gt_mem_nhds hd)] with n h₁ h₂ h₃ D A hd' ha hA' w hw'
  have he : dist ((D / (n * c), A / n), jointTrial v n w)
      ((0, 0), (jointPoint v).truth) < δ := by
    simp only [Prod.dist_eq, dist_zero_right, Real.norm_eq_abs, abs_div,
      abs_of_nonneg (show 0 ≤ (n : ℝ) * c by positivity),
      abs_of_nonneg (Nat.cast_nonneg n : (0:ℝ) ≤ n),
      abs_of_nonneg ha, max_lt_iff]
    rw [dist_eq_norm, jointTrial_norm]
    exact ⟨⟨(div_le_div_of_nonneg_right hd' (by positivity)).trans_lt h₁,
      (div_le_div_of_nonneg_right hA' (by positivity)).trans_lt h₂⟩,
      (div_le_div_of_nonneg_right hw' (by positivity)).trans_lt h₃⟩
  exact hg he

private theorem LineChart.local_graph (h : LineChart v S G) (hc : 0 < c) (B : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ D A : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B → ∀ w : JointParam,
      ‖w‖ ≤ B → (S (D / (n * c)) (A / n) (jointTrial v n w) ↔
        w 0 / sqrt n = G ((D / (n * c), A / n), v + w 1 / sqrt n)) := by
  filter_upwards [line_window hc B h.2.2] with n hg D A hD ha hA w hw
  simpa only [jointTrial_zero, jointTrial_one] using
    hg D A hD ha hA w hw (div_nonneg ha (Nat.cast_nonneg n))

private theorem LineChart.scaled_graph (h : LineChart v S G) (hc : 0 < c) (hB : 0 < B) :
    ∀ᶠ n : ℕ in atTop, ∀ D A u : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B → |u| ≤ B →
      |sqrt n * G ((D / (n * c), A / n), v + u / sqrt n) - u * lineTangent v G 0| ≤
        (sqrt (sqrt n))⁻¹ := by
  obtain ⟨K, hk, δ, hd, hq⟩ := h.approx
  let M := B / c + B
  have hm : 0 < M := by unfold M; positivity
  have hs := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun n : ℕ ↦ sqrt (sqrt n)) atTop atTop := tendsto_sqrt_atTop.comp hs
  have hM : Tendsto (fun n : ℕ ↦ M / sqrt n) atTop (𝓝 0) := tendsto_const_nhds.div_atTop hs
  filter_upwards [eventually_gt_atTop 0, hM.eventually (gt_mem_nhds hd),
    ht.eventually (eventually_ge_atTop (K * (M ^ 2 + M)))] with n hn hr hK D A u hD ha hA hu
  have hn' : 0 < (n : ℝ) := by positivity
  have hsn : 0 < sqrt n := by positivity
  have hW : M / n ≤ M / sqrt n := div_le_div_of_nonneg_left hm.le hsn
    (by nlinarith [sq_sqrt hn'.le, (Nat.one_le_cast.mpr hn : (1:ℝ) ≤ n)])
  have hD' : |D / (n * c)| ≤ M / n := by
    rw [abs_div, abs_of_pos (mul_pos hn' hc), mul_comm (n : ℝ) c, ← div_div]
    exact div_le_div_of_nonneg_right ((div_le_div_of_nonneg_right hD hc.le).trans
      (le_add_of_nonneg_right hB.le)) hn'.le
  have hBM : B ≤ M := le_add_of_nonneg_left (by positivity)
  have hA' : |A / n| ≤ M / n := by
    rw [abs_of_nonneg (by positivity : 0 ≤ A / n)]
    exact div_le_div_of_nonneg_right (hA.trans hBM) hn'.le
  have hu' : |u / sqrt n| ≤ M / sqrt n := by
    rw [abs_div, abs_of_pos hsn]
    exact div_le_div_of_nonneg_right (hu.trans hBM) hsn.le
  have h₁ := hq _ _ _ _ _ hD' hA' hW hu' hr
  have h₂ := mul_le_mul_of_nonneg_left h₁ hsn.le
  rw [← abs_of_pos hsn, ← abs_mul, abs_of_pos hsn, mul_sub, ← mul_assoc,
    mul_div_cancel₀ _ hsn.ne'] at h₂
  apply h₂.trans
  calc
    _ = K * (M ^ 2 + M) / sqrt n := by
      rw [div_pow, sq_sqrt hn'.le]
      field_simp
      exact sq_sqrt hn'.le
    _ ≤ sqrt (sqrt n) / sqrt n := div_le_div_of_nonneg_right hK hsn.le
    _ = _ := by
      have hp : 0 < sqrt (sqrt n) := by positivity
      field_simp
      rw [sq_sqrt hsn.le]

private theorem tangent_dist (v : ℝ) (G : LinePoint → ℝ) (w : JointParam) (u : ℝ)
    (hw : w 1 = u) :
    dist w (u • lineTangent v G) = |w 0 - u * lineTangent v G 0| := by
  rw [dist_eq_norm, EuclideanSpace.norm_eq, Fin.sum_univ_two]
  simp [Real.norm_eq_abs, hw, Real.sqrt_sq_eq_abs]

theorem LineChart.lifts (h : LineChart v S G) (hc : 0 < c) :
    ∃ e : ℕ → ℝ, Tendsto e atTop (𝓝 0) ∧ LineLifts v c S (lineTangent v G) e := by
  have ht : Tendsto (fun n : ℕ ↦ sqrt (sqrt n)) atTop atTop :=
    tendsto_sqrt_atTop.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have he := ht.inv_tendsto_atTop
  refine ⟨_, he, ?_⟩
  intro B hB
  let M := max B (1 + B * ‖lineTangent v G‖)
  have hm : B ≤ M := le_max_left _ _
  filter_upwards [eventually_gt_atTop 0, h.local_graph hc M, h.scaled_graph hc hB,
    he.eventually (gt_mem_nhds zero_lt_one)] with n hn hg hs h₁ D A hD ha hA u hu
  have hp : 0 < sqrt n := by positivity
  let a := sqrt n * G ((D / (n * c), A / n), v + u / sqrt n)
  have hd (w : JointParam) (hw : w 1 = u) (hw' : w 0 = a) :
      dist w (u • lineTangent v G) ≤ (sqrt (sqrt n))⁻¹ := by
    rw [tangent_dist _ _ _ _ hw, hw']
    exact hs D A u hD ha hA hu
  have heq := hg D A (hD.trans hm) ha (hA.trans hm)
  constructor
  · let w : JointParam := WithLp.toLp 2 ![a, u]
    have hw := hd w rfl rfl
    have hb : ‖w‖ ≤ M := by
      rw [← dist_zero_right]
      apply le_trans (dist_triangle w (u • lineTangent v G) 0)
      rw [dist_zero_right, norm_smul, Real.norm_eq_abs]
      exact (add_le_add (hw.trans h₁.le) (mul_le_mul_of_nonneg_right hu (norm_nonneg _))).trans
        (le_max_right ..)
    refine ⟨w, (heq w hb).mpr ?_, rfl, hw⟩
    exact mul_div_cancel_left₀ _ hp.ne'
  · intro w hw hf he'
    apply hd w he'
    have hr := (heq w (hw.trans hm)).mp hf
    rw [he', div_eq_iff hp.ne', mul_comm] at hr
    exact hr

end Asymptotics.ThinEdge
