module

public import Asymptotics.Families.GB2CubicLikelihood
import all Asymptotics.Families.GB2CubicContrast
import Asymptotics.Families.CuspOrthogonality
import Asymptotics.Families.RateupJointContrast

set_option linter.style.header false

/-! # Independence from regular scores at the double Pareto join

The scaled log ratio tends to zero away from the join, while its
second moment stays bounded. Weak orthogonality against fixed square
integrable functions gives a product limit for the likelihood path
and any one centered score.

## Deviations

The process holds the join and rates fixed. The score may be any fixed
scalar projection. The result does not control movement of the join
inside the smoothing layer.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoMoment LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope
open LeftGB2DoubleParetoExperiment

variable {A B T : ℝ}

private theorem scaled_step :
    Tendsto (fun n : ℕ ↦ sqrt (n : ℝ) * step n ^ 2) atTop (𝓝 0) := by
  have h := (tendsto_nhdsWithin_iff.mp step_limit).1.sqrt
  rw [sqrt_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  have he : (sqrt (n : ℝ) * step n ^ 2) ^ 2 = step n := by
    rw [mul_pow, sq_sqrt (Nat.cast_nonneg _)]
    calc
      _ = ((n : ℝ) * step n ^ 3) * step n := by ring
      _ = step n := by rw [step_cube hn, one_mul]
  exact (congrArg sqrt he).symm.trans (sqrt_sq (by positivity))

private theorem layer_away {w x : ℝ} (hw : 0 ≤ w) (hx : x ≠ 0) :
    layer w x ≤ w ^ 2 / |x| := by
  rcases hw.eq_or_lt with rfl|hw
  · simp
  have hp := abs_pos.mpr hx
  have hu : |x| / w ≤ exp (|x| / w) := by linarith [add_one_le_exp (|x| / w)]
  unfold layer
  refine (mul_le_mul_of_nonneg_left (kernel_bound _) hw.le).trans ?_
  rw [abs_div, abs_of_pos hw, exp_neg]
  calc
    _ ≤ w * (|x| / w)⁻¹ :=
      mul_le_mul_of_nonneg_left (by
        simpa only [one_div] using one_div_le_one_div_of_le (by positivity) hu) hw.le
    _ = _ := by field_simp

theorem off_join (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : Window)
    {x : ℝ} (hx : x ≠ 0) :
    Tendsto (fun n : ℕ ↦ sqrt (n : ℝ) * D A B T n s x) atTop (𝓝 0) := by
  have ho := (second_order (f := offset A B) (by simp [offset, correction_zero])
    (correction_scaled hA hB) (width_bounds hT s).1).comp step_limit
  have h1 : Tendsto (fun n : ℕ ↦ sqrt (n : ℝ) * offset A B (step n * width T s))
      atTop (𝓝 0) := by
    have h := scaled_step.mul ho
    rw [zero_mul] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    have hp := step_pos hn
    simp only [Function.comp_apply]
    field_simp
  have h2 : Tendsto (fun n : ℕ ↦ sqrt (n : ℝ) * bump A B (step n * width T s) x)
      atTop (𝓝 0) := by
    have h := scaled_step.mul_const ((A+B) * width T s ^ 2 / |x|)
    rw [zero_mul] at h
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
      (fun n ↦ mul_nonneg (sqrt_nonneg _) (bump_bound hA hB (scaled_width hT n s) x).1) ?_
    intro n
    simp only [bump_eq]
    refine (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left
      (layer_away (scaled_width hT n s) hx) (add_pos hA hB).le) (sqrt_nonneg _)).trans ?_
    exact le_of_eq (by ring)
  simpa only [D, ratio, mul_sub, sub_zero] using h1.sub h2

theorem score_cross (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : Window)
    {S : ℝ → ℝ} (hS : MemLp S 2 (law A B)) :
    Tendsto (fun n : ℕ ↦ ∫ x, |sqrt (n : ℝ) * D A B T n s x * S x| ∂law A B)
      atTop (𝓝 0) := by
  let Z (n : ℕ) (x : ℝ) := sqrt (n : ℝ) * D A B T n s x
  have hz (n) : MemLp (Z n) 2 (law A B) :=
    (ratio_two hA hB (scaled_width hT n s)).const_mul _
  have hpt : ∀ᵐ x ∂law A B, Tendsto (fun n ↦ Z n x) atTop (𝓝 0) := by
    have hae : ∀ᵐ x ∂law A B, x ≠ 0 := by
      rw [ae_iff, show {x : ℝ | ¬ x ≠ 0} = {0} by ext x; simp]
      exact (withDensity_absolutelyContinuous _ _) (measure_singleton _)
    exact hae.mono fun _ hx ↦ off_join hA hB hT s hx
  have hl : Tendsto (fun n ↦ ∫ x, Z n x ^ 2 ∂law A B) atTop (𝓝 (covariance A B T s s)) := by
    apply (cross_limit hA hB hT s s).congr
    intro n
    simp only [Z, mul_pow, sq_sqrt (Nat.cast_nonneg _), integral_const_mul]
    simp only [sq]
  apply Cusp.weak_L2_abs_zero Z S hz hS hpt (C := |covariance A B T s s| + 1) (by positivity)
  exact (hl.eventually (gt_mem_nhds (lt_add_of_le_of_pos (le_abs_self _) one_pos))).mono
    fun _ h ↦ h.le

/-- The same limiting process works for every scalar score projection. -/
theorem score_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (sample : IIDSample P (law A B)) :
    ∃ Q : ProbabilityMeasure Paths, Marginals A B T Q ∧
      ∀ S : ℝ → ℝ, Measurable S → MemLp S 2 (law A B) → (∫ x, S x ∂law A B) = 0 →
        TendstoInDistribution
          (fun n ω ↦ (likelihood hA hB hT sample n ω, normalizedScore sample S n ω))
          atTop id (fun _ ↦ P)
          (((Q : Measure Paths).map (fun f ↦ f + driftPath A B T)).prod
            (gaussianReal 0 (∫ x, S x ^ 2 ∂law A B).toNNReal)) := by
  let _ := probability hA hB
  obtain ⟨Q, hm, hL⟩ := likelihood_limit hA hB hT sample
  refine ⟨Q, hm, ?_⟩
  intro S hs hS h0
  let W : ProbabilityMeasure Paths :=
    ⟨(Q : Measure Paths).map (fun f ↦ f + driftPath A B T), by
      let := hL.aemeasurable_limit
      infer_instance⟩
  have hw : TendstoInDistribution (likelihood hA hB hT sample) atTop id (fun _ ↦ P)
      (W : Measure Paths) := by
    refine ⟨hL.forall_aemeasurable, aemeasurable_id, ?_⟩
    have he : (⟨(W : Measure Paths).map id, inferInstance⟩ : ProbabilityMeasure Paths) = W :=
      by apply Subtype.ext; simp
    rw [he]
    exact hL.tendsto
  exact RateupJointContrast.joint_contrast_limit sample (D A B T) (D_meas A B T)
    (fun n s ↦ ratio_two hA hB (scaled_width hT n s)) (covariance A B T)
    (cross_limit hA hB hT) (fun n ↦ (A+B)*(step n*T)) (by
      simpa using ((tendsto_nhdsWithin_iff.mp step_limit).1.mul_const T).const_mul (A+B))
    (.of_forall (D_bound hA hB hT))
    (fun n s ↦ ratio_normalized hA hB (scaled_width hT n s))
    S hs hS h0 (integral_nonneg fun _ ↦ sq_nonneg _) rfl
    (fun s ↦ score_cross hA hB hT s hS) _ W hw (fun _ _ _ ↦ rfl)

end Asymptotics.GB2Cubic
end
