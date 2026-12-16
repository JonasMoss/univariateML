module

public import Asymptotics.Families.EdgeLineDerivative
import Asymptotics.Families.EdgeLineLift
import all Asymptotics.Families.EdgeBoundCurve

set_option linter.style.header false

/-! # Uniform quadratic loss along a moment chart

At an interior maximum the first derivative vanishes. On the whole
segment of a bounded shape comparison, the second derivative of the
sum is bounded by a constant times sample size. A displacement of
size u divided by the square root of sample size thus costs at most
a constant times u squared.

## Deviations

The bound holds with probability tending to one. Positive narrow
widths must stay above a fixed cutoff in scaled units. A zero narrow
width is allowed.
-/

public section

open Filter Topology Set Real MeasureTheory
namespace Asymptotics.ThinEdge

variable {v c : ℝ} {N W : ℝ → ℝ} {L φ : ℝ → ℝ → ℝ} {G : LinePoint → ℝ}
    {S : ℝ → ℝ → JointParam → Prop} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem line_segment_window {H : LinePoint → Prop} (hc : 0 < c) (B : ℝ)
    (hh : ∀ᶠ p : LinePoint in 𝓝 ((0, 0), v), H p) :
    ∀ᶠ n : ℕ in atTop, ∀ D A t : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B → |t| ≤ B →
      ∀ u ∈ Icc (0 : ℝ) 1, ∀ z ∈ Icc (v + t / sqrt n) (v + t / sqrt n + u / sqrt n),
        H ((D / (n * c), A / n), z) := by
  have ht : Continuous (fun z : (ℝ × ℝ) × JointParam ↦ (z.1, z.2 1)) := by fun_prop
  have hp := (ht.tendsto ((0, 0), (jointPoint v).truth)).eventually hh
  filter_upwards [line_window hc (B + 1) hp, eventually_gt_atTop 0] with
    n hw hn D A t hD ha hA ht u hu z hz
  have hs : 0 < sqrt n := by positivity
  let w := ((z - v) * sqrt n) • shapeAxis
  have hb : |(z - v) * sqrt n| ≤ B + 1 := by
    have h₁ : t ≤ (z - v) * sqrt n :=
      (div_le_iff₀ hs).mp (le_sub_iff_add_le'.mpr hz.1)
    have h₂ : (z - v) * sqrt n ≤ t + u := by
      rw [← le_div_iff₀ hs, add_div]
      linarith only [hz.2]
    exact abs_le.mpr ⟨by linarith [(abs_le.mp ht).1], by linarith [(abs_le.mp ht).2, hu.2]⟩
  have hnorm : ‖w‖ ≤ B + 1 := by
    simpa only [w, norm_smul, Real.norm_eq_abs,
      show ‖shapeAxis‖ = 1 by simp [shapeAxis], mul_one] using hb
  have he : jointTrial v n w 1 = z := by
    simp only [w, jointTrial_one, PiLp.smul_apply, shapeAxis_apply_one, smul_eq_mul, mul_one,
      mul_div_cancel_right₀ _ hs.ne', add_sub_cancel]
  rw [← he]
  exact hw D A (hD.trans (lt_add_one B).le) ha (hA.trans (lt_add_one B).le) w hnorm

theorem KernelRegular.line_objective_curve (h : KernelRegular v N φ W) (hc : 0 < c)
    (hg : LineChart v S G) (s : IIDSample P (halfLaw (L v) c)) (hw : WeightTight s W)
    (B : ℝ) (hB : 0 < B) (δ : ℝ) (hd : 0 < δ) :
    ∃ C > (0 : ℝ), Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A t : ℝ,
      |D| ≤ B → (A = 0 ∨ δ ≤ A) → A ≤ B → |t| ≤ B →
      let F := lineObjective N φ G c (fun i : Fin n ↦ s.obs i ω) D A
      IsLocalMax F (v + t / sqrt n) → ∀ u ∈ Icc (0 : ℝ) 1,
        F (v + t / sqrt n) - C * u ^ 2 ≤ F (v + (t + u) / sqrt n)}) atTop (𝓝 0) := by
  obtain ⟨K, hk, hres⟩ := shapeResidual_bound hc hB hd
  obtain ⟨M, hm, hweight⟩ := hw K hk
  obtain ⟨C, hC, g, k, hb⟩ := h.line_curve hg
  refine ⟨C * (M + M), by positivity, tendsto_of_tendsto_of_tendsto_of_le_of_le'
    tendsto_const_nhds hweight (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [line_segment_window hc B hb, eventually_gt_atTop 0] with n hseg hn
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx hbad hgood
  apply hbad
  intro D A t hD hA hAB ht F hmax u hu
  have ha : 0 ≤ A := hA.elim (fun he ↦ he.ge) (hd.le.trans ·)
  let e := (D / (n * c), A / n)
  let y := fun i : Fin n ↦ max (s.obs i ω - D / (n * c)) 0
  let w := fun i : Fin n ↦ max ((D - c * n * s.obs i ω) / A) 0 / c
  have hy (i : Fin n) : 0 ≤ y i := le_max_right _ _
  have hw' (i : Fin n) : 0 ≤ w i := div_nonneg (le_max_right _ _) hc.le
  have hr (i : Fin n) : y i + w i ≤ K * (1 + s.obs i ω) := by
    have hr := (hres (r := 0) hn hD hA (by norm_num) (hx i)).2
    simpa only [shapeResidual, PiLp.zero_apply, zero_div, exp_zero, div_one] using hr
  have hweight₁ := hgood y (fun i ↦ ⟨hy i, (le_add_of_nonneg_right (hw' i)).trans (hr i)⟩)
  have hweight₂ := hgood w (fun i ↦ ⟨hw' i, (le_add_of_nonneg_left (hy i)).trans (hr i)⟩)
  have hn' : 0 < (n : ℝ) := by positivity
  have he : C * (M + M) * u ^ 2 = C * (M + M) * n * (u / sqrt n) ^ 2 := by
    rw [div_pow, sq_sqrt hn'.le]
    field_simp
  rw [he, add_div, ← add_assoc]
  refine lower_of_curvature
    (G := fun z ↦ ∑ i, g (y i) (w i) (e, z))
    (H := fun z ↦ ∑ i, k (y i) (w i) (e, z))
    (div_nonneg hu.1 (sqrt_nonneg _)) (by positivity) hmax ?_ ?_ ?_
  · intro z hz
    exact HasDerivAt.fun_sum fun i _ ↦ (hseg D A t hD ha hAB ht u hu z hz _ _ (hy i) (hw' i)).1
  · intro z hz
    exact HasDerivAt.fun_sum fun i _ ↦ (hseg D A t hD ha hAB ht u hu z hz _ _ (hy i) (hw' i)).2.1
  intro z hz
  refine (norm_sum_le _ _).trans ?_
  have hb (i : Fin n) : ‖k (y i) (w i) (e, z)‖ ≤ C * (W (y i) + W (w i)) :=
    (hseg D A t hD ha hAB ht u hu z hz _ _ (hy i) (hw' i)).2.2
  refine (Finset.sum_le_sum fun i _ ↦ hb i).trans ?_
  rw [← Finset.mul_sum, Finset.sum_add_distrib, mul_assoc, add_mul]
  exact mul_le_mul_of_nonneg_left
    (add_le_add ((div_le_iff₀ hn').mp hweight₁) ((div_le_iff₀ hn').mp hweight₂)) hC.le

end Asymptotics.ThinEdge
