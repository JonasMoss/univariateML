module

public import Asymptotics.Families.GB2CubicContrast
import all Asymptotics.Families.TrGamma

set_option linter.style.header false

/-! # Rate perturbations of the GB2 normalizing constant

The log gamma correction has zero gradient at the origin and locally
Lipschitz derivative. Multiplication of both rates by the width thus
contributes two powers of the width to the rate sensitivity.

## Deviations

The bound is local in the two small beta shapes. The constants can
depend on the true rates.
-/

public section
open Real Set Metric Filter Topology
namespace Asymptotics.GB2Cubic
open GB2DoubleParetoEnvelope

/-- A quadratic bound for two nearby points at a stationary point. -/
theorem stationary_lip {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {g : E → ℝ} (hg : ContDiffAt ℝ 2 g 0) (hz : fderiv ℝ g 0 = 0) :
    ∃ K : ℝ, 0 ≤ K ∧ ∃ b : ℝ, 0 < b ∧ ∀ r : ℝ, r ≤ b → ∀ p q : E, ‖p‖ ≤ r → ‖q‖ ≤ r →
      |g p - g q| ≤ K * r * ‖p-q‖ := by
  obtain ⟨K, U, hU, hK⟩ := (hg.fderiv_right (m := 1) (by norm_num)).exists_lipschitzOnWith
  have he : ∀ᶠ x in 𝓝 (0:E), DifferentiableAt ℝ g x :=
    (hg.eventually (by norm_num)).mono fun _ h ↦ h.differentiableAt (by norm_num)
  obtain ⟨b, hb, h⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (inter_mem hU he)
  refine ⟨K, K.coe_nonneg, b, hb, ?_⟩
  intro r hr p q hp hq
  have hi := (closedBall_subset_closedBall hr (x := (0:E))).trans h
  rw [← Real.norm_eq_abs]
  apply (convex_closedBall (0:E) r).norm_image_sub_le_of_norm_fderiv_le
    (𝕜 := ℝ) (fun x hx ↦ (hi hx).2) _ (by simpa using hq) (by simpa using hp)
  intro x hx
  have H := hK.dist_le_mul x (hi hx).1 0 (mem_of_mem_nhds hU)
  rw [hz, dist_zero_right] at H
  exact H.trans (mul_le_mul_of_nonneg_left hx K.coe_nonneg)

private noncomputable def corr (p : ℝ × ℝ) := correction p.1 p.2

private theorem corr_c2 : ContDiffAt ℝ 2 corr 0 := by
  have h (f : ℝ × ℝ → ℝ) (hf : ContDiffAt ℝ 2 f 0) (hf0 : f 0 = 1) :
      ContDiffAt ℝ 2 (fun p ↦ log (Gamma (f p))) 0 := by
    exact (TrGamma.analyticAt_logGamma (show 0 < f 0 by rw [hf0]; norm_num)).contDiffAt.comp 0 hf
  exact ((h (fun p ↦ 1+p.1+p.2) (by fun_prop) (by simp)).sub
    (h (fun p ↦ 1+p.1) (by fun_prop) (by simp))).sub (h (fun p ↦ 1+p.2) (by fun_prop) (by simp))

private theorem corr_zero : fderiv ℝ corr 0 = 0 := by
  let f := log ∘ Gamma
  let L := fderiv ℝ f 1
  have hh : HasFDerivAt f L 1 :=
    (TrGamma.analyticAt_logGamma one_pos).differentiableAt.hasFDerivAt
  have h (g : ℝ × ℝ → ℝ) {D : (ℝ × ℝ) →L[ℝ] ℝ} (hg : HasFDerivAt g D 0)
      (he : g 0 = 1) : HasFDerivAt (fun p ↦ f (g p)) (L.comp D) 0 :=
    (show HasFDerivAt f L (g 0) by rwa [he]).comp 0 hg
  have ha := hasFDerivAt_fst (𝕜 := ℝ) (p := (0 : ℝ × ℝ))
  have hb := hasFDerivAt_snd (𝕜 := ℝ) (p := (0 : ℝ × ℝ))
  have H := ((h _ ((ha.const_add 1).add hb) (by simp)).sub
    (h _ (ha.const_add 1) (by simp))).sub (h _ (hb.const_add 1) (by simp))
  exact H.fderiv.trans (by apply ContinuousLinearMap.ext; intro x; simp)

theorem offset_lip {A B : ℝ} (hA : 0 < A) (hB : 0 < B) :
    ∃ K : ℝ, 0 ≤ K ∧ ∃ b : ℝ, 0 < b ∧
      ∀ (r d L R u : ℝ), r ≤ b → d ≤ 1 → |L-A| ≤ d → |R-B| ≤ d → u ∈ Icc 0 r →
        |offset L R u - offset A B u| ≤ K * r^2 * d := by
  obtain ⟨K, hK, b, hb, h⟩ := stationary_lip corr_c2 corr_zero
  let c := A+B+1
  have hc : 0 < c := by unfold c; positivity
  refine ⟨K*c, mul_nonneg hK hc.le, b/c, by positivity, ?_⟩
  intro r d L R u hr hd hL hR hu
  have hl : |L| ≤ c := by
    have ht := abs_add_le (L-A) A
    rw [sub_add_cancel, abs_of_pos hA] at ht
    unfold c
    linarith
  have hh : |R| ≤ c := by
    have ht := abs_add_le (R-B) B
    rw [sub_add_cancel, abs_of_pos hB] at ht
    unfold c
    linarith
  have hbnd (x y : ℝ) (hx : |x| ≤ c) (hy : |y| ≤ c) : ‖(x*u,y*u)‖ ≤ r*c := by
    rw [Prod.norm_def, Real.norm_eq_abs, Real.norm_eq_abs, abs_mul, abs_mul, abs_of_nonneg hu.1,
      mul_comm r]
    exact max_le (mul_le_mul hx hu.2 hu.1 hc.le) (mul_le_mul hy hu.2 hu.1 hc.le)
  have he := h _ ((le_div_iff₀ hc).mp hr) _ _ (hbnd _ _ hl hh)
    (hbnd A B (by rw [abs_of_pos hA]; unfold c; linarith)
      (by rw [abs_of_pos hB]; unfold c; linarith))
  have hg : ‖(L*u,R*u) - (A*u,B*u)‖ ≤ d*r := by
    simp only [Prod.norm_def, Prod.fst_sub, Prod.snd_sub, Real.norm_eq_abs, ← sub_mul, abs_mul,
      abs_of_nonneg hu.1]
    have hd0 := (abs_nonneg _).trans hL
    exact max_le (mul_le_mul hL hu.2 hu.1 hd0) (mul_le_mul hR hu.2 hu.1 hd0)
  have hr0 := hu.1.trans hu.2
  exact he.trans ((mul_le_mul_of_nonneg_left hg (by positivity)).trans_eq (by ring))

end Asymptotics.GB2Cubic
end
