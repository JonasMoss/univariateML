module

public import Asymptotics.Families.GB2NormalProfile
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false

/-! # Slope recovery from log-density convergence

Concavity puts the slope at each point between the two adjacent secant
slopes. We first take limits at fixed secants and then shrink their lengths.

## Deviations

This is a deterministic implication. It assumes pointwise convergence of
log densities in the log-observation chart.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Normal

private theorem concave_slope_limit {f : ℕ → ℝ → ℝ} {g : ℝ → ℝ} {d : ℕ → ℝ} {y b : ℝ}
    (hc : ∀ n, ConcaveOn ℝ univ (f n)) (hd : ∀ n, HasDerivAt (f n) (d n) y)
    (hl : ∀ z, Tendsto (fun n ↦ f n z) atTop (𝓝 (g z))) (hg : HasDerivAt g b y) :
    Tendsto d atTop (𝓝 b) := by
  have hs (z : ℝ) : Tendsto (fun n ↦ slope (f n) y z) atTop (𝓝 (slope g y z)) := by
    simp only [slope_def_field]
    exact ((hl z).sub (hl y)).div_const _
  obtain ⟨hL,hR⟩ := hasDerivAt_iff_tendsto_slope_left_right.mp hg
  refine tendsto_order.mpr ⟨fun a ha ↦ ?_, fun c hbc ↦ ?_⟩
  · obtain ⟨z,hz,haz⟩ :=
      (Eventually.and (self_mem_nhdsWithin (s:=Ioi y)) (hR.eventually (Ioi_mem_nhds ha))).exists
    filter_upwards [(hs z).eventually (Ioi_mem_nhds haz)] with n hn
    exact lt_of_lt_of_le hn ((hc n).slope_le_of_hasDerivAt (mem_univ _) (mem_univ _) hz (hd n))
  · obtain ⟨z,hz,hzc⟩ :=
      (Eventually.and (self_mem_nhdsWithin (s:=Iio y)) (hL.eventually (Iio_mem_nhds hbc))).exists
    filter_upwards [(hs z).eventually (Iio_mem_nhds hzc)] with n hn
    rw [slope_comm] at hn
    exact lt_of_le_of_lt ((hc n).le_slope_of_hasDerivAt (mem_univ _) (mem_univ _) hz (hd n)) hn

theorem Profile.scaled_deriv {x h : ℝ} {G : ℝ → ℝ} (H : Profile x h G) (M S y : ℝ) :
    HasDerivAt (logDensity M S x h) (-(G ((y-M)/S)/S)) y := by
  have hd := ((H.slope ((y-M)/S)).comp y
    (((hasDerivAt_id' y).sub_const M).div_const S)).sub_const (log S)
  unfold logDensity
  simpa only [Function.comp_def, one_div, neg_mul, ← div_eq_mul_inv, neg_div] using hd

private theorem Profile.concave {M S x h : ℝ} {G : ℝ → ℝ} (H : Profile x h G)
    (hS : 0 < S) : ConcaveOn ℝ univ (logDensity M S x h) := by
  have hg : StrictMono G := strictMono_of_deriv_pos fun z ↦ by
    rw [(H.ode z).deriv]
    exact H.positive z
  apply Antitone.concaveOn_univ_of_deriv (fun y ↦ (H.scaled_deriv M S y).differentiableAt)
  intro y z hyz
  rw [(H.scaled_deriv M S y).deriv, (H.scaled_deriv M S z).deriv, neg_le_neg_iff]
  exact div_le_div_of_nonneg_right (hg.monotone
    (div_le_div_of_nonneg_right (sub_le_sub_right hyz M) hS.le)) hS.le

theorem concave_logDensity (M x : ℝ) {S h : ℝ} (hS : 0 < S) (hh : 0 ≤ h) :
    ConcaveOn ℝ univ (logDensity M S x h) := by
  obtain ⟨_,H⟩ := profile x hh
  exact H.concave hS

theorem slope_limit {M S x h : ℕ → ℝ} {G : ℕ → ℝ → ℝ}
    (hS : ∀ n, 0 < S n) (H : ∀ n, Profile (x n) (h n) (G n))
    (hl : ∀ y : ℝ, Tendsto (fun n ↦ logDensity (M n) (S n) (x n) (h n) y)
      atTop (𝓝 (logDensity 0 1 0 0 y))) (y : ℝ) :
    Tendsto (fun n ↦ G n ((y - M n) / S n) / S n) atTop (𝓝 y) := by
  have hd : HasDerivAt (logDensity 0 1 0 0) (-y) y := by
    have hz := (((hasDerivAt_id' y).pow 2).div_const 2).const_sub (-log (2*π)/2)
    unfold logDensity
    simpa [standardLog,show 2*y/2 = y by ring] using hz
  simpa only [neg_neg] using (concave_slope_limit (fun n ↦ (H n).concave (hS n))
    (fun n ↦ (H n).scaled_deriv (M n) (S n) y) hl hd).neg

end Asymptotics.GB2Normal
end
