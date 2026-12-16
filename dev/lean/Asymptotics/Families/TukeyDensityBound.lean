module

public import Asymptotics.Families.TukeySeamBounds
import all Asymptotics.Families.TukeySeamEnvelope
import Asymptotics.Families.TukeyLambdaCompact

set_option linter.style.header false

/-! # A local uniform bound on the Tukey density derivative

In probability coordinates the density cancels the score singularity
up to a power of the shorter tail. This power stays positive in a
neighborhood of every shape below one half, including shape zero.

## Deviations

The bound is on the support interior. It does not assert a derivative
at a moving support endpoint.
-/

@[expose] public section

open Real Set Filter Topology
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V}

private noncomputable def coeff (q : V) : ℝ :=
  1 / q 1 + 1 + |q 2 - 1| * ((1 + 1 + q 1) / q 1)

private theorem scoreConstant_le (hs : 0 < p 1) (v : V) :
    scoreConstant p v ≤ coeff p * ‖v‖ := by
  have hv (i : Fin 3) : |v i| ≤ ‖v‖ := PiLp.norm_apply_le v i
  unfold scoreConstant fluxConstant coeff
  rw [abs_div,abs_mul,abs_of_pos hs]
  calc
    _ ≤ ‖v‖ / p 1 + ‖v‖ + |p 2 - 1| * ((‖v‖ + ‖v‖ + p 1 * ‖v‖) / p 1) := by
      gcongr <;> apply hv
    _ = _ := by ring

private theorem pointwise_bound (hp : p ∈ wideDomain) (v : V) {u : ℝ}
    (hu : u ∈ Ioo (0 : ℝ) 1) :
    |density (physical p u) p * score p v u| ≤
      coeff p / p 1 * ‖v‖ * ((min u (1-u))^(1 - p 2 - max (p 2) 0) *
        (1 + (|log u| + |log (1-u)|)^2)) := by
  let m := min u (1-u)
  let L := |log u| + |log (1-u)|
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hs := hp.1
  have hd : density (physical p u) p = (p 1 * jac (p 2) u)⁻¹ :=
    eq_inv_of_mul_eq_one_right (density_mul_jac hp hu)
  have hd' : |density (physical p u) p| ≤ (p 1)⁻¹ * m^(1 - p 2) := by
    rw [abs_of_nonneg (density_nonneg_wide hp _),hd,mul_inv]
    exact mul_le_mul_of_nonneg_left (slope_inv_bound hu _) (by positivity)
  rw [abs_mul]
  calc
    _ ≤ (p 1)⁻¹ * m^(1 - p 2) *
        (coeff p * ‖v‖ * m^(-max (p 2) 0) * (1+L^2)) := by
      apply mul_le_mul hd' _ (abs_nonneg _) (by positivity)
      apply (score_bound_explicit hs v hu).trans
      gcongr
      exact scoreConstant_le hs v
    _ = _ := by
      rw [sub_eq_add_neg (1-p 2),rpow_add hm]
      dsimp [m,L]
      ring

/-- Uniform in the observation, nearby parameters and all directions.
The constant depends only on the center of the ball. -/
theorem density_score_bound (hs : 0 < p 1) (hl : p 2 < 1 / 2) :
    ∃ R > 0, ∃ C > 0, ∀ q ∈ Metric.ball p R, ∀ v : V, ∀ u ∈ Ioo (0 : ℝ) 1,
      |density (physical q u) q * score q v u| ≤ C * ‖v‖ := by
  let a := (max (p 2) 0 + 1/2)/2
  have ha := max_lt hl (by norm_num : (0:ℝ) < 1/2)
  have h0 : 0 < a := by unfold a; linarith [le_max_right (p 2) 0]
  have h1 : p 2 < a := by unfold a; linarith [le_max_left (p 2) 0]
  have h2 : 0 < 1 - a - a := by unfold a; linarith
  have hc : ContinuousAt (fun q ↦ coeff q / q 1) p := by
    unfold coeff
    fun_prop (disch := exact hs.ne')
  let K := |coeff p / p 1| + 1
  have hK : 0 < K := by unfold K; positivity
  have he : ∀ᶠ q : V in 𝓝 p, 0 < q 1 ∧ q 2 < a ∧ coeff q / q 1 < K :=
    ((PiLp.continuous_apply 2 _ 1).continuousAt.eventually (lt_mem_nhds hs)).and
      (((PiLp.continuous_apply 2 _ 2).continuousAt.eventually (gt_mem_nhds h1)).and
        (hc.eventually (gt_mem_nhds (by unfold K; dsimp; linarith [le_abs_self (coeff p / p 1)]))))
  obtain ⟨R,hR,hball⟩ := Metric.eventually_nhds_iff.mp he
  obtain ⟨M,hM⟩ := isCompact_Icc.bddAbove_image (tail_continuousOn h2 1)
  refine ⟨R,hR,K * (|M| + 1),by positivity,?_⟩
  intro q hq v u hu
  obtain ⟨hq1,hq2,hc'⟩ := hball hq
  have hw : q ∈ wideDomain := ⟨hq1,by linarith⟩
  let m := min u (1-u)
  let L := |log u| + |log (1-u)|
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hm' : m ≤ 1 := (min_le_left _ _).trans hu.2.le
  have hb : 1 - a - a ≤ 1 - q 2 - max (q 2) 0 := by linarith [max_lt hq2 h0]
  have henv : m^(1 - a - a) * (1 + L^2) ≤ |M| + 1 := by
    have h : 1 * m^(1 - a - a) * (1 + L^2) ≤ M :=
      hM (mem_image_of_mem _ (Ioo_subset_Icc_self hu))
    rw [one_mul] at h
    linarith [le_abs_self M]
  apply (pointwise_bound hw v hu).trans
  calc
    _ ≤ K * ‖v‖ * (m^(1 - a - a) * (1 + L^2)) := by
      exact mul_le_mul (mul_le_mul_of_nonneg_right hc'.le (norm_nonneg v))
        (mul_le_mul_of_nonneg_right (rpow_le_rpow_of_exponent_ge hm hm' hb) (by positivity))
        (by positivity) (by positivity)
    _ ≤ K * ‖v‖ * (|M| + 1) := mul_le_mul_of_nonneg_left henv (by positivity)
    _ = _ := by ring

end Asymptotics.TukeyLambdaRegular.Seam
