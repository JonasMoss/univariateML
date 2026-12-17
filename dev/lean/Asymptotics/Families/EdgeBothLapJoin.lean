module

public import Asymptotics.Families.EdgeBothFit
public import Asymptotics.Families.EdgeBothJoin
import Mathlib.Analysis.Calculus.ContDiff.RCLike

set_option linter.style.header false

/-! # Local support comparison at the half-Laplace constraint

A shape increase at fixed thin width lowers the feasible join. A strict
derivative at truth suffices for a uniform comparison with shape one.

## Deviations

This is a local deterministic comparison of feasible parameters.
-/

public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

private theorem lap_decr {f : ℝ × ℝ → ℝ} (hf : ContDiffAt ℝ 2 f (0, 1))
    (hd : deriv (fun u ↦ f (0, u)) 1 < 0) :
    ∀ᶠ p : ℝ × ℝ in 𝓝 (0, 1), 1 ≤ p.2 → f p ≤ f (p.1, 1) := by
  let L := fderiv ℝ f (0, 1)
  have hp : HasDerivAt (fun u : ℝ ↦ ((0, u) : ℝ × ℝ)) (0, 1) 1 :=
    (hasDerivAt_const 1 0).prodMk (hasDerivAt_id' 1)
  have hL : HasDerivAt (fun u ↦ f (0, u)) (L (0, 1)) 1 :=
    (hf.differentiableAt (by norm_num)).hasFDerivAt.comp_hasDerivAt 1 hp
  rw [hL.deriv] at hd
  have ht : Tendsto (fun p : ℝ × ℝ ↦ (p, (p.1, (1 : ℝ)))) (𝓝 (0, 1))
      (𝓝 ((0, 1), (0, 1))) := tendsto_id.prodMk_nhds
        (continuous_fst.continuousAt.prodMk_nhds tendsto_const_nhds)
  have hb := (hf.hasStrictFDerivAt_fderiv (by norm_num)).isLittleO.bound (neg_pos.mpr hd)
  filter_upwards [ht.eventually hb] with p h
  intro hu
  change ‖f p - f (p.1, 1) - L (p - (p.1, 1))‖ ≤ -L (0, 1) * ‖p - (p.1, 1)‖ at h
  have he : p - (p.1, 1) = (p.2 - 1) • ((0, 1) : ℝ × ℝ) := by ext <;> simp
  rw [he, map_smul, norm_smul, Real.norm_eq_abs, Real.norm_eq_abs, smul_eq_mul,
    abs_of_nonneg (sub_nonneg.mpr hu), show ‖((0, 1) : ℝ × ℝ)‖ = 1 by simp [Prod.norm_def],
    mul_one] at h
  linarith only [(abs_le.mp h).2]

private theorem power_lap_moments :
    halfMean powerHalf 1 = 1 ∧ halfSecond powerHalf 1 = 2 ∧ halfVar powerHalf 1 = 1 := by
  have h₃ : Gamma 3 = 2 := by
    rw [show (3 : ℝ) = 2 + 1 by norm_num, Gamma_add_one (by norm_num)]
    simp
  simp only [halfVar, halfMean, halfSecond, powerHalf, power_mean one_pos, power_second one_pos]
  norm_num [powerScale, h₃]

theorem lap_feasible :
    ∀ᶠ a : ℝ in 𝓝 0, bothSet powerHalf 0 1 (lapJoin a) a (lapParam a) := by
  obtain ⟨hh, hj, hg⟩ := power_lap_moments
  filter_upwards [Ioo_mem_nhds (by norm_num : (-1 : ℝ) < 0) one_pos] with a ha
  have hp : 0 < 1 - a ^ 2 := by nlinarith [ha.1, ha.2]
  have hw : 0 < lapWidth a := sqrt_pos.mpr hp
  have he : lapWidth a ^ 2 = 1 - a ^ 2 := sq_sqrt hp.le
  simp only [bothSet, lineSD, lineMean, lapParam, WithLp.ofLp_toLp, Matrix.cons_val_zero,
    Matrix.cons_val_one, exp_log hw, hh, hj, hg, lapJoin]
  exact ⟨by ring, one_pos, by nlinarith only [he]⟩

theorem lap_path :
    Tendsto (fun a : ℝ ↦ ((lapJoin a, a), lapParam a)) (𝓝 0)
      (𝓝 ((0, 0), (jointPoint 1).truth)) := by
  have hw : Tendsto lapWidth (𝓝 0) (𝓝 1) := by
    simpa [lapWidth] using (show Continuous lapWidth by unfold lapWidth; fun_prop).tendsto 0
  have hj : Tendsto lapJoin (𝓝 0) (𝓝 0) := by
    simpa [lapJoin, lapWidth] using
      (show Continuous lapJoin by unfold lapJoin lapWidth; fun_prop).tendsto 0
  apply (hj.prodMk_nhds tendsto_id).prodMk_nhds
  apply ((PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).tendsto (jointPoint 1).truth.ofLp).comp
    (f := fun a ↦ ![log (lapWidth a), 1])
  rw [tendsto_pi_nhds]
  intro i
  fin_cases i
  · change Tendsto (fun a ↦ log (lapWidth a)) (𝓝 0) (𝓝 0)
    simpa [log_one] using hw.log one_ne_zero
  · exact tendsto_const_nhds

private theorem feasible_join :
    ∀ᶠ p : (ℝ × ℝ) × JointParam in 𝓝 ((0, 0), (jointPoint 1).truth),
      0 ≤ p.1.2 → bothSet powerHalf 0 1 p.1.1 p.1.2 p.2 →
      p.1.1 = bothJoin powerHalf 1 (p.1.2, p.2 1) := by
  filter_upwards [(power_sd_line_chart one_pos).2.2] with p hp ha hs
  have hm := hs.1
  unfold lineMean at hm
  rw [(hp ha).mp hs.2] at hm
  exact eq_sub_of_add_eq hm

theorem lap_comparison {G : ℝ × ℝ → JointParam}
    (hg : BothChart 1 (bothSet powerHalf 0 1) G)
    (hd : deriv (fun u ↦ bothJoin powerHalf 1 (0, u)) 1 < 0) :
    ∃ K > (0 : ℝ), ∀ᶠ p : (ℝ × ℝ) × JointParam in 𝓝 ((0, 0), (jointPoint 1).truth),
      0 ≤ p.1.2 → 1 ≤ p.2 1 → bothSet powerHalf 0 1 p.1.1 p.1.2 p.2 →
      p.1.1 ≤ lapJoin p.1.2 ∧
      dist p.2 (lapParam p.1.2) ≤ K * (lapJoin p.1.2 - p.1.1) := by
  obtain ⟨K, U, hU, hK⟩ := hg.2.1.exists_lipschitzOnWith
  let P : Filter ((ℝ × ℝ) × JointParam) := 𝓝 ((0, 0), (jointPoint 1).truth)
  have ht : Tendsto (fun p : (ℝ × ℝ) × JointParam ↦ (p.1.2, p.2 1)) P (𝓝 (0, 1)) :=
    (show Continuous (fun p : (ℝ × ℝ) × JointParam ↦ (p.1.2, p.2 1)) by fun_prop).continuousAt
  have ha : Tendsto (fun p : (ℝ × ℝ) × JointParam ↦ p.1.2) P (𝓝 0) :=
    continuous_fst.snd.continuousAt
  have hu : ∀ᶠ p : (ℝ × ℝ) × JointParam in P, p.1 ∈ U :=
    continuous_fst.continuousAt hU
  have hc := lap_path.comp ha
  refine ⟨K + 1, by positivity, ?_⟩
  filter_upwards [ht.eventually (lap_decr (power_bothJoin_smooth one_pos) hd),
      feasible_join, hc.eventually feasible_join, ha.eventually lap_feasible,
      hg.2.2, hc.eventually hg.2.2, hu, hc.eventually hu]
    with p hdec hj hj' hf h h' h₁ h₂ hA hshape hs
  have hle : p.1.1 ≤ lapJoin p.1.2 :=
    (hj hA hs).trans_le ((hdec hshape).trans_eq (hj' hA hf).symm)
  refine ⟨hle, ?_⟩
  have he : lapParam p.1.2 = G (lapJoin p.1.2, p.1.2) := (h' hA).mp hf
  rw [(h hA).mp hs, he]
  apply (hK.dist_le_mul p.1 h₁ (lapJoin p.1.2, p.1.2) h₂).trans
  rw [Prod.dist_eq, dist_self, max_eq_left dist_nonneg, dist_comm, Real.dist_eq,
    abs_of_nonneg (sub_nonneg.mpr hle)]
  exact mul_le_mul_of_nonneg_right (le_add_of_nonneg_right zero_le_one) (sub_nonneg.mpr hle)

end Asymptotics.ThinEdge
