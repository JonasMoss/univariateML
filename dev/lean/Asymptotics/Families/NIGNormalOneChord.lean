module

public import Asymptotics.Families.NIGNormalRay
public import Asymptotics.Families.NIGNormalBessel
public import Asymptotics.Families.NIGNormalClosed
import all Asymptotics.Families.NIGIGChord
import Mathlib.Tactic

set_option linter.style.header false

/-! # One-observation likelihood chords near Gaussian truth

The smooth ray and the exact log likelihood differ by a quadratic
error in the noise increment. Comparing two points on the same ray
eliminates their shared linear term.

## Deviations

The standardized observation and the parameter scale must satisfy
the shrinking window condition.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision

private theorem chart_control (m : Mask) {δ : ℝ} (hd : 0 < δ) :
    ∃ ε > 0, ∀ u : V, ∀ x : ℝ, ‖u‖ * (1+|x|)^2 ≤ ε →
      0 < 1 + u 1 ∧ ‖chart m u‖ * (1+|x|)^2 ≤ δ := by
  obtain ⟨L,hL,hb⟩ := ((chart_smooth m).differentiableAt (by norm_num)).isBigO_sub.exists_pos
  obtain ⟨r,hr,hl⟩ := Metric.nhds_basis_closedBall.mem_iff.mp hb.bound
  refine ⟨min (min r (1/2)) (δ/L),by positivity,?_⟩
  intro u x hu
  have hn : ‖u‖ ≤ min r (1/2) :=
    (le_mul_of_one_le_right (norm_nonneg u) (one_le_pow₀ (by simp))).trans (le_min_iff.mp hu).1
  have hm : ‖chart m u‖ ≤ L * ‖u‖ := by
    simpa only [chart_zero,sub_zero,mem_ofPred_eq] using hl (show u ∈ Metric.closedBall (0:V) r by
      rw [Metric.mem_closedBall,dist_zero_right]; exact (le_min_iff.mp hn).1)
  constructor
  · have h1 : |u 1| ≤ 1/2 := (PiLp.norm_apply_le u 1).trans (le_min_iff.mp hn).2
    linarith only [(abs_le.mp h1).1]
  refine (mul_le_mul_of_nonneg_right hm (sq_nonneg _)).trans ?_
  rw [mul_assoc,mul_comm]
  exact (le_div_iff₀ hL).mp (le_min_iff.mp hu).2

theorem one_chord (m : Mask) {R : ℝ} (hR : 0 < R) :
    ∃ δ > 0, ∃ C > 0, ∀ (v : V) (x w a d : ℝ),
    ‖v‖ ≤ R → v 3 = 0 → 0 < w → w*(1+|x|)^2 ≤ δ → 0 < a → a ≤ d → d ≤ 1 →
    let L := fun t : ℝ ↦ closedLog (chart m (w • (v + t • direction m))) x - truth x
    d*(L a - L 0) ≤ a*(L d - L 0 + C*weight x*w^2*d^2) := by
  obtain ⟨δ,hδ,C,hC,hl⟩ := proxy_linear m
  obtain ⟨η,hη,B,hB,hb⟩ := bessel
  obtain ⟨ε,hε,he⟩ := chart_control m hη
  let D := R + ‖direction m‖
  have hD : 0 < D := by unfold D; positivity
  refine ⟨min δ (min (δ/R) (ε/D)),by positivity,2*(B+C),by positivity,?_⟩
  intro v x w a d hv hv3 hw hk ha had hd L
  simp only [le_min_iff] at hk
  let u := fun t : ℝ ↦ w • (v + t • direction m)
  have h3 (t : ℝ) : u t 3 = w*t := by
    have h : direction m 3 = 1 := by cases m <;> rfl
    simp [u,hv3,h]
  have hwin (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) :
      0 < 1 + u t 1 ∧ ‖chart m (u t)‖ * (1+|x|)^2 ≤ η := by
    have hv' : ‖v + t • direction m‖ ≤ D := by
      refine (norm_add_le _ _).trans (add_le_add hv ?_)
      rw [norm_smul,Real.norm_of_nonneg ht.1]
      exact mul_le_of_le_one_left (norm_nonneg _) ht.2
    apply he
    unfold u
    rw [norm_smul,Real.norm_of_nonneg hw.le,mul_right_comm]
    exact (mul_le_mul_of_nonneg_left hv' (by positivity)).trans ((le_div_iff₀ hD).mp hk.2.2)
  obtain ⟨S,hS⟩ := hl x v w hw hk.1
    ((mul_le_mul_of_nonneg_left hv (by positivity)).trans ((le_div_iff₀ hR).mp hk.2.1))
  have hz : 0 < 1 + (w • v) 1 := by simpa [u] using (hwin 0 ⟨le_rfl,zero_le_one⟩).1
  have hz' : (w • v) 3 = 0 := by simp [hv3]
  have hp (t : ℝ) (ht : 0 < t) (ht' : t ≤ 1) :
      |L t - L 0 - S*t| ≤ (B+C)*weight x*w^2*t^2 := by
    have hu : 0 < u t 3 := by rw [h3]; positivity
    obtain ⟨h1,hn⟩ := hwin t ⟨ht.le,ht'⟩
    have hlt : L t = actual (chart m (u t)) x - truth x := by
      change closedLog (chart m (u t)) x - _ = _
      rw [closedLog,chart_shape,ite_eq_right hu.ne']
    have hl0 : L 0 = proxy (chart m (w • v)) x - truth x := by
      simp [L,closedLog,chart_shape,hz']
    have hbe := hb _ x (show 0 < chart m (u t) 3 by rw [chart_shape]; exact hu) hn
    rw [chart_shape,h3,mul_pow] at hbe
    have hw' : 1 ≤ weight x := one_le_pow₀ (by simp)
    rw [hlt,hl0,sub_sub_sub_cancel_right]
    rw [show actual (chart m (u t)) x - proxy (chart m (w • v)) x - S*t =
      (actual (chart m (u t)) x - proxy (chart m (u t)) x) +
      (proxy (chart m (u t)) x - proxy (chart m (w • v)) x - S*t) by ring]
    refine (abs_add_le _ _).trans ?_
    rw [add_mul,add_mul,add_mul]
    refine add_le_add (hbe.trans ?_) (hS t ⟨ht.le,ht'⟩ h1 hu.le hz hz'.ge)
    rw [← mul_assoc]
    exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
      (le_mul_of_one_le_right hB.le hw') (sq_nonneg w)) (sq_nonneg t)
  rw [show 2*(B+C)*weight x*w^2*d^2 = 2*((B+C)*weight x*w^2)*d^2 by ring]
  have hw' : 0 ≤ weight x := by unfold weight; positivity
  exact NIGIGExpansion.chord_algebra ha had (by positivity) (hp a ha (had.trans hd))
    (hp d (ha.trans_le had) hd)

end Asymptotics.NIGNormalFit
