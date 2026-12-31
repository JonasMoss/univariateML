module

public import Asymptotics.Families.PearsonIVInverseFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The inverse gamma closure for moving Pearson IV powers

The supported kernel extends continuously in the power. At the
threshold the next larger power bounds the possible spike. A
uniformly bounded modal value and the tail at a slightly smaller
power allow dominated convergence for the normalization.

## Deviations

The limiting power is finite and strictly above one half.
The Gaussian and lower power endpoints are analyzed separately.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

open Inverse
variable {ι : Type*} {l : Filter ι} {D W M T N Y : ι → ℝ} {n : ℕ} {x : Fin n → ℝ}
variable {m d e w t y B : ℝ}

theorem factor_limit (hm : Tendsto M l (𝓝 m)) (hd : Tendsto D l (𝓝[>] 0))
    (hw : Tendsto W l (𝓝 w)) (hp : ∀ᶠ i in l, 0 < W i)
    (hy : Tendsto Y l (𝓝 y)) (hne : y = 0 → 0 < w) :
    Tendsto (fun i ↦ factor (M i) (D i) (W i) (Y i)) l (𝓝 (endpoint m w y)) := by
  have hq : Tendsto (fun i ↦ (D i * W i)^2 + Y i^2) l (𝓝 (y^2)) := by
    simpa using (((tendsto_nhds_of_tendsto_nhdsWithin hd).mul hw).pow 2).add (hy.pow 2)
  by_cases h : y = 0
  · subst y
    have ht := Inverse.factor_limit hd hw hp hy hne (m+1)
    rw [endpoint,ite_eq_right (lt_irrefl _)] at ht ⊢
    apply squeeze_zero' (.of_forall fun _ ↦ (exp_pos _).le) _ ht
    filter_upwards [hq.eventually (eventually_lt_nhds (by norm_num : (0:ℝ)^2 < 1)),
      hm.eventually (eventually_lt_nhds (lt_add_one _))] with i hq' hm'
    unfold factor
    rw [exp_le_exp,sub_le_sub_iff_right]
    exact mul_le_mul_of_nonneg_left hm'.le
      (neg_nonneg.mpr (Real.log_nonpos (by positivity) hq'.le))
  have hh := ((hq.log (by positivity)).neg.mul (hm.sub_const m)).rexp
  have hl := (Inverse.factor_limit hd hw hp hy hne m).mul hh
  rw [sub_self,mul_zero,exp_zero,mul_one] at hl
  apply hl.congr'
  filter_upwards with i
  rw [factor,factor,← exp_add]
  congr 1
  ring

theorem Z_limit [l.IsCountablyGenerated] (hm : Tendsto M l (𝓝 m))
    (hd : Tendsto D l (𝓝[>] 0)) (hm' : 1 / 2 < m) :
    Tendsto (fun i ↦ Z (M i) (D i)) l (𝓝 (Z₀ m)) := by
  obtain ⟨a,ha,ham⟩ := exists_between hm'
  have ha' : 0 < a := by linarith
  have hh : 0 < 2 * m := by linarith
  have hr := (tendsto_const_nhds (x := (1:ℝ))).div (hm.const_mul 2) hh.ne'
  have hl := factor_limit hm hd tendsto_const_nhds (.of_forall fun _ ↦ one_pos)
    hr (fun _ ↦ one_pos)
  let K := endpoint m 1 (1/(2*m)) + 1
  have hk : 0 < K := by
    unfold K endpoint
    split <;> positivity
  let R := log 2 * a
  let A := K * exp R + exp R
  have hR : 0 < exp R := exp_pos _
  have hdp : ∀ᶠ i in l, 0 < D i := hd.eventually self_mem_nhdsWithin
  refine tendsto_integral_filter_of_dominated_convergence (F := fun i ↦ factor (M i) (D i) 1)
    (fun y ↦ kernel a 0 y * A) ?_ ?_ ((kernel_integrable ha 0).mul_const A)
    (ae_of_all _ fun y ↦ factor_limit hm hd tendsto_const_nhds (.of_forall fun _ ↦ one_pos)
      (tendsto_const_nhds (x := y)) (fun _ ↦ one_pos))
  · filter_upwards [hdp] with i hi
    have hc : Continuous (factor (M i) (D i) 1) := by
      unfold factor gap
      fun_prop (disch := intro y; positivity)
    exact hc.aestronglyMeasurable
  filter_upwards [hdp,hm.eventually (eventually_gt_nhds ham),
    hl.eventually (eventually_lt_nhds (lt_add_one _))] with i hi hm₁ hb
  refine ae_of_all _ fun y ↦ ?_
  have hpos : 0 < kernel a 0 y := exp_pos _
  rw [Real.norm_of_nonneg (show 0 ≤ factor (M i) (D i) 1 y from (exp_pos _).le)]
  rcases le_total (y^2) 1 with hy|hy
  · refine (factor_peak (ha.trans hm₁) hi y).trans (hb.le.trans ?_)
    have h1 : 1 ≤ kernel a 0 y * exp R := by
      rw [kernel,tilt,← exp_add]
      apply one_le_exp
      unfold R
      linarith [mul_le_mul_of_nonneg_right (log_le_log (by positivity)
        (show 1+y^2 ≤ 2 by linarith)) ha'.le]
    change K ≤ _
    unfold A
    nlinarith [mul_le_mul_of_nonneg_left h1 hk.le,mul_pos hpos hR]
  refine le_trans ?_ (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (mul_pos hk hR).le)
    hpos.le)
  unfold factor kernel tilt R
  rw [← exp_add,exp_le_exp,mul_one]
  have hu := log_le_log (by positivity) (show 1+y^2 ≤ (D i^2 + y^2)*2 by
    nlinarith [sq_nonneg (D i)])
  rw [log_mul (by positivity) (by norm_num)] at hu
  have hv := log_nonneg (show 1 ≤ D i^2 + y^2 by nlinarith [sq_nonneg (D i)])
  linarith [mul_le_mul_of_nonneg_right hu ha'.le,
    mul_le_mul_of_nonneg_left hm₁.le hv,gap_pos hi 1 y]

end Power

end
end Asymptotics.PearsonIV.Mixed
end
