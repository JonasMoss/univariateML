module

public import Asymptotics.Families.EdgeLineFit
import Mathlib.Analysis.Calculus.ContDiff.RCLike

set_option linter.style.header false

/-! # Moving a constrained trial to the first observation

At a fixed trial shape, local Lipschitz continuity bounds the change in
log broad scale by a constant times the sum of the narrow width and the
distance from the join to first contact. Thus a sufficiently small
scale slope leaves a strict likelihood margin.

## Deviations

Only bounded scaled windows are considered. The competitor preserves
the trial shape and has zero narrow width.
-/

public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

variable {v c μ : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

theorem LineChart.contact_cost (h : LineChart v S G) (hc : 0 < c) (hμ : 0 < μ) :
    ∃ ε > 0, ∀ e > (0 : ℝ), ∀ B > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ D A Y : ℝ,
      ∀ r : JointParam, |D| ≤ B → 0 ≤ A → A ≤ B → |Y| ≤ B → ‖r‖ ≤ B →
      S (D / (n * c)) (A / n) (jointTrial v n r) →
      ∃ t : JointParam, jointTrial v n t 1 = jointTrial v n r 1 ∧
        S (Y / (n * c)) 0 (jointTrial v n t) ∧ |t 0 / sqrt n| ≤ e ∧
        n * ε * |r 0 / sqrt n - t 0 / sqrt n| ≤ A / 8 + μ * |D - Y| := by
  let p : LinePoint := ((0,0),v)
  obtain ⟨K, U, hU, hK⟩ :=
    (h.2.1.of_le (show 1 ≤ (2 : WithTop ℕ∞) by norm_num)).exists_lipschitzOnWith
  let ε := min (1 / 8) (μ * c) / ((K : ℝ) + 1)
  have hε : 0 < ε := by unfold ε; positivity
  have hsmall : ε * K ≤ min (1 / 8) (μ * c) :=
    (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right zero_le_one) hε.le).trans_eq
      (div_mul_cancel₀ _ (by positivity))
  refine ⟨ε, hε, ?_⟩
  intro e he B hB
  let q : LinePoint → JointParam := fun z ↦ WithLp.toLp 2 ![G z, z.2]
  have hq : ContinuousAt q p := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp'
    apply continuousAt_pi.mpr
    intro i
    fin_cases i
    · exact h.2.1.continuousAt
    · exact continuousAt_snd
  have ht : Tendsto (fun z : LinePoint ↦ (z.1, q z)) (𝓝 p)
      (𝓝 ((0,0), (jointPoint v).truth)) := by
    have ht := continuousAt_fst.prodMk_nhds hq
    simpa only [p, q, h.1, jointPoint] using ht
  have hg : ∀ᶠ z in 𝓝 p, |G z| < e :=
    h.2.1.continuousAt.abs.eventually (gt_mem_nhds (by simpa [h.1] using he))
  obtain ⟨η, hη, hnear⟩ := Metric.eventually_nhds_iff.mp
    ((show ∀ᶠ z in 𝓝 p, z ∈ U from hU).and (hg.and (ht.eventually h.2.2)))
  obtain ⟨ρ, hρ, heq⟩ := Metric.eventually_nhds_iff.mp h.2.2
  let β := min η ρ
  have hβ : 0 < β := lt_min hη hρ
  have hd : Tendsto (fun n : ℕ ↦ (B / c) / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have ha : Tendsto (fun n : ℕ ↦ B / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have hr : Tendsto (fun n : ℕ ↦ B / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [eventually_gt_atTop 0, hd.eventually (gt_mem_nhds hβ),
    ha.eventually (gt_mem_nhds hβ), hr.eventually (gt_mem_nhds hβ)]
      with n hn hd' ha' hr' D A Y r hD hA hAB hY hrB hS
  have hn' : 0 < (n : ℝ) := by positivity
  have hjoin (z : ℝ) (hz : |z| ≤ B) : |z / (n * c)| < β := by
    rw [abs_div, abs_of_pos (by positivity : 0 < (n : ℝ) * c), mul_comm (n : ℝ) c, ← div_div]
    exact (div_le_div_of_nonneg_right (div_le_div_of_nonneg_right hz hc.le) hn'.le).trans_lt hd'
  have ha₀ := div_nonneg hA hn'.le
  have ha₁ : A / n < β := (div_le_div_of_nonneg_right hAB hn'.le).trans_lt ha'
  have hr₁ : dist (jointTrial v n r) (jointPoint v).truth < β := by
    rw [dist_eq_norm, jointTrial_norm]
    exact (div_le_div_of_nonneg_right hrB (sqrt_nonneg _)).trans_lt hr'
  let P : LinePoint := ((D / (n * c), A / n), jointTrial v n r 1)
  let Q : LinePoint := ((Y / (n * c), 0), jointTrial v n r 1)
  have hshape : |jointTrial v n r 1 - v| < β := by
    rw [jointTrial_one, add_sub_cancel_left, abs_div, abs_of_nonneg (sqrt_nonneg _)]
    exact (div_le_div_of_nonneg_right ((PiLp.norm_apply_le r 1).trans hrB)
      (sqrt_nonneg _)).trans_lt hr'
  have hP : dist P p < β := by
    simp only [P, p, Prod.dist_eq, Real.dist_eq, sub_zero, abs_of_nonneg ha₀]
    exact max_lt (max_lt (hjoin D hD) ha₁) hshape
  have hQ : dist Q p < β := by
    simp only [Q, p, Prod.dist_eq, Real.dist_eq, sub_zero, abs_zero]
    exact max_lt (max_lt (hjoin Y hY) hβ) hshape
  have hp : dist ((D / (n * c), A / n), jointTrial v n r) ((0,0), (jointPoint v).truth) < β := by
    rw [Prod.dist_eq, Prod.dist_eq, Real.dist_eq, Real.dist_eq, sub_zero, sub_zero,
      abs_of_nonneg ha₀]
    exact max_lt (max_lt (hjoin D hD) ha₁) hr₁
  have hG : r 0 / sqrt n = G P := by
    rw [← jointTrial_zero v]
    exact (heq (hp.trans_le (min_le_right ..)) ha₀).mp hS
  obtain ⟨hQ', hGQ, hchart⟩ := hnear (hQ.trans_le (min_le_left ..))
  let t : JointParam := WithLp.toLp 2 ![sqrt n * G Q, r 1]
  have ht₀ : t 0 / sqrt n = G Q := mul_div_cancel_left₀ _ (by positivity : sqrt n ≠ 0)
  have ht₁ : jointTrial v n t 1 = jointTrial v n r 1 := by rw [jointTrial_one, jointTrial_one]; rfl
  have heQt : jointTrial v n t = q Q := by
    ext i
    fin_cases i
    · change jointTrial v n t 0 = G Q
      rw [jointTrial_zero]
      exact ht₀
    · exact ht₁
  refine ⟨t, ht₁, ?_, ht₀.symm ▸ hGQ.le, ?_⟩
  · rw [heQt]
    exact (hchart le_rfl).mpr rfl
  rw [ht₀, hG, ← Real.dist_eq]
  have hdist : dist P Q ≤ |D - Y| / (n * c) + A / n := by
    have hh : 0 ≤ |D - Y| / (n * c) := by positivity
    simp only [P, Q, Prod.dist_eq, Real.dist_eq, sub_self, abs_zero, sub_zero,
      ← sub_div, abs_div, abs_of_pos (mul_pos hn' hc), abs_of_nonneg ha₀]
    exact max_le (max_le (le_add_of_nonneg_right ha₀) (le_add_of_nonneg_left hh))
      (add_nonneg hh ha₀)
  have h₁ := (hK.dist_le_mul P (hnear (hP.trans_le (min_le_left ..))).1 Q hQ').trans
    (mul_le_mul_of_nonneg_left hdist K.coe_nonneg)
  refine (mul_le_mul_of_nonneg_left h₁ (by positivity : 0 ≤ (n : ℝ) * ε)).trans ?_
  rw [show n * ε * (K * (|D - Y| / (n * c) + A / n)) =
      ε * K * A + (ε * K / c) * |D - Y| by field_simp; ring]
  apply add_le_add
  · rw [div_eq_mul_one_div, mul_comm A]
    exact mul_le_mul_of_nonneg_right (hsmall.trans (min_le_left ..)) hA
  exact mul_le_mul_of_nonneg_right ((div_le_iff₀ hc).mpr (hsmall.trans (min_le_right ..)))
    (abs_nonneg _)

end Asymptotics.ThinEdge
