module

public import Asymptotics.Families.SkewTSymMeanChart

set_option linter.style.header false

/-! # Radial domination of the centered skew-t likelihood

Use the skew-normal score envelope on the face and the direct
Lipschitz bound only for changes of the reciprocal degrees of freedom.

## Deviations

Standard normal truth. No differentiability of the inverse cubic chart
at zero is assumed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (V N domain ell)
open Supp3STSymmetric (directPoint centeredEll efficientScore information scoreMoments)
open Singular.SkewNormal (truth direct_truth_mem truth_mem)
noncomputable section


open Supp3STDirectLip (localRadius localBound radius_pos local_box local_feasible)
local notation "p₀" => Twopiece3NormalDirect.truth truth

theorem direct_near :
    ∀ᶠ r in 𝓝 (0 : V), phys r ∈ Metric.closedBall p₀ (localRadius truth) ∧
      projected r ∈ Metric.closedBall p₀ (localRadius truth) := by
  have h := Metric.closedBall_mem_nhds p₀ (radius_pos direct_truth_mem)
  apply Eventually.and
  · exact phys_continuousAt_zero.tendsto (by rwa [phys_zero])
  exact projected_continuous.tendsto (by rwa [projected_zero])

theorem direct_lip :
    ∃ D ≥ (0 : ℝ), ∀ x : ℝ, ∀ q r : V,
      q ∈ Metric.closedBall p₀ (localRadius truth) →
      r ∈ Metric.closedBall p₀ (localRadius truth) → q ∈ domain → r ∈ domain →
      |ell x q - ell x r| ≤ D * (1 + x ^ 2) ^ 13 * ‖q - r‖ := by
  have hA : 1 ≤ localBound truth := by norm_num [localBound, truth]
  obtain ⟨D, hD, h⟩ := Supp3STDirectLip.polynomial_box_lipschitz
    (_root_.half_pos direct_truth_mem) hA
  refine ⟨D, hD, fun x q r hq hr hq' hr' ↦ ?_⟩
  obtain ⟨h₁, _, h₂, h₃, h₄⟩ := local_box direct_truth_mem hq
  obtain ⟨g₁, _, g₂, g₃, g₄⟩ := local_box direct_truth_mem hr
  exact h x q r hq' hr' h₁ g₁ h₂ g₂ h₃ g₃
    (h₄.trans (by norm_num)) (g₄.trans (by norm_num))

theorem on_face :
    ∃ C ≥ (0 : ℝ), ∀ᶠ r in 𝓝 (0 : V), ∀ x : ℝ,
      |ell x (projected r) - obj x 0| ≤ C * (1 + x ^ 2) ^ 13 * ‖r‖ := by
  obtain ⟨ρ, hρ, hb⟩ := Singular.SkewNormal.localBox_ball
  obtain ⟨C, hc, he⟩ := Singular.SkewNormal.fullScore_polynomial_envelope
  refine ⟨C * 2 ^ 6 * ‖adjust‖, by positivity, ?_⟩
  have h : ∀ᶠ r in 𝓝 (0 : V), ctr r ∈ Metric.closedBall truth ρ :=
    continuous_ctr.continuousAt.tendsto
      (by rw [ctr_zero]; exact Metric.closedBall_mem_nhds truth hρ)
  filter_upwards [h] with r hr x
  have h₁ := Singular.SkewNormal.logContrast_bound hρ hb he x (ctr r - truth)
    (by rwa [← dist_eq_norm])
  rw [add_sub_cancel] at h₁
  have eq (q : V) (hq : ctr q ∈ Singular.SkewNormal.centeredDomain) :
      ell x (projected q) = Singular.SkewNormal.logDensity x (ctr q) :=
    Supp3STSymmetric.centerLine_eq hq x
  rw [obj, phys_zero, ← projected_zero,
    eq _ (Singular.SkewNormal.localBox_subset (hb hr)), eq _ zero_mem.1, ctr_zero]
  have hW : (1 + |x|) ^ 6 ≤ 2 ^ 6 * (1 + x ^ 2) ^ 13 := by
    have hu : 1 + |x| ≤ 2 * (1 + x ^ 2) := by
      nlinarith [sq_abs x, sq_nonneg (|x| - 1)]
    refine (pow_le_pow_left₀ (by positivity) hu 6).trans ?_
    rw [mul_pow]
    exact mul_le_mul_of_nonneg_left
      (pow_le_pow_right₀ (le_add_of_nonneg_right (sq_nonneg _)) (by norm_num)) (by positivity)
  refine h₁.trans ((mul_le_mul (mul_le_mul_of_nonneg_left hW hc.le)
    (ctr_bound r) (norm_nonneg _) (by positivity)).trans_eq ?_)
  ring

theorem radial_bound :
    ∃ C ≥ (0 : ℝ), ∃ ρ > (0 : ℝ), ∀ r ∈ space, ‖r‖ ≤ ρ →
      phys r ∈ Metric.closedBall p₀ (localRadius truth) ∧
        ∀ x : ℝ, |obj x r - obj x 0| ≤ C * (1 + x ^ 2) ^ 13 * ‖r‖ := by
  obtain ⟨C, hC, hf⟩ := on_face
  obtain ⟨D, hD, hd⟩ := direct_lip
  obtain ⟨ρ, hρ, h⟩ := Metric.mem_nhds_iff.mp (direct_near.and hf)
  refine ⟨D + C, by positivity, ρ / 2, by positivity, fun r hr hn ↦ ?_⟩
  obtain ⟨⟨h₁, h₂⟩, h₃⟩ := h (Metric.mem_ball.mpr (by simpa using hn.trans_lt (half_lt_self hρ)))
  refine ⟨h₁, fun x ↦ ?_⟩
  have hp : projected r ∈ domain := local_feasible direct_truth_mem h₂
    (by simp [projected, directPoint, Twopiece3NormalDirect.truth])
  have h₄ := hd x _ _ h₁ h₂ (phys_mem hr) hp
  rw [projected_distance] at h₄
  have h₅ := h₄.trans (mul_le_mul_of_nonneg_left (coord_bound r) (by positivity))
  rw [add_mul, add_mul]
  exact (abs_sub_le _ (ell x (projected r)) _).trans (add_le_add h₅ (h₃ x))

theorem radial_score_bound (x : ℝ) {ρ B : ℝ} (hρ : 0 < ρ) (hB : 0 ≤ B)
    (h : ∀ r ∈ space, ‖r‖ ≤ ρ → |obj x r - obj x 0| ≤ B * ‖r‖) :
    ‖efficientScore x‖ ≤ B := by
  let g := efficientScore x
  by_cases hg : g = 0
  · change ‖g‖ ≤ B
    rwa [hg, norm_zero]
  let v := if 0 ≤ g 3 then g else -g
  have hv : 0 ≤ v 3 := by
    unfold v
    split_ifs with h'
    · exact h'
    simpa using neg_nonneg.mpr (le_of_not_ge h')
  have hvn : ‖v‖ = ‖g‖ := by unfold v; split_ifs <;> simp
  have hvi : |⟪g, v⟫| = ‖g‖ ^ 2 := by
    unfold v
    split_ifs <;> simp
  have hd : HasDerivAt (fun t : ℝ ↦ obj x (t • v)) ⟪g, v⟫ 0 := by
    have ht : HasDerivAt (fun t : ℝ ↦ t • v) v 0 := by
      simpa only [id_eq, one_smul] using (hasDerivAt_id (0 : ℝ)).smul_const v
    have h₀ : HasFDerivAt (obj x) (innerSL ℝ g) ((0 : ℝ) • v) := by
      rw [zero_smul]
      exact obj_derivative x
    exact h₀.comp_hasDerivAt 0 ht
  have hlim : Tendsto (fun t : ℝ ↦ |(obj x (t • v) - obj x 0) / t|)
      (𝓝[>] 0) (𝓝 |⟪g, v⟫|) := by
    simpa [smul_eq_mul, div_eq_mul_inv, mul_comm] using hd.tendsto_slope_zero_right.abs
  obtain ⟨δ, hδ, he⟩ := halfball
  have ht : ∀ᶠ t : ℝ in 𝓝[>] 0, ‖t • v‖ < min ρ δ := by
    have hc : ContinuousAt (fun t : ℝ ↦ ‖t • v‖) 0 := by fun_prop
    exact (hc.tendsto.mono_left nhdsWithin_le_nhds).eventually
      (gt_mem_nhds (by simpa using lt_min hρ hδ))
  have hlast : |⟪g, v⟫| ≤ B * ‖v‖ := by
    refine le_of_tendsto hlim ?_
    filter_upwards [ht, self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t ht ht'
    have hp : 0 < t := ht'
    obtain ⟨htρ, htδ⟩ := lt_min_iff.mp ht
    have hm := he _ (by simpa using htδ.le : t • v ∈ Metric.closedBall (0 : V) δ)
      (show 0 ≤ t * v 3 from mul_nonneg hp.le hv)
    rw [abs_div, abs_of_pos hp]
    apply (div_le_iff₀ hp).mpr
    refine (h _ hm htρ.le).trans_eq ?_
    rw [norm_smul, Real.norm_of_nonneg hp.le]
    ring
  rw [hvi, hvn, sq] at hlast
  exact le_of_mul_le_mul_right hlast (norm_pos_iff.mpr hg)

end
end Asymptotics.SkewTSym
end
