module

public import Asymptotics.Families.FKMLRegularUpper
public import Asymptotics.Convex.Quadratic
import all Asymptotics.Families.FKMLRegularTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Local exclusion for the regular FKML likelihood

## Deviations
Issue #114. The comparison is with the true likelihood. This module
handles a deterministic neighborhood, before global consistency is used.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart}

private theorem tail_upper (s : IIDSample P unitLaw)
    (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) {ε : ℝ} (he : 0 < ε) :
    ∃ d > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ t ≤ d,
      ∀ h : ScoreSpace, ‖h‖ ≤ 1 → move q h ∈ domain →
      (∀ i < n, 0 < density (physical q (s.obs i ω)) (move q h)) →
      ∑ i ∈ Finset.range n, outside t (residual q h) (s.obs i ω) ≤ n * (ε * ‖h‖ ^ 2) := by
  obtain ⟨B, hm, hi, hn, δ, hδ, H⟩ := upper_tails hs ha hb
  obtain ⟨d, hd, _, hb'⟩ := tail_mean s hm hi hn he
  refine ⟨min d δ, lt_min hd hδ, ?_⟩
  filter_upwards [hb', sample_interior s] with ω hω hu
  filter_upwards [hω, eventually_gt_atTop (0 : ℕ)] with n hB hn' t ht h hh hq hf
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  have hb'' := hB t (ht.trans (min_le_left _ _))
  rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn0] at hb''
  calc
    _ ≤ ∑ i ∈ Finset.range n, ‖h‖ ^ 2 * outside t B (s.obs i ω) := by
      apply Finset.sum_le_sum
      intro i hi'
      by_cases hp : s.obs i ω ∈ core t
      · simp [outside, hp]
      simp only [outside, indicator_of_mem (mem_compl hp)]
      have htd := ht.trans (min_le_right _ _)
      exact H _ (hu i) (fun hz ↦ hp (Icc_subset_Icc htd (sub_le_sub_left htd 1) hz))
        h hh hq (hf i (Finset.mem_range.mp hi'))
    _ ≤ _ := by
      rw [← Finset.mul_sum]
      exact (mul_le_mul_of_nonneg_left hb''.le (sq_nonneg _)).trans_eq (by ring)

theorem local_penalty (s : IIDSample P unitLaw)
    (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ r > (0 : ℝ), ∃ k > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ h : ScoreSpace, ‖h‖ ≤ r → move q h ∈ domain →
      (∀ i < n, 0 < density (physical q (s.obs i ω)) (move q h)) →
      ∑ i ∈ Finset.range n, residual q h (s.obs i ω) ≤ -(n * (k * ‖h‖ ^ 2)) := by
  have hpos (v : ScoreSpace) (hv : v ≠ 0) : 0 < ⟪fisherOperator q v, v⟫ := by
    rw [real_inner_comm, fisherOperator, Matrix.inner_toEuclideanCLM]
    simpa using (information_posDef ha hb).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  obtain ⟨k,hk,hbound⟩ := exists_quadratic_lower_bound _ hpos
  have he : 0 < k / 8 := by positivity
  obtain ⟨d, hd, ht⟩ := tail_upper s hs ha hb he
  obtain ⟨t, hp, htd, hj⟩ := choose_core (regular_hessian_integrable hs ha hb) hd he
  have hsub : core t ⊆ Ioo (0 : ℝ) 1 :=
    fun _ h ↦ ⟨hp.trans_le h.1, h.2.trans_lt (sub_lt_self _ hp)⟩
  obtain ⟨r, hr, hc⟩ := central_uniform s hs isCompact_Icc hsub he
  refine ⟨min r 1, lt_min hr zero_lt_one, k / 8, he, ?_⟩
  filter_upwards [ht, hc] with ω htail hcen
  filter_upwards [htail, hcen, eventually_gt_atTop (0 : ℕ)] with n hn hC hn' h hh hq hf
  have h₁ := hn t htd h (hh.trans (min_le_right _ _)) hq hf
  have h₂ := (abs_le.mp (hC h (hh.trans (min_le_left _ _)))).2
  let D := centerMean q (core t) - meanHessian q
  have h₃ : ⟪D h, h⟫ ≤ k / 8 * ‖h‖ ^ 2 := by
    refine (real_inner_le_norm _ _).trans ?_
    rw [sq, ← mul_assoc]
    exact mul_le_mul_of_nonneg_right ((D.le_opNorm h).trans
      (mul_le_mul_of_nonneg_right hj.le (norm_nonneg h))) (norm_nonneg h)
  simp only [D, information_identity hs ha hb, sub_apply, neg_apply, inner_sub_left,
    inner_neg_left] at h₃
  rw [split_sum s hn' ω h t]
  unfold core at h₁ h₃ ⊢
  have h₄ : centralError s q (Icc t (1 - t)) n ω h +
      ⟪centerMean q (Icc t (1 - t)) h, h⟫ / 2 ≤ -2 * (k / 8 * ‖h‖ ^ 2) := by
    linarith only [h₂, h₃, hbound h, mul_nonneg hk.le (sq_nonneg ‖h‖)]
  linarith only [h₁, mul_le_mul_of_nonneg_left h₄ (Nat.cast_nonneg (α := ℝ) n)]

/-- Every competitive point in one fixed ball satisfies a pathwise
root-n bound. This does not require a measurable choice of competitor. -/
theorem local_radius (s : IIDSample P unitLaw)
    (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ r > (0 : ℝ), ∃ k > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ h : ScoreSpace, ‖h‖ ≤ r → move q h ∈ domain →
      (∀ i < n, 0 < density (physical q (s.obs i ω)) (move q h)) →
      (∑ i ∈ Finset.range n, logAt q (s.obs i ω) 0) ≤
        ∑ i ∈ Finset.range n, logAt q (s.obs i ω) h →
      k * ‖√(n : ℝ) • h‖ ≤ ‖normalizedScore s (scoreVector q.2.1 q.2.2) n ω‖ := by
  obtain ⟨r, hr, k, hk, ht⟩ := local_penalty s hs ha hb
  refine ⟨r, hr, k, hk, ?_⟩
  filter_upwards [ht] with ω hω
  filter_upwards [hω, eventually_gt_atTop (0 : ℕ)] with n hn hn' h hh hq hf hfit
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  have H := hn h hh hq hf
  simp only [residual, Finset.sum_sub_distrib, ← sum_inner] at H
  let S := ∑ i ∈ Finset.range n, scoreVector q.2.1 q.2.2 (s.obs i ω)
  have hb' : (n : ℝ) * (k * ‖h‖ ^ 2) ≤ ‖S‖ * ‖h‖ := by
    refine le_trans ?_ (real_inner_le_norm S h)
    unfold S
    linarith only [H, hfit]
  by_cases hz : h = 0
  · simp [hz]
  rw [normalizedScore, norm_smul, norm_smul, Real.norm_of_nonneg (by positivity),
    Real.norm_of_nonneg (by positivity), inv_mul_eq_div, le_div_iff₀ (by positivity)]
  apply le_of_mul_le_mul_right _ (norm_pos_iff.mpr hz)
  rw [show k * (√(n : ℝ) * ‖h‖) * √(n : ℝ) * ‖h‖ =
    n * (k * ‖h‖ ^ 2) by ring_nf; rw [Real.sq_sqrt hn0.le]; ring]
  exact hb'

end Asymptotics.FKMLRegular
