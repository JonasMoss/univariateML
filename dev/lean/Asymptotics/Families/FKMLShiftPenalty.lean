module

public import Asymptotics.Families.FKMLMixedDrift
public import Asymptotics.Families.FKMLSlowLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Quadratic penalty for moving a fractional FKML endpoint

## Deviations
Issue #114. Both probabilities must be near the fractional end. The
opposite shape is fixed in this comparison and may be nonpositive.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.FKMLFractionalDensity (curvature logDensity)
namespace Asymptotics.FKMLMixed

local notation "A" => FKMLFractionalDensity.score

variable {t r p u d c : ℝ} {q : Chart}

private theorem near_curvature (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    ∃ c > (0 : ℝ), ∃ d ∈ Ioo (0 : ℝ) 1, ∀ p ∈ Ioo (0 : ℝ) d,
      curvature t r p + 2 * c / (gap t r p) ^ 2 ≤ 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hb : 0 < 1 / t - 1 := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  let B (p : ℝ) := (p ^ t + t * (2 * p)) ^ (1 / t - 1)
  have hc : ContinuousAt B 0 := by
    have h₁ : ContinuousAt (fun p : ℝ ↦ p ^ t) 0 :=
      (Real.continuous_rpow_const ht0.le).continuousAt
    exact (Real.continuous_rpow_const hb.le).continuousAt.comp
      (h₁.add (continuousAt_const.mul (continuousAt_const.mul continuousAt_id)))
  have hB : B 0 = 0 := by
    simp only [B, zero_rpow ht0.ne', mul_zero, add_zero, zero_rpow hb.ne']
  have he := hc.tendsto.eventually_lt_const
    (show B 0 < (1 / t - 1) / 14800 by rw [hB]; positivity)
  obtain ⟨δ, (hδ : 0 < δ), hδ'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (eventually_nhdsWithin_of_eventually_nhds he)
  refine ⟨(1 / t - 1) / 4, by positivity, min δ (1 / 2),
    ⟨by positivity, (min_le_right _ _).trans_lt (by norm_num)⟩, ?_⟩
  intro p hp
  obtain ⟨hpδ, hp'⟩ := lt_min_iff.mp hp.2
  have hg := (rpow_pos_of_pos hp.1 t).trans_le
    (power_le_gap ht0 hr ⟨hp.1.le, by linarith⟩)
  have hbd : gap t r p ^ (1 / t - 1) < (1 / t - 1) / 14800 :=
    (rpow_le_rpow hg.le (gap_le_power_add ht0 hr ⟨hp.1.le, hp'.le⟩) hb.le).trans_lt
      (hδ' ⟨hp.1, hpδ⟩)
  have h : curvature t r p + (1 / t - 1) / (gap t r p) ^ 2 ≤
      7400 * gap t r p ^ (1 / t - 3) :=
    (le_abs_self _).trans (FKMLFractionalDensity.curvature_error ht hr ⟨hp.1, hp'.le⟩)
  rw [show 1 / t - 3 = 1 / t - 1 - 2 by ring, rpow_sub hg, rpow_two,
    ← mul_div_assoc] at h
  have hpos := sq_pos_of_pos hg
  have h' : 7400 * gap t r p ^ (1 / t - 1) / (gap t r p) ^ 2 ≤
      ((1 / t - 1) / 2) / (gap t r p) ^ 2 :=
    div_le_div_of_nonneg_right (by linarith) hpos.le
  convert sub_nonpos.mpr (h.trans h') using 1
  ring

private theorem log_at_zero (hq : q ∈ domain) (hp : p ∈ Ioo (0 : ℝ) 1) :
    logAt q p 0 = logDensity q.2.1 q.2.2 p - log q.1.2 := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  rw [logAt, move_zero, density_on hq hp, FKMLGlobal.weight, log_inv,
    log_mul hq.1.ne' (by positivity), logDensity]
  ring

/-- With the target probability fixed, differentiate the penalized
tangent line as its point of tangency varies. -/
private theorem tangent_bound (ht : 0 < t) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hc : 0 < c) (hd : d < 1)
    (hcurv : ∀ v ∈ Ioo (0 : ℝ) d, curvature t r v + 2 * c / (gap t r v) ^ 2 ≤ 0)
    (hp : p ∈ Ioo (0 : ℝ) d) (hu : u ∈ Ioo (0 : ℝ) d) :
    let g := gap t r
    logDensity t r u - logDensity t r p ≤ A t r p * (g u - g p) -
      c * ((g u - g p) / max (g u) (g p)) ^ 2 := by
  let g := gap t r
  let M := max (g u) (g p)
  let K := c / M ^ 2
  let F (v : ℝ) := logDensity t r v + A t r v * (g u - g v) - K * (g u - g v) ^ 2
  let D (v : ℝ) := (curvature t r v + 2 * K) * jac t r v * (g u - g v)
  have hv (v : ℝ) (h : v ∈ Ioo (0 : ℝ) d) : v ∈ Ioo (0 : ℝ) 1 :=
    ⟨h.1, h.2.trans hd⟩
  have hder (v : ℝ) (h : v ∈ Ioo (0 : ℝ) d) : HasDerivAt F (D v) v := by
    have hg := (gap_deriv (r := r) ht (hv _ h)).const_sub (g u)
    have hs : HasDerivAt (A t r) (curvature t r v * jac t r v) v :=
      FKMLFractionalDensity.curvature_derivative ht (hv _ h)
    have hl : HasDerivAt (logDensity t r) (A t r v * jac t r v) v :=
      (FKMLFractionalDensity.score_derivative ht (hv _ h)).2.2
    convert (hl.add (hs.mul hg)).sub ((hg.pow 2).const_mul K) using 1
    dsimp [D, g]
    ring
  have hbound (v : ℝ) (h : v ∈ Ioo (0 : ℝ) d) (hle : g v ≤ M) :
      (curvature t r v + 2 * K) * jac t r v ≤ 0 := by
    have hv' := hv v h
    have hg : 0 < g v :=
      (rpow_pos_of_pos hv'.1 t).trans_le (power_le_gap ht hr ⟨hv'.1.le, hv'.2⟩)
    apply mul_nonpos_of_nonpos_of_nonneg _ (jac_pos ht hv').le
    unfold K
    rw [← mul_div_assoc]
    exact (add_le_add_right (div_le_div_of_nonneg_left (by positivity)
      (by positivity) (pow_le_pow_left₀ hg.le hle 2)) _).trans (hcurv v h)
  have hm := (gap_strictMonoOn ht r).monotoneOn
  have hmin : F u ≤ F p := by
    rcases lt_trichotomy p u with hpu|hpu|hpu
    · have hsub : Icc p u ⊆ Ioo (0 : ℝ) d :=
        fun _ h ↦ ⟨hp.1.trans_le h.1, h.2.trans_lt hu.2⟩
      obtain ⟨v, h, he⟩ := exists_hasDerivAt_eq_slope F D hpu
        (fun v h ↦ (hder v (hsub h)).continuousAt.continuousWithinAt)
        (fun v h ↦ hder v (hsub (Ioo_subset_Icc_self h)))
      have hv' := hsub (Ioo_subset_Icc_self h)
      have hgu := hm (hv v hv') (hv u hu) h.2.le
      have hn : D v ≤ 0 := mul_nonpos_of_nonpos_of_nonneg
        (hbound v hv' (hgu.trans (le_max_left _ _))) (sub_nonneg.mpr hgu)
      rw [he, div_le_iff₀ (sub_pos.mpr hpu), zero_mul, sub_nonpos] at hn
      exact hn
    · exact le_of_eq (congrArg F hpu.symm)
    have hsub : Icc u p ⊆ Ioo (0 : ℝ) d :=
      fun _ h ↦ ⟨hu.1.trans_le h.1, h.2.trans_lt hp.2⟩
    obtain ⟨v, h, he⟩ := exists_hasDerivAt_eq_slope F D hpu
      (fun v h ↦ (hder v (hsub h)).continuousAt.continuousWithinAt)
      (fun v h ↦ hder v (hsub (Ioo_subset_Icc_self h)))
    have hv' := hsub (Ioo_subset_Icc_self h)
    have hgp := hm (hv v hv') (hv p hp) h.2.le
    have hn : 0 ≤ D v := mul_nonneg_of_nonpos_of_nonpos
      (hbound v hv' (hgp.trans (le_max_right _ _)))
      (sub_nonpos.mpr (hm (hv u hu) (hv v hv') h.1.le))
    rw [he, le_div_iff₀ (sub_pos.mpr hpu), zero_mul, sub_nonneg] at hn
    exact hn
  change logDensity t r u - logDensity t r p ≤ A t r p * (g u - g p) -
    c * ((g u - g p) / M) ^ 2
  simp only [F, sub_self, mul_zero, zero_pow (by decide : 2 ≠ 0), add_zero, sub_zero] at hmin
  rw [div_pow, show c * ((g u - g p) ^ 2 / M ^ 2) = K * (g u - g p) ^ 2 by unfold K; ring]
  linarith only [hmin]

theorem shift_penalty (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ u ∈ Ioo (0 : ℝ) d,
      let g := gap q.2.1 q.2.2
      logAt q u 0 - logAt q p 0 ≤ A q.2.1 q.2.2 p * (g u - g p) -
        c * ((g u - g p) / max (g u) (g p)) ^ 2 := by
  have hr' : q.2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  obtain ⟨c, hc, d, hd, h⟩ := near_curvature ht hr'
  refine ⟨c, hc, d, hd.1, fun p hp u hu ↦ ?_⟩
  dsimp only
  rw [log_at_zero hq ⟨hu.1, hu.2.trans hd.2⟩, log_at_zero hq ⟨hp.1, hp.2.trans hd.2⟩,
    sub_sub_sub_cancel_right]
  exact tangent_bound (by linarith [ht.1]) hr' hc hd.2 h hp hu

end Asymptotics.FKMLMixed
