module

public import Asymptotics.Families.FKMLScaleOnly
import all Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Families.FKMLMixedResidual
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scale score at a moving reference fit

## Deviations
Issue #114. The fractional endpoint is on the left and the reference
varies only scale. The increment estimate is uniform outside a fixed
neighborhood of that endpoint. The absolute score sum at truth uses
the entire sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLMixed

local notation "A" => FKMLFractionalDensity.score
variable {t r p b d : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem linear_sum (s : IIDSample P unitLaw) {W : ℝ → ℝ}
    (hm : Measurable W) (hi : Integrable W unitLaw) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      (∑ i ∈ Finset.range n, W (s.obs i w)) ≤ K * n := by
  let K := |∫ p, W p ∂unitLaw| + 1
  have hK : (∫ p, W p ∂unitLaw) < K := (le_abs_self _).trans_lt (lt_add_one _)
  refine ⟨K, by unfold K; positivity, ?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hm hi] with w hw
  filter_upwards [hw.eventually (ge_mem_nhds hK), eventually_gt_atTop 0] with n hn hn'
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn'
  simp only [empiricalMean, smul_eq_mul, inv_mul_le_iff₀ hn0] at hn
  rwa [mul_comm K]

/-- The ordinary scale score has a finite absolute moment in both mixed
tail regimes even though its second moment need not exist. -/
theorem stretch_score_sum (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      (∑ i ∈ Finset.range n, |scaleScore t r (s.obs i w)|) ≤ K * n := by
  have hm : Measurable (scaleScore t r) := by
    unfold scaleScore locationScore contribution quantile tail
    fun_prop
  have hl := loc_int ht.2 (show r < 1 by linarith [hr.2])
  have hs := (components ht hr 0).integrable (by norm_num)
  have hi : Integrable (scaleScore t r) unitLaw := by
    apply (hs.sub (hl.div_const t)).congr
    exact ae_of_all _ fun p ↦ by simp [score]
  exact linear_sum s (continuous_abs.measurable.comp hm) hi.abs

private theorem stretch_pole (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hd : 0 < d)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hp' : d ≤ p) (hb : |b| ≤ d / 2) :
    |poleTerm t r p b - basePole t r p| ≤ 1 / (d / 2 * d) * |b| := by
  have hg : d ≤ gap t r p := hp'.trans
    ((self_le_rpow_of_le_one hp.1.le hp.2.le ht.2.le).trans
      (power_le_gap (by linarith [ht.1]) ⟨hr.1, by linarith [hr.2]⟩ ⟨hp.1.le, hp.2⟩))
  have hu : d / 2 ≤ gap t r p + b := by linarith [(abs_le.mp hb).1]
  have hx := hd.trans_le hg
  have hy := (half_pos hd).trans_le hu
  have he := exponent ht
  have hβ : 0 < 1 / t - 1 := by linarith [he.1]
  have h_inv : (gap t r p + b)⁻¹ - (gap t r p)⁻¹ =
      -b / ((gap t r p + b) * gap t r p) := by
    field_simp
    ring
  simp only [basePole, poleTerm, add_zero, ← mul_sub, sub_sub_sub_cancel_right]
  rw [h_inv, abs_mul, abs_of_pos hβ, abs_div, abs_of_pos (mul_pos hy hx), abs_neg,
    ← mul_div_assoc, div_mul_eq_mul_div]
  gcongr
  linarith [he.2]

private theorem stretch_envelope (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ δ > (0 : ℝ), ∃ L > (0 : ℝ), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1, ∀ b : ℝ, |b| ≤ δ →
        gap t r p + b = (1 + b) * gap t r u →
        |b| * L ≤ (1 - p) ^ r / 2 →
        |(A t r u + score t r u 0) - (poleTerm t r p b + remainder t r p + score t r p 0)| ≤
          1 / 2 * |poleTerm t r p b - basePole t r p| + |b| * W p := by
  let q : Chart := ((0, 1), t, r)
  have hk : 0 < (1 / 2 : ℝ) := by norm_num
  rcases le_or_gt r 0 with hr0|hr0
  · obtain ⟨W, hWm, hWi, _, hW⟩ := unbounded_error (q := q) ht ⟨hr.1, hr0⟩ hk le_rfl
    refine ⟨1 / 16, by norm_num, 1, one_pos, fun p ↦ 2 * W p, by fun_prop,
      hWi.const_mul 2, fun p hp u hu b hb he _ ↦ ?_⟩
    have hsize : |b| + |1 + b - 1| ≤ 1 / 2 / 4 := by
      rw [add_sub_cancel_left]
      linarith
    have h := hW p hp u hu (1 + b) b hsize he
    rw [add_sub_add_comm]
    apply (abs_add_le _ _).trans
    apply h.trans
    rw [add_sub_cancel_left]
    exact le_of_eq (by ring)
  obtain ⟨δ, hδ, W, hm, hi, hW⟩ := held_pole_error (q := q) ht ⟨hr0, hr.2⟩ hk le_rfl
  have ht0 : 0 < t := by linarith [ht.1]
  refine ⟨δ, hδ, 2 + t / r, by positivity, W, hm, hi, fun p hp u hu b hb he hc ↦ ?_⟩
  exact hW p hp u hu b hb he (fun _ ↦ hc)

private theorem stretch_point (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hd : 0 < d) :
    ∃ δ > (0 : ℝ), ∃ L > (0 : ℝ), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      (∀ p, 0 ≤ W p) ∧ ∀ p ∈ Ioo (0 : ℝ) 1, d ≤ p → ∀ u ∈ Ioo (0 : ℝ) 1, ∀ b : ℝ,
        |b| ≤ δ → gap t r p + b = (1 + b) * gap t r u →
        |b| * L ≤ (1 - p) ^ r / 2 →
        |scaleScore t r u - scaleScore t r p| ≤ W p * |b| := by
  obtain ⟨δ, hδ, L, hL, W, hm, hi, h⟩ := stretch_envelope ht hr
  let C := 2 * (1 / (d / 2 * d))
  have hC : 0 ≤ C := by unfold C; positivity
  refine ⟨min δ (d / 2), lt_min hδ (half_pos hd), L, hL, fun p ↦ |W p| + C, by fun_prop,
    hi.abs.add (integrable_const C), fun p ↦ by positivity, fun p hp hp' u hu b hb he hc ↦ ?_⟩
  have hscore (v : ℝ) : A t r v + score t r v 0 = scaleScore t r v := by
    rw [shift_eq]
    simp [score, neg_div]
  obtain ⟨h₁, h₂⟩ := le_min_iff.mp hb
  have hinc := h p hp u hu b h₁ he hc
  have hpo := stretch_pole ht hr hd hp hp' h₂
  rw [← hscore u, ← hscore p]
  apply (abs_sub_le _ (poleTerm t r p b + remainder t r p + score t r p 0) _).trans
  rw [add_sub_add_right_eq_sub, remainder,
    show poleTerm t r p b + (A t r p - basePole t r p) - A t r p =
      poleTerm t r p b - basePole t r p by ring]
  apply (add_le_add hinc le_rfl).trans
  unfold C
  linarith only [hpo, abs_nonneg (poleTerm t r p b - basePole t r p),
    mul_le_mul_of_nonneg_left (le_abs_self (W p)) (abs_nonneg b)]

/-- The total scale-score increment outside the fast endpoint neighborhood
is bounded by a multiple of sample size times the relative scale change,
uniformly over each bounded fractional window. -/
theorem stretch_reference_error (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {d R : ℝ} (hd : 0 < d) (hR : 0 < R) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, |(n : ℝ) ^ t * b| ≤ R →
      ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap t r (s.obs i w) + b = (1 + b) * gap t r (u i)) →
      (∑ i ∈ Finset.range n, if d ≤ s.obs i w then
        |scaleScore t r (u i) - scaleScore t r (s.obs i w)| else 0) ≤ K * n * |b| := by
  obtain ⟨δ, hδ, L, hL, W, hm, hi, hw, h⟩ := stretch_point ht hr hd
  obtain ⟨K, hK, hsum⟩ := linear_sum s hm hi
  obtain ⟨_, _, hguard⟩ := weight_control s hr.2 ht (mul_pos hR hL) zero_lt_one
  have ht0 : 0 < t := by linarith [ht.1]
  have hl : Tendsto (fun n : ℕ ↦ R / (n : ℝ) ^ t) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop ((tendsto_rpow_atTop ht0).comp tendsto_natCast_atTop_atTop)
  refine ⟨K, hK, ?_⟩
  filter_upwards [hsum, hguard, sample_interior s] with w hw' hg hp
  filter_upwards [hw', hg, hl.eventually (ge_mem_nhds hδ), eventually_gt_atTop 0]
    with n hn hguard' hδ' hn' b hb u hu
  have hpow : 0 < (n : ℝ) ^ t := rpow_pos_of_pos (Nat.cast_pos.mpr hn') _
  rw [abs_mul, abs_of_pos hpow] at hb
  have hsmall : |b| ≤ δ := ((le_div_iff₀' hpow).mpr hb).trans hδ'
  apply le_trans _ (mul_le_mul_of_nonneg_right hn (abs_nonneg _))
  rw [Finset.sum_mul]
  refine Finset.sum_le_sum fun i hi' ↦ ?_
  have hil : i < n := Finset.mem_range.mp hi'
  split
  next hdi =>
    refine h _ (hp i) hdi _ (hu i hil).1 b hsmall (hu i hil).2 (hguard'.2 i hil _ ?_)
    rw [← mul_assoc]
    exact mul_le_mul_of_nonneg_right hb hL.le
  exact mul_nonneg (hw _) (abs_nonneg _)

end Asymptotics.FKMLMixed
