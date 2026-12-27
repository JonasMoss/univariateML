module

public import Asymptotics.Families.FKMLShiftSlope
import all Asymptotics.Families.FKMLShiftSlope
import all Asymptotics.Families.FKMLFastNear
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Slow score under a change in the fast shape

## Deviations
Issue #114. The bound compares equal observations at fixed location,
scale and slow shape. Both probabilities are local to the fractional end.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}

/-- Clearing the singular power in the Jacobian leaves a denominator tending
to one. The remaining velocity is divided by only one power of probability. -/
private def normalizedRight (r p a : ℝ) :=
  let x := p ^ (1 - a)
  let d := 1 + x * (1 - p) ^ (r - 1)
  let b := p * (1 - r) * (1 - p) ^ (r - 2)
  (-slowTerm r p * x * d + velocity r (1 - p) / p * ((1 - a) * x - b * x ^ 2)) / d ^ 2

private theorem normalized_eq (a r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    rightScore a r p = normalizedRight r p a := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have h2 : p ^ (a - 2) = p ^ a / p ^ 2 := by simpa using rpow_sub_natCast hx.ne' a 2
  unfold rightScore leftScore locationScore contribution displacement normalizedRight slowTerm
  rw [sub_sub_cancel, add_comm ((1 - p) ^ (r - 1)), rpow_sub_one hx.ne',
    rpow_sub hx 1 a, rpow_one, h2]
  field_simp

private def rightDifferential (r a p x dx w : ℝ) :=
  let d := 1 + x * (1 - p) ^ (r - 1)
  let dd := dx * (1 - p) ^ (r - 1)
  let b := p * (1 - r) * (1 - p) ^ (r - 2)
  let n := -slowTerm r p * x * d + w * ((1 - a) * x - b * x ^ 2)
  let dn := -slowTerm r p * dx * d + -slowTerm r p * x * dd +
    w * (-1 * x + (1 - a) * dx - b * (2 * x * dx))
  (dn * d ^ 2 - n * (2 * d * dd)) / (d ^ 2) ^ 2

private def fastPartial (r p a : ℝ) :=
  rightDifferential r a p (p ^ (1 - a)) (-(p ^ (1 - a) * log p)) (velocity r (1 - p) / p)

private theorem partial_deriv (a r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (fun z ↦ rightScore z r p) (fastPartial r p a) a := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have he : (fun z ↦ rightScore z r p) = normalizedRight r p :=
    funext fun z ↦ normalized_eq z r hp
  rw [he]
  have ha := (hasDerivAt_id' a).const_sub 1
  have hu : HasDerivAt (fun z : ℝ ↦ p ^ (1 - z)) (-(p ^ (1 - a) * log p)) a := by
    apply (ha.const_rpow hx).congr_deriv
    ring
  have hd := (hu.mul_const ((1 - p) ^ (r - 1))).const_add 1
  have hn := ((hu.const_mul (-slowTerm r p)).mul hd).add
    (((ha.mul hu).sub ((hu.pow 2).const_mul (p * (1 - r) * (1 - p) ^ (r - 2)))).const_mul
      (velocity r (1 - p) / p))
  refine (hn.div (hd.pow 2) (by dsimp; positivity)).congr_deriv ?_
  simp [fastPartial, rightDifferential]

private theorem opposite_velocity_lim (r : ℝ) :
    Tendsto (fun p : ℝ ↦ velocity r (1 - p) / p) (𝓝[>] 0) (𝓝 0) := by
  obtain ⟨d, hd, h⟩ := velocity_small r
  have hp : Tendsto (fun p : ℝ ↦ p) (𝓝[>] 0) (𝓝 0) := tendsto_nhdsWithin_of_tendsto_nhds
    tendsto_id
  have he := hp.const_mul 2
  rw [mul_zero] at he
  apply squeeze_zero_norm' _ he
  filter_upwards [Ioo_mem_nhdsGT hd.1] with p hp
  rw [Real.norm_eq_abs, abs_div, abs_of_pos hp.1, div_le_iff₀ hp.1, mul_assoc, ← sq]
  exact (h p hp).2.2

private theorem partial_lim (r : ℝ) (ht : t < 1) :
    Tendsto (fun z : ℝ × ℝ ↦ fastPartial r z.2 z.1) (axis t) (𝓝 0) := by
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝[>] 0) := tendsto_snd
  have hv := (opposite_velocity_lim r).comp hp
  have hu := small_lim ht
  have hd := ((pl_zero (sub_pos.mpr ht)).comp ((ha.const_sub 1).prodMk hp)).neg
  rw [neg_zero] at hd
  have hp' := hp.mono_right nhdsWithin_le_nhds
  have hy : Tendsto (fun z : ℝ × ℝ ↦ 1 - z.2) (axis t) (𝓝 1) := by
    simpa using hp'.const_sub 1
  have hq := hy.rpow_const (p := r - 1) (.inl one_ne_zero)
  have hB := (hp'.mul_const (1 - r)).mul (hy.rpow_const (p := r - 2) (.inl one_ne_zero))
  have hL := (hq.mul (hy.log one_ne_zero)).neg
  have hD := (hu.mul hq).const_add 1
  have hdD := hd.mul hq
  have hn := ((hL.mul hu).mul hD).add
    (hv.mul (((ha.const_sub 1).mul hu).sub (hB.mul (hu.pow 2))))
  have hdn := (((hL.mul hd).mul hD).add ((hL.mul hu).mul hdD)).add
    (hv.mul (((hu.const_mul (-1)).add ((ha.const_sub 1).mul hd)).sub
      (hB.mul ((hu.const_mul 2).mul hd))))
  have h := ((hdn.mul (hD.pow 2)).sub (hn.mul ((hD.const_mul 2).mul hdD))).div
    ((hD.pow 2).pow 2) (by norm_num)
  simp only [one_rpow, log_one, zero_mul, mul_zero, add_zero, neg_zero, sub_zero,
    one_pow, zero_div] at h
  exact h

private theorem fixed_probability (r : ℝ) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ m : ℝ, |m| ≤ d →
      |rightScore (t + m) r p - rightScore t r p| ≤ |m| ∧
      |quantile (t + m) r p - quantile t r p| ≤ C * |m| := by
  have ht0 : 0 < t := by linarith [ht.1]
  let C := |1 / t ^ 2| + 1
  have h₁ := (partial_lim r ht.2).abs.eventually_lt_const (by simp : |(0 : ℝ)| < 1)
  have h₂ := (vel_lim ht0).abs.eventually_lt_const (lt_add_one _)
  obtain ⟨A,hA,B,hB,hAB⟩ := eventually_prod_iff.mp ((h₁.and h₂).and (ea ht0))
  obtain ⟨δ, hδ, hδ'⟩ := Metric.eventually_nhds_iff.mp hA
  obtain ⟨ε, hε, hε'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hB
  let d := min (δ / 2) ε
  have hd : 0 < d := lt_min (half_pos hδ) hε
  refine ⟨C, by unfold C; positivity, d, hd, fun p hp m hm ↦ ?_⟩
  have hb := hε' (show p ∈ Ioo (0 : ℝ) ε from ⟨hp.1, hp.2.trans_le (min_le_right _ _)⟩)
  have h₀ : t ∈ Icc (t - d) (t + d) := ⟨by linarith, by linarith⟩
  have hm' : t + m ∈ Icc (t - d) (t + d) := by
    rw [abs_le] at hm
    exact ⟨by linarith, by linarith⟩
  have hA' (a : ℝ) (ha : a ∈ Icc (t - d) (t + d)) : A a := by
    apply hδ'
    have hdd : d ≤ δ / 2 := min_le_left _ _
    rw [Real.dist_eq, abs_lt]
    constructor <;> linarith [ha.1, ha.2]
  have hi : p ∈ Ioo (0 : ℝ) 1 := (hAB (hA' t h₀) hb).2.2
  constructor
  · have hd' (a : ℝ) (_ : a ∈ Icc (t - d) (t + d)) :=
      (partial_deriv a r hi).hasDerivWithinAt (s := Icc (t - d) (t + d))
    have hu (a : ℝ) (ha : a ∈ Icc (t - d) (t + d)) : ‖fastPartial r p a‖ ≤ 1 :=
      (hAB (hA' a ha) hb).1.1.le
    simpa using Convex.norm_image_sub_le_of_norm_hasDerivWithin_le hd' hu
      (convex_Icc _ _) h₀ hm'
  have hd' (a : ℝ) (_ : a ∈ Icc (t - d) (t + d)) :=
    ((shape_deriv ⟨hi.1, hi.2.le⟩ a).const_add (tail r (1 - p))).hasDerivWithinAt
      (s := Icc (t - d) (t + d))
  have hu (a : ℝ) (ha : a ∈ Icc (t - d) (t + d)) : ‖velocity a p‖ ≤ C :=
    (hAB (hA' a ha) hb).1.2.le
  simpa [quantile, sub_eq_add_neg] using Convex.norm_image_sub_le_of_norm_hasDerivWithin_le
    hd' hu (convex_Icc _ _) h₀ hm'

/-- At the same observation, a fast shape increment changes the slow score
by at most a constant times the increment, uniformly near the fast end. -/
theorem both_slope (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ v ∈ Ioo (0 : ℝ) d,
      ∀ m : ℝ, |m| ≤ d → quantile (t + m) r v = quantile t r p →
        |rightScore (t + m) r v - rightScore t r p| ≤ C * |m| := by
  obtain ⟨K, hK, δ, hδ, h⟩ := shift_slope ht hr
  obtain ⟨L, hL, ε, hε, h'⟩ := fixed_probability r ht
  have ht0 : 0 < t := by linarith [ht.1]
  refine ⟨1 + K * (t * L), by positivity, min δ ε, lt_min hδ hε, fun p hp v hv m hm he ↦ ?_⟩
  obtain ⟨hvδ, hvε⟩ := lt_min_iff.mp hv.2
  obtain ⟨hs, hq⟩ := h' v ⟨hv.1, hvε⟩ m (hm.trans (min_le_right _ _))
  have hgap : gap t r v - gap t r p = t * (quantile t r v - quantile t r p) := by
    rw [← true_gap ht0, ← true_gap ht0]
    simp only [physical, trueParam, quantile]
    field_simp
    ring
  have hg : |gap t r v - gap t r p| ≤ t * (L * |m|) := by
    rw [hgap, abs_mul, abs_of_pos ht0, abs_sub_comm, ← he]
    exact mul_le_mul_of_nonneg_left hq ht0.le
  have hpδ := (lt_min_iff.mp hp.2).1
  apply (abs_sub_le _ (rightScore t r v) _).trans
  apply (add_le_add hs (h p ⟨hp.1, hpδ⟩ v ⟨hv.1, hvδ⟩)).trans
  apply (add_le_add le_rfl (mul_le_mul_of_nonneg_left hg hK.le)).trans_eq
  ring

end Asymptotics.FKMLMixed
