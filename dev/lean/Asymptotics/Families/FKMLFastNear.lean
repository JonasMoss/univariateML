module

public import Asymptotics.Families.FKMLFastDerivative
public import Asymptotics.Families.FKMLMixedScore
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fast-shape derivatives near the moving endpoint

## Deviations
Issue #114. The limits below vary the fast shape and the probability
jointly. The opposite shape is held fixed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {a p t r : ℝ}

private abbrev axis (t : ℝ) := (𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))

private theorem pa_zero (ht : 0 < t) :
    Tendsto (fun z : ℝ × ℝ ↦ z.2 ^ z.1) (axis t) (𝓝 0) := by
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝 0) :=
    tendsto_snd.mono_right nhdsWithin_le_nhds
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  simpa [zero_rpow ht.ne'] using hp.rpow ha (.inr ht)

private theorem pl_zero (ht : 0 < t) :
    Tendsto (fun z : ℝ × ℝ ↦ z.2 ^ z.1 * log z.2) (axis t) (𝓝 0) := by
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝[>] 0) := tendsto_snd
  have h := ((continuous_mul_log.tendsto _).comp (pa_zero ht)).div ha ht.ne'
  simp only [zero_mul, zero_div] at h
  apply h.congr'
  filter_upwards [ha.eventually (lt_mem_nhds ht), hp.eventually self_mem_nhdsWithin] with z hz hzp
  dsimp
  rw [log_rpow (show 0 < z.2 from hzp)]
  field_simp

private def dN (a r p : ℝ) := 1 + p ^ (1 - a) * (1 - p) ^ (r - 1)
private def bN (a r p : ℝ) := (a - 1) - (r - 1) * p * p ^ (1 - a) * (1 - p) ^ (r - 2)
private def cN (a r p : ℝ) :=
  (a - 1) * (a - 2) + (r - 1) * (r - 2) * p ^ 2 * p ^ (1 - a) * (1 - p) ^ (r - 3)

private theorem norm_eq (a r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    p ^ a * leftScore a r p = -(p ^ a * log p) / dN a r p +
      velocity a p * bN a r p / (dN a r p) ^ 2 := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have h2 : p ^ (a - 2) = p ^ a / p ^ 2 := by simpa using rpow_sub_natCast hx.ne' a 2
  unfold leftScore displacement locationScore contribution dN bN
  rw [sub_sub_cancel, add_comm ((1 - p) ^ (r - 1)), rpow_sub_one hx.ne',
    rpow_sub hx 1 a, rpow_one, h2]
  field_simp
  ring

private theorem hess_eq (a r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    (p ^ a) ^ 2 * fastH a r p =
      2 * (p ^ a * leftScore a r p) ^ 2 - (p ^ a * log p / dN a r p) ^ 2 -
      (p ^ a * log p) ^ 2 / dN a r p +
      2 * (p ^ a + (a - 1) * (p ^ a * log p)) * velocity a p / dN a r p ^ 2 -
      cN a r p * velocity a p ^ 2 / dN a r p ^ 3 +
      bN a r p * (p ^ a * acceleration a p) / dN a r p ^ 2 := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have h2 : p ^ (a - 2) = p ^ a / p ^ 2 := by simpa using rpow_sub_natCast hx.ne' a 2
  have h3 : p ^ (a - 3) = p ^ a / p ^ 3 := by simpa using rpow_sub_natCast hx.ne' a 3
  simp only [fastH, bN, cN, dN, h2, h3, rpow_sub_one hx.ne',
    rpow_sub hx 1 a, rpow_one]
  field_simp

private theorem ea (ht : 0 < t) : ∀ᶠ z in axis t, 0 < z.1 ∧ z.2 ∈ Ioo (0 : ℝ) 1 := by
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝[>] 0) := tendsto_snd
  exact (ha.eventually (lt_mem_nhds ht)).and (hp.eventually (Ioo_mem_nhdsGT zero_lt_one))

private theorem vel_lim (ht : 0 < t) :
    Tendsto (fun z : ℝ × ℝ ↦ velocity z.1 z.2) (axis t) (𝓝 (1 / t ^ 2)) := by
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have h := ((tendsto_const_nhds (x := (1:ℝ)) |>.div (ha.pow 2) (by positivity)).add
      ((pl_zero ht).div ha ht.ne')).sub ((pa_zero ht).div (ha.pow 2) (by positivity))
  simp only [zero_div, add_zero, sub_zero] at h
  apply h.congr'
  filter_upwards [ea ht] with z hz
  exact (fast_velocity hz.1 hz.2).symm

private theorem acc_lim (ht : 0 < t) :
    Tendsto (fun z : ℝ × ℝ ↦ z.2 ^ z.1 * acceleration z.1 z.2) (axis t) (𝓝 0) := by
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have h := (((pl_zero ht).pow 2).sub
    (((pa_zero ht).const_mul 2).mul (vel_lim ht))).div ha ht.ne'
  norm_num at h
  apply h.congr'
  filter_upwards [ea ht] with z hz
  dsimp
  rw [fast_acceleration hz.1 hz.2, fast_velocity hz.1 hz.2]
  have hx := hz.1
  field_simp
  ring

private theorem small_lim (ht : t < 1) :
    Tendsto (fun z : ℝ × ℝ ↦ z.2 ^ (1 - z.1)) (axis t) (𝓝 0) := by
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝 0) :=
    tendsto_snd.mono_right nhdsWithin_le_nhds
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  simpa [zero_rpow (sub_pos.mpr ht).ne'] using hp.rpow (ha.const_sub 1) (.inr (sub_pos.mpr ht))

private theorem gap_lim_closed_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 / z.2 ^ z.1) (axis t) (𝓝 1) := by
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝 0) :=
    tendsto_snd.mono_right nhdsWithin_le_nhds
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have h := (ha.mul ((small_lim ht.2).const_mul 2)).const_add 1
  simp only [mul_zero, add_zero] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
  · filter_upwards [ea ht0] with z hz
    exact (one_le_div (rpow_pos_of_pos hz.2.1 _)).mpr (power_le_gap hz.1 hr' ⟨hz.2.1.le,hz.2.2⟩)
  filter_upwards [ea ht0, hp.eventually (ge_mem_nhds (by norm_num : (0:ℝ) < 1/2))] with z hz hzp
  have hx := hz.2.1
  rw [rpow_sub hx 1 z.1, rpow_one, div_le_iff₀ (by positivity)]
  exact (gap_le_power_add hz.1 hr' ⟨hx.le,hzp⟩).trans_eq (by field_simp)

private theorem norms (r : ℝ) (ht : t < 1) :
    Tendsto (fun z : ℝ × ℝ ↦ dN z.1 r z.2) (axis t) (𝓝 1) ∧
    Tendsto (fun z : ℝ × ℝ ↦ bN z.1 r z.2) (axis t) (𝓝 (t - 1)) ∧
    Tendsto (fun z : ℝ × ℝ ↦ cN z.1 r z.2) (axis t) (𝓝 ((t - 1) * (t - 2))) := by
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝 0) :=
    tendsto_snd.mono_right nhdsWithin_le_nhds
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have h (c : ℝ) : Tendsto (fun z : ℝ × ℝ ↦ (1 - z.2) ^ c) (axis t) (𝓝 1) := by
    simpa using (hp.const_sub 1).rpow_const (p := c) (.inl (by norm_num))
  have hs := small_lim ht
  refine ⟨?_, ?_, ?_⟩
  · simpa [dN] using (hs.mul (h (r - 1))).const_add 1
  · simpa [bN] using (ha.sub_const 1).sub (((hp.const_mul (r - 1)).mul hs).mul (h (r - 2)))
  simpa [cN] using ((ha.sub_const 1).mul (ha.sub_const 2)).add
    ((((hp.pow 2).const_mul ((r - 1) * (r - 2))).mul hs).mul (h (r - 3)))

private theorem left_lim (r : ℝ) (ht : t ∈ Ico (1 / 2 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ z.2 ^ z.1 * leftScore z.1 r z.2)
      (axis t) (𝓝 (1 / t ^ 2 * (t - 1))) := by
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨hd,hb,_⟩ := norms r ht.2
  have h := (((pl_zero ht0).neg).div hd one_ne_zero).add
    (((vel_lim ht0).mul hb).div (hd.pow 2) (by norm_num))
  simp only [neg_zero, zero_add, one_pow, div_one] at h
  apply h.congr'
  filter_upwards [ea ht0] with z hz
  exact (norm_eq z.1 r hz.2).symm

theorem left_near_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * leftScore z.1 r z.2)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h := ((gap_lim_closed_wide ht hr).pow 2).mul ((pa_zero ht0).mul (left_lim r ht))
  rw [zero_mul, mul_zero] at h
  apply h.congr'
  filter_upwards [ea ht0] with z hz
  have hx := hz.2.1
  field_simp

theorem fast_near_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastH z.1 r z.2)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 ((t - 1) / t ^ 3)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  obtain ⟨hd,hb,hc⟩ := norms r ht.2
  have hv := vel_lim ht0
  have hl := pl_zero ht0
  have h₁ := ((((left_lim r ht).pow 2).const_mul 2).sub
    ((hl.div hd one_ne_zero).pow 2)).sub ((hl.pow 2).div hd one_ne_zero)
  have h₂ := ((((pa_zero ht0).add ((ha.sub_const 1).mul hl)).const_mul 2).mul hv).div
    (hd.pow 2) (by norm_num)
  have h₃ := (hc.mul (hv.pow 2)).div (hd.pow 3) (by norm_num)
  have h₄ := (hb.mul (acc_lim ht0)).div (hd.pow 2) (by norm_num)
  have h := ((gap_lim_closed_wide ht hr).pow 2).mul (((h₁.add h₂).sub h₃).add h₄)
  norm_num at h
  rw [show (t - 1) / t ^ 3 =
      2 * (1 / t ^ 2 * (t - 1)) ^ 2 - (t - 1) * (t - 2) * (1 / t ^ 2) ^ 2 by
    field_simp
    ring]
  norm_num
  apply h.congr'
  filter_upwards [ea ht0] with z hz
  have hx := hz.2.1
  rw [← hess_eq z.1 r hz.2]
  field_simp

theorem left_near_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * leftScore z.1 r z.2)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 0) :=
  left_near_closed ht ⟨hr.1, hr.2.le⟩

theorem fast_near_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastH z.1 r z.2)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 ((t - 1) / t ^ 3)) :=
  fast_near_closed ht ⟨hr.1, hr.2.le⟩

private theorem gap_lim_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 / z.2 ^ z.1) (axis t) (𝓝 1) :=
  gap_lim_closed_wide ht ⟨hr.1, by linarith [hr.2]⟩

theorem left_near (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * leftScore z.1 r z.2)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 0) :=
  left_near_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩

theorem fast_near (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastH z.1 r z.2)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 ((t - 1) / t ^ 3)) :=
  fast_near_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩

end Asymptotics.FKMLMixed
