module

public import Asymptotics.Families.FKMLFastDerivative
import all Asymptotics.Families.FKMLRegularShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fast-shape score and curvature away from the moving endpoint

## Deviations
Issue #114. The fast shape and the quantile vary jointly. The opposite
shape is held fixed, including the exponential and heavy-tailed cases.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}
private def far (t : ℝ) := (𝓝 t) ×ˢ (𝓝[<] (1 : ℝ))

private theorem fst_far (t : ℝ) : Tendsto Prod.fst (far t) (𝓝 t) := tendsto_fst
private theorem snd_far (t : ℝ) : Tendsto Prod.snd (far t) (𝓝 1) :=
  tendsto_snd.mono_right nhdsWithin_le_nhds

private theorem inside_far (t : ℝ) : ∀ᶠ z in far t, z.2 ∈ Ioo (0 : ℝ) 1 := by
  filter_upwards [(snd_far t).eventually_const_lt zero_lt_one,
    (show Tendsto Prod.snd (far t) (𝓝[<] 1) from tendsto_snd).eventually self_mem_nhdsWithin]
    with z hz hz' using ⟨hz,hz'⟩

private theorem far_quot (ht : t ∈ Ico (1 / 2 : ℝ) 1) (f : ℝ → ℝ → ℝ)
    (n : ℕ) (hn : n ≠ 0) (hb : ∀ p ∈ Ioo (0 : ℝ) 1, ∀ a, |f a p| ≤ |log p| ^ n * tail a p) :
    Tendsto (fun z : ℝ × ℝ ↦ f z.1 z.2 / (1 - z.2)) (far t) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hu := (((snd_far t).log one_ne_zero).abs.pow n).div (fst_far t) ht0.ne'
  rw [Real.log_one, abs_zero, zero_pow hn, zero_div] at hu
  rw [tendsto_zero_iff_abs_tendsto_zero]
  refine squeeze_zero' (Eventually.of_forall fun _ ↦ abs_nonneg _) ?_ hu
  filter_upwards [inside_far t, (fst_far t).eventually_const_lt ht0,
    (fst_far t).eventually_lt_const ht.2] with z hp ha ha'
  have h := hb z.2 hp z.1
  rw [tail, ite_eq_right ha.ne'] at h
  simp only [Function.comp_apply, abs_div, abs_of_pos (sub_pos.mpr hp.2)]
  rw [Pi.div_apply, div_le_iff₀ (sub_pos.mpr hp.2), div_mul_eq_mul_div, mul_div_assoc]
  exact h.trans (mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right
    (sub_le_sub_left (self_le_rpow_of_le_one hp.1.le hp.2.le ha'.le) _) ha.le) (by positivity))

private def den (a r u : ℝ) := u ^ (a - 1) + (1 - u) ^ (r - 1)

private theorem far_inv (t : ℝ) (hr : r ∈ Ico (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ (den z.1 r z.2)⁻¹) (far t) (𝓝 0) := by
  have hh : Tendsto (fun z : ℝ × ℝ ↦ 1 - z.2) (far t) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]
    refine ⟨by simpa using (snd_far t).const_sub 1, ?_⟩
    filter_upwards [inside_far t] with z hz using sub_pos.mpr hz.2
  apply tendsto_inv_atTop_zero.comp (f := fun z : ℝ × ℝ ↦ den z.1 r z.2)
  apply tendsto_atTop_mono' _ _ ((tendsto_rpow_neg_nhdsGT_zero (show r - 1 < 0 by
    linarith [hr.2])).comp hh)
  filter_upwards [inside_far t] with z hz using
    le_add_of_nonneg_left (rpow_nonneg hz.1.le _)

private theorem left_eq {a : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    let J := (den a r p)⁻¹
    leftScore a r p =
      p ^ (a - 1) * log p * (-J) +
      ((1 - r) * (1 - p ^ (a - 1) * J) * J * (velocity a p / (1 - p)) -
        velocity a p * ((1 - a) * p ^ (a - 2) * J ^ 2)) := by
  have hy := sub_pos.mpr hp.2
  have hx := hp.1
  have hd : den a r p ≠ 0 := by unfold den; positivity
  have hrel : 1 - p ^ (a - 1) * (den a r p)⁻¹ = (1 - p) ^ (r - 1) * (den a r p)⁻¹ := by
    rw [sub_eq_iff_eq_add, ← add_mul, add_comm, ← den, mul_inv_cancel₀ hd]
  dsimp only
  rw [hrel]
  unfold leftScore displacement locationScore contribution
  rw [sub_sub_cancel, add_comm ((1 - p) ^ (r - 1)), ← den,
    show r - 2 = r - 1 - 1 by ring, rpow_sub_one hy.ne']
  simp only [div_eq_mul_inv, inv_pow]
  ring

private theorem H_eq {a : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    let J := (den a r p)⁻¹
    let V := velocity a p
    let B := 1 - p ^ (a - 1) * J
    fastH a r p =
      2 * leftScore a r p ^ 2 - (p ^ (a - 1) * log p * J) ^ 2 -
      p ^ (a - 1) * log p ^ 2 * J +
      2 * p ^ (a - 2) * (1 + (a - 1) * log p) * V * J ^ 2 -
      ((a - 1) * (a - 2) * p ^ (a - 3) * V ^ 2 * J ^ 3 +
        (r - 1) * (r - 2) * B * (V / (1 - p)) ^ 2 * J ^ 2) +
      ((a - 1) * p ^ (a - 2) * acceleration a p * J ^ 2 -
        (r - 1) * B * (acceleration a p / (1 - p)) * J) := by
  have hy := sub_pos.mpr hp.2
  have hx := hp.1
  have hd : den a r p ≠ 0 := by unfold den; positivity
  have hrel : 1 - p ^ (a - 1) * (den a r p)⁻¹ = (1 - p) ^ (r - 1) * (den a r p)⁻¹ := by
    rw [sub_eq_iff_eq_add, ← add_mul, add_comm, ← den, mul_inv_cancel₀ hd]
  dsimp only [fastH]
  rw [hrel, ← den, show r - 3 = r - 2 - 1 by ring, rpow_sub_one hy.ne',
    show r - 2 = r - 1 - 1 by ring, rpow_sub_one hy.ne']
  simp only [div_eq_mul_inv, inv_pow]
  ring

private theorem far_vel (ht : t ∈ Ico (1 / 2 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ velocity z.1 z.2 / (1 - z.2)) (far t) (𝓝 0) :=
  far_quot ht velocity 1 one_ne_zero (fun p hp a ↦ by simpa using velocity_bound hp a)

private theorem far_lift {f : ℝ → ℝ → ℝ}
    (hf : Tendsto (fun z : ℝ × ℝ ↦ f z.1 z.2 / (1 - z.2)) (far t) (𝓝 0)) :
    Tendsto (fun z : ℝ × ℝ ↦ f z.1 z.2) (far t) (𝓝 0) := by
  have h := hf.mul ((snd_far t).const_sub 1)
  rw [zero_mul] at h
  apply h.congr'
  filter_upwards [inside_far t] with z hz
  exact div_mul_cancel₀ _ (sub_pos.mpr hz.2).ne'

private theorem far_inv_limit (t : ℝ) (hr : r ∈ Icc (-1 : ℝ) 1) :
    ∃ l, Tendsto (fun z : ℝ × ℝ ↦ (den z.1 r z.2)⁻¹) (far t) (𝓝 l) := by
  rcases hr.2.eq_or_lt with h|h
  · subst r
    simp only [den, sub_self, rpow_zero]
    exact ⟨_, (((snd_far t).rpow ((fst_far t).sub_const 1) (.inl one_ne_zero)).add_const 1).inv₀
      (by rw [one_rpow]; norm_num)⟩
  exact ⟨_, far_inv t ⟨hr.1,h⟩⟩

theorem far_leftScore_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ leftScore z.1 r z.2) ((𝓝 t) ×ˢ (𝓝[<] (1 : ℝ))) (𝓝 0) := by
  obtain ⟨_, J⟩ := far_inv_limit t hr
  have P (c : ℝ) := (snd_far t).rpow ((fst_far t).sub_const c) (.inl one_ne_zero)
  have V := far_vel ht
  have B := ((P 1).mul J).const_sub 1
  have h₁ := ((P 1).mul ((snd_far t).log one_ne_zero)).mul J.neg
  have h₂ := ((B.const_mul (1 - r)).mul J).mul V
  have h₃ := (far_lift V).mul ((((fst_far t).const_sub 1).mul (P 2)).mul (J.pow 2))
  have hh := h₁.add (h₂.sub h₃)
  simp only [Real.log_one, zero_mul, mul_zero, zero_pow (by decide : (2 : ℕ) ≠ 0), neg_zero,
    sub_zero, add_zero] at hh
  apply hh.congr'
  filter_upwards [inside_far t] with z hz
  exact (left_eq hz).symm

theorem far_fastH_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ fastH z.1 r z.2) ((𝓝 t) ×ˢ (𝓝[<] (1 : ℝ))) (𝓝 0) := by
  obtain ⟨_, J⟩ := far_inv_limit t hr
  have P (c : ℝ) := (snd_far t).rpow ((fst_far t).sub_const c) (.inl one_ne_zero)
  have V := far_vel ht
  have A := far_quot ht acceleration 2 (by decide) (fun p hp ↦ acceleration_bound hp)
  have B := ((P 1).mul J).const_sub 1
  have L := (snd_far t).log one_ne_zero
  have X := (fst_far t).sub_const 1
  have h₀ := ((far_leftScore_closed ht hr).pow 2).const_mul 2
  have h₁ := (((P 1).mul L).mul J).pow 2
  have h₂ := ((P 1).mul (L.pow 2)).mul J
  have h₃ := ((((P 2).const_mul 2).mul ((X.mul L).const_add 1)).mul (far_lift V)).mul (J.pow 2)
  have h₄ := ((((X.mul ((fst_far t).sub_const 2)).mul (P 3)).mul
    ((far_lift V).pow 2)).mul (J.pow 3))
  have h₅ := ((B.const_mul ((r - 1) * (r - 2))).mul (V.pow 2)).mul (J.pow 2)
  have h₆ := (((X.mul (P 2)).mul (far_lift A)).mul (J.pow 2))
  have h₇ := ((B.const_mul (r - 1)).mul A).mul J
  have hh := ((((h₀.sub h₁).sub h₂).add h₃).sub (h₄.add h₅)).add (h₆.sub h₇)
  simp only [Real.log_one, zero_mul, mul_zero, zero_pow (by decide : (2 : ℕ) ≠ 0),
    zero_pow (by decide : (3 : ℕ) ≠ 0), sub_zero, add_zero] at hh
  apply hh.congr'
  filter_upwards [inside_far t] with z hz
  exact (H_eq hz).symm

theorem continuousAt_leftScore_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (_hr : r ∈ Icc (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ leftScore z.1 r z.2) (t,p) := by
  have hv := continuousAt_velocity (a := t) (by linarith [ht.1]) hp
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  simp only [leftScore, displacement, locationScore, contribution, sub_sub_cancel]
  have hpw (c : ℝ) : ContinuousAt (fun z : ℝ × ℝ ↦ z.2 ^ (z.1 - c)) (t,p) :=
    continuousAt_snd.rpow (continuousAt_fst.sub continuousAt_const) (.inl hx.ne')
  have hqw (c : ℝ) : ContinuousAt (fun z : ℝ × ℝ ↦ (1 - z.2) ^ (r - c)) (t,p) :=
    (continuousAt_const.sub continuousAt_snd).rpow_const (.inl hy.ne')
  fun_prop (disch := first | positivity | left; positivity)

theorem continuousAt_fastH_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Icc (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ fastH z.1 r z.2) (t,p) := by
  have hv := continuousAt_velocity (a := t) (by linarith [ht.1]) hp
  have hc := continuousAt_acceleration (a := t) (by linarith [ht.1]) hp
  have hs := continuousAt_leftScore_closed ht hr hp
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  dsimp only [fastH]
  have hpw (c : ℝ) : ContinuousAt (fun z : ℝ × ℝ ↦ z.2 ^ (z.1 - c)) (t,p) :=
    continuousAt_snd.rpow (continuousAt_fst.sub continuousAt_const) (.inl hx.ne')
  have hqw (c : ℝ) : ContinuousAt (fun z : ℝ × ℝ ↦ (1 - z.2) ^ (r - c)) (t,p) :=
    (continuousAt_const.sub continuousAt_snd).rpow_const (.inl hy.ne')
  fun_prop (disch := first | positivity | left; positivity)

theorem far_leftScore_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ leftScore z.1 r z.2) ((𝓝 t) ×ˢ (𝓝[<] (1 : ℝ))) (𝓝 0) :=
  far_leftScore_closed ht ⟨hr.1, hr.2.le⟩

theorem far_fastH_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ fastH z.1 r z.2) ((𝓝 t) ×ˢ (𝓝[<] (1 : ℝ))) (𝓝 0) :=
  far_fastH_closed ht ⟨hr.1, hr.2.le⟩

theorem continuousAt_leftScore_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (_hr : r ∈ Ico (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ leftScore z.1 r z.2) (t,p) :=
  continuousAt_leftScore_closed ht ⟨_hr.1, _hr.2.le⟩ hp

theorem continuousAt_fastH_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ fastH z.1 r z.2) (t,p) :=
  continuousAt_fastH_closed ht ⟨hr.1, hr.2.le⟩ hp

theorem far_leftScore (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ leftScore z.1 r z.2) ((𝓝 t) ×ˢ (𝓝[<] (1 : ℝ))) (𝓝 0) :=
  far_leftScore_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩

theorem far_fastH (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ fastH z.1 r z.2) ((𝓝 t) ×ˢ (𝓝[<] (1 : ℝ))) (𝓝 0) :=
  far_fastH_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩

theorem continuousAt_leftScore (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ leftScore z.1 r z.2) (t,p) :=
  continuousAt_leftScore_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩ hp

theorem continuousAt_fastH (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ fastH z.1 r z.2) (t,p) :=
  continuousAt_fastH_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩ hp

end Asymptotics.FKMLMixed
