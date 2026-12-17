module

public import Asymptotics.Families.NIGLevyNearly
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stability of the Lévy tempering profile under approximate maximization

The square identity for the tempering contrast bounds the scaled
distance between a trial and the exact rate at the same base. A
vanishing total likelihood loss suffices even when the fitted noise
goes to zero at an unknown speed.

## Deviations

The base must converge to the true Lévy parameters and the normalized
sum must have a strictly positive limit. The likelihood tolerance is
1/n on the total contrast. The gain compares to zero rate at that base.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGLevyProfile

private theorem absorb {x y e v δ : ℝ} (hx : 0 ≤ x) (hy : 0 ≤ y) (hv : y ≤ v)
    (hu : 0 ≤ x + y - e) (hl : x + y - e ≤ δ)
    (hg : (x - v) ^ 2 = (x + y - e) * (x + y + e)) :
    (v - x)^2 ≤ 8 * δ * x + 4 * δ^2 := by
  have he : x + y + e ≤ 2 * (x + v) := by linarith
  have he' := mul_le_mul_of_nonneg_left he hu
  have hg' := add_nonneg hx (hy.trans hv)
  have ha := mul_le_mul_of_nonneg_right hl (mul_nonneg (show (0:ℝ) ≤ 2 by norm_num) hg')
  nlinarith only [he',ha,hg,sq_nonneg (v-x-2*δ)]

theorem rate_gap {h r w a N : ℝ} (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w)
    (ha : a ∈ domain r) (hN : 0 < N)
    (hn : N * gain h r w ≤ N * contrast h r w a + N⁻¹) :
    |N * D h r w * a - N * gain h r w| ≤
      √(8 * N⁻¹ * (N * gain h r w) + 4 * (N⁻¹)^2) := by
  have hd : w ≤ D h r w := le_sqrt_of_sq_le (le_add_of_nonneg_right (mul_nonneg hh.le hr))
  have hl := mul_le_mul_of_nonneg_left (optimal hh hr hw ha).1 hN.le
  unfold contrast at hn hl
  rw [← Real.sqrt_sq_eq_abs]
  apply sqrt_le_sqrt
  refine absorb (e := N * eta h r a) (y := N * w * a)
    (mul_nonneg hN.le (div_nonneg hh.le (add_nonneg (hw.le.trans hd) hw.le)))
    (mul_nonneg (mul_nonneg hN.le hw.le) ha.1)
    (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hd hN.le) ha.1)
    (by linarith only [hl]) (by linarith only [hn]) ?_
  linear_combination -N^2 * gap hh hr hw ha

variable {h : ℝ}

theorem near_limit {u : ℕ → ℕ} {b : ℕ → Base} {Y : ∀ j, Fin (u j) → ℝ} {a : ℕ → ℝ}
    {T : ℝ} (hh : 0 < h) (hT : 0 < T) (hu : Tendsto u atTop atTop)
    (hs : Tendsto (fun j ↦ (∑ i, Y j i) / (u j : ℝ) ^ 2) atTop (𝓝 T))
    (hb : Tendsto b atTop (𝓝 (h, 0, 0))) (hf : ∀ j, nearly (Y j) (b j) (a j)) :
    Tendsto (fun j ↦ report (Y j) (b j) (a j)) atTop (𝓝 (target h T)) := by
  let w (j : ℕ) := average (fun i ↦ Y j i - (b j).2.1)
  let N (j : ℕ) := (u j : ℝ)
  let H (j : ℕ) := (b j).1
  let R (j : ℕ) := (b j).2.2
  let G (j : ℕ) := N j * gain (H j) (R j) (w j)
  let F (j : ℕ) := N j * contrast (H j) (R j) (w j) (a j)
  let V (j : ℕ) := N j * D (H j) (R j) (w j) * a j
  have hu' : Tendsto N atTop atTop := tendsto_natCast_atTop_atTop.comp hu
  have hw : Tendsto (fun j ↦ w j / N j) atTop (𝓝 T) := by
    apply (shifted_average (S := fun j ↦ ∑ i, Y j i) hu hs hb.snd_nhds.fst_nhds).congr'
    filter_upwards [hu'.eventually (eventually_gt_atTop 0)] with j hn
    simp only [w,N,average,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_fin,nsmul_eq_mul]
    rw [sub_div _ (_ * _) _,mul_div_cancel_left₀ _ hn.ne']
  have hp : ∀ᶠ j in atTop, 0 < N j ∧ 0 < w j := by
    filter_upwards [hu'.eventually (eventually_gt_atTop 0),
      hw.eventually (lt_mem_nhds hT)] with j hn hwj
    exact ⟨hn,by simpa only [zero_mul] using (lt_div_iff₀ hn).mp hwj⟩
  have hd := D_limit (H := H) (R := R) (W := w) hu hb.fst_nhds hb.snd_nhds.snd_nhds hw hT
  have hg : Tendsto G atTop (𝓝 (h / (T+T))) := by
    apply (hb.fst_nhds.div (hd.add hw) (add_pos hT hT).ne').congr'
    filter_upwards [hp] with j hj
    change H j / (D (H j) (R j) (w j) / N j + w j / N j) = _
    rw [← add_div,div_div_eq_mul_div]
    unfold G gain
    ring
  have hi : Tendsto (fun j ↦ (N j)⁻¹) atTop (𝓝 0) := hu'.inv_tendsto_atTop
  have hv : Tendsto V atTop (𝓝 (h / (T+T))) := by
    have he : Tendsto (fun j ↦ V j - G j) atTop (𝓝 0) := by
      have hd' := (((hi.const_mul 8).mul hg).add ((hi.pow 2).const_mul 4)).sqrt
      norm_num at hd'
      apply squeeze_zero_norm' _ hd'
      filter_upwards [hp] with j hj
      rw [Real.norm_eq_abs,← inv_pow]
      exact rate_gap (hf j).1 (hf j).2.1 hj.2 (hf j).2.2.1 hj.1 ((hf j).2.2.2 hj.2)
    simpa only [zero_add,sub_add_cancel] using he.add hg
  have hrate : Tendsto (fun j ↦ N j ^ 2 * a j) atTop (𝓝 (h / (2*T^2))) := by
    rw [show h / (2*T^2) = h / (T+T) / T by ring]
    apply (hv.div hd hT.ne').congr'
    filter_upwards [hp] with j hj
    have hD : 0 < D (H j) (R j) (w j) := D_pos (hf j).1 (hf j).2.1 hj.2
    change V j / (D (H j) (R j) (w j) / N j) = _
    unfold V
    field_simp
  have hfit : Tendsto F atTop (𝓝 (h / (T+T))) := by
    have he := hg.sub hi
    rw [sub_zero] at he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' he hg
    · filter_upwards [hp] with j hj
      exact sub_le_iff_le_add.mpr ((hf j).2.2.2 hj.2)
    · filter_upwards [hp] with j hj
      exact mul_le_mul_of_nonneg_left
        (optimal (hf j).1 (hf j).2.1 hj.2 (hf j).2.2.1).1 hj.1.le
  have heta : Tendsto (fun j ↦ N j * eta (H j) (R j) (a j)) atTop (𝓝 (h / T)) := by
    rw [show h / T = h / (T+T) + T * (h / (2*T^2)) by field_simp; ring]
    apply (hfit.add (hw.mul hrate)).congr'
    filter_upwards [hp] with j hj
    have hn := hj.1
    unfold F contrast
    field_simp
    ring
  have hgain := hfit.const_mul 2
  rw [show 2 * (h / (T+T)) = h / T by ring] at hgain
  have hu0 : Tendsto (fun j ↦ if a j = 0 then (1 : ℝ) else 0) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [hrate.eventually (lt_mem_nhds (by positivity : 0 < h / (2*T^2)))] with j hj
    exact (ite_eq_right (fun he ↦ by simp [he] at hj)).symm
  exact hrate.prodMk_nhds (heta.prodMk_nhds (hgain.prodMk_nhds hu0))

end Asymptotics.NIGLevyProfile
