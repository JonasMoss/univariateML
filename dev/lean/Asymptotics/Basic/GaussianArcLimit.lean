module

public import Asymptotics.Basic.GaussianArc
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Bounds

set_option linter.style.header false

/-! # Sharp high excursion probability for the Gaussian cosine process

The sector bounds give the exact leading constant on an arc of fixed
length. The mesh error vanishes if its product with the level tends to
zero.

## Deviations

The arc starts at zero and lies in the first quadrant. Only positive
excursions are considered here.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GaussianPolar
noncomputable section

variable {α : Type*} {l : Filter α} {S : α → Set ℝ} {u h : α → ℝ} {T δ : ℝ}

theorem tail_shift (v b : ℝ) (hb : 0 < cos b) :
    exp (v ^ 2 / 2) * exp (-((v / cos b) ^ 2) / 2) =
      exp (-((v * sin b) ^ 2) / (2 * (cos b) ^ 2)) := by
  rw [← exp_add]
  congr 1
  field_simp
  linarith only [congrArg (fun z ↦ v ^ 2 * z) (sin_sq_add_cos_sq b)]

theorem mesh_tail (hh : Tendsto h l (𝓝 0)) (hu : Tendsto (fun n ↦ u n * h n) l (𝓝 0)) :
    Tendsto (fun n ↦ exp (u n ^ 2 / 2) * exp (-((u n / cos (h n)) ^ 2) / 2)) l (𝓝 1) := by
  have hs : Tendsto (fun n ↦ (u n * sin (h n)) ^ 2) l (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (show Tendsto (fun n ↦ (u n * h n) ^ 2) l (𝓝 0) by simpa using hu.pow 2)
      (fun n ↦ sq_nonneg _) ?_
    intro n
    dsimp only
    rw [mul_pow, mul_pow]
    exact mul_le_mul_of_nonneg_left sin_sq_le_sq (sq_nonneg _)
  have hc : Tendsto (fun n ↦ cos (h n)) l (𝓝 1) := by
    simpa [Function.comp_def] using (Real.continuous_cos.tendsto 0).comp hh
  have ht := (hs.neg.div ((hc.pow 2).const_mul 2) (by norm_num)).rexp
  simp only [neg_zero, zero_div, exp_zero] at ht
  refine ht.congr' ?_
  filter_upwards [hc.eventually (lt_mem_nhds one_pos)] with n hn
  exact (tail_shift _ _ hn).symm

/-- The Gaussian tail beyond the ray at angle `b n` is negligible when
`u n * sin (b n) → ∞` and `cos (b n)` has a positive limit. -/
theorem ray_tail {b : α → ℝ} {c : ℝ} (hc : 0 < c) (hcos : Tendsto (fun n ↦ cos (b n)) l (𝓝 c))
    (hs : Tendsto (fun n ↦ u n * sin (b n)) l atTop) :
    Tendsto (fun n ↦ exp (u n ^ 2 / 2) * exp (-((u n / cos (b n)) ^ 2) / 2)) l (𝓝 0) := by
  have ht := ((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp hs).atTop_mul_pos
    (by positivity : (0 : ℝ) < (2 * c ^ 2)⁻¹) (((hcos.pow 2).const_mul 2).inv₀ (by positivity))
  refine (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp ht)).congr' ?_
  filter_upwards [hcos.eventually (lt_mem_nhds hc)] with n hn
  rw [tail_shift _ _ hn]
  simp only [Function.comp_apply, div_eq_mul_inv, neg_mul]

theorem arc_limit (hu : Tendsto u l atTop) (hh : Tendsto h l (𝓝 0))
    (hm : Tendsto (fun n ↦ u n * h n) l (𝓝 0))
    (hT : 0 ≤ T) (hT' : T ≤ π / 2)
    (hs : ∀ᶠ n in l, 0 ≤ h n ∧ S n ⊆ Icc 0 T ∧
      ∀ θ ∈ Ioo 0 T, ∃ t ∈ S n, |θ - t| ≤ h n) :
    Tendsto (fun n ↦ exp (u n ^ 2 / 2) * law.real (excursion (S n) (u n))) l
      (𝓝 (T / (2 * π))) := by
  apply tendsto_order.mpr
  constructor
  · intro b hb
    have hl := (mesh_tail hh hm).const_mul (T / (2 * π))
    rw [mul_one] at hl
    filter_upwards [hu.eventually (eventually_ge_atTop 0),
      hh.eventually (gt_mem_nhds (half_pos pi_pos)), hs, hl.eventually (lt_mem_nhds hb)]
      with n hn hh' hS hb'
    refine hb'.trans_le ?_
    rw [mul_left_comm]
    exact mul_le_mul_of_nonneg_left (arc_lower hn hT hT' hS.1 hh' hS.2.2) (exp_pos _).le
  intro b hb
  have hc : Tendsto (fun d : ℝ ↦ (T + 2 * d) / (2 * π)) (𝓝[>] 0) (𝓝 (T / (2 * π))) := by
    simpa using
      ((show Continuous (fun d : ℝ ↦ (T + 2 * d) / (2 * π)) by fun_prop).continuousWithinAt
        (x := 0) (s := Ioi 0)).tendsto
  have hd₀ : ∀ᶠ d in 𝓝[>] (0 : ℝ), 0 < d ∧ d < π / 2 := by
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (Iio_mem_nhds (half_pos pi_pos))] with d hd hd'
    exact ⟨hd, hd'⟩
  obtain ⟨d, ⟨hd, hd'⟩, hd''⟩ := (hd₀.and (hc.eventually (gt_mem_nhds hb))).exists
  have hc := cos_pos_of_mem_Ioo (show d ∈ Ioo (-(π / 2)) (π / 2) from
    ⟨by linarith [pi_pos], hd'⟩)
  have he := (ray_tail (b := fun _ ↦ d) hc tendsto_const_nhds (hu.atTop_mul_const
    (sin_pos_of_pos_of_lt_pi hd (by linarith)))).const_add ((T + 2 * d) / (2 * π))
  rw [add_zero] at he
  filter_upwards [hu.eventually (eventually_ge_atTop 0), hs, he.eventually (gt_mem_nhds hd'')]
    with n hn hS hb'
  refine (mul_le_mul_of_nonneg_left (arc_upper hn hT hT' (le_of_lt hd) hd' hS.2.1)
    (exp_pos _).le).trans_lt ?_
  rw [mul_add, mul_left_comm, neg_div, ← exp_add, add_neg_cancel, exp_zero, mul_one]
  exact hb'

end
end Asymptotics.GaussianPolar
end
