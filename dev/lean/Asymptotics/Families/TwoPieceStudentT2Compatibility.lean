module

public import Asymptotics.Families.TwoPieceStudentBase
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Positivity

@[expose] public section

open Real Set Filter Topology
namespace Asymptotics.TwoPieceStudentRegular

open UnivariateML.TwoPieceStudent (halfMoment)
open UnivariateML.SS3HeldMomentsShape (varianceFraction varianceFraction_pos)

theorem halfMoment_continuousAt_two : ContinuousAt halfMoment 2 := by
  unfold halfMoment
  have h1 : ContinuousAt Gamma ((2-1)/2 : ℝ) :=
    (differentiableAt_Gamma (fun m ↦ by linarith [Nat.cast_nonneg (α := ℝ) m])).continuousAt
  have h2 : ContinuousAt Gamma ((2:ℝ)/2) :=
    (differentiableAt_Gamma (fun m ↦ by linarith [Nat.cast_nonneg (α := ℝ) m])).continuousAt
  exact (h1.comp (f := fun v : ℝ ↦ (v-1)/2) (by fun_prop)).div
    (continuousAt_const.mul (h2.comp (f := fun v : ℝ ↦ v/2) (by fun_prop)))
    (mul_pos (sqrt_pos.2 pi_pos) (Gamma_pos_of_pos (by norm_num))).ne'

/-- Uniform in the skew fraction, including its two extremes. -/
theorem varianceFraction_lower {v u : ℝ} (hv : 2<v) (hu : u∈Icc (0:ℝ) 1) :
    1/(4*(v-2)) - halfMoment v^2 ≤ varianceFraction v u := by
  have ha : (1:ℝ)/4 ≤ (1-2*u)^2+u*(1-u) := by nlinarith [sq_nonneg (u-1/2)]
  have hb : (1-2*u)^2≤1 := by nlinarith [mul_nonneg hu.1 (sub_nonneg.mpr hu.2)]
  have hc := mul_le_mul_of_nonneg_right ha (show 0≤1/(v-2) by positivity)
  have hd := mul_le_mul_of_nonneg_left hb (sq_nonneg (halfMoment v))
  unfold varianceFraction
  rw [show 1/(4*(v-2))=1/4*(1/(v-2)) by rw [one_div, mul_inv_rev]; ring]
  simp only [div_eq_mul_inv, one_mul] at hc hd ⊢
  nlinarith

/-- A nonzero ordinary total width forces divergent reported SD as df falls
to two, regardless of the skew fraction. -/
theorem fixed_sd_excludes_t2 {σ : ℝ} (p : ℕ → V)
    (hp : ∀ n, p n∈domain) (hs : ∀ n, p n 1=σ)
    (hv : Tendsto (fun n ↦ p n 3) atTop (𝓝 2)) :
    Tendsto (fun n ↦ total (p n)) atTop (𝓝 0) := by
  have hm := halfMoment_continuousAt_two.tendsto.comp hv
  have hbounded : ∀ᶠ n in atTop, |halfMoment (p n 3)| < |halfMoment 2|+1 := by
    exact hm.eventually (p := fun y ↦ |y| < |halfMoment 2|+1) ( (isOpen_lt continuous_abs continuous_const).mem_nhds (by simp))
  have hdiff : Tendsto (fun n ↦ p n 3-2) atTop (𝓝 0) := by simpa using hv.sub_const 2
  have hpos : ∀ n, 0<p n 3-2 := fun n ↦ sub_pos.mpr (hp n).2.2
  have hinv : Tendsto (fun n ↦ (4*(p n 3-2))⁻¹) atTop atTop := by
    apply tendsto_inv_nhdsGT_zero.comp
    rw [tendsto_nhdsWithin_iff]
    exact ⟨by simpa using hdiff.const_mul 4, .of_forall fun n ↦ show 0 < 4*(p n 3-2) from mul_pos (by norm_num) (hpos n)⟩
  have hvar : Tendsto (fun n ↦ varianceFraction (p n 3) (w (p n 2))) atTop atTop := by
    apply tendsto_atTop.2
    intro b
    filter_upwards [(tendsto_atTop.1 hinv (b+(|halfMoment 2|+1)^2)), hbounded] with n hn hb
    have hw := w_mem (hp n).2.1
    have hl := varianceFraction_lower (hp n).2.2 ⟨hw.1.le,hw.2.le⟩
    have hsq : halfMoment (p n 3)^2≤(|halfMoment 2|+1)^2 := by
      rw [← sq_abs (halfMoment (p n 3))]
      exact pow_le_pow_left₀ (abs_nonneg _) hb.le 2
    rw [one_div] at hl
    linarith
  have hf : Tendsto (fun n ↦ factor (p n 3) (w (p n 2))) atTop atTop := by
    apply tendsto_atTop.2
    intro b
    have hroot := tendsto_atTop.1 (Real.tendsto_sqrt_atTop.comp hvar) (max b 0)
    filter_upwards [hroot] with n hn
    have hν : 1≤sqrt (p n 3) := by
      rw [← sqrt_one]
      exact sqrt_le_sqrt (by linarith [(hp n).2.2])
    change max b 0 ≤ sqrt (varianceFraction (p n 3) (w (p n 2))) at hn
    unfold factor
    exact (le_max_left b 0).trans (hn.trans (le_mul_of_one_le_left (sqrt_nonneg _) hν))
  have hi := tendsto_inv_atTop_zero.comp hf
  have hres := hi.const_mul σ
  simpa only [total, hs, div_eq_mul_inv, mul_zero, Function.comp_apply] using hres

end Asymptotics.TwoPieceStudentRegular
