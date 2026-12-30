module

public import Asymptotics.Families.PearsonIVGaussianLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainable Gaussian comparisons under Pearson IV holds

Three explicit paths cover free location and scale, held location
and held scale. They determine the Gaussian means available under
the restrictions, including arbitrary means at held location when
skew is free.

## Deviations

All limiting widths are positive. Zero residual variance can
instead be tested by sending the Gaussian width to zero.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

variable {ι : Type*} {l : Filter ι} {P : ι → V} {p : V} {w u c : ℝ}
variable {n : ℕ} {x : Fin n → ℝ} {B : ℝ}

theorem width_eq (hp : p ∈ proper) :
    width p = sqrt (((mode p - p 0)^2 + (p 1)^2) / (2 * p 2)) := by
  rw [width,Q_eq hp]

theorem power_top : Tendsto (fun r : ℝ ↦ r^2/2) atTop atTop :=
  (tendsto_pow_atTop (by norm_num : (2:ℕ) ≠ 0)).atTop_div_const two_pos

theorem power_large : ∀ᶠ r : ℝ in atTop, 0 < r ∧ 1 ≤ r^2/2 :=
  (eventually_gt_atTop _).and (power_top.eventually (eventually_ge_atTop _))

private theorem id_top : Tendsto (fun r : ℝ ↦ r) atTop atTop := tendsto_id

theorem width_path {r : ℝ} (hr : 0 < r) (hp : p ∈ proper) (hm : p 2 = r ^ 2 / 2) :
    width p = sqrt (((mode p - p 0)/r)^2 + (p 1 / r)^2) := by
  rw [width_eq hp,hm]
  congr 1
  field_simp

theorem skew_path (c ν : ℝ) (hw : 0 < w) (x : Fin n → ℝ) :
    Tendsto (fun r : ℝ ↦ logLik x c (w*r) (r^2/2) ν) atTop (𝓝 (normal x c w)) := by
  let P (r : ℝ) : V := !₂[c,w*r,r^2/2,ν]
  have hp : ∀ᶠ r : ℝ in atTop, P r ∈ proper := power_large.mono fun r h ↦
    ⟨mul_pos hw h.1, lt_of_lt_of_le (by norm_num : (1:ℝ)/2 < 1) h.2⟩
  have hc : Tendsto (fun r ↦ mode (P r)) atTop (𝓝 c) := by
    have ht := ((tendsto_const_nhds (x := w*ν)).div_atTop id_top).const_sub c
    rw [sub_zero] at ht
    apply ht.congr'
    filter_upwards [eventually_gt_atTop 0] with r hr
    change c - w*ν/r = c - w*r*ν / (2*(r^2/2))
    field_simp
  have ht : Tendsto (fun r ↦ width (P r)) atTop (𝓝 w) := by
    have hlim := ((((hc.sub_const c).div_atTop id_top).pow 2).add_const (w^2)).sqrt
    rw [zero_pow (by norm_num : 2 ≠ 0),zero_add,sqrt_sq hw.le] at hlim
    apply hlim.congr'
    filter_upwards [hp,eventually_gt_atTop 0] with r h hr
    rw [width_path hr h rfl]
    change sqrt (((mode (P r)-c)/r)^2 + w^2) = sqrt (((mode (P r)-c)/r)^2 + (w*r/r)^2)
    rw [mul_div_cancel_right₀ _ hr.ne']
  exact normal_limit hp power_top hc ht hw x

def target (t σ c r : ℝ) : V := !₂[t,σ,r^2/2,r^2*(t-c)/σ]

theorem target_mode (t c : ℝ) {σ r : ℝ} (hs : 0 < σ) (hr : 0 < r) :
    mode (target t σ c r) = c := by
  change t - σ * (r^2*(t-c)/σ) / (2 * (r^2/2)) = c
  field_simp
  ring

theorem location_path (c t : ℝ) (hw : 0 < w) (x : Fin n → ℝ) :
    Tendsto (fun r : ℝ ↦ value x (target t (w*r) c r)) atTop (𝓝 (normal x c w)) := by
  let P (r : ℝ) := target t (w*r) c r
  have hp : ∀ᶠ r : ℝ in atTop, P r ∈ proper := power_large.mono fun r h ↦
    ⟨mul_pos hw h.1, lt_of_lt_of_le (by norm_num : (1:ℝ)/2 < 1) h.2⟩
  have hc : Tendsto (fun r ↦ mode (P r)) atTop (𝓝 c) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop 0] with r hr
    exact (target_mode t c (mul_pos hw hr) hr).symm
  have ht : Tendsto (fun r ↦ width (P r)) atTop (𝓝 w) := by
    have hlim := ((((hc.sub_const t).div_atTop id_top).pow 2).add_const (w^2)).sqrt
    rw [zero_pow (by norm_num : 2 ≠ 0),zero_add,sqrt_sq hw.le] at hlim
    apply hlim.congr'
    filter_upwards [hp,eventually_gt_atTop 0] with r h hr
    rw [width_path hr h rfl]
    change sqrt (((mode (P r)-t)/r)^2 + w^2) = sqrt (((mode (P r)-t)/r)^2 + (w*r/r)^2)
    rw [mul_div_cancel_right₀ _ hr.ne']
  exact normal_limit hp power_top hc ht hw x

theorem scale_path (c : ℝ) {σ : ℝ} (hs : 0 < σ) (hw : 0 < w) (x : Fin n → ℝ) :
    Tendsto (fun r : ℝ ↦ value x (target (c+w*r) σ c r)) atTop (𝓝 (normal x c w)) := by
  let P (r : ℝ) := target (c+w*r) σ c r
  have hp : ∀ᶠ r : ℝ in atTop, P r ∈ proper := power_large.mono fun r h ↦
    ⟨hs, lt_of_lt_of_le (by norm_num : (1:ℝ)/2 < 1) h.2⟩
  have hc : Tendsto (fun r ↦ mode (P r)) atTop (𝓝 c) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop 0] with r hr
    exact (target_mode _ c hs hr).symm
  have ht : Tendsto (fun r ↦ width (P r)) atTop (𝓝 w) := by
    have hlim := ((((tendsto_const_nhds (x := σ)).div_atTop id_top).pow 2).const_add (w^2)).sqrt
    rw [zero_pow (by norm_num : 2 ≠ 0),add_zero,sqrt_sq hw.le] at hlim
    apply hlim.congr'
    filter_upwards [hp,eventually_gt_atTop 0] with r h hr
    rw [width_path hr h rfl]
    change sqrt (w^2 + (σ/r)^2) =
      sqrt (((mode (target (c+w*r) σ c r)-(c+w*r))/r)^2 + (σ/r)^2)
    rw [target_mode _ _ hs hr, show (c - (c + w*r))/r = -w by field_simp; ring,neg_sq]
  exact normal_limit hp power_top hc ht hw x

theorem not_constant (hn : 0 < n) (h : ∀ w > 0, normal x c w ≤ B) :
    ∃ j, x j ≠ c := by
  by_contra! h'
  have hn' : (0:ℝ) < n := by positivity
  let u := -(B/n + 1 + log (sqrt (2*π)))
  have hl := h _ (exp_pos u)
  simp only [normal,h',sub_self,zero_div,zero_pow (by norm_num : 2 ≠ 0),neg_zero,log_exp,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hl
  unfold u at hl
  linarith [mul_div_cancel₀ B hn'.ne']

end Power

end
end Asymptotics.PearsonIV.Mixed
end
