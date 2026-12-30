module

public import Asymptotics.Families.GandhCritical
import all Asymptotics.Families.GandhConsistency
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Directional tail correction at the critical Tukey exponent

Writing B for the skew transform, subtract the leading power of a
standardized observation from its log density. The remainder equals
log |B| / h minus log (exp (g z) / |B| + h |z|). Only the side with
g z > 0 receives a gain of linear order in the latent coordinate.

## Deviations

The tail is strictly positive. All formulas involving logarithms of
residuals require a nonzero observation on the standardized scale.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GQuantileAttainment
open Asymptotics.GandhSections

namespace Asymptotics.GandhCritical

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {g h t y z : ℝ}

open GandhSymmetric (r δ)

def W (g h z : ℝ) := forward (Gandh.shape g) 0 1 h z

def drift (g h y : ℝ) := ℓ g h y + r h * log |y|

def den (g h z : ℝ) := exp (g*z) / |Gandh.base g z| + h * |z|

theorem W_eq (g h z : ℝ) : W g h z = exp (h*(z^2/2)) * Gandh.base g z := by
  simp [W,forward,Gandh.shape]

theorem base_id (g z : ℝ) : exp (g*z) = 1 + g * Gandh.base g z := by
  by_cases hg : g = 0
  · simp [hg]
  rw [Gandh.base,ite_eq_right hg,mul_div_cancel₀ _ hg]
  ring

theorem base_mono (g : ℝ) : StrictMono (Gandh.base g) := by
  apply strictMono_of_deriv_pos
  intro z
  have he : HasDerivAt (Gandh.base g) (exp (g*z)) z := Gandh.deriv_B g z
  rw [he.deriv]
  exact exp_pos _

theorem base_ne (g : ℝ) (hz : z ≠ 0) : Gandh.base g z ≠ 0 :=
  fun he ↦ hz ((base_mono g).injective (he.trans (Gandh.regular g).center.symm))

theorem den_pos (g : ℝ) (hh : 0 < h) (hz : z ≠ 0) : 0 < den g h z := by
  have hb := base_ne g hz
  unfold den
  positivity

theorem W_log (g h : ℝ) (hz : z ≠ 0) :
    log |W g h z| = h*(z^2/2) + log |Gandh.base g z| := by
  rw [W_eq,abs_mul,abs_of_pos (exp_pos _),log_mul (exp_pos _).ne'
    (abs_pos.mpr (base_ne g hz)).ne',log_exp]

theorem drift_eq (g : ℝ) (hh : 0 < h) (hz : z ≠ 0) :
    drift g h (W g h z) = log |Gandh.base g z| / h - log (den g h z) := by
  have hb := abs_pos.mpr (base_ne g hz)
  have hj : jac (Gandh.shape g) 1 h z =
      exp (h*(z^2/2)) * (|Gandh.base g z| * den g h z) := by
    have hp : 0 ≤ z * Gandh.base g z := (Gandh.regular g).monoP z
    simp only [jac,Gandh.shape,one_mul,den]
    rw [mul_add |Gandh.base g z|,mul_div_cancel₀ _ hb.ne',
      show |Gandh.base g z| * (h * |z|) = h * (z * Gandh.base g z) by
        rw [← mul_assoc,mul_comm _ h,mul_assoc,mul_comm _ |z|,← abs_mul,abs_of_nonneg hp]]
  have he : ℓ g h (W g h z) = score (Gandh.shape g) 1 h z :=
    (GandhConsistency.transport g hh).base_eq z
  have hp := den_pos g hh hz
  rw [drift,he,score,hj,log_mul (exp_pos _).ne' (mul_pos hb hp).ne',
    log_exp,log_mul hb.ne' hp.ne',W_log _ _ hz,r]
  field_simp
  ring

theorem decompose (g : ℝ) (_hh : 0 < h) {q : V} (hq : q ∈ D) (hy : y ≠ q 0) :
    L (ℓ g h) y q = drift g h ((y - q 0) / q 1) - r h * log |y - q 0| + (1/h) * log (q 1) := by
  have hs : 0 < q 1 := hq
  rw [L,drift,abs_div,abs_of_pos hs,log_div (abs_pos.mpr (sub_ne_zero.mpr hy)).ne' hs.ne',r]
  ring

def d (g : ℝ) := min (-(Gandh.base g (-1))) (Gandh.base g 1)

theorem dpos (g : ℝ) : 0 < d g :=
  lt_min (neg_pos.mpr (Gandh.regular g).left) (Gandh.regular g).right

theorem d_le (g : ℝ) (hz : 1 ≤ |z|) : d g ≤ |Gandh.base g z| := by
  rcases le_abs.mp hz with h|h
  · exact ((min_le_right _ _).trans ((base_mono g).monotone h)).trans (le_abs_self _)
  · exact ((min_le_left _ _).trans (neg_le_neg ((base_mono g).monotone
      (le_neg.mp h)))).trans (neg_le_abs _)

theorem W_bound (g : ℝ) (hh : 0 < h) {K : ℝ} (hz : |z| ≤ K) :
    |W g h z| ≤ exp (h*(K^2/2) + (1+|g|)*K) := by
  rw [W_eq,abs_mul,abs_of_pos (exp_pos _),exp_add]
  have hs : z^2 ≤ K^2 := by rw [← sq_abs]; gcongr
  refine mul_le_mul ?_ ((GandhConsistency.B_bound g z).trans ?_) (abs_nonneg _) (exp_pos _).le
  · gcongr
  · gcongr

theorem den_bound (g : ℝ) (_hh : 0 < h) (hz : 1 ≤ |z|) :
    den g h z ≤ ((d g)⁻¹ + |g| + h) * |z| := by
  have hd := dpos g
  have hb := hd.trans_le (d_le g hz)
  have h₁ : exp (g*z) / |Gandh.base g z| ≤ (d g)⁻¹ + |g| := by
    rw [base_id,add_div]
    refine add_le_add ?_ ?_
    · rw [← one_div]
      exact one_div_le_one_div_of_le hd (d_le g hz)
    · rw [div_le_iff₀ hb,← abs_mul]
      exact le_abs_self _
  unfold den
  rw [add_mul]
  exact add_le_add_left (h₁.trans (le_mul_of_one_le_right (by positivity) hz)) _

theorem positive_gain (hz : 1 ≤ |z|) (hs : 0 < g * W g h z) :
    |g| * |z| - log ((d g)⁻¹ + |g|) ≤ log |Gandh.base g z| := by
  have hd := dpos g
  have hb := hd.trans_le (d_le g hz)
  rw [W_eq,mul_left_comm] at hs
  have hp := pos_of_mul_pos_right hs (exp_pos _).le
  have he : 0 < g*z := by
    rw [← one_lt_exp_iff,base_id]
    exact lt_add_of_pos_right _ hp
  rw [← abs_mul,abs_of_pos he,sub_le_iff_le_add',← log_mul (by positivity) hb.ne',le_log_iff_exp_le
    (by positivity),base_id,add_mul,← abs_mul,abs_of_pos hp]
  have h₂ : 1 ≤ (d g)⁻¹ * |Gandh.base g z| := by
    rw [← div_eq_inv_mul,le_div_iff₀ hd,one_mul]
    exact d_le g hz
  linarith

theorem negative_bound (hg : g ≠ 0) (hh : 0 < h) (hz : z ≠ 0) (hs : g * W g h z ≤ 0) :
    drift g h (W g h z) ≤ log (1/|g|) / h - log (h*|z|) := by
  rw [W_eq,mul_left_comm] at hs
  have hp : g * Gandh.base g z ≤ 0 := nonpos_of_mul_nonpos_right hs (exp_pos _)
  have hb : |Gandh.base g z| ≤ 1/|g| := by
    rw [le_div_iff₀ (abs_pos.mpr hg),mul_comm,← abs_mul,abs_of_nonpos hp]
    linarith [base_id g z,exp_pos (g*z)]
  rw [drift_eq _ hh hz]
  apply sub_le_sub (div_le_div_of_nonneg_right (log_le_log (abs_pos.mpr (base_ne g hz)) hb) hh.le)
  exact log_le_log (by positivity) (le_add_of_nonneg_left (by positivity))

theorem negative_small (hg : g ≠ 0) (hh : 0 < h) (hy : g * (y - t) ≤ 0) (he : y ≠ t)
    (A : ℝ) : ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q : V, q 1 = s → |t-q 0| ≤ |y-q 0| →
      L (ℓ g h) y q ≤ A + (1/h) * log s := by
  let D₀ := |y-t|/2
  have hd : 0 < D₀ := half_pos (abs_pos.mpr (sub_ne_zero.mpr he))
  let K := exp (log (1/|g|)/h - (A + r h * log D₀)) / h
  have hk : 0 < K := by unfold K; positivity
  let M := exp (h*(K^2/2)+(1+|g|)*K)
  have ht : Tendsto (fun s ↦ D₀/s) (𝓝[>] (0:ℝ)) atTop := by
    simp_rw [div_eq_mul_inv]
    exact tendsto_inv_nhdsGT_zero.const_mul_atTop hd
  filter_upwards [self_mem_nhdsWithin,ht.eventually (eventually_gt_atTop M)] with s hs hl q hq hm
  have hd' : D₀ ≤ |y-q 0| := by
    have h' := abs_sub (y - q 0) (t - q 0)
    rw [sub_sub_sub_cancel_right] at h'
    unfold D₀
    linarith
  have hs' : 0 < q 1 := hq.symm ▸ (show 0 < s from hs)
  have hm' : g * (y-q 0) ≤ 0 := by
    have h₁ : |g*(t-q 0)| ≤ |g*(y-q 0)| := by rw [abs_mul,abs_mul]; gcongr
    by_contra! hu
    rw [abs_of_pos hu] at h₁
    have h₂ : g*(y-t) ≠ 0 := mul_ne_zero hg (sub_ne_zero.mpr he)
    linarith [lt_of_le_of_ne hy h₂,le_abs_self (g*(t-q 0))]
  obtain ⟨z,hz⟩ := (GandhConsistency.transport g hh).onto ((y-q 0)/q 1)
  change W g h z = _ at hz
  have hz' : K < |z| := by
    by_contra! hu
    have hw := W_bound g hh hu
    rw [hz,abs_div,abs_of_pos hs',hq] at hw
    exact hl.not_ge ((div_le_div_of_nonneg_right hd' (show 0 < s from hs).le).trans hw)
  have hx : g * W g h z ≤ 0 := by
    rw [hz,← mul_div_assoc]
    exact div_nonpos_of_nonpos_of_nonneg hm' hs'.le
  have hr : 0 < r h := by unfold r; positivity
  have hL : log (1/|g|)/h - (A + r h * log D₀) ≤ log (h*|z|) := by
    rw [le_log_iff_exp_le (mul_pos hh (hk.trans hz')),mul_comm h |z|]
    exact (div_le_iff₀ hh).mp hz'.le
  rw [decompose g hh (q := q) hs' (sub_ne_zero.mp (abs_pos.mp (hd.trans_le hd'))),← hq,← hz]
  linarith [negative_bound hg hh (abs_pos.mp (hk.trans hz')) hx,
    mul_le_mul_of_nonneg_left (log_le_log hd hd') hr.le]

end
end Asymptotics.GandhCritical
end
