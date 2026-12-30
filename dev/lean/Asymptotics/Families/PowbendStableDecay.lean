module

public import Asymptotics.Families.PowbendStableChar
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Decay of the stable characteristic function

Its real exponent is independent of the compensation. A dilation
gives the exact stable power and strict positivity follows by
looking at a neighborhood of π.

## Deviations

The decay constant is given by an integral. No special-function
evaluation or convention for the skewness parameter is required.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s : ℝ}

def loss (s t x : ℝ) := x ^ (-s) * (1 - cos (t * x))
def penalty (s : ℝ) := (∫ x in Ioi 0, loss s 1 x) / Z (s, 0)

theorem real_part (s t x : ℝ) :
    RCLike.re (density s (comp s t) x) = -loss s t x := by
  change (density s (comp s t) x).re = _
  simp [loss,density,comp,phase,Complex.real_smul,Complex.mul_re,Complex.mul_im,Complex.exp_re]
  ring

theorem loss_int (hs : 1 < s) (hu : s < 3) (t : ℝ) :
    IntegrableOn (loss s t) (Ioi 0) := by
  have h := (comp_test hs hu (le_refl |t|)).integrable.re
  simp_rw [real_part] at h
  simpa using h.neg

theorem penalty_pos (hs : 1 < s) (hu : s < 3) : 0 < penalty s := by
  have hp : 0 ≤ᵐ[volume.restrict (Ioi 0)] loss s 1 := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    exact mul_nonneg (rpow_nonneg (le_of_lt hx) _) (sub_nonneg.mpr (cos_le_one _))
  refine div_pos (lt_of_le_of_ne (integral_nonneg_of_ae hp) ?_) (Z_pos (valid hs le_rfl))
  intro he
  have hae := (integral_eq_zero_iff_of_nonneg_ae hp (loss_int hs hu 1)).mp he.symm
  have hc : ContinuousOn (loss s 1) (Ioi 0) := by
    intro x hx
    have hx' : 0 < x := hx
    exact ((continuousAt_id.rpow_const (Or.inl hx'.ne')).mul
      (show ContinuousAt (fun y : ℝ ↦ 1 - cos (1*y)) x by fun_prop)).continuousWithinAt
  have hh := Measure.eqOn_open_of_ae_eq hae isOpen_Ioi hc continuousOn_const
    (show π ∈ Ioi (0 : ℝ) from pi_pos)
  change loss s 1 π = 0 at hh
  rw [loss,one_mul,cos_pi] at hh
  exact (mul_pos (rpow_pos_of_pos pi_pos _) (show 0 < 1 - (-1 : ℝ) by norm_num)).ne' hh

theorem loss_scale (s t : ℝ) (ht : t ≠ 0) :
    (∫ x in Ioi 0, loss s t x) =
      |t| ^ (s - 1) * ∫ x in Ioi 0, loss s 1 x := by
  have ha := abs_pos.mpr ht
  have he : (∫ x in Ioi 0, loss s t x) =
      ∫ x in Ioi 0, |t| ^ s * loss s 1 (|t| * x) := by
    refine setIntegral_congr_fun measurableSet_Ioi ?_
    intro x hx
    have hx' : 0 < x := hx
    change loss s t x = |t| ^ s * loss s 1 (|t| * x)
    rw [loss,loss,one_mul,mul_rpow ha.le hx'.le,
      show cos (|t| * x) = cos (t * x) by
        rcases le_total 0 t with h|h
        · rw [abs_of_nonneg h]
        rw [abs_of_nonpos h, neg_mul,cos_neg],
      ← mul_assoc,← mul_assoc,← rpow_add ha,add_neg_cancel,rpow_zero,one_mul]
  rw [he,integral_const_mul,integral_comp_mul_left_Ioi _ _ ha,mul_zero,smul_eq_mul,rpow_sub ha,
    rpow_one,div_eq_mul_inv,mul_assoc]

theorem norm_char (hs : 1 < s) (hu : s < 3) {t : ℝ} (ht : t ≠ 0) :
    ‖characteristic s t‖ = exp (-penalty s * |t| ^ (s - 1)) := by
  have he := integral_re (comp_test hs hu (le_refl |t|)).integrable
  simp_rw [real_part] at he
  rw [integral_neg,loss_scale _ _ ht] at he
  change _ = (∫ x in Ioi 0, density s (comp s t) x).re at he
  rw [characteristic,Complex.norm_exp,exponent,Complex.div_ofReal_re,← he,penalty]
  congr 1
  ring

theorem char_decay (hs : 1 < s) (hu : s < 3) {x : ℝ} (hx : x ≠ 0) :
    Tendsto (fun n : ℕ ↦ ‖characteristic s ((n : ℝ) * x)‖) atTop (𝓝 0) := by
  have ht := tendsto_natCast_atTop_atTop.atTop_mul_const (abs_pos.mpr hx)
  have h := ((tendsto_rpow_atTop (sub_pos.mpr hs)).comp ht).const_mul_atTop
    (penalty_pos hs hu)
  apply (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp h)).congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  change exp (-(penalty s * ((n : ℝ) * |x|) ^ (s - 1))) = _
  rw [norm_char hs hu (mul_ne_zero (by positivity) hx),abs_mul,
    abs_of_nonneg (show (0 : ℝ) ≤ n from Nat.cast_nonneg _),neg_mul]

end
end Asymptotics.Powbend.Stable
end
