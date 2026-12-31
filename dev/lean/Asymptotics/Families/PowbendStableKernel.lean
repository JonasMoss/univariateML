module

public import Asymptotics.Families.PowbendStableGrid
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Compensated stable characteristic exponent

Above two the compensation is the whole rank. At or below two the
compensation decays exponentially, keeping the mean correction finite
without introducing a jump into the Riemann sum.

## Deviations

The limiting stable law is specified by its Lévy exponent, with the
damping convention stated here rather than a stable-law chart.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s M x t : ℝ}

def centre (s x : ℝ) := if 2 < s then x else x * exp (-x)
def power (s : ℝ) := if 2 < s then (1 : ℝ) else 0
def phase (t x : ℝ) := Complex.exp ((↑(t * x) : ℂ) * Complex.I)
def comp (s t x : ℝ) : ℂ := phase t x - 1 - (↑(t * centre s x) : ℂ) * Complex.I
def budget (M : ℝ) := (exp 1 + 3) * M ^ 2 + M + 2

theorem centre_cont (s : ℝ) : Continuous (centre s) := by
  unfold centre
  split_ifs <;> fun_prop

theorem damped_le (hx : 0 ≤ x) : x * exp (-x) ≤ 1 := by
  rw [exp_neg,← div_eq_mul_inv,div_le_iff₀ (exp_pos _)]
  linarith [add_one_le_exp x]

theorem centre_le (s : ℝ) (hx : 0 ≤ x) :
    0 ≤ centre s x ∧ centre s x ≤ x ∧ x - centre s x ≤ x ^ 2 := by
  unfold centre
  split
  · exact ⟨hx,le_rfl,by simpa using sq_nonneg x⟩
  refine ⟨by positivity, mul_le_of_le_one_right hx (exp_le_one_iff.mpr (by linarith)), ?_⟩
  nlinarith [mul_le_mul_of_nonneg_left (add_one_le_exp (-x)) hx]

theorem centre_power (s : ℝ) (hx : 0 < x) : centre s x ≤ x ^ power s := by
  unfold centre power
  split
  · simp
  simpa using damped_le hx.le

theorem power_le (s : ℝ) : 0 ≤ power s ∧ power s ≤ 1 := by
  unfold power
  split <;> norm_num

theorem power_lt (hs : 1 < s) : power s < s - 1 := by
  unfold power
  split <;> linarith

theorem phase_norm (t x : ℝ) : ‖phase t x‖ = 1 := by
  simp [phase,Complex.norm_exp,Complex.mul_re]

theorem quadratic (u : ℝ) :
    ‖Complex.exp ((↑u : ℂ) * Complex.I) - 1 - u * Complex.I‖ ≤
      (exp 1 + 3) * u ^ 2 := by
  rcases le_total |u| 1 with hu|hu
  · have h := Complex.norm_exp_sub_sum_le_norm_mul_exp ((↑u : ℂ) * Complex.I) 2
    norm_num [Finset.sum_range_succ,Complex.norm_mul,sq_abs] at h
    rw [sub_sub]
    exact h.trans (by nlinarith [mul_le_mul_of_nonneg_left (exp_le_exp.mpr hu) (sq_nonneg u)])
  have he : ‖Complex.exp ((↑u : ℂ) * Complex.I)‖ = 1 := by
    simp [Complex.norm_exp,Complex.mul_re]
  refine (norm_sub_le _ _).trans ((add_le_add_left (norm_sub_le _ _) _).trans ?_)
  simp only [he,norm_one,norm_mul,Complex.norm_I,mul_one,Complex.norm_real,Real.norm_eq_abs]
  nlinarith [sq_abs u,mul_nonneg (exp_pos 1).le (sq_nonneg u)]

theorem comp_small (s : ℝ) (ht : |t| ≤ M) (hx : 0 < x) :
    ‖comp s t x‖ ≤ budget M * x ^ 2 := by
  obtain ⟨_,hb,hc⟩ := centre_le s hx.le
  have hm := (abs_nonneg t).trans ht
  have he : comp s t x =
      (phase t x - 1 - (↑(t*x) : ℂ) * Complex.I) +
        (↑(t * (x - centre s x)) : ℂ) * Complex.I := by
    unfold comp
    push_cast
    ring
  rw [he]
  refine (norm_add_le _ _).trans (add_le_add (quadratic (t*x)) le_rfl |>.trans ?_)
  rw [norm_mul,Complex.norm_I,mul_one,Complex.norm_real,Real.norm_eq_abs,abs_mul,
    abs_of_nonneg (sub_nonneg.mpr hb),mul_pow]
  have h₁ := mul_le_mul ht hc (sub_nonneg.mpr hb) hm
  have h₂ := mul_le_mul_of_nonneg_left
    (mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (abs_nonneg _) ht 2) (sq_nonneg x))
    (show 0 ≤ exp 1 + 3 by positivity)
  rw [sq_abs] at h₂
  unfold budget
  linarith [sq_nonneg x]

theorem budget_nonneg (hM : 0 ≤ M) : 0 ≤ budget M := by unfold budget; positivity

theorem comp_large (s : ℝ) (ht : |t| ≤ M) (hx : 0 < x) :
    ‖comp s t x‖ ≤ budget M * x ^ power s := by
  have hm := (abs_nonneg t).trans ht
  rcases le_total x 1 with hu|hu
  · refine (comp_small s ht hx).trans (mul_le_mul_of_nonneg_left ?_ (budget_nonneg hm))
    rw [← Real.rpow_ofNat]
    exact rpow_le_rpow_of_exponent_ge hx hu (by linarith [(power_le s).2])
  have h₀ : 1 ≤ x ^ power s := one_le_rpow hu (power_le s).1
  unfold comp
  refine (norm_sub_le _ _).trans ((add_le_add_left (norm_sub_le _ _) _).trans ?_)
  rw [phase_norm,norm_one,norm_mul,Complex.norm_I,mul_one,Complex.norm_real,Real.norm_eq_abs,
    abs_mul,abs_of_nonneg (centre_le s hx.le).1]
  have h := mul_le_mul ht (centre_power s hx) (centre_le s hx.le).1 hm
  have h' := mul_nonneg (show 0 ≤ (exp 1 + 3) * M ^ 2 by positivity)
    (show 0 ≤ x ^ power s by positivity)
  unfold budget
  linarith

theorem comp_cont (s : ℝ) : Continuous (fun p : ℝ × ℝ ↦ comp s p.1 p.2) := by
  have := centre_cont s
  unfold comp phase
  fun_prop

theorem comp_test (hs : 1 < s) (hu : s < 3) (ht : |t| ≤ M) :
    Test s (power s) (budget M) (comp s t) :=
  ⟨hu,power_lt hs,budget_nonneg ((abs_nonneg _).trans ht),
    (comp_cont s).comp (continuous_const.prodMk continuous_id),
    fun _ hx ↦ comp_small s ht hx, fun _ hx ↦ comp_large s ht hx⟩

def exponent (s t : ℝ) : ℂ := (∫ x in Ioi 0, density s (comp s t) x) / Z (s, 0)
def characteristic (s t : ℝ) := Complex.exp (exponent s t)

theorem exponent_cont (hs : 1 < s) (hu : s < 3) (t : ℝ) :
    ContinuousAt (exponent s) t := by
  have hcont : ∀ᶠ u in 𝓝 t, |u| ≤ |t| + 1 :=
    (continuous_abs.continuousAt (x := t)).eventually (Iic_mem_nhds (by simp))
  unfold exponent
  apply ContinuousAt.div_const
  apply tendsto_integral_filter_of_dominated_convergence _
    (hcont.mono (fun u hh ↦ (comp_test hs hu hh).integrable.aestronglyMeasurable)) _
      (comp_test hs hu (show |t| ≤ |t| + 1 by simp)).env
  · refine ae_of_all _ fun x ↦ ?_
    exact ((comp_cont s).comp (continuous_id.prodMk (continuous_const (y := x)))).continuousAt
      |>.const_smul _
  filter_upwards [hcont] with u hh
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact (comp_test hs hu hh).bound hx le_rfl

theorem characteristic_cont (hs : 1 < s) (hu : s < 3) :
    ContinuousAt (characteristic s) 0 :=
  Complex.continuous_exp.continuousAt.comp (exponent_cont hs hu _)

end
end Asymptotics.Powbend.Stable
end
