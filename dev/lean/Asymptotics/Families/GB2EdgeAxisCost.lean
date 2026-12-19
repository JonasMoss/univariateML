module

public import Asymptotics.Families.GB2EdgeLaw

set_option linter.style.header false

/-! # A uniform cost for smoothing a double Pareto contact

At a mark where the contact slope lies strictly between its left and
right bounds, the smoothing penalty exceeds the linear interpolation
by a fixed multiple of the smoothing width, up to the log shift.
Only linear lower bounds are needed at earlier observations.

## Deviations

The two widths are strictly positive. The interpolation margin is an
input, and these inequalities do not require a maximizing fit.
-/

@[expose] public section
open Real
namespace Asymptotics.GB2Edge

private theorem soft_bound {u k : ℝ} (hu : 0 < u) (hk : 0 < k) (D : ℝ) :
    (log (1 + exp (D/u)) - log (1 + u/k))*u ≤ k * penalty u k (-D) := by
  rw [penalty, ite_eq_left hu, ite_eq_left hk, neg_neg, ← mul_assoc, mul_div_cancel₀ _ hk.ne',
    mul_comm _ u, ← log_div (by positivity) (by positivity)]
  apply mul_le_mul_of_nonneg_left _ hu.le
  apply log_le_log (by positivity)
  rw [add_div]
  exact add_le_add_left ((div_le_one (by positivity)).mpr
    (le_add_of_nonneg_right (by positivity))) _

private theorem log_bound (t : ℝ) : t ≤ log (1 + exp t) :=
  (log_exp t).symm.trans_le (log_le_log (exp_pos _) (le_add_of_nonneg_left zero_le_one))

private theorem interpolate {δ τ : ℝ} (hd : 0 < δ) (hl : δ ≤ τ) (hh : τ ≤ 1 - δ) (t : ℝ) :
    τ*t + δ*log 2 ≤ log (1 + exp t) := by
  have hδ : 0 ≤ 1 - δ := by linarith
  rcases le_total 0 t with ht | ht
  · have h₂ : log 2 ≤ log (1 + exp t) :=
      log_le_log (by norm_num) (by linarith [one_le_exp_iff.mpr ht])
    linarith only [mul_le_mul_of_nonneg_right hh ht,
      mul_le_mul_of_nonneg_left (log_bound t) hδ, mul_le_mul_of_nonneg_left h₂ hd.le]
  · have h₂ : log 2 + t ≤ log (1 + exp t) := by
      have h := log_le_log (show 0 < 2 * exp t by positivity)
        (show 2 * exp t ≤ 1 + exp t by linarith [exp_le_one_iff.mpr ht])
      rwa [log_mul (by norm_num) (exp_pos t).ne',log_exp] at h
    have h₀ : 0 ≤ log (1 + exp t) := log_nonneg (le_add_of_nonneg_right (exp_pos t).le)
    linarith only [mul_le_mul_of_nonpos_right hl ht, mul_nonneg hδ h₀,
      mul_le_mul_of_nonneg_left h₂ hd.le]

theorem earlier_cost {u k : ℝ} (hu : 0 < u) (hk : 0 < k) (D : ℝ) :
    D - log (1+u/k)*u ≤ k * penalty u k (-D) := by
  apply le_trans _ (soft_bound hu hk D)
  rw [sub_mul]
  exact sub_le_sub_right (by simpa [hu.ne'] using
    mul_le_mul_of_nonneg_right (log_bound (D/u)) hu.le) _

theorem kink_cost {u k δ τ D : ℝ} (hu : 0 < u) (hk : 0 < k) (hd : 0 < δ)
    (hl : δ ≤ τ) (hh : τ ≤ 1 - δ) :
    τ*D + (δ * log 2 - log (1+u/k))*u ≤ k * penalty u k (-D) := by
  apply le_trans _ (soft_bound hu hk D)
  have h := mul_le_mul_of_nonneg_right (interpolate hd hl hh (D/u)) hu.le
  rw [add_mul,mul_assoc,div_mul_cancel₀ _ hu.ne'] at h
  linarith only [h]

end Asymptotics.GB2Edge
end
