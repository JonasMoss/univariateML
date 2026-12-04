module

public import UnivariateML.Family.Lomax
public import UnivariateML.Family.BurrHeld
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum

set_option linter.style.header false

public section

namespace Asymptotics.BurrCommon

open Real

/-- A common pointwise log-density bound for positive-power Burr models.
The variable (u) is the positive power of the rescaled observation.
The term (a/x) is the derivative of the power map divided by its value. -/
theorem logKernel_le {k u : ℝ} (hk : 0 < k) (hu : 0 < u) :
    log k + log u - (k + 1) * log (1 + u) ≤ -1 := by
  have hpos : 0 < 1 + u := by positivity
  have hlog : 0 < log (1 + u) := log_pos (by linarith)
  have hratio : u / (1 + u) ≤ log (1 + u) := by
    have h := one_sub_inv_le_log_of_pos hpos
    have he : u / (1 + u) = 1 - (1 + u)⁻¹ := by
      field_simp
      ring
    rwa [he]
  have h1 := log_le_log (div_pos hu hpos) hratio
  rw [log_div hu.ne' hpos.ne'] at h1
  have h2 := log_le_sub_one_of_pos (mul_pos hk hlog)
  rw [log_mul hk.ne' hlog.ne'] at h2
  linarith

/-- A shape-independent upper bound that vanishes as the power variable
diverges (in density rather than log-density units). -/
theorem logKernel_le_large {k u : ℝ} (hk : 0 < k) (hu : 0 < u) :
    log k + log u - (k + 1) * log (1 + u) ≤
      -1 - log (log (1 + u)) := by
  have hpos : 0 < 1 + u := by positivity
  have hlog : 0 < log (1 + u) := log_pos (by linarith)
  have h1 := log_le_log hu (show u ≤ 1 + u by linarith)
  have h2 := log_le_sub_one_of_pos (mul_pos hk hlog)
  rw [log_mul hk.ne' hlog.ne'] at h2
  linarith

/-- In the Lomax reported shape-rate coordinates the common bound is
independent of both coefficients. -/
theorem lomax_logDensity_le {k r x : ℝ} (hk : 0 < k) (hr : 0 < r) (hx : 0 < x) :
    UnivariateML.Lomax.logDensity k r x ≤ -1 - log x := by
  have h := logKernel_le hk (mul_pos hr hx)
  rw [log_mul hr.ne' hx.ne'] at h
  unfold UnivariateML.Lomax.logDensity
  linarith

/-- The high-rate face has a stronger one-observation bound. -/
theorem lomax_logDensity_le_large {k r x : ℝ} (hk : 0 < k) (hr : 0 < r) (hx : 0 < x) :
    UnivariateML.Lomax.logDensity k r x ≤
      -1 - log x - log (log (1 + r * x)) := by
  have h := logKernel_le_large hk (mul_pos hr hx)
  rw [log_mul hr.ne' hx.ne'] at h
  unfold UnivariateML.Lomax.logDensity
  linarith

/-- Small product of shape and rate forces the likelihood down uniformly. -/
theorem lomax_logDensity_le_product {k r x : ℝ} (hk : 0 < k) (hr : 0 < r)
    (hx : 0 < x) :
    UnivariateML.Lomax.logDensity k r x ≤ log (k * r) := by
  unfold UnivariateML.Lomax.logDensity
  rw [log_mul hk.ne' hr.ne']
  have h : 0 ≤ log (1 + r * x) := log_nonneg (by linarith [mul_pos hr hx])
  linarith [mul_nonneg (show 0 ≤ k + 1 by linarith) h]

/-- A large product with bounded rate has an exponential upper envelope
on the likelihood scale, without assuming a finite first moment. -/
theorem lomax_logDensity_le_bounded_rate {k r x R : ℝ} (hk : 0 < k) (hr : 0 < r)
    (hx : 0 < x) (hR : r ≤ R) :
    UnivariateML.Lomax.logDensity k r x ≤
      log (k * r) - (k * r) * (x / (1 + R * x)) := by
  have hu : 0 < 1 + r * x := by positivity
  have hR' : 0 < R := hr.trans_le hR
  have hv : 0 < 1 + R * x := by positivity
  have h := one_sub_inv_le_log_of_pos hu
  have he : 1 - (1 + r * x)⁻¹ = r * x / (1 + r * x) := by
    field_simp
    ring
  rw [he] at h
  have hden : 1 + r * x ≤ 1 + R * x := by nlinarith
  have hq := div_le_div_of_nonneg_left (mul_pos hr hx).le hu hden
  have hh := hq.trans h
  have hmul := mul_le_mul_of_nonneg_left hh hk.le
  have hlog := log_nonneg (show 1 ≤ 1 + r * x by linarith [mul_pos hr hx])
  unfold UnivariateML.Lomax.logDensity
  rw [log_mul hk.ne' hr.ne']
  calc
    _ ≤ log k + log r - k * (r * x / (1 + R * x)) := by nlinarith
    _ = _ := by ring

/-- For the log-data Burr likelihood, positive and negative observations
relative to the location give a two-sided linear penalty. -/
theorem softplus_penalty {k z : ℝ} (hk : 0 < k) :
    min 1 k * |z| ≤ UnivariateML.BurrHeld.softplus (-z) +
      k * UnivariateML.BurrHeld.softplus z := by
  have hsp (t : ℝ) : 0 ≤ UnivariateML.BurrHeld.softplus t := by
    unfold UnivariateML.BurrHeld.softplus
    exact log_nonneg (by linarith [exp_pos t])
  have hge (t : ℝ) : t ≤ UnivariateML.BurrHeld.softplus t := by
    unfold UnivariateML.BurrHeld.softplus
    calc
      t = log (exp t) := (log_exp t).symm
      _ ≤ _ := log_le_log (exp_pos t) (by linarith)
  by_cases hz : 0 ≤ z
  · rw [abs_of_nonneg hz]
    linarith [mul_le_mul_of_nonneg_right (min_le_right 1 k) hz,
      mul_le_mul_of_nonneg_left (hge z) hk.le,hsp (-z)]
  · rw [abs_of_neg (lt_of_not_ge hz)]
    linarith [mul_le_mul_of_nonneg_right (min_le_left 1 k)
      (neg_nonneg.mpr (le_of_not_ge hz)),hge (-z),mul_nonneg hk.le (hsp z)]

/-- A large first shape is handled in the shifted log-data intercept
w = c log(x/s) + log k. The bound is independent of k and has linear
decay in both tails, so it is useful even as k tends to infinity. -/
theorem shifted_logKernel_le {k w : ℝ} (hk : 2 ≤ k) :
    w - (k+1)*log (1 + exp w/k) ≤ 2*log 2 - |w| := by
  have hk' : 0 < k := by linarith
  have ha : 0 ≤ 2/k := by positivity
  have hb : 0 ≤ 1-2/k := sub_nonneg.mpr ((div_le_iff₀ hk').mpr (by simpa using hk))
  have hconc := strictConcaveOn_log_Ioi.concaveOn.2
    (show 1+exp w/2 ∈ Set.Ioi (0:ℝ) by change 0 < 1+exp w/2; positivity)
    (show (1:ℝ) ∈ Set.Ioi 0 by norm_num) ha hb (by ring : 2/k+(1-2/k)=1)
  simp only [smul_eq_mul,log_one,mul_zero,add_zero] at hconc
  have he : 2/k*(1+exp w/2)+(1-2/k)*1 = 1+exp w/k := by ring
  rw [he] at hconc
  have hmul := mul_le_mul_of_nonneg_left hconc hk'.le
  have he' : k*(2/k*log (1+exp w/2)) = 2*log (1+exp w/2) := by
    field_simp
  rw [he'] at hmul
  have hl : 0 ≤ log (1+exp w/k) := log_nonneg (by linarith [div_pos (exp_pos w) hk'])
  have hbound : w - (k+1)*log (1+exp w/k) ≤ w-2*log (1+exp w/2) := by
    nlinarith only [hmul,hl]
  apply hbound.trans
  by_cases hw : 0 ≤ w
  · have h := log_le_log (div_pos (exp_pos w) (by norm_num : (0:ℝ)<2))
        (show exp w/2 ≤ 1+exp w/2 by linarith)
    rw [log_div (exp_ne_zero _) (by norm_num),log_exp] at h
    rw [abs_of_nonneg hw]
    linarith
  · have h := log_nonneg (show 1 ≤ 1+exp w/2 by linarith [exp_pos w])
    rw [abs_of_neg (lt_of_not_ge hw)]
    linarith [log_nonneg (by norm_num : (1:ℝ)≤2)]

/-- Exact stable-chart identity for the existing physical Burr density. -/
theorem burr_shifted_logDensity {k c s x : ℝ} (hk : 0 < k) :
    UnivariateML.BurrHeld.logDensity k c s x + log x =
      log c + (c*log (x/s)+log k) -
        (k+1)*log (1+exp (c*log (x/s)+log k)/k) := by
  unfold UnivariateML.BurrHeld.logDensity UnivariateML.BurrHeld.softplus
  rw [exp_add, exp_log hk,mul_div_cancel_right₀ _ hk.ne']
  ring

/-- The large-shape envelope in physical parameters, including the
data-only log-Jacobian of the log observation chart. -/
theorem burr_large_shape_envelope {k c s x : ℝ} (hk : 2 ≤ k) :
    UnivariateML.BurrHeld.logDensity k c s x + log x ≤
      log c + 2*log 2 - |c*log (x/s)+log k| := by
  rw [burr_shifted_logDensity (by linarith : 0 < k)]
  linarith [shifted_logKernel_le (w := c*log (x/s)+log k) hk]

end Asymptotics.BurrCommon

end
