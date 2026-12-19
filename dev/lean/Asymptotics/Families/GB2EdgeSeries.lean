module

public import Asymptotics.Families.GB2EdgeLaw
import Mathlib.Analysis.Calculus.SmoothSeries
import Mathlib.Analysis.Calculus.ContDiff.Deriv

set_option linter.style.header false

/-! # Smooth exponential sums on the inverse transformed gamma axis

Every polynomial moment of the exponentially tilted centered marks
converges for positive tilts. Termwise differentiation in the tilt
raises the moment order by one. This gives continuously differentiable
score series jointly in log amplitude and tilt.

## Deviations

The convergence arguments require an arrival path and positive tilt.
There is no assertion at tilt zero.
-/

@[expose] public section
open Real Filter Topology Set
open scoped ContDiff
namespace Asymptotics.GB2Edge
noncomputable section

def v (E : Path) (a t : ℝ) (i : ℕ) := exp (a - (E i - E 0)*t)

private def term (E : Path) (p i : ℕ) (t : ℝ) :=
  (E i - E 0) ^ p * exp (-(t * (E i - E 0)))

private def moment (E : Path) (p : ℕ) (t : ℝ) := ∑' i, term E p i t

variable {E : Path} (h : Arrival E) {t : ℝ}

include h in
private theorem term_summable (p : ℕ) (ht : 0 < t) :
    Summable (fun i ↦ term E p i t) := by
  let c := t/2
  have hc := half_pos ht
  have hpos (i : ℕ) := sub_nonneg.mpr (h.strict.monotone (Nat.zero_le i))
  apply Summable.of_nonneg_of_le (fun i ↦ mul_nonneg (pow_nonneg (hpos i) p) (exp_pos _).le)
    _ ((marks_summable h.growth hc).mul_left ((p.factorial : ℝ) / c ^ p))
  intro i
  let y := E i - E 0
  have hfac := pow_div_factorial_le_exp _ (mul_nonneg hc.le (hpos i)) p
  have hp : y ^ p ≤ ((p.factorial : ℝ) / c ^ p) * exp (c*y) := by
    rw [div_mul_eq_mul_div, le_div_iff₀ (pow_pos hc _)]
    rw [div_le_iff₀ (by positivity), mul_pow] at hfac
    rw [mul_comm, mul_comm (p.factorial : ℝ)]
    exact hfac
  apply (mul_le_mul_of_nonneg_right hp (exp_pos (-(t*y))).le).trans
  rw [mul_assoc, ← exp_add, show c*y + -(t*y) = -(t/2*y) by unfold c; ring]

private theorem term_deriv (E : Path) (p i : ℕ) (t : ℝ) :
    HasDerivAt (term E p i) (-term E (p+1) i t) t := by
  have ht := (((hasDerivAt_id' t).mul_const (E i - E 0)).neg.exp).const_mul ((E i - E 0)^p)
  convert ht using 1
  · rfl
  unfold term
  simp only [pow_succ, Pi.neg_apply]
  ring

include h in
private theorem moment_deriv (p : ℕ) (ht : 0 < t) :
    HasDerivAt (moment E p) (-moment E (p+1) t) t := by
  unfold moment
  rw [← tsum_neg]
  refine hasDerivAt_tsum_of_isPreconnected
    (g := term E p) (g' := fun i s ↦ -term E (p+1) i s)
    (term_summable h (p+1) (half_pos ht)) isOpen_Ioi (convex_Ioi _).isPreconnected
    (fun i s _ ↦ term_deriv E p i s) ?_ (half_lt_self ht) (term_summable h p ht) (half_lt_self ht)
  intro i s hs
  have hy := sub_nonneg.mpr (h.strict.monotone (Nat.zero_le i))
  unfold term
  rw [norm_neg, Real.norm_of_nonneg (mul_nonneg (pow_nonneg hy _) (exp_pos _).le)]
  exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg
    (mul_le_mul_of_nonneg_right (le_of_lt hs) hy))) (pow_nonneg hy _)

include h in
private theorem moment_smooth (p : ℕ) (ht : 0 < t) :
    ContDiffAt ℝ 1 (moment E p) t := by
  have hd : ContDiffOn ℝ 1 (moment E p) (Ioi 0) := by
    rw [show (1 : ℕ∞ω) = 0 + 1 by simp, contDiffOn_succ_iff_deriv_of_isOpen isOpen_Ioi]
    refine ⟨fun _ hs ↦ (moment_deriv h p hs).differentiableAt.differentiableWithinAt,by simp,?_⟩
    rw [contDiffOn_zero]
    have hc : ContinuousOn (fun s ↦ -moment E (p+1) s) (Ioi 0) :=
      fun _ hs ↦ (moment_deriv h (p+1) hs).continuousAt.neg.continuousWithinAt
    exact hc.congr (fun _ hs ↦ (moment_deriv h p hs).deriv)
  exact hd.contDiffAt (Ioi_mem_nhds ht)

private theorem v_term (E : Path) (a t : ℝ) (i : ℕ) :
    v E a t i = exp a * term E 0 i t := by
  rw [v,term,pow_zero,one_mul,← exp_add,sub_eq_add_neg,mul_comm (E i - E 0)]

private theorem gap_term (E : Path) (a t : ℝ) (i : ℕ) :
    (E i - E 0) * v E a t i = exp a * term E 1 i t := by
  rw [v_term,term,term,pow_one,pow_zero,one_mul,mul_left_comm]

private theorem sq_term (E : Path) (a t : ℝ) (i : ℕ) :
    (v E a t i) ^ 2 = v E (2*a) (2*t) i := by
  rw [v,v,sq,← exp_add]
  congr 1
  ring

private theorem log_term (E : Path) (a t : ℝ) (i : ℕ) :
    v E a t i * log (v E a t i) =
      a * v E a t i - t * ((E i - E 0) * v E a t i) := by
  rw [v,log_exp]
  ring

private theorem v_tsum (E : Path) (a t : ℝ) :
    (∑' i, v E a t i) = exp a * moment E 0 t := by
  simp_rw [v_term,tsum_mul_left,moment]

private theorem gap_tsum (E : Path) (a t : ℝ) :
    (∑' i, (E i - E 0) * v E a t i) = exp a * moment E 1 t := by
  simp_rw [gap_term,tsum_mul_left,moment]

include h

theorem v_summable (a : ℝ) (ht : 0 < t) : Summable (v E a t) :=
  ((term_summable h 0 ht).mul_left (exp a)).congr fun i ↦ (v_term E a t i).symm

theorem v_gap_summable (a : ℝ) (ht : 0 < t) :
    Summable (fun i ↦ (E i - E 0) * v E a t i) :=
  ((term_summable h 1 ht).mul_left (exp a)).congr fun i ↦ (gap_term E a t i).symm

theorem v_sq_summable (a : ℝ) (ht : 0 < t) :
    Summable (fun i ↦ (v E a t i) ^ 2) :=
  (v_summable h (2*a) (show 0 < 2*t by positivity)).congr fun i ↦ (sq_term E a t i).symm

theorem v_log_summable (a : ℝ) (ht : 0 < t) :
    Summable (fun i ↦ v E a t i * log (v E a t i)) :=
  (((v_summable h a ht).mul_left a).sub ((v_gap_summable h a ht).mul_left t)).congr
    fun i ↦ (log_term E a t i).symm

theorem v_hasDerivAt (a : ℝ) (ht : 0 < t) :
    HasDerivAt (fun s ↦ ∑' i, v E a s i) (-(∑' i, (E i - E 0) * v E a t i)) t := by
  simp_rw [v_tsum,gap_tsum,← mul_neg]
  exact (moment_deriv h 0 ht).const_mul (exp a)

theorem v_contDiffAt (a : ℝ) (ht : 0 < t) :
    ContDiffAt ℝ 1 (fun z : ℝ × ℝ ↦ ∑' i, v E z.1 z.2 i) (a,t) := by
  simp_rw [v_tsum]
  exact contDiffAt_fst.exp.mul ((moment_smooth h 0 ht).comp (a,t) contDiffAt_snd)

theorem v_sq_contDiffAt (a : ℝ) (ht : 0 < t) :
    ContDiffAt ℝ 1 (fun z : ℝ × ℝ ↦ ∑' i, (v E z.1 z.2 i) ^ 2) (a,t) := by
  simp_rw [sq_term]
  exact (v_contDiffAt h (2*a) (show 0 < 2*t by positivity)).comp (a,t)
    (f := fun z : ℝ × ℝ ↦ (2*z.1,2*z.2)) (by fun_prop)

theorem v_log_contDiffAt (a : ℝ) (ht : 0 < t) :
    ContDiffAt ℝ 1 (fun z : ℝ × ℝ ↦ ∑' i, v E z.1 z.2 i * log (v E z.1 z.2 i)) (a,t) := by
  have hs : ContDiffAt ℝ 1 (fun z : ℝ × ℝ ↦ ∑' i, (E i - E 0) * v E z.1 z.2 i) (a,t) := by
    simp_rw [gap_tsum]
    exact contDiffAt_fst.exp.mul ((moment_smooth h 1 ht).comp (a,t) contDiffAt_snd)
  apply ((contDiffAt_fst.mul (v_contDiffAt h a ht)).sub
    (contDiffAt_snd.mul hs)).congr_of_eventuallyEq
  filter_upwards [(continuous_snd.tendsto (a,t)).eventually_const_lt ht] with z hz
  simp only [log_term]
  rw [((v_summable h z.1 hz).mul_left z.1).tsum_sub
    ((v_gap_summable h z.1 hz).mul_left z.2), tsum_mul_left, tsum_mul_left]

end
end Asymptotics.GB2Edge
end
