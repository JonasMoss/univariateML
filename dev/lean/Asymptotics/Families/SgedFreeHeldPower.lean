module

public import Asymptotics.Special.Binet
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

/-! # Temperature derivative of a power on the opposite SGED side

For fixed opposite temperature q > 0, s = (Y+z)/(q λ) is independent
of the tested temperature p. Differentiating in p is differentiating
in t = p+q. The analytic extension of log(1+x)/x gives the n-scaled
derivative limit without subtracting divergent terms.

## Deviations

The summed limit requires a linear lower bound on the standardized marks.
The gamma terms in the likelihood are separate.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedFreeHeld
open Binet

noncomputable def power (N s t : ℝ) := (max (1 - s * t / N) 0) ^ (N / t)

private theorem log_identity {u : ℝ} : log (1+u) = u * logQuot u := by
  by_cases h : u = 0
  · simp [h]
  · rw [logQuot_formula h, mul_div_cancel₀ _ h]

private theorem power_eq {N s t : ℝ} (hN : 0 < N) (ht : 0 < t)
    (h : -1 < -s * t / N) : power N s t = exp (-s * logQuot (-s * t / N)) := by
  rw [power, show 1 - s * t / N = 1 + (-s * t / N) by ring,
    max_eq_left (by linarith), Real.rpow_def_of_pos (by linarith), log_identity]
  congr 1
  field_simp

theorem power_deriv {N s t : ℝ} (hN : 0 < N) (ht : 0 < t)
    (h : -1 < -s * t / N) :
    DifferentiableAt ℝ (power N s) t ∧ N * deriv (power N s) t =
      exp (-s * logQuot (-s * t / N)) * (s ^ 2 * deriv logQuot (-s * t / N)) := by
  let u := fun r : ℝ ↦ -s*r/N
  have du : HasDerivAt u (-s/N) t := by
    simpa [u] using (((hasDerivAt_id' t).const_mul (-s)).div_const N)
  have dh := (((logQuot_analytic h).differentiableAt.hasDerivAt.comp t du).const_mul (-s)).exp
  have he : power N s =ᶠ[𝓝 t] fun r ↦ exp (-s * logQuot (u r)) := by
    filter_upwards [lt_mem_nhds ht, du.continuousAt.tendsto.eventually (lt_mem_nhds h)]
      with r hr h' using power_eq hN hr h'
  refine ⟨(dh.congr_of_eventuallyEq he).differentiableAt, ?_⟩
  rw [he.deriv_eq]
  change N * deriv (fun r ↦ exp (-s * (logQuot ∘ u) r)) t = _
  rw [dh.deriv]
  simp only [Function.comp_apply, u]
  field_simp

/-- The first correction to the derivative on each fixed converging mark.
Only positivity of t and vanishing t/N are needed. -/
theorem power_deriv_limit {I : Type*} {l : Filter I} {N s t : I → ℝ} {S : ℝ}
    (hN : ∀ᶠ i in l, 0 < N i) (ht : ∀ᶠ i in l, 0 < t i)
    (hv : Tendsto (fun i ↦ t i / N i) l (𝓝 0)) (hs : Tendsto s l (𝓝 S)) :
    Tendsto (fun i ↦ N i * deriv (power (N i) (s i)) (t i)) l
      (𝓝 (-S ^ 2 / 2 * exp (-S))) := by
  have hu : Tendsto (fun i ↦ -s i*t i/N i) l (𝓝 0) := by
    simpa [← mul_div_assoc] using hs.neg.mul hv
  have hf := logQuot_first.continuousAt.tendsto.comp hu
  have hg := logQuot_second.continuousAt.tendsto.comp hu
  rw [logQuot_zero] at hf
  rw [logQuot_first.deriv] at hg
  have hd := (Real.continuous_exp.continuousAt.tendsto.comp (hs.neg.mul hf)).mul ((hs.pow 2).mul hg)
  rw [show exp (-S * 1) * (S^2 * (-1/2)) = -S ^ 2 / 2 * exp (-S) by rw [mul_one]; ring] at hd
  apply hd.congr'
  filter_upwards [hN, ht, hu.eventually (lt_mem_nhds (show (-1:ℝ) < 0 by norm_num))]
    with i hn hp hi using (power_deriv hn hp hi).2.symm

private theorem logQuot_bound {u : ℝ} (hu : -1 < u) :
    |deriv logQuot u| ≤ 1 / (1 + u) := by
  by_cases h : u = 0
  · rw [h, logQuot_first.deriv]
    norm_num
  have hpos : 0 < 1 + u := by linarith
  have hl := ((hasDerivAt_id' u).const_add 1).log hpos.ne'
  have hr := (hasDerivAt_id' u).mul (logQuot_analytic hu).differentiableAt.hasDerivAt
  have he : 1 / (1 + u) = 1 * logQuot u + u * deriv logQuot u := by
    apply hl.unique
    exact hr.congr_of_eventuallyEq (.of_forall (fun _ ↦ log_identity))
  have eq : u^2 * deriv logQuot u = u / (1+u) - log (1+u) := by
    rw [log_identity, show u/(1+u) = u * (1/(1+u)) by ring, he]
    ring
  have h₁ := Real.log_le_sub_one_of_pos hpos
  have h₂ := Real.log_le_sub_one_of_pos (inv_pos.mpr hpos)
  rw [log_inv] at h₂
  apply le_of_mul_le_mul_left _ (sq_pos_of_ne_zero h)
  rw [← abs_of_nonneg (sq_nonneg u), ← abs_mul, eq, abs_of_nonneg (sq_nonneg u)]
  have he₁ : u / (1 + u) = 1 - (1 + u)⁻¹ := by field_simp; ring
  have he₂ : u ^ 2 * (1 / (1 + u)) = u - u / (1 + u) := by field_simp; ring
  rw [abs_le]
  constructor
  · linarith only [h₁,he₂]
  · linarith only [h₂,he₁,show 0 ≤ u ^ 2 * (1 / (1 + u)) by positivity]

/-- A summable bound on the region of positive bases, with constants
independent of the sample size and the opposite temperature. -/
theorem power_deriv_bound {N s t : ℝ} (hN : 0 < N) (ht : 0 < t)
    (hv : 2 ≤ N / t) (hs : 0 ≤ s) (h : -1 < -s * t / N) :
    |N * deriv (power N s) t| ≤ s ^ 2 * exp (-s / 2) := by
  have hb : 0 < 1 + -s * t / N := by linarith
  have hp : 0 ≤ power N s t := Real.rpow_nonneg (le_max_right _ _) _
  rw [(power_deriv hN ht h).2, ← power_eq hN ht h, abs_mul, abs_of_nonneg hp,
    abs_mul, abs_of_nonneg (sq_nonneg _), mul_left_comm]
  apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
  apply le_trans (mul_le_mul_of_nonneg_left (logQuot_bound h) hp)
  rw [power, show 1 - s * t / N = 1 + -s * t / N by ring, max_eq_left hb.le,
    ← div_eq_mul_one_div, Real.rpow_def_of_pos hb, ← exp_log hb, log_exp,
    ← Real.exp_sub, Real.exp_le_exp]
  have hh := Real.log_le_sub_one_of_pos hb
  have h₁ : log (1 + -s * t / N) ≤ -s * t / N := by linarith only [hh]
  have h₂ := mul_le_mul_of_nonneg_right h₁ (show 0 ≤ N / t-1 by linarith)
  have h₃ := mul_le_mul_of_nonpos_left (show N / t/2 ≤ N / t-1 by linarith)
    (show -s * t / N ≤ 0 from div_nonpos_of_nonpos_of_nonneg
      (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hs) ht.le) hN.le)
  have h₄ : -s * t / N * (N / t/2) = -s / 2 := by field_simp
  linarith only [h₂,h₃,h₄]

/-- A mark at or across the join contributes zero derivative, even when
both the base and exponent vary. -/
theorem power_zero_deriv {N s t : ℝ} (hN : 0 < N) (ht : 0 < t)
    (hv : 2 < N / t) (hs : 0 ≤ s) (h : -s * t / N ≤ -1) :
    HasDerivAt (power N s) 0 t := by
  have hbase : 1 - s * t / N ≤ 0 := by rw [neg_mul, neg_div] at h; linarith
  have hz : power N s t = 0 := by
    rw [power, max_eq_right hbase, zero_rpow (by positivity)]
  let g := fun u : ℝ ↦ (s*(t-u)/N)^2
  have dg : HasDerivAt g 0 t := by
    have h₀ := (((hasDerivAt_id' t).const_sub t).const_mul s).div_const N
    simpa [g, Pi.pow_def] using h₀.pow 2
  have hd := dg.isLittleO
  have hg : g t = 0 := by simp [g]
  rw [hasDerivAt_iff_isLittleO]
  simp only [hz, hg, smul_zero, sub_zero] at hd ⊢
  refine Asymptotics.IsBigO.trans_isLittleO ?_ hd
  refine Asymptotics.isBigO_iff.mpr ⟨1, ?_⟩
  have hh : ContinuousAt (fun u : ℝ ↦ N/u) t := by fun_prop (disch := positivity)
  filter_upwards [lt_mem_nhds ht, hh.tendsto.eventually (lt_mem_nhds hv)]
    with u (hu : 0 < u) (hu' : 2 < N/u)
  have hp : 0 ≤ power N s u := rpow_nonneg (le_max_right _ _) _
  have hg' : 0 ≤ g u := sq_nonneg _
  rw [one_mul, Real.norm_of_nonneg hp, Real.norm_of_nonneg hg']
  unfold power g
  have hmax : max (1 - s*u/N) 0 ≤ 1 :=
    max_le (sub_le_self _ (by positivity)) zero_le_one
  apply le_trans (Real.rpow_le_rpow_of_exponent_ge_of_imp (le_max_right _ _) hmax
    hu'.le (by intro _ h'; linarith))
  rw [Real.rpow_two]
  rcases le_total (1 - s*u/N) 0 with h₀ | h₀
  · rw [max_eq_right h₀]
    simpa using sq_nonneg (s * (t-u)/N)
  · rw [max_eq_left h₀]
    apply pow_le_pow_left₀ h₀ _ 2
    rw [mul_sub, sub_div]
    linarith only [hbase]

theorem power_differentiable {N s t : ℝ} (hN : 0 < N) (ht : 0 < t)
    (hv : 2 < N / t) : DifferentiableAt ℝ (power N s) t := by
  rcases lt_or_ge (-1) (-s * t / N) with h | h
  · exact (power_deriv hN ht h).1
  have hs : 0 ≤ s := by
    by_contra! hn
    have hh := div_pos (mul_pos (neg_pos.mpr hn) ht) hN
    linarith
  exact (power_zero_deriv hN ht hv hs h).differentiableAt

/-- The tail estimate also covers marks at or across the join. -/
theorem power_tail {N s t : ℝ} (hN : 0 < N) (ht : 0 < t)
    (hv : 2 < N / t) (hs : 0 ≤ s) :
    |N * deriv (power N s) t| ≤ s ^ 2 * exp (-s / 2) := by
  rcases lt_or_ge (-1) (-s * t / N) with h | h
  · exact power_deriv_bound hN ht hv.le hs h
  rw [(power_zero_deriv hN ht hv hs h).deriv, mul_zero, abs_zero]
  positivity

private theorem power_geometric {N s t : ℝ} (hN : 0 < N) (ht : 0 < t)
    (hv : 2 < N / t) (hs : 0 ≤ s) :
    |N * deriv (power N s) t| ≤ 32 * exp (-s / 4) := by
  have h := Real.pow_div_factorial_le_exp (s/4) (by positivity) 2
  norm_num at h
  apply (power_tail hN ht hv hs).trans
  calc
    _ ≤ 32 * exp (s/4) * exp (-s / 2) :=
      mul_le_mul_of_nonneg_right (by linarith only [h]) (exp_pos _).le
    _ = _ := by rw [mul_assoc, ← exp_add, show s/4 + -s / 2 = -s / 4 by ring]

/-- Sum along a moving subsequence of sample sizes. Marked couplings
may send some fixed ranks to infinity on the opposite side. -/
theorem sum_limit {n : ℕ → ℕ} {t g : ℕ → ℝ} {s : ℕ → ℕ → ℝ}
    {J : ℕ} {c : ℝ} (hn : Tendsto n atTop atTop) (ht : ∀ᶠ j in atTop, 0 < t j)
    (hv : Tendsto (fun j ↦ t j / n j) atTop (𝓝 0)) (hc : 0 < c)
    (hl : ∀ᶠ j in atTop, ∀ i ≥ J, i < n j → c * i ≤ s j i)
    (hm : ∀ i, (∃ S, Tendsto (fun j ↦ s j i) atTop (𝓝 S) ∧
        g i = -S ^ 2 / 2 * exp (-S)) ∨
      (Tendsto (fun j ↦ s j i) atTop atTop ∧ g i = 0)) :
    Tendsto (fun j ↦ (n j : ℝ) * deriv
      (fun r ↦ ∑ i ∈ Finset.range (n j), power (n j) (s j i) r) (t j))
      atTop (𝓝 (∑' i, g i)) := by
  have hN : ∀ᶠ j in atTop, 0 < (n j : ℝ) :=
    (tendsto_natCast_atTop_atTop.comp hn).eventually (eventually_gt_atTop 0)
  have hv' : ∀ᶠ j in atTop, 2 < (n j : ℝ) / t j := by
    filter_upwards [hN, ht, hv.eventually (gt_mem_nhds (show (0:ℝ) < 1/2 by norm_num))]
      with j hj hj' hj''
    rw [div_lt_iff₀ hj] at hj''
    rw [lt_div_iff₀ hj']
    linarith
  let f (j i : ℕ) := if i < n j then (n j : ℝ) * deriv (power (n j) (s j i)) (t j) else 0
  have hf (i : ℕ) : Tendsto (fun j ↦ f j i) atTop (𝓝 (g i)) := by
    rcases hm i with ⟨S,hS,hg⟩ | ⟨hS,hg⟩
    · rw [hg]
      apply (power_deriv_limit hN ht hv hS).congr'
      filter_upwards [hn.eventually (eventually_gt_atTop i)] with j hj
      exact (ite_eq_left hj).symm
    · rw [hg]
      have he := (tendsto_exp_neg_atTop_nhds_zero.comp (hS.atTop_div_const
        (show (0 : ℝ) < 4 by norm_num))).const_mul 32
      rw [mul_zero] at he
      apply squeeze_zero_norm' _ he
      filter_upwards [hN,ht,hv',hS.eventually (eventually_ge_atTop 0),
        hn.eventually (eventually_gt_atTop i)] with j hj hj' hjv hjs hi
      simp only [f, ite_eq_left hi, Function.comp_apply, Real.norm_eq_abs, ← neg_div]
      exact power_geometric hj hj' hjv hjs
  let w (i : ℕ) := if i < J then ‖g i‖ + 1 else 32 * exp (-c/4) ^ i
  have hw : Summable w := by
    apply ((summable_geometric_of_lt_one (exp_pos (-c/4)).le
      (exp_lt_one_iff.mpr (by linarith))).mul_left 32).congr_atTop
    filter_upwards [eventually_ge_atTop J] with i hi
    exact (ite_eq_right (not_lt.mpr hi)).symm
  have hfirst : ∀ᶠ j in atTop, ∀ i ∈ Finset.range J, ‖f j i‖ ≤ ‖g i‖ + 1 :=
    (Finset.eventually_all _).mpr (fun i _ ↦ (hf i).norm.eventually (ge_mem_nhds (lt_add_one _)))
  have hb : ∀ᶠ j in atTop, ∀ i, ‖f j i‖ ≤ w i := by
    filter_upwards [hfirst,hl,hN,ht,hv'] with j hj hd h₁ h₂ h₃ i
    unfold w
    split
    · next hi => exact hj _ (Finset.mem_range.mpr hi)
    · next hi =>
      unfold f
      split
      · next hi' =>
        have h₄ := hd i (not_lt.mp hi) hi'
        rw [Real.norm_eq_abs, ← Real.exp_nat_mul]
        apply (power_geometric h₁ h₂ h₃ (le_trans (by positivity) h₄)).trans
        exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (by linarith only [h₄])) (by norm_num)
      · rw [norm_zero]
        positivity
  apply (tendsto_tsum_of_dominated_convergence hw hf hb).congr'
  filter_upwards [hN, ht, hv'] with j hj htj hvj
  have hd := HasDerivAt.fun_sum (u := Finset.range (n j))
    (fun i _ ↦ (power_differentiable (s := s j i) hj htj hvj).hasDerivAt)
  rw [hd.deriv, Finset.mul_sum]
  rw [tsum_eq_sum (s := Finset.range (n j))]
  · exact Finset.sum_congr rfl fun i hi ↦ ite_eq_left (Finset.mem_range.mp hi)
  · exact fun i hi ↦ ite_eq_right (mt Finset.mem_range.mpr hi)

end Asymptotics.SgedFreeHeld
