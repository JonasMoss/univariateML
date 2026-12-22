module

public import UnivariateML.Family.BBinomStrict
import UnivariateML.Generic.D8ExpInteger
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Beta-binomial with size and both shapes free: a finite list of winning sizes

The size `N` is an integer at least every count and both shapes are positive.
For every nonempty count sample, `finite_winning_sizes` gives a finite set `S` of
sizes, empty exactly when no maximum is attained, such that the global maximizers
are exactly the fixed-size maximizers at the sizes in `S`. `finite_comparison`
says what to compare in each case of `sample_cases`, with `V` the variance and
`μ` the mean:

* Constant samples: the maximizers are the pairs at size zero, so a positive
  constant has none. Mixed zeros and ones: the ridge at size one. Mixed zeros and
  `M ≥ 2`: none.
* `V < μ`: compare the sizes below the explicit cutoff `μ² / (μ - V)` with the
  best binomial height.
* `V = μ`: compare a finite size prefix with the fitted Poisson height, which a
  maximizer beats strictly.
* `V > μ`: compare a finite size prefix with the fitted negative-binomial height.

For `V > μ`, `overdispersed_tail_sign` decides the tail. At the fitted shape `a₀`
the coefficient of `1 / N` in the likelihood gain has the sign of `μ² - a₀ (V - μ)`.
It is never zero, since `a₀` would then be rational and a rational number above one
would have a rational logarithm. If it is positive, all large sizes beat the
boundary, with an explicit witness pair. If it is negative, all large sizes lose
strictly at every pair of shapes.

## Schanuel

Only `overdispersed_finite_list_of_schanuel` takes `RealSchanuel` as a hypothesis. It
adds that a maximizer beats the negative-binomial height strictly when `V > μ`.
Every other theorem here, including the finite list for `V > μ`, does without it.

## Deviations

The prefix bound `K` is explicit only for `V < μ`. For `V ≥ μ` it is an existence
statement. For `V = μ` there is no sign rule here for the tail: when no finite size
beats the fitted Poisson height, the theorem says that there is no maximizer but does
not give a size at which a search may stop.

Uniqueness of the pair at a fixed size is not used or proved here.
`finite_maximizers_of_size_unique` takes it as a hypothesis.
-/

@[expose] public section

open Real Set Filter
open scoped Topology BigOperators

namespace UnivariateML.AE17BBinomFree

open BetaBinomial

/-! ### First-order expansion in the reciprocal size -/

private noncomputable def bb (N k : ℕ) (a b : ℝ) : ℝ :=
  log (N.choose k) + risingLog k a + risingLog (N-k) b - risingLog N (a+b)

private noncomputable def nb (k : ℕ) (a p : ℝ) : ℝ :=
  (∑ j ∈ Finset.range k, log (a+j)) + a*log p + k*log (1-p) - log (k.factorial : ℝ)

private theorem nb_sum {n : ℕ} (x : Fin n → ℕ) (a p : ℝ) :
    NegBinomial.logLik x a p = ∑ i, nb (x i) a p := by
  unfold NegBinomial.logLik NegBinomial.total NegBinomial.constant nb
  simp only [Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul]
  ring

private theorem choose_log {N : ℕ} (b : ℝ) (k : ℕ) (hk : k ≤ N) :
    log (N.choose k) + log (k.factorial : ℝ) + risingLog (N-k) b =
      risingLog N b + ∑ j ∈ Finset.range k, (log ((N : ℝ)-j) - log (b+N-(j+1))) := by
  induction k with
  | zero => simp
  | succ k ih =>
    have ih := ih (by omega)
    have hC : 0 < (N.choose k : ℝ) := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
    have hC' : 0 < (N.choose (k+1) : ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hk)
    have hNk : 0 < (N : ℝ)-k := by
      have : (k : ℝ)+1 ≤ N := by exact_mod_cast hk
      linarith
    have h1 : (N.choose (k+1) : ℝ)*(k+1) = N.choose k*((N : ℝ)-k) := by
      have := Nat.choose_succ_right_eq N k
      have h := congrArg (Nat.cast (R := ℝ)) this
      push_cast [Nat.cast_sub (show k ≤ N by omega)] at h
      exact h
    have h2 := congrArg log h1
    rw [log_mul hC'.ne' (by positivity), log_mul hC.ne' hNk.ne'] at h2
    have h3 : log ((k+1).factorial : ℝ) = log ((k : ℝ)+1) + log (k.factorial : ℝ) := by
      rw [Nat.factorial_succ, Nat.cast_mul, log_mul (by positivity) (by positivity)]
      push_cast
      rfl
    have h4 : risingLog (N-k) b = risingLog (N-(k+1)) b + log (b+N-(k+1)) := by
      rw [show N-k = N-(k+1)+1 by omega]
      unfold risingLog
      rw [Finset.sum_range_succ, Nat.cast_sub hk]
      congr 2
      push_cast
      ring
    rw [Finset.sum_range_succ, ← add_assoc, ← ih, h3, h4]
    linarith

private theorem bb_sub_nb {N k : ℕ} (hN : 0 < N) (hk : k ≤ N) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) :
    bb N k a b - nb k a (b/(b+N)) =
      -(∑ j ∈ Finset.range N, (log (1+a*(b+j)⁻¹) - a*log (1+(b+j)⁻¹))) +
      ∑ j ∈ Finset.range k, (log (1+-(j/(N : ℝ))) - log (1+-((j+1)/(b+N)))) := by
  have hN' : 0 < (N : ℝ) := Nat.cast_pos.mpr hN
  have h1 : ∑ j ∈ Finset.range N, log (1+a*(b+j)⁻¹) = risingLog N (a+b) - risingLog N b := by
    unfold risingLog
    rw [← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    rw [← log_div (by positivity) (by positivity)]
    congr 1
    field_simp
    ring
  have h2 : ∑ j ∈ Finset.range N, log (1+(b+j)⁻¹) = log (b+N) - log b := by
    have := Finset.sum_range_sub (fun j : ℕ ↦ log (b+j)) N
    rw [Nat.cast_zero, add_zero] at this
    rw [← this]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    rw [← log_div (by positivity) (by positivity)]
    congr 1
    push_cast
    field_simp
    ring
  have h3 : ∑ j ∈ Finset.range k, (log (1+-(j/(N : ℝ))) - log (1+-((j+1)/(b+N)))) =
      (∑ j ∈ Finset.range k, (log ((N : ℝ)-j) - log (b+N-(j+1)))) -
        k*(log N - log (b+N)) := by
    rw [show (k : ℝ)*(log N - log (b+N)) = ∑ _j ∈ Finset.range k, (log (N : ℝ) - log (b+N)) by
      rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul],
      ← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun j hj ↦ ?_
    have hj' : (j : ℝ)+1 ≤ N := by exact_mod_cast (Finset.mem_range.mp hj).trans_le hk
    have e1 : 1+-(j/(N : ℝ)) = (N-j)/N := by field_simp; ring
    have e2 : 1+-((j+1)/(b+N)) = (b+N-(j+1))/(b+N) := by field_simp; ring
    rw [e1, e2, log_div (by linarith) hN'.ne', log_div (by linarith) (by positivity)]
    ring
  have h4 : 1-b/(b+N) = N/(b+N) := by field_simp; ring
  have h5 := choose_log b k hk
  rw [Finset.sum_sub_distrib, h1, ← Finset.mul_sum, h2, h3]
  unfold bb nb
  rw [h4, log_div hb.ne' (by positivity), log_div hN'.ne' (by positivity)]
  change _ = _ at h5
  rw [show ∑ j ∈ Finset.range k, log (a+(j : ℝ)) = risingLog k a from rfl]
  linarith

private theorem log_first {ι : Type*} {F : Filter ι} {N u : ι → ℝ} {s : ℝ}
    (hN : Tendsto N F atTop) (hu : Tendsto (fun j ↦ N j * u j) F (𝓝 s)) :
    Tendsto (fun j ↦ N j*log (1+u j)) F (𝓝 s) := by
  have h0 : Tendsto u F (𝓝 0) := by
    have := hu.mul (tendsto_inv_atTop_zero.comp hN)
    rw [mul_zero] at this
    refine this.congr' ?_
    filter_upwards [hN.eventually (eventually_gt_atTop 0)] with j hj
    simp only [Function.comp]
    field_simp
  have h1 : Tendsto (fun j ↦ N j*u j/(1+u j)) F (𝓝 s) := by
    have := hu.div (h0.const_add 1) (by norm_num)
    rwa [add_zero, div_one] at this
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' h1 hu ?_ ?_ <;>
  filter_upwards [hN.eventually (eventually_gt_atTop 0),
    h0.eventually (Ioi_mem_nhds (show (-1 : ℝ) < 0 by norm_num))] with j hj hj'
  · have hp : 0 < 1+u j := by have : -1 < u j := hj'; linarith
    rw [mul_div_assoc]
    refine mul_le_mul_of_nonneg_left ?_ hj.le
    have := one_sub_inv_le_log_of_pos hp
    refine le_trans (le_of_eq ?_) this
    field_simp
    ring
  · have hp : 0 < 1+u j := by have : -1 < u j := hj'; linarith
    exact mul_le_mul_of_nonneg_left (by linarith [log_le_sub_one_of_pos hp]) hj.le

private theorem log_cubic {u : ℝ} (hu : 0 ≤ u) : |log (1+u)-(u-u^2/2)| ≤ u^3 := by
  have hd (t : ℝ) (ht : 0 ≤ t) : HasDerivAt (fun t : ℝ ↦ log (1+t)-(t-t^2/2))
      (t^2/(1+t)) t := by
    have H := (((hasDerivAt_id t).const_add 1).log (show 1+t ≠ 0 by positivity)).sub
      ((hasDerivAt_id t).sub (((hasDerivAt_id t).pow 2).div_const 2))
    convert H using 1
    · rfl
    · simp only [id]
      have : 1+t ≠ 0 := by positivity
      field_simp
      ring
  have hd' (t : ℝ) (ht : 0 ≤ t) : HasDerivAt (fun t : ℝ ↦ t^3-(log (1+t)-(t-t^2/2)))
      (3*t^2-t^2/(1+t)) t := by
    convert ((hasDerivAt_id t).pow 3).sub (hd t ht) using 1
    · rfl
    · simp
  have h1 : MonotoneOn (fun t : ℝ ↦ log (1+t)-(t-t^2/2)) (Ici 0) :=
    monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
      (fun t ht ↦ (hd t (interior_subset ht)).differentiableAt.differentiableWithinAt)
      (fun t ht ↦ by
        have ht' : 0 ≤ t := interior_subset ht
        rw [(hd t ht').deriv]; positivity)
  have h2 : MonotoneOn (fun t : ℝ ↦ t^3-(log (1+t)-(t-t^2/2))) (Ici 0) :=
    monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun t ht ↦ (hd' t ht).continuousAt.continuousWithinAt)
      (fun t ht ↦ (hd' t (interior_subset ht)).differentiableAt.differentiableWithinAt)
      (fun t ht ↦ by
        have ht' : 0 ≤ t := interior_subset ht
        rw [(hd' t ht').deriv]
        have : t^2/(1+t) ≤ t^2 := div_le_self (sq_nonneg t) (by linarith)
        nlinarith [sq_nonneg t])
  have h1' := h1 (show (0 : ℝ) ∈ Ici 0 from le_rfl) hu hu
  have h2' := h2 (show (0 : ℝ) ∈ Ici 0 from le_rfl) hu hu
  norm_num at h1' h2'
  rw [abs_le]
  constructor <;> nlinarith [pow_nonneg hu 3]

private theorem zero_atom_bound (N : ℕ) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    |∑ j ∈ Finset.range N, (log (1+a*(b+j)⁻¹) - a*log (1+(b+j)⁻¹)) -
      (a-a^2)/2*(b⁻¹-(b+N)⁻¹)| ≤ (a^3+a+|(a-a^2)/2|)*(N*(b⁻¹)^3) := by
  have ht : b⁻¹-(b+N)⁻¹ = ∑ j ∈ Finset.range N, ((b+(j : ℝ))⁻¹-(b+(j : ℝ)+1)⁻¹) := by
    have := Finset.sum_range_sub' (fun j : ℕ ↦ (b+(j : ℝ))⁻¹) N
    rw [Nat.cast_zero, add_zero] at this
    rw [← this]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    push_cast
    rw [add_assoc]
  rw [ht, Finset.mul_sum, ← Finset.sum_sub_distrib]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  have hterm (j : ℕ) : |log (1+a*(b+j)⁻¹) - a*log (1+(b+j)⁻¹) -
      (a-a^2)/2*((b+(j : ℝ))⁻¹-(b+(j : ℝ)+1)⁻¹)| ≤ (a^3+a+|(a-a^2)/2|)*(b⁻¹)^3 := by
    set t := (b+(j : ℝ))⁻¹ with htdef
    have hbj : 0 < b+(j : ℝ) := by positivity
    have ht0 : 0 ≤ t := by positivity
    have htb : t ≤ b⁻¹ := inv_anti₀ hb (by linarith [Nat.cast_nonneg (α := ℝ) j])
    have ht3 : t^3 ≤ (b⁻¹)^3 := pow_le_pow_left₀ ht0 htb 3
    have e1 := log_cubic (mul_nonneg ha.le ht0)
    have e2 := log_cubic ht0
    have e3 : |t^2-(t-(b+(j : ℝ)+1)⁻¹)| ≤ t^3 := by
      have : t^2-(t-(b+(j : ℝ)+1)⁻¹) = t^2*(b+(j : ℝ)+1)⁻¹ := by
        rw [htdef]; field_simp; ring
      rw [this, abs_of_nonneg (by positivity), pow_succ t 2]
      exact mul_le_mul_of_nonneg_left (inv_anti₀ hbj (by linarith)) (by positivity)
    have hsplit : log (1+a*t) - a*log (1+t) - (a-a^2)/2*(t-(b+(j : ℝ)+1)⁻¹) =
        (log (1+a*t)-(a*t-(a*t)^2/2)) - a*(log (1+t)-(t-t^2/2)) +
          (a-a^2)/2*(t^2-(t-(b+(j : ℝ)+1)⁻¹)) := by ring
    rw [hsplit]
    calc _ ≤ |log (1+a*t)-(a*t-(a*t)^2/2)| + |a*(log (1+t)-(t-t^2/2))| +
          |(a-a^2)/2*(t^2-(t-(b+(j : ℝ)+1)⁻¹))| :=
        (abs_add_le _ _).trans (add_le_add_left (abs_sub _ _) _)
      _ ≤ (a*t)^3 + a*t^3 + (|(a-a^2)/2|)*t^3 := by
        rw [abs_mul, abs_mul, abs_of_pos ha]
        gcongr
      _ = (a^3+a+|(a-a^2)/2|)*t^3 := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_left ht3 (by positivity)
  refine (Finset.sum_le_sum fun j _ ↦ hterm j).trans (le_of_eq ?_)
  simp
  ring

private noncomputable def firstGain {n : ℕ} (x : Fin n → ℕ) (A c : ℝ) : ℝ :=
  ∑ i, (-((A-A^2)/2*(c⁻¹-(c+1)⁻¹)) +
    ∑ j ∈ Finset.range (x i), (-(j : ℝ)+(j+1)*(c+1)⁻¹))

private theorem expansion_limit {n : ℕ} (x : Fin n → ℕ) {N : ℕ → ℕ} {a b : ℕ → ℝ}
    {A c : ℝ} (hc : 0 < c) (hN : Tendsto N atTop atTop) (hN0 : ∀ j, 0 < N j)
    (hx : ∀ j i, x i ≤ N j) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (hA : Tendsto a atTop (𝓝 A)) (hbN : Tendsto (fun j ↦ b j / N j) atTop (𝓝 c)) :
    Tendsto (fun j ↦ (N j : ℝ)*(logLik (N j) x (a j) (b j) -
      NegBinomial.logLik x (a j) (b j/(b j+N j)))) atTop (𝓝 (firstGain x A c)) := by
  have hN' : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hN
  have hpos (j) : (0 : ℝ) < N j := Nat.cast_pos.mpr (hN0 j)
  have hinv : Tendsto (fun j ↦ (N j : ℝ)⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero.comp hN'
  have h1 : Tendsto (fun j ↦ (N j : ℝ)*(b j)⁻¹) atTop (𝓝 c⁻¹) :=
    (hbN.inv₀ hc.ne').congr fun j ↦ by rw [inv_div, div_eq_mul_inv]
  have h2 : Tendsto (fun j ↦ (N j : ℝ)*(b j+N j)⁻¹) atTop (𝓝 (c+1)⁻¹) := by
    refine ((hbN.add_const 1).inv₀ (by positivity)).congr fun j ↦ ?_
    have := hpos j
    have := hb j
    field_simp
  have hzero : Tendsto (fun j ↦ (N j : ℝ)*∑ i ∈ Finset.range (N j),
      (log (1+a j*(b j+i)⁻¹) - a j*log (1+(b j+i)⁻¹))) atTop
      (𝓝 ((A-A^2)/2*(c⁻¹-(c+1)⁻¹))) := by
    have hm : Tendsto (fun j ↦ (a j-a j^2)/2*((N j : ℝ)*(b j)⁻¹-(N j : ℝ)*(b j+N j)⁻¹)) atTop
        (𝓝 ((A-A^2)/2*(c⁻¹-(c+1)⁻¹))) :=
      ((hA.sub (hA.pow 2)).div_const 2).mul (h1.sub h2)
    have he : Tendsto (fun j ↦ (a j^3+a j+|(a j-a j^2)/2|)*(((N j : ℝ)*(b j)⁻¹)^3*(N j : ℝ)⁻¹))
        atTop (𝓝 0) := by
      have := (((hA.pow 3).add hA).add ((hA.sub (hA.pow 2)).div_const 2).abs).mul
        ((h1.pow 3).mul hinv)
      simpa using this
    have hd : Tendsto (fun j ↦ (N j : ℝ)*∑ i ∈ Finset.range (N j),
        (log (1+a j*(b j+i)⁻¹) - a j*log (1+(b j+i)⁻¹)) -
        (a j-a j^2)/2*((N j : ℝ)*(b j)⁻¹-(N j : ℝ)*(b j+N j)⁻¹)) atTop (𝓝 0) := by
      refine squeeze_zero_norm (fun j ↦ ?_) he
      have H := mul_le_mul_of_nonneg_left (zero_atom_bound (N j) (ha j) (hb j)) (hpos j).le
      rw [← abs_of_pos (hpos j), ← abs_mul, abs_of_pos (hpos j)] at H
      rw [Real.norm_eq_abs]
      refine le_trans (le_of_eq ?_) (H.trans (le_of_eq ?_))
      · congr 1; ring
      · have := hpos j
        field_simp
    simpa using hd.add hm
  have hterm (i : Fin n) : Tendsto (fun j ↦ (N j : ℝ)*(bb (N j) (x i) (a j) (b j) -
      nb (x i) (a j) (b j/(b j+N j)))) atTop (𝓝 (-((A-A^2)/2*(c⁻¹-(c+1)⁻¹)) +
        ∑ j ∈ Finset.range (x i), (-(j : ℝ)+(j+1)*(c+1)⁻¹))) := by
    have hs : Tendsto (fun j ↦ ∑ k ∈ Finset.range (x i),
        ((N j : ℝ)*log (1+-(k/(N j : ℝ))) - N j*log (1+-((k+1)/(b j+N j))))) atTop
        (𝓝 (∑ j ∈ Finset.range (x i), (-(j : ℝ)+(j+1)*(c+1)⁻¹))) := by
      refine tendsto_finsetSum _ fun k _ ↦ ?_
      have t1 : Tendsto (fun j ↦ (N j : ℝ)*(-(k/(N j : ℝ)))) atTop (𝓝 (-(k : ℝ))) := by
        refine tendsto_const_nhds.congr fun j ↦ ?_
        have := hpos j
        field_simp
      have t2 : Tendsto (fun j ↦ (N j : ℝ)*(-((k+1)/(b j+N j)))) atTop
          (𝓝 (-((k+1)*(c+1)⁻¹))) :=
        (h2.const_mul ((k : ℝ)+1)).neg.congr fun j ↦ by ring
      simpa using (log_first hN' t1).sub (log_first hN' t2)
    refine (hzero.neg.add hs).congr fun j ↦ ?_
    rw [bb_sub_nb (hN0 j) (hx j i) (ha j) (hb j), mul_add, Finset.mul_sum (s := Finset.range (x i))]
    simp only [mul_sub, mul_neg]
  refine (tendsto_finsetSum Finset.univ fun i _ ↦ hterm i).congr fun j ↦ ?_
  rw [nb_sum, ← Finset.mul_sum, Finset.sum_sub_distrib]
  rfl

private theorem moment_sums {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    ∑ i, (x i : ℝ) = n*mean x ∧ ∑ i, (x i : ℝ)^2 = n*(variance x+mean x^2) := by
  have hn' : (n : ℝ) ≠ 0 := (Nat.cast_pos.mpr hn).ne'
  have h1 : ∑ i, (x i : ℝ) = n*mean x := by
    unfold mean countSum; field_simp
  refine ⟨h1, ?_⟩
  have : ∑ i, ((x i : ℝ)-mean x)^2 = n*variance x := by unfold variance; field_simp
  simp only [sub_sq, Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul, ← Finset.mul_sum] at this
  rw [h1] at this
  linarith

private theorem index_sum (k : ℕ) (q : ℝ) :
    ∑ j ∈ Finset.range k, (-(j : ℝ)+(j+1)*q) =
      ((q-1)*(k : ℝ)^2+(q+1)*k)/2 := by
  induction k with
  | zero => simp
  | succ k ih => rw [Finset.sum_range_succ, ih]; push_cast; ring

/-- At mean `μ` the first coefficient is the moment expression of the written proof. -/
private theorem firstGain_eq {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) {A : ℝ} (hA : 0 < A)
    (hm : 0 < mean x) :
    firstGain x A (A/mean x) =
      n*(mean x^2-A*(variance x-mean x))/(2*(A+mean x)) := by
  have hn' : (n : ℝ) ≠ 0 := (Nat.cast_pos.mpr hn).ne'
  obtain ⟨h1, h2⟩ := moment_sums hn x
  unfold firstGain
  simp only [index_sum]
  simp only [Finset.sum_add_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_div, ← Finset.mul_sum]
  rw [h1, h2]
  have : A+mean x ≠ 0 := by positivity
  field_simp
  ring

/-! ### The negative-binomial optimum -/

private theorem log_second {r : ℕ → ℝ} {s : ℝ} (hs : 0 ≤ s) (hr : Tendsto r atTop atTop) :
    Tendsto (fun j ↦ r j*(r j*log (1+s/r j)-s)) atTop (𝓝 (-(s^2/2))) := by
  have h0 : Tendsto (fun j ↦ s^3*(r j)⁻¹) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp hr).const_mul (s^3)
  have hd : Tendsto (fun j ↦ r j*(r j*log (1+s/r j)-s)+s^2/2) atTop (𝓝 0) := by
    refine squeeze_zero_norm' ?_ h0
    filter_upwards [hr.eventually (eventually_gt_atTop 0)] with j hj
    have H := mul_le_mul_of_nonneg_left (log_cubic (show 0 ≤ s/r j by positivity))
      (sq_nonneg (r j))
    rw [← abs_of_nonneg (sq_nonneg (r j)), ← abs_mul, abs_of_nonneg (sq_nonneg (r j))] at H
    rw [Real.norm_eq_abs]
    refine le_trans (le_of_eq ?_) (H.trans (le_of_eq ?_))
    · congr 1; field_simp; ring
    · field_simp
  have := hd.sub_const (s^2/2)
  rw [zero_sub] at this
  exact this.congr fun j ↦ by ring

private theorem poisson_lt_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < mean x) (hv : mean x < variance x) :
    ∃ r > 0, NegBinomial.poisson x < NegBinomial.profile x r := by
  set u := mean x with hu
  let r : ℕ → ℝ := fun j ↦ (j : ℝ)+1
  have hr0 (j) : 0 < r j := by positivity
  have hr : Tendsto r atTop atTop := tendsto_natCast_atTop_atTop.atTop_add tendsto_const_nhds
  have hterm (i : Fin n) : Tendsto (fun j ↦ r j*(nb (x i) (r j) (r j/(r j+u)) -
      (x i*log u-u-log ((x i).factorial : ℝ)))) atTop
      (𝓝 ((∑ k ∈ Finset.range (x i), (k : ℝ)) - x i*u + u^2/2)) := by
    have h1 := log_second hm.le hr
    have h2 (s : ℝ) : Tendsto (fun j ↦ r j*log (1+s/r j)) atTop (𝓝 s) := by
      refine log_first hr (tendsto_const_nhds.congr fun j ↦ ?_)
      have := hr0 j
      field_simp
    have h3 := tendsto_finsetSum (Finset.range (x i)) fun k _ ↦ h2 (k : ℝ)
    have h4 := (h3.sub ((h2 u).const_mul (x i : ℝ))).sub h1
    rw [sub_neg_eq_add] at h4
    refine h4.congr fun j ↦ ?_
    have hj := hr0 j
    have e1 : ∑ k ∈ Finset.range (x i), log (r j+k) =
        ∑ k ∈ Finset.range (x i), log (1+(k : ℝ)/r j) + x i*log (r j) := by
      rw [show (x i : ℝ)*log (r j) = ∑ _k ∈ Finset.range (x i), log (r j) by
        rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul], ← Finset.sum_add_distrib]
      refine Finset.sum_congr rfl fun k _ ↦ ?_
      rw [← log_mul (by positivity) hj.ne']
      congr 1
      field_simp
    have e2 : log (r j/(r j+u)) = -log (1+u/r j) := by
      rw [← log_inv]; congr 1; field_simp
    have e3 : log (1-r j/(r j+u)) = log u-log (r j)-log (1+u/r j) := by
      rw [← log_div hm.ne' hj.ne', ← log_div (by positivity) (by positivity)]
      congr 1; field_simp; ring
    unfold nb
    rw [e1, e2, e3, ← Finset.mul_sum]
    ring
  have hsum := tendsto_finsetSum Finset.univ fun i _ ↦ hterm i
  have hG : ∑ i, ((∑ k ∈ Finset.range (x i), (k : ℝ)) - x i*u + u^2/2) =
      n*(variance x-u)/2 := by
    have hk (k : ℕ) : ∑ j ∈ Finset.range k, (j : ℝ) = ((k : ℝ)^2-k)/2 := by
      induction k with
      | zero => simp
      | succ k ih => rw [Finset.sum_range_succ, ih]; push_cast; ring
    simp only [hk, Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul, ← Finset.sum_div]
    rw [(moment_sums hn x).1, (moment_sums hn x).2, ← hu]
    ring
  rw [hG] at hsum
  have hG0 : 0 < n*(variance x-u)/2 :=
    div_pos (mul_pos (Nat.cast_pos.mpr hn) (sub_pos.mpr hv)) two_pos
  obtain ⟨j, hj⟩ := (hsum.eventually (Ioi_mem_nhds hG0)).exists
  refine ⟨r j, hr0 j, ?_⟩
  have hj' : 0 < ∑ i, r j*(nb (x i) (r j) (r j/(r j+u)) -
      (x i*log u-u-log ((x i).factorial : ℝ))) := hj
  rw [← Finset.mul_sum, Finset.sum_sub_distrib, ← nb_sum] at hj'
  have hp : NegBinomial.poisson x =
      ∑ i, (x i*log u-u-log ((x i).factorial : ℝ)) := by
    unfold NegBinomial.poisson NegBinomial.total NegBinomial.constant
    simp only [Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul]
    rfl
  rw [hp]
  exact sub_pos.mp (pos_of_mul_pos_right hj' (hr0 j).le)

/-- A rational number above one has an irrational logarithm. -/
private theorem log_rat_ne {r s : ℚ} (hr : 1 < r) : log (r : ℝ) ≠ s := by
  intro h
  have hr' : (1 : ℝ) < r := by exact_mod_cast hr
  have hs : 0 < s := by
    have := log_pos hr'
    rw [h] at this
    exact_mod_cast this
  have he : exp (s.num : ℝ) = (r : ℝ)^s.den := by
    rw [← exp_log (zero_lt_one.trans hr'), h, ← exp_nat_mul]
    congr 1
    have := s.den_ne_zero
    have h1 : (s : ℝ) = s.num/s.den := by exact_mod_cast (Rat.num_div_den s).symm
    rw [h1]
    field_simp
  refine D8ExpInteger.exp_int_transcendental s.num (Rat.num_pos.mpr hs).ne' ?_
  rw [he]
  exact_mod_cast isAlgebraic_ratCast ℚ (A := ℝ) (r^s.den)

private theorem nb_max_facts {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hm : 0 < mean x)
    {w : ℝ × ℝ} (hw : w ∈ NegBinomial.domain)
    (hmax : IsMaxOn (fun p : ℝ × ℝ ↦ NegBinomial.logLik x p.1 p.2) NegBinomial.domain w) :
    w.2 = w.1/(w.1+mean x) ∧ NegBinomial.score x w.1 = 0 := by
  have hm' : 0 < NegBinomial.mean x := hm
  have bound (r : ℝ) (hr : 0 < r) : NegBinomial.profile x r ≤ NegBinomial.logLik x w.1 w.2 :=
    @hmax (r, NegBinomial.prob x r) ⟨hr, (NegBinomial.heldSize hn hm' hr).1⟩
  have hp : w.2 = NegBinomial.prob x w.1 := by
    by_contra h
    exact ((NegBinomial.heldSize hn hm' hw.1).2 w.2 hw.2 h).not_ge (bound w.1 hw.1)
  refine ⟨hp, ?_⟩
  have he : NegBinomial.logLik x w.1 w.2 = NegBinomial.profile x w.1 := by rw [hp]; rfl
  have hprof : IsMaxOn (NegBinomial.profile x) (Ioi 0) w.1 :=
    fun ⦃r⦄ hr ↦ (bound r hr).trans_eq he
  exact (hprof.isLocalMax (Ioi_mem_nhds hw.1)).hasDerivAt_eq_zero
    (NegBinomial.profile_hasDerivAt hn hm' hw.1)

/-- The fitted negative-binomial shape never equals the moment shape, since
otherwise a rational number above one would have a rational logarithm. -/
theorem nb_shape_ne_moment_shape {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hm : 0 < mean x)
    {w : ℝ × ℝ} (hw : w ∈ NegBinomial.domain)
    (hmax : IsMaxOn (fun p : ℝ × ℝ ↦ NegBinomial.logLik x p.1 p.2) NegBinomial.domain w) :
    w.1*(variance x-mean x) ≠ mean x^2 := by
  intro h
  have hs := (nb_max_facts hn x hm hw hmax).2
  let K : Subfield ℝ := (algebraMap ℚ ℝ).fieldRange
  have hnat (k : ℕ) : (k : ℝ) ∈ K := ⟨k, by simp⟩
  have hmK : mean x ∈ K := K.div_mem (sum_mem fun i _ ↦ hnat (x i)) (hnat n)
  have hvK : variance x ∈ K := K.div_mem
    (sum_mem fun i _ ↦ pow_mem (K.sub_mem (hnat (x i)) hmK) 2) (hnat n)
  have hd : variance x-mean x ≠ 0 := by
    intro h0
    rw [h0, mul_zero] at h
    exact (pow_pos hm 2).ne h
  have haK : w.1 ∈ K := by
    rw [eq_div_of_mul_eq hd h]
    exact K.div_mem (pow_mem hmK 2) (K.sub_mem hvK hmK)
  have hl : log (1+mean x/w.1) ∈ K := by
    have : log (1+mean x/w.1) = NegBinomial.reciprocalSum x w.1/n :=
      NegBinomial.log_eq_reciprocalSum_div hn hs
    rw [this]
    exact K.div_mem (sum_mem fun i _ ↦ sum_mem fun j _ ↦
      K.inv_mem (K.add_mem haK (hnat j))) (hnat n)
  obtain ⟨s, hs'⟩ := hl
  obtain ⟨r, hr⟩ : 1+mean x/w.1 ∈ K := K.add_mem K.one_mem (K.div_mem hmK haK)
  have hr1 : (1 : ℝ) < r := by
    change (r : ℝ) = _ at hr
    rw [hr]
    exact lt_add_of_pos_right _ (div_pos hm hw.1)
  refine log_rat_ne (r := r) (s := s) (by exact_mod_cast hr1) ?_
  change (r : ℝ) = _ at hr
  change (s : ℝ) = _ at hs'
  rw [hr, hs']

private theorem poisson_height_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    {r : ℝ} (hr : 0 < r) (hm : 0 < mean x) :
    (∏ i, exp (-r)*r^(x i)/(x i).factorial) ≤ exp (NegBinomial.poisson x) := by
  have hlog (i : Fin n) : log (exp (-r)*r^(x i)/(x i).factorial) =
      -r+(x i : ℝ)*log r-log ((x i).factorial : ℝ) := by
    rw [log_div (by positivity) (by positivity), log_mul (by positivity) (by positivity),
      log_exp, log_pow]
  have hp : 0 < ∏ i, exp (-r)*r^(x i)/(x i).factorial :=
    Finset.prod_pos fun i _ ↦ by positivity
  rw [← exp_log hp, exp_le_exp, log_prod (fun i _ ↦ by positivity)]
  simp_rw [hlog, Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.sum_mul]
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  unfold NegBinomial.poisson NegBinomial.constant NegBinomial.total
  change (n : ℝ)*(-r)+(∑ i, (x i : ℝ))*log r-∑ i, log ((x i).factorial : ℝ) ≤
    (∑ i, (x i : ℝ))*log (mean x)-(n : ℝ)*mean x-∑ i, log ((x i).factorial : ℝ)
  rw [(moment_sums hn x).1]
  have H := log_le_sub_one_of_pos (div_pos hr hm)
  rw [log_div hr.ne' hm.ne'] at H
  have H' := mul_le_mul_of_nonneg_left H (mul_nonneg (Nat.cast_nonneg n) hm.le)
  rw [show (n : ℝ)*mean x*(r/mean x-1) = n*(r-mean x) by field_simp] at H'
  linarith only [H']

/-! ### Localizing competitive growing-size sequences -/

private noncomputable def cell (N k : ℕ) (a b : ℝ) : ℝ :=
  (N.choose k : ℝ)*((∏ i ∈ Finset.range k, (a+(i : ℝ)))*
    (∏ i ∈ Finset.range (N-k), (b+(i : ℝ))))/(∏ i ∈ Finset.range N, (a+b+(i : ℝ)))

private theorem cell_pos {N k : ℕ} (hk : k ≤ N) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    0 < cell N k a b := by
  have : 0 < (N.choose k : ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hk)
  have h (m : ℕ) {z : ℝ} (hz : 0 < z) : 0 < ∏ i ∈ Finset.range m, (z+(i : ℝ)) :=
    Finset.prod_pos fun _ _ ↦ by positivity
  exact div_pos (mul_pos this (mul_pos (h k ha) (h _ hb))) (h N (add_pos ha hb))

private theorem cell_eq_exp {N k : ℕ} (hk : k ≤ N) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    cell N k a b = exp (bb N k a b) := by
  have hC : 0 < (N.choose k : ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hk)
  have h (m : ℕ) {z : ℝ} (hz : 0 < z) :
      exp (risingLog m z) = ∏ i ∈ Finset.range m, (z+(i : ℝ)) := by
    unfold risingLog
    rw [exp_sum]
    exact Finset.prod_congr rfl fun i _ ↦ exp_log (by positivity)
  unfold cell bb
  rw [exp_sub, exp_add, exp_add, exp_log hC, h _ ha, h _ hb, h _ (add_pos ha hb), mul_assoc]

private theorem exp_logLik {n N : ℕ} (x : Fin n → ℕ) (hx : ∀ i, x i ≤ N) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) : exp (logLik N x a b) = ∏ i, cell N (x i) a b := by
  simp_rw [cell_eq_exp (hx _) ha hb]
  rw [← exp_sum]
  rfl

private theorem cell_le_one {N k : ℕ} (hk : k ≤ N) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    cell N k a b ≤ 1 := by
  have H := (Base8bBBinom.all_free_constant one_pos (fun _ : Fin 1 ↦ k) (fun _ ↦ rfl)).1.1
    ⟨(N,a,b),⟨fun _ ↦ hk,ha,hb⟩,rfl⟩
  have := exp_logLik (fun _ : Fin 1 ↦ k) (fun _ ↦ hk) ha hb
  rw [Finset.prod_const, Finset.card_univ, Fintype.card_fin, pow_one] at this
  rw [← this]
  exact exp_le_one_iff.mpr H

private theorem cell_step_zero {N : ℕ} (hN : 1 ≤ N) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    cell N 1 a b/cell N 0 a b = N*a/(b+N-1) := by
  obtain ⟨M,rfl⟩ := Nat.exists_eq_add_of_le' hN
  have h (m : ℕ) {z : ℝ} (hz : 0 < z) : (∏ i ∈ Finset.range m, (z+(i : ℝ))) ≠ 0 :=
    (Finset.prod_pos fun _ _ ↦ by positivity).ne'
  have h1 := h M hb
  have h2 := h (M+1) (add_pos ha hb)
  have h3 : b+(M : ℝ) ≠ 0 := by positivity
  unfold cell
  rw [show M+1-1 = M by omega, Nat.sub_zero,
    Finset.prod_range_succ (n := M) (f := fun i ↦ b+(i : ℝ)),
    show b+((M+1 : ℕ) : ℝ)-1 = b+M by push_cast; ring]
  simp only [Nat.choose_one_right, Nat.choose_zero_right, Finset.range_zero, Finset.prod_empty,
    Finset.prod_range_one]
  push_cast
  field_simp
  ring

private theorem cell_step_one {N : ℕ} (hN : 2 ≤ N) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    2*(cell N 2 a b/cell N 1 a b) = (N-1)*(a+1)/(b+N-2) := by
  obtain ⟨M,rfl⟩ := Nat.exists_eq_add_of_le' hN
  have h (m : ℕ) {z : ℝ} (hz : 0 < z) : (∏ i ∈ Finset.range m, (z+(i : ℝ))) ≠ 0 :=
    (Finset.prod_pos fun _ _ ↦ by positivity).ne'
  have h1 := h M hb
  have h2 := h (M+2) (add_pos ha hb)
  have h3 : b+(M : ℝ) ≠ 0 := by positivity
  unfold cell
  rw [show M+2-2 = M by omega, show M+2-1 = M+1 by omega,
    Finset.prod_range_succ (n := M) (f := fun i ↦ b+(i : ℝ)),
    show b+((M+2 : ℕ) : ℝ)-2 = b+M by push_cast; ring, Nat.cast_choose_two]
  simp only [Nat.choose_one_right, Finset.prod_range_succ,
    Finset.range_zero, Finset.prod_empty]
  push_cast
  field_simp

/-- The first three limiting masses recover the limiting shape and rate. -/
private theorem parameters_of_masses {N : ℕ → ℕ} {a b : ℕ → ℝ} {A p : ℝ}
    (hA : 0 < A) (hp : p ∈ Ioo (0 : ℝ) 1) (hN : Tendsto N atTop atTop)
    (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (h : ∀ k, Tendsto (fun j ↦ cell (N j) k (a j) (b j)) atTop
      (𝓝 (p ^ A * ((∏ i ∈ Finset.range k, (A + (i : ℝ))) / k.factorial) * (1 - p) ^ k))) :
    Tendsto a atTop (𝓝 A) ∧ Tendsto (fun j ↦ b j/N j) atTop (𝓝 (p/(1-p))) := by
  have hq : 0 < 1-p := sub_pos.mpr hp.2
  have hpA : 0 < p^A := rpow_pos_of_pos hp.1 A
  have hN' : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hN
  have h0 := h 0
  have h1 := h 1
  have h2 := h 2
  norm_num [Finset.prod_range_succ] at h0 h1 h2
  have hu : Tendsto (fun j ↦ (N j : ℝ)*a j/(b j+N j-1)) atTop (𝓝 (A*(1-p))) := by
    have H := h1.div h0 hpA.ne'
    rw [show p^A*A*(1-p)/p^A = A*(1-p) by field_simp] at H
    refine H.congr' ?_
    filter_upwards [hN.eventually (eventually_ge_atTop 1)] with j hj
    exact cell_step_zero hj (ha j) (hb j)
  have hv : Tendsto (fun j ↦ ((N j : ℝ)-1)*(a j+1)/(b j+N j-2)) atTop (𝓝 ((A+1)*(1-p))) := by
    have H := (h2.div h1 (by positivity)).const_mul 2
    rw [show 2*(p^A*(A*(A+1)/2)*(1-p)^2/(p^A*A*(1-p))) = (A+1)*(1-p) by field_simp] at H
    refine H.congr' ?_
    filter_upwards [hN.eventually (eventually_ge_atTop 2)] with j hj
    exact cell_step_one hj (ha j) (hb j)
  have hrho : Tendsto (fun j ↦ (b j-1)/(N j*(b j+N j-2))) atTop (𝓝 0) := by
    refine squeeze_zero_norm' ?_ (tendsto_inv_atTop_zero.comp hN')
    filter_upwards [hN.eventually (eventually_ge_atTop 3)] with j hj
    have hj' : (3 : ℝ) ≤ N j := by exact_mod_cast hj
    have hbj := hb j
    have hd : 0 < b j+N j-2 := by linarith
    rw [Real.norm_eq_abs, abs_div, abs_of_pos (mul_pos (by linarith) hd),
      div_le_iff₀ (mul_pos (by linarith) hd)]
    simp only [Function.comp]
    rw [inv_mul_cancel_left₀ (by linarith)]
    exact abs_le.mpr ⟨by linarith, by linarith⟩
  have hr : Tendsto (fun j ↦ (N j : ℝ)/(b j+N j-1)) atTop (𝓝 (1-p)) := by
    have H := (hv.div (hrho.const_sub 1) (by norm_num)).sub hu
    rw [show (A+1)*(1-p)/(1-0)-A*(1-p) = 1-p by ring] at H
    refine H.congr' ?_
    filter_upwards [hN.eventually (eventually_ge_atTop 3)] with j hj
    have hj' : (3 : ℝ) ≤ N j := by exact_mod_cast hj
    have hbj := hb j
    have d1 : b j+N j-2 ≠ 0 := by linarith
    have d2 : b j+N j-1 ≠ 0 := by linarith
    have d3 : (N j : ℝ) ≠ 0 := by linarith
    have d4 : (N j : ℝ)-1 ≠ 0 := by linarith
    have e : 1-(b j-1)/(N j*(b j+N j-2)) = (N j-1)*(b j+N j-1)/(N j*(b j+N j-2)) := by
      field_simp; ring
    simp only [Pi.div_apply]
    rw [e]
    field_simp
    ring
  constructor
  · have H := hu.div hr hq.ne'
    rw [mul_div_cancel_right₀ _ hq.ne'] at H
    refine H.congr' ?_
    filter_upwards [hN.eventually (eventually_ge_atTop 3)] with j hj
    have hj' : (3 : ℝ) ≤ N j := by exact_mod_cast hj
    have hbj := hb j
    have d2 : b j+N j-1 ≠ 0 := by linarith
    have d3 : (N j : ℝ) ≠ 0 := by linarith
    simp only [Pi.div_apply]
    field_simp
  · have H := ((hr.inv₀ hq.ne').sub_const 1).add (tendsto_inv_atTop_zero.comp hN')
    rw [show (1-p)⁻¹-1+0 = p/(1-p) by field_simp; ring] at H
    refine H.congr' ?_
    filter_upwards [hN.eventually (eventually_ge_atTop 3)] with j hj
    have hj' : (3 : ℝ) ≤ N j := by exact_mod_cast hj
    have hbj := hb j
    have d2 : b j+N j-1 ≠ 0 := by linarith
    have d3 : (N j : ℝ) ≠ 0 := by linarith
    simp only [Function.comp]
    field_simp
    ring

private theorem nb_continuous {n : ℕ} (x : Fin n → ℕ) {A p : ℝ} (hA : 0 < A)
    (hp : p ∈ Ioo (0 : ℝ) 1) {a q : ℕ → ℝ} (ha : Tendsto a atTop (𝓝 A))
    (hq : Tendsto q atTop (𝓝 p)) :
    Tendsto (fun j ↦ NegBinomial.logLik x (a j) (q j)) atTop
      (𝓝 (NegBinomial.logLik x A p)) := by
  unfold NegBinomial.logLik
  have h1 := hq.log hp.1.ne'
  have h2 := (hq.const_sub 1).log (sub_pos.mpr hp.2).ne'
  have h3 : Tendsto (fun j ↦ ∑ i, ∑ k ∈ Finset.range (x i), log (a j+k)) atTop
      (𝓝 (∑ i, ∑ k ∈ Finset.range (x i), log (A+k))) :=
    tendsto_finsetSum _ fun i _ ↦ tendsto_finsetSum _ fun k _ ↦
      (ha.add_const (k : ℝ)).log (by positivity)
  exact ((h3.add ((ha.const_mul (n : ℝ)).mul h1)).add
    (h2.const_mul (NegBinomial.total x))).sub_const (NegBinomial.constant x)

private theorem limit_rate {N : ℕ → ℕ} {b : ℕ → ℝ} {c : ℝ} (hc : 0 < c)
    (hN0 : ∀ j, 0 < N j) (hb : ∀ j, 0 < b j)
    (h : Tendsto (fun j ↦ b j / N j) atTop (𝓝 c)) :
    Tendsto (fun j ↦ b j/(b j+N j)) atTop (𝓝 (c/(c+1))) := by
  refine (h.div (h.add_const 1) (by positivity)).congr fun j ↦ ?_
  have := hb j
  have : (0 : ℝ) < N j := Nat.cast_pos.mpr (hN0 j)
  simp only [Pi.div_apply]
  field_simp

/-- Above equidispersion, shapes that reach the fitted negative-binomial height
along growing sizes converge along a subsequence to the fitted parameters. -/
private theorem competitive_localize {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < mean x) (hv : mean x < variance x) {w : ℝ × ℝ} (hw : w ∈ NegBinomial.domain)
    (hmax : IsMaxOn (fun p : ℝ × ℝ ↦ NegBinomial.logLik x p.1 p.2) NegBinomial.domain w)
    {N : ℕ → ℕ} {a b : ℕ → ℝ} (hN : Tendsto N atTop atTop) (hN0 : ∀ j, 0 < N j)
    (hx : ∀ j i, x i ≤ N j) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (hL : ∀ j, NegBinomial.logLik x w.1 w.2 ≤ logLik (N j) x (a j) (b j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (fun j ↦ a (φ j)) atTop (𝓝 w.1) ∧
      Tendsto (fun j ↦ b (φ j)/N (φ j)) atTop (𝓝 (w.1/mean x)) := by
  have hm' : 0 < NegBinomial.mean x := hm
  set B := NegBinomial.logLik x w.1 w.2 with hB
  have bounds (j) : exp B ≤ ∏ i, cell (N j) (x i) (a j) (b j) := by
    rw [← exp_logLik x (hx j) (ha j) (hb j)]
    exact exp_le_exp.mpr (hL j)
  obtain ⟨i,hi⟩ := (NegBinomial.mean_pos_iff hn x).mp hm'
  have hc (j) : exp B ≤ cell (N j) (x i) (a j) (b j) := (bounds j).trans (by
    rw [← Finset.prod_erase_mul _ _ (Finset.mem_univ i)]
    exact mul_le_of_le_one_left (cell_pos (hx j i) (ha j) (hb j)).le
      (Finset.prod_le_one₀ (fun k _ ↦ (cell_pos (hx j k) (ha j) (hb j)).le)
        (fun k _ ↦ cell_le_one (hx j k) (ha j) (hb j))))
  obtain ⟨φ,hφ,H⟩ := D8BBinomAlpha.positive_growing_subsequence hN ha hb hi (exp_pos B)
    (Eventually.of_forall hc)
  refine ⟨φ,hφ,?_⟩
  dsimp only at H
  have hNφ := hN.comp hφ.tendsto_atTop
  rcases H with ⟨A,hA,p,hp,ht⟩ | ⟨r,hr,ht⟩
  · obtain ⟨h1,h2⟩ := parameters_of_masses (N := N ∘ φ) (a := a ∘ φ) (b := b ∘ φ) hA hp hNφ
      (fun j ↦ ha _) (fun j ↦ hb _) ht
    have hq : 0 < 1-p := sub_pos.mpr hp.2
    have hc0 : 0 < p/(1-p) := div_pos hp.1 hq
    have hpc : p/(1-p)/(p/(1-p)+1) = p := by field_simp; ring
    have h3 := limit_rate hc0 (N := N ∘ φ) (b := b ∘ φ) (fun j ↦ hN0 _) (fun j ↦ hb _) h2
    rw [hpc] at h3
    have h4 := nb_continuous x hA hp h1 h3
    have h5 := expansion_limit x hc0 hNφ (fun j ↦ hN0 _) (fun j ↦ hx _) (fun j ↦ ha _)
      (fun j ↦ hb _) h1 h2
    have h6 := h5.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop.comp hNφ))
    rw [mul_zero] at h6
    have h7 : B ≤ NegBinomial.logLik x A p := by
      have := h6.add h4
      rw [zero_add] at this
      refine ge_of_tendsto this (Eventually.of_forall fun j ↦ ?_)
      have hpos : ((N (φ j) : ℕ) : ℝ) ≠ 0 := (Nat.cast_pos.mpr (hN0 _)).ne'
      simp only [Function.comp]
      rw [mul_right_comm, mul_inv_cancel₀ hpos, one_mul, sub_add_cancel]
      exact hL _
    have hmem : (A,p) ∈ NegBinomial.domain := ⟨hA,hp⟩
    have hmax' : IsMaxOn (fun p : ℝ × ℝ ↦ NegBinomial.logLik x p.1 p.2)
        NegBinomial.domain (A,p) := fun q hq ↦ (hmax hq).trans h7
    obtain ⟨_,_,huniq⟩ := (NegBinomial.jointMLE_iff hn hm').mpr hv
    have he : (A,p) = w := (huniq _ ⟨hmem,hmax'⟩).trans (huniq _ ⟨hw,hmax⟩).symm
    have hw2 := (nb_max_facts hn x hm hw hmax).1
    rw [← he] at hw2 ⊢
    refine ⟨h1,?_⟩
    have : p/(1-p) = A/mean x := by
      change p = A/(A+mean x) at hw2
      have h8 : 0 < A+mean x := add_pos hA hm
      have h9 : 1-p = mean x/(A+mean x) := by rw [hw2]; field_simp; ring
      rw [h9, hw2]
      field_simp
    rw [← this]
    exact h2
  · exfalso
    have Hlim := tendsto_finsetProd (Finset.univ : Finset (Fin n)) (fun i _ ↦ ht (x i))
    have hh : exp B ≤ ∏ i, exp (-r)*r^(x i)/(x i).factorial :=
      ge_of_tendsto Hlim (Eventually.of_forall fun j ↦ bounds (φ j))
    obtain ⟨s,hs,hP⟩ := poisson_lt_profile hn x hm hv
    have h1 := exp_le_exp.mp (hh.trans (poisson_height_bound hn x hr hm))
    have h2 : NegBinomial.profile x s ≤ B :=
      hmax (a := (s,NegBinomial.prob x s)) ⟨hs,(NegBinomial.heldSize hn hm' hs).1⟩
    linarith

/-! ### The sign rule for the tail above equidispersion -/

/-- Overdispersed tail, unconditionally. At the fitted negative-binomial shape
`w.1` the first correction in the reciprocal size is nonzero. If it is positive,
every sufficiently large size beats the negative-binomial height. If it is
negative, every sufficiently large size loses strictly at all shapes. -/
theorem overdispersed_tail_sign {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < mean x) (hv : mean x < variance x) {w : ℝ × ℝ} (hw : w ∈ NegBinomial.domain)
    (hmax : IsMaxOn (fun p : ℝ × ℝ ↦ NegBinomial.logLik x p.1 p.2) NegBinomial.domain w) :
    w.1*(variance x-mean x) ≠ mean x^2 ∧
    (w.1*(variance x-mean x) < mean x^2 →
      ∃ K : ℕ, ∀ N > K, (∀ i, x i ≤ N) ∧
        NegBinomial.logLik x w.1 w.2 < logLik N x w.1 (w.1/mean x*N)) ∧
    (mean x^2 < w.1*(variance x-mean x) →
      ∃ K : ℕ, ∀ N > K, (∀ i, x i ≤ N) → ∀ a > 0, ∀ b > 0,
        logLik N x a b < NegBinomial.logLik x w.1 w.2) := by
  have hw1 : 0 < w.1 := hw.1
  have hc0 : 0 < w.1/mean x := div_pos hw1 hm
  have hw2 := (nb_max_facts hn x hm hw hmax).1
  have hden : 0 < 2*(w.1+mean x) := by positivity
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  refine ⟨nb_shape_ne_moment_shape hn x hm hw hmax, fun hs ↦ ?_, fun hs ↦ ?_⟩
  · let s := Finset.univ.sup x
    let N : ℕ → ℕ := fun j ↦ j+s+1
    have hN : Tendsto N atTop atTop :=
      tendsto_atTop_mono (fun j ↦ by dsimp [N]; omega) tendsto_id
    have hx (j i) : x i ≤ N j := by
      have := Finset.le_sup (f := x) (Finset.mem_univ i)
      dsimp [N, s]; omega
    have hN0 (j) : 0 < N j := by dsimp [N]; omega
    have hN0' (j) : (0 : ℝ) < N j := Nat.cast_pos.mpr (hN0 j)
    have H := expansion_limit x hc0 hN hN0 hx (a := fun _ ↦ w.1)
      (b := fun j ↦ w.1/mean x*N j) (fun _ ↦ hw1) (fun j ↦ mul_pos hc0 (hN0' j))
      tendsto_const_nhds (tendsto_const_nhds.congr fun j ↦
        (mul_div_cancel_right₀ _ (hN0' j).ne').symm)
    rw [firstGain_eq hn x hw1 hm] at H
    have hpos : 0 < n*(mean x^2-w.1*(variance x-mean x))/(2*(w.1+mean x)) :=
      div_pos (mul_pos hn' (sub_pos.mpr hs)) hden
    obtain ⟨J,hJ⟩ := eventually_atTop.mp (H.eventually (Ioi_mem_nhds hpos))
    refine ⟨J+s+1,fun M hM ↦ ?_⟩
    have hMj : N (M-s-1) = M := by dsimp [N]; omega
    have h1 := hJ (M-s-1) (by omega)
    have h2 := hx (M-s-1)
    have h3 := hN0' (M-s-1)
    rw [hMj] at h1 h2 h3
    refine ⟨h2,?_⟩
    have hp : w.1/mean x*M/(w.1/mean x*M+M) = w.2 := by
      rw [hw2]; field_simp
    rw [hp] at h1
    exact sub_pos.mp (pos_of_mul_pos_right h1 h3.le)
  · by_contra! h
    choose N hN hx a ha b hb hL using h
    have hNt : Tendsto N atTop atTop := tendsto_atTop_mono (fun j ↦ (hN j).le) tendsto_id
    have hN0 (j) : 0 < N j := (Nat.zero_le j).trans_lt (hN j)
    obtain ⟨φ,hφ,h1,h2⟩ := competitive_localize hn x hm hv hw hmax hNt hN0 hx ha hb hL
    have H := expansion_limit x hc0 (N := N ∘ φ) (a := a ∘ φ) (b := b ∘ φ)
      (hNt.comp hφ.tendsto_atTop) (fun _ ↦ hN0 _) (fun _ ↦ hx _) (fun _ ↦ ha _)
      (fun _ ↦ hb _) h1 h2
    rw [firstGain_eq hn x hw1 hm] at H
    have hneg : n*(mean x^2-w.1*(variance x-mean x))/(2*(w.1+mean x)) < 0 :=
      div_neg_of_neg_of_pos (mul_neg_of_pos_of_neg hn' (sub_neg.mpr hs)) hden
    refine hneg.not_ge (ge_of_tendsto H (Eventually.of_forall fun j ↦ ?_))
    have hN' : (0 : ℝ) < N (φ j) := Nat.cast_pos.mpr (hN0 _)
    have hb' := hb (φ j)
    refine mul_nonneg hN'.le (sub_nonneg.mpr (le_trans ?_ (hL (φ j))))
    refine hmax (a := (a (φ j),b (φ j)/(b (φ j)+N (φ j)))) ⟨ha _,?_,?_⟩
    · positivity
    · exact (div_lt_one (by positivity)).mpr (by linarith)

/-! ### Finite comparison lists -/

/-- With a strict finite witness, or a tail that loses strictly, the maximizers
are the best pairs over a finite size prefix that reach the boundary height. -/
private theorem prefix_criterion {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M) (hv : mean x ≤ variance x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let B := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
    ((∃ w ∈ D, B < L w) ∨ ∃ K : ℕ, ∀ q ∈ D, K < q.1 → L q < B) →
    ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q ↔
      q.1 ≤ K ∧ B ≤ L q ∧ IsMaxOn L {r ∈ D | r.1 ≤ K} q := by
  intro D L B h
  obtain ⟨hA,hP⟩ := D8BBinomAlpha.active_face_attainment hn x hM hi hv
  have hB (q) (hq : q ∈ D) (hq' : IsMaxOn L D q) : B ≤ L q := by
    obtain ⟨r,hr,hr'⟩ := hA.mp ⟨q,hq,hq'⟩
    exact hr'.trans (hq' hr)
  rcases h with ⟨w,hw,hwB⟩ | ⟨K,hK⟩
  · obtain ⟨K,_,_,_,_,H⟩ := hP w hw hwB
    refine ⟨K,fun q hq ↦ ⟨fun hq' ↦ ?_,fun hq' ↦ (H q hq).mpr ⟨⟨hq,hq'.1⟩,hq'.2.2⟩⟩⟩
    have h := (H q hq).mp hq'
    exact ⟨h.1.2,hB q hq hq',h.2⟩
  · refine ⟨K,fun q hq ↦ ⟨fun hq' ↦ ?_,?_⟩⟩
    · exact ⟨le_of_not_gt fun h ↦ (hK q hq h).not_ge (hB q hq hq'),hB q hq hq',
        fun r hr ↦ hq' hr.1⟩
    · rintro ⟨_,h1,h2⟩ r hr
      by_cases h : r.1 ≤ K
      · exact h2 ⟨hr,h⟩
      · exact (hK r hr (lt_of_not_ge h)).le.trans h1

/-- If no fixed-size supremum equals the boundary height, the list is finite and
every maximizer beats the boundary height strictly. -/
private theorem strict_prefix_criterion {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M) (hv : mean x ≤ variance x) {B : ℝ}
    (hB : sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain) = B)
    (hne : ∀ m : ℕ, (∀ i, x i ≤ m) →
      sSup ((fun p : ℝ × ℝ ↦ logLik m x p.1 p.2) '' domain) ≠ B) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q ↔
      q.1 ≤ K ∧ B < L q ∧ IsMaxOn L {r ∈ D | r.1 ≤ K} q := by
  intro D L
  have key (q) (hq : q ∈ D) (h : ∀ p ∈ domain, L (q.1,p) ≤ L q) : L q ≠ B := by
    intro he
    have hg : IsGreatest ((fun p : ℝ × ℝ ↦ logLik q.1 x p.1 p.2) '' domain) (L q) :=
      ⟨⟨q.2,hq.2,rfl⟩, by rintro _ ⟨p,hp,rfl⟩; exact h p hp⟩
    exact hne q.1 hq.1 (hg.csSup_eq.trans he)
  have H := prefix_criterion hn x hM hi hv
  rw [hB] at H
  obtain ⟨K,hK⟩ := H (by
    by_cases h : ∃ w ∈ D, B < L w
    · exact .inl h
    · push Not at h
      exact .inr ⟨0,fun q hq _ ↦ (h q hq).lt_of_ne
        fun he ↦ key q hq (fun p hp ↦ (h (q.1,p) ⟨hq.1,hp⟩).trans he.ge) he⟩)
  refine ⟨K,fun q hq ↦ ⟨fun hq' ↦ ?_,fun hq' ↦ (hK q hq).mpr ⟨hq'.1,hq'.2.1.le,hq'.2.2⟩⟩⟩
  have h := (hK q hq).mp hq'
  exact ⟨h.1,h.2.1.lt_of_ne (key q hq fun p hp ↦ hq' (a := (q.1,p)) ⟨hq.1,hp⟩).symm,h.2.2⟩

private theorem poisson_eq {n : ℕ} (x : Fin n → ℕ) :
    NegBinomial.poisson x = BinomialSize.poissonLogLik x := by
  unfold NegBinomial.poisson NegBinomial.constant BinomialSize.poissonLogLik
  rw [Finset.sum_sub_distrib, Finset.sum_sub_distrib, ← Finset.sum_mul,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  unfold NegBinomial.mean NegBinomial.total BinomialSize.mean
  ring

/-- Equidispersion, unconditionally: the maximizers are the best pairs over a
finite size prefix, and each beats the fitted Poisson height strictly. -/
theorem equidispersed_finite_list {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M) (hv : variance x = mean x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q ↔
      q.1 ≤ K ∧ BinomialSize.poissonLogLik x < L q ∧ IsMaxOn L {r ∈ D | r.1 ≤ K} q := by
  obtain ⟨i,hpos,_⟩ := id hi
  have ht := hpos.trans_le (Finset.single_le_sum (f := x) (fun _ _ ↦ Nat.zero_le _)
    (Finset.mem_univ i))
  refine strict_prefix_criterion hn x hM hi hv.ge ?_
    (fun _ hx ↦ AlgebraicBBinomHeights.held_size_ne_poisson hn x hx ht)
  rw [← poisson_eq x]
  exact (NegBinomial.poisson_supremum hn ((NegBinomial.mean_pos_iff hn x).mpr ⟨i,hpos⟩) hv.le).2

/-- Overdispersion, assuming real Schanuel: the maximizers are the best pairs over
a finite size prefix, and each beats the fitted negative-binomial height strictly. -/
theorem overdispersed_finite_list_of_schanuel (hSC : RealSchanuel) {n M : ℕ} (hn : 0 < n)
    (x : Fin n → ℕ) (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hv : mean x < variance x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let B := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
    ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q ↔
      q.1 ≤ K ∧ B < L q ∧ IsMaxOn L {r ∈ D | r.1 ≤ K} q :=
  strict_prefix_criterion hn x hM hi hv.le rfl fun _ hx ↦
    AlgebraicBBinomHeights.held_size_ne_nb hSC hn x hx (hi.imp fun _ h ↦ h.1) hv

/-- Overdispersion, unconditionally: the maximizers are the best pairs over a
finite size prefix whose height is at least the fitted negative-binomial height. -/
theorem overdispersed_finite_list {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M) (hv : mean x < variance x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let B := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
    ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q ↔
      q.1 ≤ K ∧ B ≤ L q ∧ IsMaxOn L {r ∈ D | r.1 ≤ K} q := by
  intro D L B
  have hx : ∃ i, 0 < x i := hi.imp fun _ h ↦ h.1
  have hm : 0 < mean x := (NegBinomial.mean_pos_iff hn x).mpr hx
  obtain ⟨w,hw,hmax,hB⟩ := (D8BBinomAlpha.active_face_cutoff hn x hx).2.1 hv
  obtain ⟨hne,hpos,hneg⟩ := overdispersed_tail_sign hn x hm hv hw hmax
  refine prefix_criterion hn x hM hi hv.le ?_
  rw [hB]
  rcases lt_or_gt_of_ne hne with h | h
  · obtain ⟨K,hK⟩ := hpos h
    obtain ⟨h1,h2⟩ := hK (K+1) (Nat.lt_succ_self K)
    exact .inl ⟨(K+1,w.1,w.1/mean x*(K+1 : ℕ)),
      ⟨h1,hw.1,mul_pos (div_pos hw.1 hm) (Nat.cast_pos.mpr K.succ_pos)⟩,h2⟩
  · obtain ⟨K,hK⟩ := hneg h
    exact .inr ⟨K,fun q hq hqK ↦ hK q.1 hqK hq.1 _ hq.2.1 _ hq.2.2⟩

/-- Every nonempty count sample is constant, mixed binary, supported on zero and
its maximum `M ≥ 2` with both observed, or has a count strictly between zero and
its maximum. -/
theorem sample_cases {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    (∃ c, ∀ i, x i = c) ∨
    ((∀ i, x i ≤ 1) ∧ (∃ i, x i = 0) ∧ ∃ i, x i = 1) ∨
    (∃ M ≥ 2, (∀ i, x i = 0 ∨ x i = M) ∧ (∃ i, x i = 0) ∧ ∃ i, x i = M) ∨
    (∃ M, (∃ i, x i = M) ∧ ∃ i, 0 < x i ∧ x i < M) := by
  have : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  obtain ⟨j,hj⟩ := Finite.exists_max x
  by_cases hi : ∃ i, 0 < x i ∧ x i < x j
  · exact .inr (.inr (.inr ⟨x j,⟨j,rfl⟩,hi⟩))
  have h (i) : x i = 0 ∨ x i = x j := by
    have := hj i
    have := not_exists.mp hi i
    omega
  by_cases h0 : ∃ i, x i = 0
  · rcases Nat.lt_or_ge (x j) 2 with h2 | h2
    · rcases Nat.eq_zero_or_pos (x j) with hz | hz
      · exact .inl ⟨0,fun i ↦ by have := h i; omega⟩
      · exact .inr (.inl ⟨fun i ↦ by have := hj i; omega,h0,j,by omega⟩)
    · exact .inr (.inr (.inl ⟨x j,h2,h,h0,j,rfl⟩))
  · exact .inl ⟨x j,fun i ↦ (h i).resolve_left fun h' ↦ h0 ⟨i,h'⟩⟩

/-- The finite comparison for every nonempty count sample, by the cases of
`sample_cases`. No case assumes Schanuel. -/
theorem finite_comparison {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    (∀ c : ℕ, (∀ i, x i = c) →
      ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
    ((∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 1 ∧ q.2.1/(q.2.1+q.2.2) = proportion 1 x) ∧
    (∀ M : ℕ, 2 ≤ M → (∀ i, x i = 0 ∨ x i = M) → (∃ i, x i = 0) → (∃ i, x i = M) →
      ∀ q ∈ D, ¬ IsMaxOn L D q) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) → variance x < mean x →
      let cutoff := mean x^2/(mean x-variance x)
      let B := sSup (BinomialSize.profile x '' BinomialSize.feasible x)
      ∀ q ∈ D, IsMaxOn L D q ↔
        (q.1 : ℝ) < cutoff ∧ B ≤ L q ∧ IsMaxOn L {r ∈ D | (r.1 : ℝ) < cutoff} q) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) → variance x = mean x →
      ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q ↔
        q.1 ≤ K ∧ BinomialSize.poissonLogLik x < L q ∧ IsMaxOn L {r ∈ D | r.1 ≤ K} q) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) → mean x < variance x →
      let B := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
      ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q ↔
        q.1 ≤ K ∧ B ≤ L q ∧ IsMaxOn L {r ∈ D | r.1 ≤ K} q) := by
  intro D L
  obtain ⟨h1,h2,h3,_⟩ := D7BBinom.all_free_criterion_branches hn x
  refine ⟨fun c hc ↦ (h1 c hc).2, fun a b c ↦ (h2 a b c).2,
    fun M a b c d q hq hq' ↦ h3 M a b c d ⟨q,hq,hq'⟩, ?_,
    fun M hM hi hv ↦ equidispersed_finite_list hn x hM hi hv,
    fun M hM hi hv ↦ overdispersed_finite_list hn x hM hi hv⟩
  intro M hM hi hv cutoff B q hq
  refine (D7BBinom.underdispersed_maximizers hn x hM hi hv q hq).trans ?_
  exact ⟨fun h ↦ ⟨h.1.2,h.2⟩,fun h ↦ ⟨⟨hq,h.1⟩,h.2⟩⟩

/-- For every nonempty count sample there is a finite set `S` of feasible sizes,
empty exactly when no maximum is attained, such that the global maximizers are
exactly the fixed-size maximizers at the sizes in `S`. Unconditional. -/
theorem finite_winning_sizes {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    ∃ S : Finset ℕ, (∀ N ∈ S, ∀ i, x i ≤ N) ∧
      ((∃ q ∈ D, IsMaxOn L D q) ↔ S.Nonempty) ∧
      ∀ q ∈ D, IsMaxOn L D q ↔ q.1 ∈ S ∧
        IsMaxOn (fun p : ℝ × ℝ ↦ logLik q.1 x p.1 p.2) domain q.2 := by
  classical
  intro D L
  have hK : ∃ K : ℕ, ∀ q ∈ D, IsMaxOn L D q → q.1 ≤ K := by
    obtain ⟨h1,h2,h3,h4,h5,h6⟩ := finite_comparison hn x
    rcases sample_cases hn x with ⟨c,hc⟩ | ⟨a,b,c⟩ | ⟨M,hM,a,b,c⟩ | ⟨M,hM,hi⟩
    · exact ⟨0,fun q hq hq' ↦ ((h1 c hc q hq).mp hq').le⟩
    · exact ⟨1,fun q hq hq' ↦ ((h2 a b c q hq).mp hq').1.le⟩
    · exact ⟨0,fun q hq hq' ↦ (h3 M hM a b c q hq hq').elim⟩
    · rcases lt_trichotomy (variance x) (mean x) with hv | hv | hv
      · refine ⟨⌈mean x^2/(mean x-variance x)⌉₊,fun q hq hq' ↦ ?_⟩
        have := ((h4 M hM hi hv q hq).mp hq').1
        exact_mod_cast this.le.trans (Nat.le_ceil _)
      · obtain ⟨K,hK⟩ := h5 M hM hi hv
        exact ⟨K,fun q hq hq' ↦ ((hK q hq).mp hq').1⟩
      · obtain ⟨K,hK⟩ := h6 M hM hi hv
        exact ⟨K,fun q hq hq' ↦ ((hK q hq).mp hq').1⟩
  obtain ⟨K,hK⟩ := hK
  let S := (Finset.range (K+1)).filter fun N ↦ ∃ p, (N,p) ∈ D ∧ IsMaxOn L D (N,p)
  have hS (N : ℕ) : N ∈ S ↔ ∃ p, (N,p) ∈ D ∧ IsMaxOn L D (N,p) := by
    refine ⟨fun h ↦ (Finset.mem_filter.mp h).2,fun h ↦ Finset.mem_filter.mpr ⟨?_,h⟩⟩
    obtain ⟨p,hp,hp'⟩ := h
    exact Finset.mem_range.mpr (Nat.lt_succ_of_le (hK _ hp hp'))
  refine ⟨S,fun N hN ↦ ?_,⟨?_,?_⟩,fun q hq ↦ ⟨fun h ↦ ⟨(hS _).mpr ⟨q.2,hq,h⟩,?_⟩,?_⟩⟩
  · obtain ⟨p,hp,_⟩ := (hS N).mp hN
    exact hp.1
  · rintro ⟨q,hq,h⟩
    exact ⟨q.1,(hS _).mpr ⟨q.2,hq,h⟩⟩
  · rintro ⟨N,hN⟩
    obtain ⟨p,hp,hp'⟩ := (hS N).mp hN
    exact ⟨_,hp,hp'⟩
  · exact fun p hp ↦ h (a := (q.1,p)) ⟨hq.1,hp⟩
  · rintro ⟨hN,h⟩ r hr
    obtain ⟨p,hp,hp'⟩ := (hS _).mp hN
    exact (hp' hr).trans (h hp.2)

/-- Hook for fixed-size uniqueness: when a count lies strictly between zero and the
maximum and the best pair at each feasible size `N ≥ 2` is unique, the maximizing
set is finite and different maximizers have different sizes. -/
theorem finite_maximizers_of_size_unique {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hU : ∀ N ≥ 2, (∀ i, x i ≤ N) → ∀ p ∈ domain, ∀ r ∈ domain,
      IsMaxOn (fun p : ℝ × ℝ ↦ logLik N x p.1 p.2) domain p →
      IsMaxOn (fun p : ℝ × ℝ ↦ logLik N x p.1 p.2) domain r → p = r) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    {q ∈ D | IsMaxOn L D q}.Finite ∧ Set.InjOn Prod.fst {q ∈ D | IsMaxOn L D q} := by
  intro D L
  obtain ⟨S,_,_,H⟩ := finite_winning_sizes hn x
  have h2 (N : ℕ) (hN : ∀ i, x i ≤ N) : 2 ≤ N := by
    obtain ⟨i,hiM⟩ := hM
    obtain ⟨j,hj⟩ := hi
    have := hN i
    omega
  have hinj : Set.InjOn Prod.fst {q ∈ D | IsMaxOn L D q} := by
    rintro ⟨N,p⟩ ⟨hp,hp'⟩ ⟨N',r⟩ ⟨hr,hr'⟩ he
    obtain rfl : N = N' := he
    exact Prod.ext rfl (hU N (h2 N hp.1) hp.1 p hp.2 r hr.2
      ((H _ hp).mp hp').2 ((H _ hr).mp hr').2)
  exact ⟨Set.Finite.of_finite_image (S.finite_toSet.subset (by
    rintro _ ⟨q,⟨hq,hq'⟩,rfl⟩
    exact ((H q hq).mp hq').1)) hinj,hinj⟩

end UnivariateML.AE17BBinomFree

end
