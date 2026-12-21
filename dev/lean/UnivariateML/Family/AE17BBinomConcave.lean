module

public import UnivariateML.Family.AE17BBinomInterp
public import UnivariateML.Generic.MC2TrigammaIntegral
import Mathlib.Analysis.Calculus.SmoothSeries
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.whitespace false

/-!
# Concavity half of the beta-binomial interpolation lemma

`concaveHalf` proves `AE17BBinomInterp.ConcaveHalf` unconditionally: for every shape `a > 0` the
height `H/(a J)` is a strictly concave function of the count coordinate `z = x/(a H)` on `[1, ∞)`.
The source is `dev/research/evaluations/2026-12-13-bbinom-uniqueness.md`.

With `y = a + x`, all quantities become series: `S k y = ∑ 1/(y+j)^k`, `H = x (S 2 y + x P)` and
`J = x (R + P)`, where `P = ∑ 1/((a+j)(y+j)^2)` and `R = ∑ 1/((a+j)^2(y+j))`. The slope of the
height in `z` is a function of `x` whose derivative has the sign of `curvature`. Cauchy's mean
value theorem turns its strict decrease into strict concavity (`concave_of_param`).

`curvature` is the note's inequality (1). Under the weights `1/(y+j)^3`, put `s = x/(y+j)` and
`g = 1/(1-s)`. The proof uses the first two moments of `g`, the means of `s` and `1/s`, and

* `ratio_upper`: `3 S₂ S₄ ≤ 4 S₃²`, the note's `u ≤ 2/m`;
* `mean_lower`: `2 S₃ ≤ 3 y S₄`, the note's `m ≥ 2/β`;
* `variance_lower`: `(13/12) S₄² ≤ S₅ S₃` for `y ≥ 10/3`, used only when `x/y ≤ 3/10`.

All three follow from telescoping rational bounds.

## Deviations

The statement is the full target. The proof of (1) differs from the note: the variance bound
replaces its inequality (2), and one polynomial inequality in three variables (`phi_pos_far`,
`phi_pos_near`) replaces the Gamma-mixture parameter `v` and the scalar case analysis.
-/

@[expose] public section

open Set MeasureTheory Filter Topology

namespace UnivariateML.AE17BBinomConcave

open AE17BBinomInterp

/-! ### The final polynomial inequality -/

private theorem phi_pos_far {g t r : ℝ} (hg : 5/4 ≤ g) (ht : 0 ≤ t) (hr : 0 ≤ r)
    (hrg : 3*r ≤ g-1) :
    4*g*((2*g+1)*(g-1)+2*t+3*r)^2 <
      ((g-1)^2+t+3*r)*(g^2+g+t)*(1+3*g-3*r)^2 := by
  obtain ⟨q, rfl⟩ : ∃ q, g = 1+3*(r+q) := ⟨(g-1)/3-r, by ring⟩
  have hq : 0 ≤ q := by linarith
  have hs : 1/12 ≤ r+q := by linarith
  have key : 0 < 96*r - 36*q^2 + 324*q^3 + 3402*q^4 := by
    rcases le_total (1/14) q with h | h
    · have h1 : 0 < -36 + 324*q + 3402*q^2 := by nlinarith
      have h2 : 0 < q^2 := by positivity
      nlinarith [mul_pos h2 h1]
    · have : 0 ≤ q^3 := by positivity
      have : 0 ≤ q^4 := by positivity
      nlinarith
  have rest : 0 ≤ 8505*q^5 + 6561*q^6 + 576*r*q + 2322*r*q^2 + 13527*r*q^3 + 38394*r*q^4
      + 34992*r*q^5 + 432*r^2 + 2592*r^2*q + 18225*r^2*q^2 + 67797*r^2*q^3 + 77274*r^2*q^4
      + 648*r^3 + 9720*r^3*q + 58320*r^3*q^2 + 90396*r^3*q^3 + 1620*r^4 + 24300*r^4*q
      + 59049*r^4*q^2 + 3888*r^5 + 20412*r^5*q + 2916*r^6 + 32*t + 144*t*q + 378*t*q^2
      + 1161*t*q^3 + 1458*t*q^4 + 96*t*r + 504*t*r*q + 2808*t*r*q^2 + 4860*t*r*q^3
      + 72*t*r^2 + 2052*t*r^2*q + 5994*t*r^2*q^2 + 432*t*r^3 + 3240*t*r^3*q + 648*t*r^4
      + 24*t^2*q + 81*t^2*q^2 + 108*t^2*r*q + 36*t^2*r^2 := by positivity
  nlinarith [key, rest]

private theorem phi_pos_near {g t r : ℝ} (hg : 1 < g) (hg' : g ≤ 5/4)
    (ht : (g-1)^2/25 ≤ t) (hr : (g-1)^2/25 ≤ r) (hrg : 3*r ≤ g-1) :
    4*g*((2*g+1)*(g-1)+2*t+3*r)^2 <
      ((g-1)^2+t+3*r)*(g^2+g+t)*(1+3*g-3*r)^2 := by
  obtain ⟨q, rfl⟩ : ∃ q, g = 1+3*(r+q) := ⟨(g-1)/3-r, by ring⟩
  have hr0 : 0 < r := lt_of_lt_of_le (by have : 0 < 1+3*(r+q)-1 := by linarith
                                         positivity) hr
  have ht0 : 0 < t := lt_of_lt_of_le (by have : 0 < 1+3*(r+q)-1 := by linarith
                                         positivity) ht
  have hq : 0 ≤ q := by linarith
  have key : 0 < 96*r + 32*t - 36*q^2 := by nlinarith [mul_nonneg hr0.le hq]
  have rest : 0 ≤ 324*q^3 + 3402*q^4 + 8505*q^5 + 6561*q^6 + 576*r*q + 2322*r*q^2
      + 13527*r*q^3 + 38394*r*q^4
      + 34992*r*q^5 + 432*r^2 + 2592*r^2*q + 18225*r^2*q^2 + 67797*r^2*q^3 + 77274*r^2*q^4
      + 648*r^3 + 9720*r^3*q + 58320*r^3*q^2 + 90396*r^3*q^3 + 1620*r^4 + 24300*r^4*q
      + 59049*r^4*q^2 + 3888*r^5 + 20412*r^5*q + 2916*r^6 + 144*t*q + 378*t*q^2
      + 1161*t*q^3 + 1458*t*q^4 + 96*t*r + 504*t*r*q + 2808*t*r*q^2 + 4860*t*r*q^3
      + 72*t*r^2 + 2052*t*r^2*q + 5994*t*r^2*q^2 + 432*t*r^3 + 3240*t*r^3*q + 648*t*r^4
      + 24*t^2*q + 81*t^2*q^2 + 108*t^2*r*q + 36*t^2*r^2 := by positivity
  nlinarith [key, rest]

/-- The normalized curvature inequality. Here `g`, `G` are the first two moments of
`1/(1-s)`, `m` is the mean of `s` and `T` is the mean of `1/s`. -/
private theorem normalized {g G m T : ℝ} (hg : 1 < g) (hG : g^2 ≤ G) (hm : 0 < m)
    (hr : 1 ≤ g*(1-m)) (hrg : g*(1-m) ≤ g/3+2/3) (hT : 0 < T) (hT1 : 1 ≤ T*m)
    (hT2 : 3*(T*m) ≤ 4)
    (h : 5/4 ≤ g ∨ ((g-1)^2/25 ≤ G-g^2 ∧ (g-1)^2/25 ≤ g*(1-m)-1)) :
    g*(T*(G+g-2)-2*g)^2 < (T+g)^2*(G+g)*(G+g-3*(m*g)-2) := by
  have phi : 4*g*((2*g+1)*(g-1)+2*(G-g^2)+3*(g*(1-m)-1))^2 <
      ((g-1)^2+(G-g^2)+3*(g*(1-m)-1))*(g^2+g+(G-g^2))*(1+3*g-3*(g*(1-m)-1))^2 := by
    rcases le_total (5/4) g with h1 | h1
    · exact phi_pos_far h1 (by linarith) (by linarith) (by linarith)
    · rcases h with h2 | h2
      · exact phi_pos_far h2 (by linarith) (by linarith) (by linarith)
      · exact phi_pos_near hg h1 h2.1 h2.2 (by linarith)
  have hgm : g*m ≤ g-1 := by linarith
  have hX : (g-1)*(g+2) ≤ G+g-2 := by linarith
  have hN : 0 ≤ T*(G+g-2)-2*g := by
    have h1 : g ≤ T*(g-1) := by nlinarith [mul_le_mul_of_nonneg_left hgm hT.le]
    have h2 := mul_le_mul_of_nonneg_left hX hT.le
    nlinarith [mul_le_mul_of_nonneg_right h1 (show 0 ≤ g+2 by linarith)]
  have hD : 0 < T+g := by linarith
  have hE : 0 < 4+3*(g*m) := by positivity
  have hle : (T*(G+g-2)-2*g)*(4+3*(g*m)) ≤ (4*(G+g-2)-6*(g*m))*(T+g) := by
    have : 0 ≤ g*(4-3*(T*m))*(G+g) := by
      have : 0 ≤ 4-3*(T*m) := by linarith
      have : 0 ≤ G+g := by nlinarith
      positivity
    nlinarith
  have hsq := pow_le_pow_left₀ (mul_nonneg hN hE.le) hle 2
  have h3 : g*(T*(G+g-2)-2*g)^2*(4+3*(g*m))^2 <
      (T+g)^2*(G+g)*(G+g-3*(m*g)-2)*(4+3*(g*m))^2 := by
    have h4 := mul_le_mul_of_nonneg_left hsq (show 0 ≤ g by linarith)
    have h5 := mul_lt_mul_of_pos_left phi (show 0 < (T+g)^2 by positivity)
    calc _ = g*((T*(G+g-2)-2*g)*(4+3*(g*m)))^2 := by ring
      _ ≤ _ := h4
      _ = _ := by ring
      _ < _ := h5
      _ = _ := by ring
  exact lt_of_mul_lt_mul_right h3 (by positivity)

/-! ### Rational bounds for the power sums -/

private noncomputable def S (k : ℕ) (y : ℝ) : ℝ := ∑' j : ℕ, 1/(y+j)^k

private theorem summable_S {y : ℝ} (hy : 0 < y) {k : ℕ} (hk : 1 < k) :
    Summable (fun j : ℕ ↦ 1/(y+j)^k) := MC2TrigammaIntegral.summable_shifted_inv_pow hy hk

private theorem S_pos {y : ℝ} (hy : 0 < y) {k : ℕ} (hk : 1 < k) : 0 < S k y :=
  (summable_S hy hk).tsum_pos (fun _ ↦ by positivity) 0 (by positivity)

private theorem S_succ {y : ℝ} (hy : 0 < y) {k : ℕ} (hk : 1 < k) :
    S k y = 1/y^k + S k (y+1) := by
  unfold S
  rw [(summable_S hy hk).tsum_eq_zero_add]
  congr 1
  · simp
  · apply tsum_congr
    intro j
    push_cast
    ring

private theorem hasSum_telescope {T : ℝ → ℝ} {y : ℝ} (hT : Tendsto T atTop (𝓝 0)) :
    Tendsto (fun n : ℕ ↦ ∑ j ∈ Finset.range n, (T (y+j) - T (y+j+1))) atTop (𝓝 (T y)) := by
  have h (n : ℕ) : ∑ j ∈ Finset.range n, (T (y+j) - T (y+j+1)) = T y - T (y+n) := by
    induction n with
    | zero => simp
    | succ n ih => rw [Finset.sum_range_succ, ih]; push_cast; ring_nf
  simp_rw [h]
  have := hT.comp (tendsto_atTop_add_const_left atTop y tendsto_natCast_atTop_atTop)
  simpa using this.const_sub (T y)

private theorem S_le {T : ℝ → ℝ} {y : ℝ} (hy : 0 < y) {k : ℕ} (hk : 1 < k)
    (hT : Tendsto T atTop (𝓝 0)) (h : ∀ Y > 0, 1/Y^k ≤ T Y - T (Y+1)) : S k y ≤ T y :=
  le_of_tendsto_of_tendsto' (summable_S hy hk).hasSum.tendsto_sum_nat (hasSum_telescope hT)
    fun _ ↦ Finset.sum_le_sum fun _ _ ↦ h _ (by positivity)

private theorem le_S {T : ℝ → ℝ} {y : ℝ} (hy : 0 < y) {k : ℕ} (hk : 1 < k)
    (hT : Tendsto T atTop (𝓝 0)) (h : ∀ Y > 0, T Y - T (Y+1) ≤ 1/Y^k) : T y ≤ S k y :=
  le_of_tendsto_of_tendsto' (hasSum_telescope hT) (summable_S hy hk).hasSum.tendsto_sum_nat
    fun _ ↦ Finset.sum_le_sum fun _ _ ↦ h _ (by positivity)

private theorem tz (c : ℝ) {n : ℕ} (hn : n ≠ 0) :
    Tendsto (fun Y : ℝ ↦ c/Y^n) atTop (𝓝 0) :=
  tendsto_const_nhds.div_atTop (tendsto_pow_atTop hn)

private theorem S2_le {y : ℝ} (hy : 0 < y) : S 2 y ≤ 1/y^1+(1/2)/y^2+(1/6)/y^3 := by
  refine S_le (T := fun y ↦ 1/y^1+(1/2)/y^2+(1/6)/y^3) hy (by norm_num) ?_ ?_
  · simpa using ((tz 1 one_ne_zero).add (tz (1/2) two_ne_zero)).add (tz (1/6) three_ne_zero)
  · intro Y hY
    have : 1/Y^1+(1/2)/Y^2+(1/6)/Y^3 - (1/(Y+1)^1+(1/2)/(Y+1)^2+(1/6)/(Y+1)^3) - 1/Y^2
        = 1/(6*Y^3*(Y+1)^3) := by field_simp; ring
    have h2 : 0 ≤ 1/(6*Y^3*(Y+1)^3) := by positivity
    linarith

private theorem S4_le {y : ℝ} (hy : 0 < y) : S 4 y ≤ (1/3)/y^3+(1/2)/y^4+(1/3)/y^5 := by
  refine S_le (T := fun y ↦ (1/3)/y^3+(1/2)/y^4+(1/3)/y^5) hy (by norm_num) ?_ ?_
  · simpa using ((tz (1/3) three_ne_zero).add (tz (1/2) four_ne_zero)).add
      (tz (1/3) (n := 5) (by norm_num))
  · intro Y hY
    have : (1/3)/Y^3+(1/2)/Y^4+(1/3)/Y^5 - ((1/3)/(Y+1)^3+(1/2)/(Y+1)^4+(1/3)/(Y+1)^5) - 1/Y^4
        = (7*Y^2+7*Y+2)/(6*Y^5*(Y+1)^5) := by field_simp; ring
    have h2 : 0 ≤ (7*Y^2+7*Y+2)/(6*Y^5*(Y+1)^5) := by positivity
    linarith

private theorem S3_le {y : ℝ} (hy : 0 < y) : S 3 y ≤ (1/2)/y^2+(1/2)/y^3+(1/4)/y^4 := by
  refine S_le (T := fun y ↦ (1/2)/y^2+(1/2)/y^3+(1/4)/y^4) hy (by norm_num) ?_ ?_
  · simpa using ((tz (1/2) two_ne_zero).add (tz (1/2) three_ne_zero)).add (tz (1/4) four_ne_zero)
  · intro Y hY
    have : (1/2)/Y^2+(1/2)/Y^3+(1/4)/Y^4 - ((1/2)/(Y+1)^2+(1/2)/(Y+1)^3+(1/4)/(Y+1)^4) - 1/Y^3
        = (2*Y+1)/(4*Y^4*(Y+1)^4) := by field_simp; ring
    have h2 : 0 ≤ (2*Y+1)/(4*Y^4*(Y+1)^4) := by positivity
    linarith

private theorem le_S3 {y : ℝ} (hy : 0 < y) :
    (1/2)/y^2+(1/2)/y^3+(1/4)/y^4-(1/12)/y^6 ≤ S 3 y := by
  refine le_S (T := fun y ↦ (1/2)/y^2+(1/2)/y^3+(1/4)/y^4-(1/12)/y^6) hy (by norm_num) ?_ ?_
  · simpa using (((tz (1/2) two_ne_zero).add (tz (1/2) three_ne_zero)).add
      (tz (1/4) four_ne_zero)).sub (tz (1/12) (n := 6) (by norm_num))
  · intro Y hY
    have : 1/Y^3 - ((1/2)/Y^2+(1/2)/Y^3+(1/4)/Y^4-(1/12)/Y^6
          - ((1/2)/(Y+1)^2+(1/2)/(Y+1)^3+(1/4)/(Y+1)^4-(1/12)/(Y+1)^6))
        = (8*Y^3+12*Y^2+6*Y+1)/(12*Y^6*(Y+1)^6) := by field_simp; ring
    have h2 : 0 ≤ (8*Y^3+12*Y^2+6*Y+1)/(12*Y^6*(Y+1)^6) := by positivity
    linarith

private theorem le_S4 {y : ℝ} (hy : 0 < y) : (1/3)/y^3+(1/2)/y^4 ≤ S 4 y := by
  refine le_S (T := fun y ↦ (1/3)/y^3+(1/2)/y^4) hy (by norm_num) ?_ ?_
  · simpa using (tz (1/3) three_ne_zero).add (tz (1/2) four_ne_zero)
  · intro Y hY
    have : 1/Y^4 - ((1/3)/Y^3+(1/2)/Y^4 - ((1/3)/(Y+1)^3+(1/2)/(Y+1)^4))
        = (10*Y^2+10*Y+3)/(6*Y^4*(Y+1)^4) := by field_simp; ring
    have h2 : 0 ≤ (10*Y^2+10*Y+3)/(6*Y^4*(Y+1)^4) := by positivity
    linarith

private theorem le_S5 {y : ℝ} (hy : 0 < y) :
    (1/4)/y^4+(1/2)/y^5+(5/12)/y^6-(7/24)/y^8 ≤ S 5 y := by
  refine le_S (T := fun y ↦ (1/4)/y^4+(1/2)/y^5+(5/12)/y^6-(7/24)/y^8) hy (by norm_num) ?_ ?_
  · simpa using (((tz (1/4) four_ne_zero).add (tz (1/2) (n := 5) (by norm_num))).add
      (tz (5/12) (n := 6) (by norm_num))).sub (tz (7/24) (n := 8) (by norm_num))
  · intro Y hY
    have : 1/Y^5 - ((1/4)/Y^4+(1/2)/Y^5+(5/12)/Y^6-(7/24)/Y^8
          - ((1/4)/(Y+1)^4+(1/2)/(Y+1)^5+(5/12)/(Y+1)^6-(7/24)/(Y+1)^8))
        = (120*Y^5+300*Y^4+324*Y^3+186*Y^2+56*Y+7)/(24*Y^8*(Y+1)^8) := by field_simp; ring
    have h2 : 0 ≤ (120*Y^5+300*Y^4+324*Y^3+186*Y^2+56*Y+7)/(24*Y^8*(Y+1)^8) := by positivity
    linarith

/-- The mean of `1/s` against the mean of `s`. -/
private theorem ratio_upper {y : ℝ} (hy : 0 < y) : 3*(S 2 y*S 4 y) ≤ 4*S 3 y^2 := by
  have hy1 : 0 < y+1 := by linarith
  have h2 := S2_le hy1
  have h4 := S4_le hy1
  have h3 := le_S3 hy1
  have p2 := S_pos hy1 (k := 2) (by norm_num)
  have p4 := S_pos hy1 (k := 4) (by norm_num)
  rw [S_succ hy (k := 2) (by norm_num), S_succ hy (k := 3) (by norm_num),
    S_succ hy (k := 4) (by norm_num)]
  have hb : 0 ≤ 1/y^3+((1/2)/(y+1)^2+(1/2)/(y+1)^3+(1/4)/(y+1)^4-(1/12)/(y+1)^6) := by
    have : 1/y^3+((1/2)/(y+1)^2+(1/2)/(y+1)^3+(1/4)/(y+1)^4-(1/12)/(y+1)^6)
      = 1/y^3 + (6*(y+1)^4+6*(y+1)^3+3*y^2+6*y+2)/(12*(y+1)^6) := by field_simp; ring
    rw [this]; positivity
  have e : 4*(1/y^3+((1/2)/(y+1)^2+(1/2)/(y+1)^3+(1/4)/(y+1)^4-(1/12)/(y+1)^6))^2
      - 3*((1/y^2+(1/(y+1)^1+(1/2)/(y+1)^2+(1/6)/(y+1)^3))
        *(1/y^4+((1/3)/(y+1)^3+(1/2)/(y+1)^4+(1/3)/(y+1)^5)))
      = (3*y^12+45*y^11+297*y^10+1266*y^9+3855*y^8+8475*y^7+13366*y^6+15012*y^5+11844*y^4
        +6366*y^3+2196*y^2+432*y+36)/(36*y^6*(y+1)^12) := by field_simp; ring
  have hp : 0 ≤ (3*y^12+45*y^11+297*y^10+1266*y^9+3855*y^8+8475*y^7+13366*y^6+15012*y^5
        +11844*y^4+6366*y^3+2196*y^2+432*y+36)/(36*y^6*(y+1)^12) := by positivity
  have hl : (1/y^2+S 2 (y+1))*(1/y^4+S 4 (y+1)) ≤
      (1/y^2+(1/(y+1)^1+(1/2)/(y+1)^2+(1/6)/(y+1)^3))
        *(1/y^4+((1/3)/(y+1)^3+(1/2)/(y+1)^4+(1/3)/(y+1)^5)) := by gcongr
  have hu := pow_le_pow_left₀ hb (add_le_add_right h3 (1/y^3)) 2
  linarith

private theorem mean_lower {y : ℝ} (hy : 1 ≤ y) : 2*S 3 y ≤ 3*y*S 4 y := by
  have hy0 : 0 < y := by linarith
  have h3 := S3_le hy0
  have h4 := mul_le_mul_of_nonneg_left (le_S4 hy0) (show 0 ≤ 3*y by positivity)
  have e : 3*y*((1/3)/y^3+(1/2)/y^4) - 2*((1/2)/y^2+(1/2)/y^3+(1/4)/y^4)
      = (y-1)/(2*y^4) := by field_simp; ring
  have : 0 ≤ (y-1)/(2*y^4) := div_nonneg (by linarith) (by positivity)
  linarith

private theorem variance_poly {h : ℝ} (hh0 : 0 < h) (hh1 : h ≤ 3/10) :
    0 ≤ 1/2+h/2+h^2/4-h^4/12 ∧ 0 ≤ 1/4+h/2+5*h^2/12-7*h^4/24 ∧
    13/12*(h^3*(1/3+h/2+h^2/3))^2 ≤
      h^4*(1/4+h/2+5*h^2/12-7*h^4/24)*(h^2*(1/2+h/2+h^2/4-h^4/12)) := by
  have c2 := pow_le_pow_left₀ hh0.le hh1 2
  have c3 := pow_le_pow_left₀ hh0.le hh1 3
  have c4 := pow_le_pow_left₀ hh0.le hh1 4
  have c5 := pow_le_pow_left₀ hh0.le hh1 5
  have c6 := pow_le_pow_left₀ hh0.le hh1 6
  norm_num at c2 c3 c4 c5 c6
  have p2 : 0 < h^2 := by positivity
  have p8 : 0 < h^8 := by positivity
  refine ⟨by linarith, by linarith, ?_⟩
  have pol : 0 ≤ 21*h^8-93*h^6-162*h^5-158*h^4-24*h^3+8*h^2+12*h+4 := by linarith
  have e : h^4*(1/4+h/2+5*h^2/12-7*h^4/24)*(h^2*(1/2+h/2+h^2/4-h^4/12))
      - 13/12*(h^3*(1/3+h/2+h^2/3))^2
      = h^6*(21*h^8-93*h^6-162*h^5-158*h^4-24*h^3+8*h^2+12*h+4)/864 := by ring
  have : 0 ≤ h^6*(21*h^8-93*h^6-162*h^5-158*h^4-24*h^3+8*h^2+12*h+4)/864 :=
    div_nonneg (mul_nonneg (by positivity) pol) (by norm_num)
  linarith only [e, this]

private theorem variance_lower {y : ℝ} (hy : 10/3 ≤ y) : 13/12*S 4 y^2 ≤ S 5 y*S 3 y := by
  have hy0 : 0 < y := by linarith
  have h3 := le_S3 hy0
  have h4 := S4_le hy0
  have h5 := le_S5 hy0
  have p4 := S_pos hy0 (k := 4) (by norm_num)
  obtain ⟨h, hh, hh0, hh1⟩ : ∃ h : ℝ, y = 1/h ∧ 0 < h ∧ h ≤ 3/10 := by
    refine ⟨1/y, by simp, by positivity, ?_⟩
    rw [div_le_iff₀ hy0]; linarith
  have e3 : (1/2)/y^2+(1/2)/y^3+(1/4)/y^4-(1/12)/y^6
      = h^2*(1/2+h/2+h^2/4-h^4/12) := by rw [hh]; field_simp
  have e4 : (1/3)/y^3+(1/2)/y^4+(1/3)/y^5 = h^3*(1/3+h/2+h^2/3) := by rw [hh]; field_simp
  have e5 : (1/4)/y^4+(1/2)/y^5+(5/12)/y^6-(7/24)/y^8
      = h^4*(1/4+h/2+5*h^2/12-7*h^4/24) := by rw [hh]; field_simp
  rw [e3] at h3
  rw [e4] at h4
  rw [e5] at h5
  obtain ⟨b3, b5, pol⟩ := variance_poly hh0 hh1
  have m1 := mul_le_mul h5 h3 (mul_nonneg (by positivity) b3)
    ((mul_nonneg (by positivity) b5).trans h5)
  have m2 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ p4.le h4 2)
    (show (0 : ℝ) ≤ 13/12 by norm_num)
  exact m2.trans (pol.trans m1)

/-! ### The tilted sums -/

private noncomputable def P (a y : ℝ) : ℝ := ∑' j : ℕ, 1/((a+j)*(y+j)^2)

private noncomputable def R (a y : ℝ) : ℝ := ∑' j : ℕ, 1/((a+j)^2*(y+j))

private theorem summable_P {a y : ℝ} (ha : 0 < a) (hy : a ≤ y) :
    Summable (fun j : ℕ ↦ 1/((a+j)*(y+j)^2)) := by
  refine Summable.of_nonneg_of_le (fun j ↦ ?_) (fun j ↦ ?_)
    (summable_S ha (k := 3) (by norm_num))
  · have : 0 < y := by linarith
    positivity
  · rw [show (a+(j : ℝ))^3 = (a+j)*(a+j)^2 by ring]
    gcongr

private theorem summable_R {a y : ℝ} (ha : 0 < a) (hy : a ≤ y) :
    Summable (fun j : ℕ ↦ 1/((a+j)^2*(y+j))) := by
  refine Summable.of_nonneg_of_le (fun j ↦ ?_) (fun j ↦ ?_)
    (summable_S ha (k := 3) (by norm_num))
  · have : 0 < y := by linarith
    positivity
  · rw [show (a+(j : ℝ))^3 = (a+j)^2*(a+j) by ring]
    gcongr

section sums
variable {a x : ℝ} (ha : 0 < a) (hx : 0 < x)
include ha hx

private theorem P_ge : S 3 (a+x) + x*S 4 (a+x) ≤ P a (a+x) := by
  have hy : 0 < a+x := by linarith
  refine hasSum_le (fun j ↦ ?_) ((summable_S hy (k := 3) (by norm_num)).hasSum.add
    ((summable_S hy (k := 4) (by norm_num)).hasSum.mul_left x))
    (summable_P ha (by linarith : a ≤ a+x)).hasSum
  obtain ⟨A, hA, e⟩ : ∃ A : ℝ, 0 < A ∧ a+(j : ℝ) = A := ⟨_, by positivity, rfl⟩
  rw [show a+x+(j : ℝ) = A+x by linarith, e]
  have : 1/(A*(A+x)^2) - (1/(A+x)^3+x*(1/(A+x)^4)) = x^2/(A*(A+x)^4) := by field_simp; ring
  have h2 : 0 ≤ x^2/(A*(A+x)^4) := by positivity
  linarith

private theorem P_le : P a (a+x) ≤ (a+x)/a*S 3 (a+x) := by
  have hy : 0 < a+x := by linarith
  refine hasSum_le (fun j ↦ ?_) (summable_P ha (by linarith : a ≤ a+x)).hasSum
    ((summable_S hy (k := 3) (by norm_num)).hasSum.mul_left _)
  have hj : (0 : ℝ) ≤ j := j.cast_nonneg
  have : (a+x)/a*(1/(a+x+j)^3) - 1/((a+j)*(a+x+j)^2) = x*j/(a*(a+j)*(a+x+j)^3) := by
    field_simp; ring
  have h2 : 0 ≤ x*j/(a*(a+j)*(a+x+j)^3) := by positivity
  linarith

private theorem P_le' : P a (a+x) ≤ S 3 (a+x) + (a+x)/a*(x*S 4 (a+x)) := by
  have hy : 0 < a+x := by linarith
  refine hasSum_le (fun j ↦ ?_) (summable_P ha (by linarith : a ≤ a+x)).hasSum
    ((summable_S hy (k := 3) (by norm_num)).hasSum.add
      (((summable_S hy (k := 4) (by norm_num)).hasSum.mul_left x).mul_left _))
  have hj : (0 : ℝ) ≤ j := j.cast_nonneg
  have : 1/(a+x+j)^3+(a+x)/a*(x*(1/(a+x+j)^4)) - 1/((a+j)*(a+x+j)^2)
      = x^2*j/(a*(a+j)*(a+x+j)^4) := by
    field_simp; ring
  have h2 : 0 ≤ x^2*j/(a*(a+j)*(a+x+j)^4) := by positivity
  linarith

/-- Second moment about `c` of `s = x/(y+j)` under the weights `1/(y+j)^3`. -/
private theorem spread_hasSum (c : ℝ) :
    HasSum (fun j : ℕ ↦ 1/(a+x+j)^3*(x/(a+x+j)-c)^2)
      (x^2*S 5 (a+x) - 2*x*c*S 4 (a+x) + c^2*S 3 (a+x)) := by
  have hy : 0 < a+x := by linarith
  refine ((((summable_S hy (k := 5) (by norm_num)).hasSum.mul_left (x^2)).sub
    ((summable_S hy (k := 4) (by norm_num)).hasSum.mul_left (2*x*c))).add
    ((summable_S hy (k := 3) (by norm_num)).hasSum.mul_left (c^2))).congr_fun ?_
  intro j
  field_simp
  ring

private theorem spread_nonneg (c : ℝ) :
    0 ≤ x^2*S 5 (a+x) - 2*x*c*S 4 (a+x) + c^2*S 3 (a+x) :=
  (spread_hasSum ha hx c).nonneg fun _ ↦ by positivity

private theorem spread_le_R {g : ℝ} (hg : 1 ≤ g) :
    x^2*S 5 (a+x) - 2*x*(1-1/g)*S 4 (a+x) + (1-1/g)^2*S 3 (a+x) ≤
      R a (a+x) - 2*g*P a (a+x) + g^2*S 3 (a+x) := by
  have hy : 0 < a+x := by linarith
  refine hasSum_le (fun j ↦ ?_) (spread_hasSum ha hx (1-1/g))
    (((summable_R ha (by linarith : a ≤ a+x)).hasSum.sub
      ((summable_P ha (by linarith : a ≤ a+x)).hasSum.mul_left (2*g))).add
      ((summable_S hy (k := 3) (by norm_num)).hasSum.mul_left (g^2)))
  obtain ⟨A, hA, e⟩ : ∃ A : ℝ, 0 < A ∧ a+(j : ℝ) = A := ⟨_, by positivity, rfl⟩
  rw [show a+x+(j : ℝ) = A+x by linarith, e]
  have hg0 : 0 < g := by linarith
  have : 1/(A^2*(A+x)) - 2*g*(1/(A*(A+x)^2)) + g^2*(1/(A+x)^3)
      - 1/(A+x)^3*(x/(A+x)-(1-1/g))^2
      = ((A+x)-g*A)^2*((A+x)*g-A)*((A+x)*g+A)/(A^2*(A+x)^5*g^2) := by field_simp; ring
  have h1 : 0 ≤ (A+x)*g-A := by nlinarith
  have h2 : 0 ≤ ((A+x)-g*A)^2*((A+x)*g-A)*((A+x)*g+A)/(A^2*(A+x)^5*g^2) := by positivity
  linarith

private theorem spread_le_P {g : ℝ} (hg : 1 ≤ g) :
    g^2*(x^2*S 5 (a+x) - 2*x*(1-1/g)*S 4 (a+x) + (1-1/g)^2*S 3 (a+x)) ≤
      P a (a+x) - 2*g*S 3 (a+x) + g^2*(S 3 (a+x) - x*S 4 (a+x)) := by
  have hy : 0 < a+x := by linarith
  have s3 := (summable_S hy (k := 3) (by norm_num)).hasSum
  refine hasSum_le (fun j ↦ ?_) ((spread_hasSum ha hx (1-1/g)).mul_left (g^2))
    (((summable_P ha (by linarith : a ≤ a+x)).hasSum.sub (s3.mul_left (2*g))).add
      ((s3.sub ((summable_S hy (k := 4) (by norm_num)).hasSum.mul_left x)).mul_left (g^2)))
  obtain ⟨A, hA, e⟩ : ∃ A : ℝ, 0 < A ∧ a+(j : ℝ) = A := ⟨_, by positivity, rfl⟩
  rw [show a+x+(j : ℝ) = A+x by linarith, e]
  have hg0 : 0 < g := by linarith
  have : 1/(A*(A+x)^2) - 2*g*(1/(A+x)^3) + g^2*(1/(A+x)^3-x*(1/(A+x)^4))
      - g^2*(1/(A+x)^3*(x/(A+x)-(1-1/g))^2)
      = ((A+x)-g*A)^2*x/(A*(A+x)^5) := by field_simp; ring
  have h2 : 0 ≤ ((A+x)-g*A)^2*x/(A*(A+x)^5) := by positivity
  linarith

omit ha hx in
private theorem cauchy {y : ℝ} (hy : 0 < y) : S 3 y^2 ≤ S 2 y*S 4 y := by
  have p2 := S_pos hy (k := 2) (by norm_num)
  have h : 0 ≤ S 4 y - 2*(S 3 y/S 2 y)*S 3 y + (S 3 y/S 2 y)^2*S 2 y := by
    have key : HasSum (fun j : ℕ ↦ 1/(y+j)^2*(1/(y+j)-S 3 y/S 2 y)^2)
        (S 4 y - 2*(S 3 y/S 2 y)*S 3 y + (S 3 y/S 2 y)^2*S 2 y) := by
      refine ((((summable_S hy (k := 4) (by norm_num)).hasSum).sub
        ((summable_S hy (k := 3) (by norm_num)).hasSum.mul_left (2*(S 3 y/S 2 y)))).add
        ((summable_S hy (k := 2) (by norm_num)).hasSum.mul_left ((S 3 y/S 2 y)^2))).congr_fun ?_
      intro j
      generalize S 3 y/S 2 y = c
      field_simp
      ring
    exact key.nonneg fun _ ↦ by positivity
  have e : S 4 y - 2*(S 3 y/S 2 y)*S 3 y + (S 3 y/S 2 y)^2*S 2 y
      = (S 2 y*S 4 y-S 3 y^2)/S 2 y := by field_simp; ring
  rw [e, le_div_iff₀ p2] at h
  linarith

omit hx in
/-- The curvature inequality of the written proof, in terms of the sums. -/
private theorem curvature (hx : 1 ≤ x) :
    P a (a+x)*(S 2 (a+x)*(R a (a+x)+P a (a+x)-2*S 3 (a+x))-2*x*S 3 (a+x)*P a (a+x))^2 <
      (S 2 (a+x)+x*P a (a+x))^2*(R a (a+x)+P a (a+x))*
        (S 3 (a+x)*(R a (a+x)+P a (a+x))-3*x*S 4 (a+x)*P a (a+x)-2*S 3 (a+x)^2) := by
  have hx0 : 0 < x := by linarith
  have hy : 0 < a+x := by linarith
  have p2 := S_pos hy (k := 2) (by norm_num)
  have p3 := S_pos hy (k := 3) (by norm_num)
  have p4 := S_pos hy (k := 4) (by norm_num)
  have f1 := ratio_upper hy
  have f2 := mean_lower (show 1 ≤ a+x by linarith)
  have f3 := cauchy hy
  have q1 := P_ge ha hx0
  have q2 := P_le ha hx0
  have q3 := P_le' ha hx0
  obtain ⟨g, hg⟩ : ∃ g, P a (a+x) = g*S 3 (a+x) := ⟨P a (a+x)/S 3 (a+x), by field_simp⟩
  obtain ⟨G, hG⟩ : ∃ G, R a (a+x) = G*S 3 (a+x) := ⟨R a (a+x)/S 3 (a+x), by field_simp⟩
  obtain ⟨m, hm⟩ : ∃ m, S 4 (a+x) = m*S 3 (a+x)/x := ⟨x*S 4 (a+x)/S 3 (a+x), by field_simp⟩
  obtain ⟨T, hT⟩ : ∃ T, S 2 (a+x) = T*x*S 3 (a+x) := ⟨S 2 (a+x)/(x*S 3 (a+x)), by field_simp⟩
  have hm4 : x*S 4 (a+x) = m*S 3 (a+x) := by rw [hm]; field_simp
  have hm0 : 0 < m := by
    have : 0 < m*S 3 (a+x) := hm4 ▸ mul_pos hx0 p4
    exact pos_of_mul_pos_left this p3.le
  have hT0 : 0 < T := by
    rw [hT] at p2
    exact pos_of_mul_pos_left (pos_of_mul_pos_left p2 p3.le) hx0.le
  have hTm : S 2 (a+x)*S 4 (a+x) = T*m*S 3 (a+x)^2 := by rw [hT, hm]; field_simp
  have hg1 : 1+m ≤ g := by
    rw [hm4, hg] at q1
    exact le_of_mul_le_mul_right (by linarith) p3
  have hg0 : 0 < g := by linarith
  have hga : g*a ≤ a+x := by
    rw [hg] at q2
    exact (le_div_iff₀ ha).mp (le_of_mul_le_mul_right q2 p3)
  have hga' : (g-1)*a ≤ (a+x)*m := by
    rw [hm4, hg] at q3
    have : (g-1) ≤ (a+x)/a*m := le_of_mul_le_mul_right (by linarith) p3
    have h := mul_le_mul_of_nonneg_right this ha.le
    have e : (a+x)/a*m*a = (a+x)*m := by field_simp
    linarith
  have hmy : 2*x ≤ 3*(a+x)*m := by
    have h := mul_le_mul_of_nonneg_left f2 hx0.le
    have e : x*(3*(a+x)*S 4 (a+x)) = 3*(a+x)*(x*S 4 (a+x)) := by ring
    rw [e, hm4] at h
    exact le_of_mul_le_mul_right (by linarith) p3
  obtain ⟨L, hL⟩ : ∃ L, x^2*S 5 (a+x) - 2*x*(1-1/g)*S 4 (a+x) + (1-1/g)^2*S 3 (a+x)
    = L*S 3 (a+x) := ⟨(x^2*S 5 (a+x) - 2*x*(1-1/g)*S 4 (a+x) + (1-1/g)^2*S 3 (a+x))/S 3 (a+x),
      by field_simp⟩
  have hL0 : 0 ≤ L := by
    have := spread_nonneg ha hx0 (1-1/g)
    rw [hL] at this
    exact nonneg_of_mul_nonneg_left this p3
  have r1 : L ≤ G-g^2 := by
    have := spread_le_R ha hx0 (show 1 ≤ g by linarith)
    rw [hL, hg, hG] at this
    exact le_of_mul_le_mul_right (by linarith) p3
  have r2 : g*L ≤ g*(1-m)-1 := by
    have := spread_le_P ha hx0 (show 1 ≤ g by linarith)
    rw [hL, hg, hm4] at this
    have h : g*(g*L) ≤ g*(g*(1-m)-1) := le_of_mul_le_mul_right (by linarith) p3
    exact le_of_mul_le_mul_left h hg0
  have r3 : L ≤ g*(1-m)-1 := by
    have : 1*L ≤ g*L := mul_le_mul_of_nonneg_right (by linarith) hL0
    linarith
  have hcase : 5/4 ≤ g ∨ ((g-1)^2/25 ≤ G-g^2 ∧ (g-1)^2/25 ≤ g*(1-m)-1) := by
    rcases le_total (3*(a+x)) (10*x) with h | h
    · left
      have : 1/5 ≤ m := by
        by_contra hc
        push Not at hc
        have := mul_lt_mul_of_pos_left hc (show 0 < 3*(a+x) by positivity)
        linarith
      have h1 := mul_le_mul_of_nonneg_left this hg0.le
      have h2 := mul_nonneg hg0.le hL0
      linarith
    · right
      have v := variance_lower (show 10/3 ≤ a+x by linarith)
      have hLm : m^2/12 ≤ L := by
        have h1 : L*S 3 (a+x)^2 = x^2*(S 5 (a+x)*S 3 (a+x)) - 2*(1-1/g)*(x*S 4 (a+x))*S 3 (a+x)
            + (1-1/g)^2*S 3 (a+x)^2 := by
          rw [pow_two (S 3 (a+x)), ← mul_assoc, ← hL]; ring
        have h2 := mul_le_mul_of_nonneg_left v (sq_nonneg x)
        have h3 : x^2*(13/12*S 4 (a+x)^2) = 13/12*(m*S 3 (a+x))^2 := by rw [← hm4]; ring
        rw [hm4] at h1
        rw [h3] at h2
        have h4 : (m^2/12+(m-(1-1/g))^2)*S 3 (a+x)^2 ≤ L*S 3 (a+x)^2 := by
          rw [h1]
          have e : (m^2/12+(m-(1-1/g))^2)*S 3 (a+x)^2 = 13/12*(m*S 3 (a+x))^2
            - 2*(1-1/g)*(m*S 3 (a+x))*S 3 (a+x) + (1-1/g)^2*S 3 (a+x)^2 := by ring
          linarith only [e, h2]
        have h5 := le_of_mul_le_mul_right h4 (by positivity)
        have h6 := sq_nonneg (m-(1-1/g))
        linarith only [h5, h6]
      have hgm : (g-1) ≤ 10/7*m := by
        have h1 : 7*(a+x) ≤ 10*a := by linarith
        have h2 : (g-1)*a ≤ 10/7*m*a := by
          have := mul_le_mul_of_nonneg_right h1 hm0.le
          linarith
        exact le_of_mul_le_mul_right h2 ha
      have h2 := pow_le_pow_left₀ (show 0 ≤ g-1 by linarith) hgm 2
      have h3 : (g-1)^2/25 ≤ L := by
        have e : (10/7*m)^2 = 100/49*m^2 := by ring
        have h4 := sq_nonneg m
        linarith only [e, h2, h4, hLm]
      exact ⟨h3.trans r1, h3.trans r3⟩
  have main := normalized (g := g) (G := G) (m := m) (T := T) (by linarith) (by linarith) hm0
    (by linarith [mul_nonneg hg0.le hL0])
    (by
      have h1 := mul_le_mul_of_nonneg_left hmy hg0.le
      have h2 : (a+x)*(2*(g-1)) ≤ (a+x)*(3*(g*m)) := by linarith
      have := le_of_mul_le_mul_left h2 hy
      linarith) hT0
    (by
      rw [hTm] at f3
      exact le_of_mul_le_mul_right (by linarith) (show 0 < S 3 (a+x)^2 by positivity))
    (by
      rw [hTm] at f1
      exact le_of_mul_le_mul_right (by linarith) (show 0 < S 3 (a+x)^2 by positivity)) hcase
  have hs := mul_lt_mul_of_pos_left main (show 0 < x^2*S 3 (a+x)^5 by positivity)
  rw [show 3*x*S 4 (a+x) = 3*(x*S 4 (a+x)) by ring, hm4, hg, hG, hT]
  calc _ = _ := by ring
    _ < _ := hs
    _ = _ := by ring

end sums

/-! ### The integrals as series, and their derivatives -/

/-- The harmonic series behind `H`. -/
private noncomputable def hs (a x : ℝ) : ℝ := ∑' j : ℕ, (1/(a+j) - 1/(a+x+j))

private theorem summable_hs {a x : ℝ} (ha : 0 < a) (hx : 0 ≤ x) :
    Summable (fun j : ℕ ↦ 1/(a+j) - 1/(a+x+j)) := by
  refine Summable.of_nonneg_of_le (fun j ↦ ?_) (fun j ↦ ?_)
    ((summable_S ha (k := 2) (by norm_num)).mul_left x)
  · have : 1/(a+j) - 1/(a+x+j) = x/((a+j)*(a+x+j)) := by field_simp; ring
    rw [this]; positivity
  · have : x*(1/(a+j)^2) - (1/(a+j) - 1/(a+x+j)) = x^2/((a+j)^2*(a+x+j)) := by field_simp; ring
    have h2 : 0 ≤ x^2/((a+j)^2*(a+x+j)) := by positivity
    linarith

private theorem exp_integral {b : ℝ} (hb : 0 < b) :
    IntegrableOn (fun s ↦ Real.exp (-b*s)) (Ioi 0) ∧
      ∫ s in Ioi (0 : ℝ), Real.exp (-b*s) = 1/b := by
  refine ⟨exp_neg_integrableOn_Ioi 0 hb, ?_⟩
  rw [integral_exp_mul_Ioi (by linarith) 0]
  simp

private theorem mul_exp_integral {b : ℝ} (hb : 0 < b) :
    IntegrableOn (fun s ↦ s*Real.exp (-b*s)) (Ioi 0) ∧
      ∫ s in Ioi (0 : ℝ), s*Real.exp (-b*s) = 1/b^2 := by
  constructor
  · simpa only [Real.rpow_one] using
      (integrableOn_rpow_mul_exp_neg_mul_rpow (p := 1) (s := 1) (b := b)
        (by norm_num) one_pos hb)
  · have h := integral_rpow_mul_exp_neg_mul_rpow (p := 1) (q := 1) one_pos (by norm_num) hb
    have hΓ : Real.Gamma 2 = 1 := by
      rw [show (2 : ℝ) = 1+1 by norm_num, Real.Gamma_add_one one_ne_zero, Real.Gamma_one, one_mul]
    rw [show -(1+1)/(1 : ℝ) = -2 by norm_num, Real.rpow_neg hb.le, Real.rpow_two,
      show (1+1)/(1 : ℝ) = 2 by norm_num, hΓ] at h
    simpa [Real.rpow_one, one_div] using h

private theorem geometric_point (a x : ℝ) {s : ℝ} (hs : 0 < s) :
    ∑' j : ℕ, (Real.exp (-(a+j)*s) - Real.exp (-(a+x+j)*s)) =
      Real.exp (-a*s) * ((1-Real.exp (-x*s))/(1-Real.exp (-s))) := by
  have hE := Real.exp_lt_one_iff.mpr (neg_neg_of_pos hs)
  have hpoint (j : ℕ) : Real.exp (-(a+j)*s) - Real.exp (-(a+x+j)*s)
      = (Real.exp (-a*s)*(1-Real.exp (-x*s))) * (Real.exp (-s))^j := by
    rw [← Real.exp_nat_mul, mul_sub, mul_one, sub_mul, ← Real.exp_add, ← Real.exp_add,
      ← Real.exp_add]
    congr 2 <;> ring
  simp_rw [hpoint, tsum_mul_left, tsum_geometric_of_lt_one (Real.exp_pos _).le hE, div_eq_mul_inv,
    mul_assoc]

private theorem exp_sub_nonneg (a : ℝ) {x s : ℝ} (hx : 0 ≤ x) (hs : 0 < s) (j : ℕ) :
    0 ≤ Real.exp (-(a+j)*s) - Real.exp (-(a+x+j)*s) := by
  rw [sub_nonneg, Real.exp_le_exp]
  nlinarith [mul_nonneg hx hs.le]

private theorem H_eq {a x : ℝ} (ha : 0 < a) (hx : 0 ≤ x) : H a x = hs a x := by
  have hi (j : ℕ) := exp_integral (show 0 < a+(j : ℝ) by positivity)
  have hi' (j : ℕ) := exp_integral (show 0 < a+x+(j : ℝ) by positivity)
  have hv (j : ℕ) : ∫ s in Ioi (0 : ℝ), (Real.exp (-(a+j)*s) - Real.exp (-(a+x+j)*s))
      = 1/(a+j) - 1/(a+x+j) := by
    rw [integral_sub (hi j).1 (hi' j).1, (hi j).2, (hi' j).2]
  have hn (j : ℕ) : ∫ s in Ioi (0 : ℝ), ‖Real.exp (-(a+j)*s) - Real.exp (-(a+x+j)*s)‖
      = 1/(a+j) - 1/(a+x+j) := by
    rw [← hv j]
    exact setIntegral_congr_fun measurableSet_Ioi fun s h ↦
      Real.norm_of_nonneg (exp_sub_nonneg a hx h j)
  have h := integral_tsum_of_summable_integral_norm (fun j ↦ (hi j).1.sub (hi' j).1)
    ((summable_hs ha hx).congr fun j ↦ (hn j).symm)
  simp only [Pi.sub_apply] at h
  rw [H, hs, ← setIntegral_congr_fun measurableSet_Ioi fun s h ↦ geometric_point a x h, ← h]
  exact tsum_congr fun j ↦ hv j

private theorem J_eq {a x : ℝ} (ha : 0 < a) (hx : 0 ≤ x) : J a x = S 2 a - S 2 (a+x) := by
  have hi (j : ℕ) := mul_exp_integral (show 0 < a+(j : ℝ) by positivity)
  have hi' (j : ℕ) := mul_exp_integral (show 0 < a+x+(j : ℝ) by positivity)
  have hsum := (summable_S ha (k := 2) (by norm_num)).sub
    (summable_S (show 0 < a+x by linarith) (k := 2) (by norm_num))
  have hv (j : ℕ) : ∫ s in Ioi (0 : ℝ), (s*Real.exp (-(a+j)*s) - s*Real.exp (-(a+x+j)*s))
      = 1/(a+j)^2 - 1/(a+x+j)^2 := by
    rw [integral_sub (hi j).1 (hi' j).1, (hi j).2, (hi' j).2]
  have hn (j : ℕ) : ∫ s in Ioi (0 : ℝ), ‖s*Real.exp (-(a+j)*s) - s*Real.exp (-(a+x+j)*s)‖
      = 1/(a+j)^2 - 1/(a+x+j)^2 := by
    rw [← hv j]
    refine setIntegral_congr_fun measurableSet_Ioi fun s h ↦ Real.norm_of_nonneg ?_
    rw [← mul_sub]
    exact mul_nonneg (le_of_lt h) (exp_sub_nonneg a hx h j)
  have h := integral_tsum_of_summable_integral_norm (fun j ↦ (hi j).1.sub (hi' j).1)
    (hsum.congr fun j ↦ (hn j).symm)
  simp only [Pi.sub_apply] at h
  have hp : ∀ s ∈ Ioi (0 : ℝ), ∑' j : ℕ, (s*Real.exp (-(a+j)*s) - s*Real.exp (-(a+x+j)*s))
      = s * Real.exp (-a*s) * ((1-Real.exp (-x*s))/(1-Real.exp (-s))) := by
    intro s h
    simp_rw [← mul_sub]
    rw [tsum_mul_left, geometric_point a x h, mul_assoc]
  rw [J, ← setIntegral_congr_fun measurableSet_Ioi hp, ← h, S, S,
    ← (summable_S ha (k := 2) (by norm_num)).tsum_sub
      (summable_S (show 0 < a+x by linarith) (k := 2) (by norm_num))]
  exact tsum_congr fun j ↦ hv j

private theorem S_hasDerivAt {y : ℝ} (hy : 0 < y) {k : ℕ} (hk : 1 < k) :
    HasDerivAt (S k) (-(k*S (k+1) y)) y := by
  have h2 : 0 < y/2 := by linarith
  have h := hasDerivAt_tsum_of_isPreconnected (t := Ioi (y/2))
    (g := fun (j : ℕ) (u : ℝ) ↦ 1/(u+j)^k) (g' := fun (j : ℕ) (u : ℝ) ↦ -k*(1/(u+j)^(k+1)))
    ((summable_S h2 (k := k+1) (by omega)).mul_left (k : ℝ)) isOpen_Ioi isPreconnected_Ioi
    (fun j u hu ↦ ?_) (fun j u hu ↦ ?_) (show y ∈ Ioi (y/2) by simp [hy]) (summable_S hy hk)
    (show y ∈ Ioi (y/2) by simp [hy])
  · rw [tsum_mul_left, neg_mul] at h
    exact h
  · have hu0 : 0 < u := h2.trans hu
    have hne : u+(j : ℝ) ≠ 0 := by positivity
    have h1 := (((hasDerivAt_id u).add_const (j : ℝ)).pow k).inv (pow_ne_zero k hne)
    simp only [id, Pi.pow_apply] at h1
    convert h1 using 1
    · funext v; simp
    · obtain ⟨n, rfl⟩ : ∃ n, k = n+1 := ⟨k-1, by omega⟩
      simp only [Nat.add_sub_cancel]
      field_simp
      ring
  · have hu0 : 0 < u := h2.trans hu
    rw [neg_mul, norm_neg, Real.norm_of_nonneg (by positivity)]
    have : y/2 ≤ u := le_of_lt hu
    gcongr

private theorem hs_hasDerivAt {a x : ℝ} (ha : 0 < a) (hx : 0 < x) :
    HasDerivAt (hs a) (S 2 (a+x)) x := by
  refine hasDerivAt_tsum_of_isPreconnected (t := Ioi (0 : ℝ))
    (g := fun (j : ℕ) (u : ℝ) ↦ 1/(a+j) - 1/(a+u+j)) (g' := fun (j : ℕ) (u : ℝ) ↦ 1/(a+u+j)^2)
    (summable_S ha (k := 2) (by norm_num)) isOpen_Ioi isPreconnected_Ioi
    (fun j u hu ↦ ?_) (fun j u hu ↦ ?_) hx (summable_hs ha hx.le) hx
  · have hu0 : 0 < u := hu
    have hne : a+u+(j : ℝ) ≠ 0 := by positivity
    have h1 := ((((hasDerivAt_id u).const_add a).add_const (j : ℝ)).inv hne).const_sub (1/(a+j))
    simp only [id] at h1
    convert h1 using 1
    · funext v; simp
    · field_simp
  · have hu0 : 0 < u := hu
    rw [Real.norm_of_nonneg (by positivity)]
    gcongr
    linarith

private theorem hs_eq {a x : ℝ} (ha : 0 < a) (hx : 0 < x) :
    hs a x = x*(S 2 (a+x)+x*P a (a+x)) := by
  have hy : 0 < a+x := by linarith
  refine ((((summable_S hy (k := 2) (by norm_num)).hasSum.add
    ((summable_P ha (by linarith : a ≤ a+x)).hasSum.mul_left x)).mul_left x).congr_fun ?_).tsum_eq
  intro j
  field_simp
  ring

private theorem js_eq {a x : ℝ} (ha : 0 < a) (hx : 0 < x) :
    S 2 a - S 2 (a+x) = x*(R a (a+x)+P a (a+x)) := by
  have hy : 0 < a+x := by linarith
  have h1 := (summable_S ha (k := 2) (by norm_num)).hasSum.sub
    (summable_S hy (k := 2) (by norm_num)).hasSum
  refine h1.unique ((((summable_R ha (by linarith : a ≤ a+x)).hasSum.add
    (summable_P ha (by linarith : a ≤ a+x)).hasSum).mul_left x).congr_fun ?_)
  intro j
  field_simp
  ring

private theorem hs_one {a : ℝ} (ha : 0 < a) : hs a 1 = 1/a := by
  refine tendsto_nhds_unique (summable_hs ha zero_le_one).hasSum.tendsto_sum_nat ?_
  have := hasSum_telescope (T := fun y ↦ 1/y) (y := a) (by simpa using tz 1 one_ne_zero)
  refine this.congr fun n ↦ Finset.sum_congr rfl fun j _ ↦ ?_
  ring_nf

private theorem z_tendsto {a : ℝ} (ha : 0 < a) :
    Tendsto (fun x ↦ x/(a*hs a x)) atTop atTop := by
  have hlim : Tendsto (fun x : ℝ ↦ ∑' j : ℕ, 1/((a+j)*(a+x+j))) atTop (𝓝 (∑' _ : ℕ, 0)) := by
    refine tendsto_tsum_of_dominated_convergence (summable_S ha (k := 2) (by norm_num))
      (fun j ↦ ?_) ?_
    · have h1 : Tendsto (fun x : ℝ ↦ (a+j)*(a+x+j)) atTop atTop :=
        Tendsto.const_mul_atTop (by positivity)
          (tendsto_atTop_add_const_right _ _ (tendsto_atTop_add_const_left _ _ tendsto_id))
      exact h1.inv_tendsto_atTop.congr fun x ↦ (one_div _).symm
    · filter_upwards [eventually_ge_atTop 0] with x hx j
      rw [Real.norm_of_nonneg (by positivity), pow_two]
      gcongr
      linarith
  rw [tsum_zero] at hlim
  have he : ∀ᶠ x : ℝ in atTop, a*∑' j : ℕ, 1/((a+j)*(a+x+j)) = a*hs a x/x := by
    filter_upwards [eventually_gt_atTop 0] with x hx
    rw [hs, mul_div_assoc, ← tsum_div_const]
    congr 1
    refine tsum_congr fun j ↦ ?_
    field_simp
    ring
  have h2 : Tendsto (fun x ↦ a*hs a x/x) atTop (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
    · have := (hlim.const_mul a).congr' he
      simpa using this
    · filter_upwards [eventually_gt_atTop 0] with x hx
      have hy : 0 < a+x := by linarith
      have := P_ge ha hx
      have := S_pos hy (k := 2) (by norm_num)
      have := S_pos hy (k := 3) (by norm_num)
      have := S_pos hy (k := 4) (by norm_num)
      have : 0 < P a (a+x) := by nlinarith [mul_pos hx ‹0 < S 4 (a+x)›]
      rw [hs_eq ha hx]
      change 0 < _
      positivity
  refine h2.inv_tendsto_nhdsGT_zero.congr fun x ↦ ?_
  simp

/-! ### Concavity along a parametrized curve -/

private theorem concave_of_param {u v u' v' : ℝ → ℝ}
    (hu : ∀ x ≥ 1, HasDerivAt u (u' x) x) (hv : ∀ x ≥ 1, HasDerivAt v (v' x) x)
    (hpos : ∀ x ≥ 1, 0 < u' x) (hanti : StrictAntiOn (fun x ↦ v' x/u' x) (Ici 1))
    (h1 : u 1 = 1) (htop : Tendsto u atTop atTop) :
    ∃ F : ℝ → ℝ, StrictConcaveOn ℝ (Ici 1) F ∧ ∀ x ≥ 1, F (u x) = v x := by
  have cu : ContinuousOn u (Ici 1) := fun x hx ↦ (hu x hx).continuousAt.continuousWithinAt
  have cv : ContinuousOn v (Ici 1) := fun x hx ↦ (hv x hx).continuousAt.continuousWithinAt
  have mono : StrictMonoOn u (Ici 1) := by
    refine strictMonoOn_of_deriv_pos (convex_Ici 1) cu fun x hx ↦ ?_
    rw [interior_Ici] at hx
    rw [(hu x (le_of_lt hx)).deriv]
    exact hpos x (le_of_lt hx)
  have surj : ∀ w ∈ Ici (1 : ℝ), ∃ x ∈ Ici (1 : ℝ), u x = w := by
    intro w hw
    obtain ⟨N, hN, hN1⟩ := ((htop.eventually_ge_atTop w).and (eventually_ge_atTop 1)).exists
    obtain ⟨x, hx, e⟩ := intermediate_value_Icc hN1 (cu.mono Icc_subset_Ici_self)
      (show w ∈ Icc (u 1) (u N) from ⟨h1.le.trans hw, hN⟩)
    exact ⟨x, hx.1, e⟩
  have slope {p q : ℝ} (hp : 1 ≤ p) (hpq : p < q) :
      ∃ c ∈ Ioo p q, (v q - v p)/(u q - u p) = v' c/u' c := by
    obtain ⟨c, hc, e⟩ := exists_ratio_hasDerivAt_eq_ratio_slope v v' hpq
      (cv.mono fun t ht ↦ hp.trans ht.1) (fun t ht ↦ hv t (hp.trans ht.1.le)) u u'
      (cu.mono fun t ht ↦ hp.trans ht.1) (fun t ht ↦ hu t (hp.trans ht.1.le))
    refine ⟨c, hc, ?_⟩
    have hd : 0 < u q - u p := sub_pos.mpr (mono hp (hp.trans hpq.le) hpq)
    have hc' := hpos c (hp.trans hc.1.le)
    rw [div_eq_div_iff hd.ne' hc'.ne']
    linarith
  have left {x : ℝ} (hx : 1 ≤ x) : Function.invFunOn u (Ici 1) (u x) = x :=
    mono.injOn.leftInvOn_invFunOn hx
  refine ⟨fun w ↦ v (Function.invFunOn u (Ici 1) w), ?_, fun x hx ↦ by simp only [left hx]⟩
  refine strictConcaveOn_of_slope_strict_anti_adjacent (convex_Ici 1) ?_
  intro w₁ w₂ w₃ h₁ h₃ h₁₂ h₂₃
  obtain ⟨x₁, hx₁, rfl⟩ := surj w₁ h₁
  obtain ⟨x₂, hx₂, rfl⟩ := surj w₂ (le_trans h₁ h₁₂.le)
  obtain ⟨x₃, hx₃, rfl⟩ := surj w₃ h₃
  simp only [left hx₁, left hx₂, left hx₃]
  obtain ⟨c, hc, ec⟩ := slope hx₁ ((mono.lt_iff_lt hx₁ hx₂).mp h₁₂)
  obtain ⟨d, hd, ed⟩ := slope hx₂ ((mono.lt_iff_lt hx₂ hx₃).mp h₂₃)
  rw [ec, ed]
  exact hanti (le_trans hx₁ hc.1.le) (le_trans hx₂ hd.1.le) (hc.2.trans hd.1)

/-! ### The slope decreases -/

section final
variable {a : ℝ} (ha : 0 < a)
include ha

private theorem S_shift {x : ℝ} (hx : 0 < x) {k : ℕ} (hk : 1 < k) :
    HasDerivAt (fun x ↦ S k (a+x)) (-(k*S (k+1) (a+x))) x := by
  simpa using (S_hasDerivAt (show 0 < a+x by linarith) hk).comp_const_add a x

private theorem positives {x : ℝ} (hx : 0 < x) :
    0 < S 2 (a+x) ∧ 0 < P a (a+x) ∧ 0 < R a (a+x) := by
  have hy : 0 < a+x := by linarith
  have h := P_ge ha hx
  have h3 := S_pos hy (k := 3) (by norm_num)
  have h4 := mul_pos hx (S_pos hy (k := 4) (by norm_num))
  exact ⟨S_pos hy (by norm_num), by linarith,
    (summable_R ha (by linarith)).tsum_pos (fun _ ↦ by positivity) 0 (by positivity)⟩

/-- Slope of the height against the coordinate, up to the common positive factor. -/
private noncomputable def slopeFn (a x : ℝ) : ℝ :=
  (hs a x^2*(S 2 (a+x)*(S 2 a - S 2 (a+x)) - hs a x*(2*S 3 (a+x))))/
    ((S 2 a - S 2 (a+x))^2*(hs a x - x*S 2 (a+x)))

private theorem slopeFn_deriv {x : ℝ} (hx : 1 ≤ x) :
    ∃ d < 0, HasDerivAt (slopeFn a) d x := by
  have hx0 : 0 < x := by linarith
  have dh := hs_hasDerivAt ha hx0
  have d2 := S_shift ha hx0 (k := 2) (by norm_num)
  have d3 := S_shift ha hx0 (k := 3) (by norm_num)
  norm_num at d2 d3
  have dj := d2.const_sub (S 2 a)
  have key := curvature ha hx
  obtain ⟨p2, pP, pR⟩ := positives ha hx0
  have eh := hs_eq ha hx0
  have ej := js_eq ha hx0
  have hD : (S 2 a - S 2 (a+x))^2*(hs a x - x*S 2 (a+x)) ≠ 0 := by
    rw [ej, eh, show x*(S 2 (a+x)+x*P a (a+x))-x*S 2 (a+x) = x^2*P a (a+x) by ring]
    positivity
  have hd := ((dh.pow 2).mul ((d2.mul dj).sub (dh.mul (d3.const_mul 2)))).div
    ((dj.pow 2).mul (dh.sub ((hasDerivAt_id x).mul d2))) hD
  refine ⟨_, ?_, hd⟩
  refine div_neg_of_neg_of_pos ?_ (by simpa using sq_pos_of_ne_zero hD)
  simp only [Pi.mul_apply, Pi.sub_apply, Pi.pow_apply, id]
  rw [ej, eh]
  have hs := mul_lt_mul_of_pos_left key
    (show 0 < 2*x^6*(S 2 (a+x)+x*P a (a+x))*(R a (a+x)+P a (a+x)) by positivity)
  generalize S 2 (a+x) = s2 at *
  generalize S 3 (a+x) = s3 at *
  generalize S 4 (a+x) = s4 at *
  generalize P a (a+x) = p at *
  generalize R a (a+x) = r at *
  norm_num
  linarith

private theorem slopeFn_anti : StrictAntiOn (slopeFn a) (Ici 1) := by
  refine strictAntiOn_of_deriv_neg (convex_Ici 1) (fun x hx ↦ ?_) fun x hx ↦ ?_
  · obtain ⟨d, -, h⟩ := slopeFn_deriv ha hx
    exact h.continuousAt.continuousWithinAt
  · rw [interior_Ici] at hx
    obtain ⟨d, h0, h⟩ := slopeFn_deriv ha (le_of_lt hx)
    rwa [h.deriv]

end final

/-- **Concavity half of the interpolation lemma.** For every shape `a > 0` the height is a
strictly concave function of the count coordinate on `[1, ∞)`. -/
theorem concaveHalf : ConcaveHalf := by
  intro a ha
  suffices h : ∃ F : ℝ → ℝ, StrictConcaveOn ℝ (Ici 1) F ∧
      ∀ x ≥ 1, F (x/(a*hs a x)) = hs a x/(a*(S 2 a - S 2 (a+x))) by
    obtain ⟨F, hF, hz⟩ := h
    refine ⟨F, hF, fun x hx ↦ ?_⟩
    have hx0 : 0 ≤ x := by linarith
    rw [z, height, H_eq ha hx0, J_eq ha hx0]
    exact hz x hx
  refine concave_of_param (u := fun x ↦ x/(a*hs a x))
    (v := fun x ↦ hs a x/(a*(S 2 a - S 2 (a+x))))
    (u' := fun x ↦ (hs a x - x*S 2 (a+x))/(a*hs a x^2))
    (v' := fun x ↦ (S 2 (a+x)*(S 2 a - S 2 (a+x)) - hs a x*(2*S 3 (a+x)))/
      (a*(S 2 a - S 2 (a+x))^2))
    (fun x hx ↦ ?_) (fun x hx ↦ ?_) (fun x hx ↦ ?_) ?_ ?_ (z_tendsto ha)
  · have hx0 : 0 < x := by linarith
    obtain ⟨p2, pP, pR⟩ := positives ha hx0
    have hp : 0 < hs a x := by rw [hs_eq ha hx0]; positivity
    convert (hasDerivAt_id x).div ((hs_hasDerivAt ha hx0).const_mul a) (by positivity) using 1
    · rfl
    · simp only [id]
      field_simp
  · have hx0 : 0 < x := by linarith
    obtain ⟨p2, pP, pR⟩ := positives ha hx0
    have hp : 0 < hs a x := by rw [hs_eq ha hx0]; positivity
    have hj : 0 < S 2 a - S 2 (a+x) := by rw [js_eq ha hx0]; positivity
    have d2 := S_shift ha hx0 (k := 2) (by norm_num)
    norm_num at d2
    convert (hs_hasDerivAt ha hx0).div ((d2.const_sub (S 2 a)).const_mul a) (by positivity) using 1
    field_simp
  · have hx0 : 0 < x := by linarith
    obtain ⟨p2, pP, pR⟩ := positives ha hx0
    rw [hs_eq ha hx0, show x*(S 2 (a+x)+x*P a (a+x))-x*S 2 (a+x) = x^2*P a (a+x) by ring]
    positivity
  · refine (slopeFn_anti ha).congr fun x hx ↦ ?_
    have hx0 : 0 < x := lt_of_lt_of_le one_pos hx
    obtain ⟨p2, pP, pR⟩ := positives ha hx0
    have hp : 0 < hs a x := by rw [hs_eq ha hx0]; positivity
    have hj : 0 < S 2 a - S 2 (a+x) := by rw [js_eq ha hx0]; positivity
    have hA : 0 < hs a x - x*S 2 (a+x) := by
      rw [hs_eq ha hx0, show x*(S 2 (a+x)+x*P a (a+x))-x*S 2 (a+x) = x^2*P a (a+x) by ring]
      positivity
    rw [slopeFn]
    field_simp
  · rw [hs_one ha]
    field_simp

end UnivariateML.AE17BBinomConcave
