module

public import UnivariateML.Family.AE17BBinomInterp
public import UnivariateML.Family.AE17BBinomSize
import Mathlib.Tactic
import Mathlib.MeasureTheory.Integral.ExpDecay
import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Analysis.Convex.Jensen
import Mathlib.Analysis.Asymptotics.SpecificAsymptotics
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Beta-binomial at a held size: shape monotonicity and stationary curvature

The written proof is `dev/research/evaluations/2026-12-13-bbinom-uniqueness.md`. The definitions
`H`, `J`, `z`, `height`, `ConcaveHalf`, `MonotoneHalf` are those of `AE17BBinomInterp`; the
likelihood, domain and `StationaryCurvature` are those of `AE17BBinomSize`.

* `monotoneHalf`: at a common count coordinate above one, the height increases strictly with the
  shape. Unconditional.
* `H_nat`, `J_nat`: the interpolated sums equal the finite sums at natural counts.
* `stationaryCurvature`: from the concave half, every stationary point of a nonempty sample at
  size `N ≥ 2` has a negative definite Hessian. Constant samples need no exclusion: all counts `0`
  or all counts `N` have no stationary point.
* `attained_iff_existsUnique`: from the concave half, at `N ≥ 2` a finite maximum is attained
  exactly when it is unique.

## The monotone half

The proof differs from the written one and avoids the implicit derivative in the shape. After
scaling, both heights come from kernels `e^{-s} L(xs/a) / L(s/a)` with `L w = (1 - e^{-w})/w` and
equal integrals. With `phi = -w (log L)'` and `chi = w phi'`, the function `w chi'/chi` is
strictly decreasing. By Cauchy's mean value theorem the derivative of the log ratio of the two
kernels then has only strict upward zeros. The log ratio vanishes at the origin, so it changes
sign at most once, from negative to positive, which orders the first moments.

## Deviations

* **Conditional.** `stationaryCurvature` and `attained_iff_existsUnique` take
  `AE17BBinomInterp.ConcaveHalf` as an explicit hypothesis, and no other.
* `0 < n` is needed: `not_stationaryCurvature_empty`.

The hypothesis is discharged in `AE17BBinomSizeUnique`, which states the unconditional result.
-/

@[expose] public section

open Real Set Filter MeasureTheory
open scoped Topology BigOperators

namespace UnivariateML.AE17BBinomMono
open AE17BBinomInterp AE17BBinomSize BetaBinomial

/-! ### The interpolated sums at natural counts -/

private theorem one_sub_exp_pos {s : ℝ} (hs : 0 < s) : 0 < 1 - exp (-s) := by
  have : exp (-s) < 1 := by rw [← exp_zero]; exact exp_lt_exp.mpr (by linarith)
  linarith

private theorem ratio_nat (k : ℕ) {s : ℝ} (hs : 0 < s) :
    (1 - exp (-(k : ℝ) * s)) / (1 - exp (-s)) = ∑ j ∈ Finset.range k, exp (-(j : ℝ) * s) := by
  have h := one_sub_exp_pos hs
  have e (j : ℕ) : exp (-(j : ℝ) * s) = exp (-s) ^ j := by
    rw [← exp_nat_mul]; ring_nf
  simp_rw [e]
  rw [geom_sum_eq (by linarith), ← neg_sub, ← neg_sub (exp (-s)) 1, neg_div_neg_eq]

private theorem ratio_nonneg {x s : ℝ} (hx : 0 ≤ x) (hs : 0 < s) :
    0 ≤ (1 - exp (-x * s)) / (1 - exp (-s)) := by
  apply div_nonneg _ (one_sub_exp_pos hs).le
  have : exp (-x * s) ≤ 1 := exp_le_one_iff.mpr (by nlinarith)
  linarith

private theorem ratio_le {x s : ℝ} {k : ℕ} (hx : x ≤ k) (hs : 0 < s) :
    (1 - exp (-x * s)) / (1 - exp (-s)) ≤ k := by
  have h := one_sub_exp_pos hs
  calc _ ≤ (1 - exp (-(k : ℝ) * s)) / (1 - exp (-s)) := by
        apply div_le_div_of_nonneg_right _ h.le
        have : exp (-(k : ℝ) * s) ≤ exp (-x * s) := exp_le_exp.mpr (by nlinarith)
        linarith
    _ = ∑ j ∈ Finset.range k, exp (-(j : ℝ) * s) := ratio_nat k hs
    _ ≤ ∑ _j ∈ Finset.range k, 1 := Finset.sum_le_sum fun j _ ↦
        exp_le_one_iff.mpr (by have : (0 : ℝ) ≤ j := j.cast_nonneg
                               nlinarith)
    _ = k := by simp

private theorem ratio_continuousOn (x : ℝ) :
    ContinuousOn (fun s ↦ (1 - exp (-x * s)) / (1 - exp (-s))) (Ioi 0) := by
  apply ContinuousOn.div (by fun_prop) (by fun_prop)
  exact fun s hs ↦ (one_sub_exp_pos hs).ne'

private theorem exp_int {a : ℝ} (ha : 0 < a) :
    IntegrableOn (fun s ↦ exp (-a * s)) (Ioi 0) := exp_neg_integrableOn_Ioi 0 ha

private theorem mul_exp_int {a : ℝ} (ha : 0 < a) :
    IntegrableOn (fun s ↦ s * exp (-a * s)) (Ioi 0) := by
  have := integrableOn_rpow_mul_exp_neg_mul_rpow (p := 1) (s := 1) (b := a)
    (by norm_num) one_pos ha
  simpa using this

private theorem exp_integral {a : ℝ} (ha : 0 < a) :
    ∫ s in Ioi (0 : ℝ), exp (-a * s) = 1 / a := by
  rw [integral_exp_mul_Ioi (by linarith)]; simp

private theorem mul_exp_integral {a : ℝ} (ha : 0 < a) :
    ∫ s in Ioi (0 : ℝ), s * exp (-a * s) = 1 / a ^ 2 := by
  have := integral_rpow_mul_exp_neg_mul_Ioi (a := 2) (r := a) (by norm_num) ha
  norm_num at this
  simpa [neg_mul] using this

private theorem weighted_int {f : ℝ → ℝ} (hf : IntegrableOn f (Ioi 0)) (h0 : ∀ s > 0, 0 ≤ f s)
    {x : ℝ} (hx : 0 ≤ x) :
    IntegrableOn (fun s ↦ f s * ((1 - exp (-x * s)) / (1 - exp (-s)))) (Ioi 0) := by
  obtain ⟨k, hk⟩ := exists_nat_ge x
  refine Integrable.mono' (hf.mul_const (k : ℝ)) (hf.aestronglyMeasurable.mul
    ((ratio_continuousOn x).aestronglyMeasurable measurableSet_Ioi)) ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with s hs
  rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (h0 s hs) (ratio_nonneg hx hs))]
  exact mul_le_mul_of_nonneg_left (ratio_le hk hs) (h0 s hs)

private theorem H_int {a x : ℝ} (ha : 0 < a) (hx : 0 ≤ x) :
    IntegrableOn (fun s ↦ exp (-a * s) * ((1 - exp (-x * s)) / (1 - exp (-s)))) (Ioi 0) :=
  weighted_int (exp_int ha) (fun _ _ ↦ (exp_pos _).le) hx

private theorem J_int {a x : ℝ} (ha : 0 < a) (hx : 0 ≤ x) :
    IntegrableOn (fun s ↦ s * exp (-a * s) * ((1 - exp (-x * s)) / (1 - exp (-s)))) (Ioi 0) :=
  weighted_int (mul_exp_int ha) (fun _ hs ↦ mul_nonneg (le_of_lt hs) (exp_pos _).le) hx

/-- At a natural count the interpolated sum is the finite shifted harmonic sum. -/
theorem H_nat {a : ℝ} (ha : 0 < a) (k : ℕ) : H a k = harm k a := by
  have e : ∀ s ∈ Ioi (0 : ℝ), exp (-a * s) * ((1 - exp (-(k : ℝ) * s)) / (1 - exp (-s))) =
      ∑ j ∈ Finset.range k, exp (-(a + j) * s) := fun s hs ↦ by
    rw [ratio_nat k hs, Finset.mul_sum]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    rw [← exp_add]; ring_nf
  have hp (j : ℕ) : 0 < a + j := by positivity
  unfold H harm
  rw [setIntegral_congr_fun measurableSet_Ioi e, integral_finsetSum _ fun j _ ↦ exp_int (hp j)]
  exact Finset.sum_congr rfl fun j _ ↦ exp_integral (hp j)

/-- At a natural count the interpolated second sum is the finite sum of squared reciprocals. -/
theorem J_nat {a : ℝ} (ha : 0 < a) (k : ℕ) : J a k = harm2 k a := by
  have e : ∀ s ∈ Ioi (0 : ℝ), s * exp (-a * s) *
      ((1 - exp (-(k : ℝ) * s)) / (1 - exp (-s))) =
      ∑ j ∈ Finset.range k, s * exp (-(a + j) * s) := fun s hs ↦ by
    rw [ratio_nat k hs, Finset.mul_sum]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    rw [mul_assoc, ← exp_add]; ring_nf
  have hp (j : ℕ) : 0 < a + j := by positivity
  unfold J harm2
  rw [setIntegral_congr_fun measurableSet_Ioi e,
    integral_finsetSum _ fun j _ ↦ mul_exp_int (hp j)]
  exact Finset.sum_congr rfl fun j _ ↦ mul_exp_integral (hp j)

private theorem harm_nonneg (k : ℕ) {a : ℝ} (ha : 0 < a) : 0 ≤ harm k a :=
  Finset.sum_nonneg fun j _ ↦ by positivity

private theorem harm2_nonneg (k : ℕ) {a : ℝ} (ha : 0 < a) : 0 ≤ harm2 k a :=
  Finset.sum_nonneg fun j _ ↦ by positivity

private theorem harm_pos {k : ℕ} (hk : 0 < k) {a : ℝ} (ha : 0 < a) : 0 < harm k a :=
  Finset.sum_pos' (fun j _ ↦ by positivity) ⟨0, Finset.mem_range.mpr hk, by positivity⟩

private theorem harm2_pos {k : ℕ} (hk : 0 < k) {a : ℝ} (ha : 0 < a) : 0 < harm2 k a :=
  Finset.sum_pos' (fun j _ ↦ by positivity) ⟨0, Finset.mem_range.mpr hk, by positivity⟩

private theorem mul_harm_le (k : ℕ) {a : ℝ} (ha : 0 < a) : a * harm k a ≤ k := by
  unfold harm
  rw [Finset.mul_sum]
  calc _ ≤ ∑ _j ∈ Finset.range k, (1 : ℝ) := Finset.sum_le_sum fun j _ ↦ by
        rw [mul_one_div, div_le_one (by positivity)]; simp
    _ = k := by simp

private theorem mul_harm_lt {k : ℕ} (hk : 2 ≤ k) {a : ℝ} (ha : 0 < a) : a * harm k a < k := by
  unfold harm
  rw [Finset.mul_sum]
  calc _ < ∑ _j ∈ Finset.range k, (1 : ℝ) := Finset.sum_lt_sum (fun j _ ↦ by
        rw [mul_one_div, div_le_one (by positivity)]; simp)
        ⟨1, Finset.mem_range.mpr (by omega), by
          rw [mul_one_div, div_lt_one (by positivity)]; simp⟩
    _ = k := by simp

private theorem z_one {a : ℝ} (ha : 0 < a) : z a 1 = 1 := by
  have := H_nat ha 1
  simp only [Nat.cast_one] at this
  rw [z, this]; simp [harm, ha.ne']

private theorem height_one {a : ℝ} (ha : 0 < a) : height a 1 = 1 := by
  have h1 := H_nat ha 1
  have h2 := J_nat ha 1
  simp only [Nat.cast_one] at h1 h2
  rw [height, h1, h2]; simp [harm, harm2]; field_simp

private theorem H_pos {a x : ℝ} (ha : 0 < a) (hx : 1 ≤ x) : 0 < H a x := by
  have h1 : H a 1 = harm 1 a := by simpa using H_nat ha 1
  refine (harm_pos one_pos ha).trans_le (h1 ▸ ?_)
  refine setIntegral_mono_on (H_int ha zero_le_one) (H_int ha (by linarith)) measurableSet_Ioi
    fun s hs ↦ ?_
  have hs' : 0 < s := hs
  refine mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right ?_ (one_sub_exp_pos hs).le)
    (exp_pos _).le
  have : exp (-x * s) ≤ exp (-1 * s) := exp_le_exp.mpr (by nlinarith)
  linarith

private theorem H_continuousOn {a : ℝ} (ha : 0 < a) (k : ℕ) :
    ContinuousOn (H a) (Icc 1 (k : ℝ)) := by
  unfold H
  refine continuousOn_of_dominated (bound := fun s ↦ exp (-a * s) * k)
    (fun x hx ↦ (H_int ha (by linarith [hx.1])).aestronglyMeasurable) (fun x hx ↦ ?_)
    ((exp_int ha).mul_const _) ?_
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with s hs
    have h0 : 0 ≤ x := by linarith [hx.1]
    rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (exp_pos _).le (ratio_nonneg h0 hs))]
    exact mul_le_mul_of_nonneg_left (ratio_le hx.2 hs) (exp_pos _).le
  · exact Eventually.of_forall fun _ ↦ Continuous.continuousOn (by fun_prop)

private theorem z_large {a : ℝ} (ha : 0 < a) (w : ℝ) : ∃ k : ℕ, 1 ≤ k ∧ w ≤ z a k := by
  have h0 : Tendsto (fun j : ℕ ↦ 1 / (a + (j : ℝ))) atTop (𝓝 0) := by
    simp_rw [one_div]
    exact tendsto_inv_atTop_zero.comp
      (tendsto_atTop_add_const_left _ a tendsto_natCast_atTop_atTop)
  have h1 := h0.cesaro
  have hp : 0 < 1 / (a * (|w| + 1)) := by positivity
  obtain ⟨k, hk, hk1⟩ := ((h1.eventually_lt_const hp).and (eventually_ge_atTop 1)).exists
  refine ⟨k, hk1, ?_⟩
  have hk0 : (0 : ℝ) < k := by exact_mod_cast hk1
  have hh := harm_pos hk1 ha
  change (k : ℝ)⁻¹ * harm k a < _ at hk
  rw [z, H_nat ha, le_div_iff₀ (by positivity)]
  rw [inv_mul_lt_iff₀ hk0, mul_one_div, lt_div_iff₀ (by positivity)] at hk
  have : w * (a * harm k a) ≤ (|w| + 1) * (a * harm k a) :=
    mul_le_mul_of_nonneg_right (by linarith [le_abs_self w]) (by positivity)
  linarith

/-- Every level `w ≥ 1` is a value of the count coordinate at some real count `x ≥ 1`. -/
theorem exists_z_eq {a w : ℝ} (ha : 0 < a) (hw : 1 ≤ w) : ∃ x ≥ 1, z a x = w := by
  obtain ⟨k, hk, hkw⟩ := z_large ha w
  have hk' : (1 : ℝ) ≤ k := by exact_mod_cast hk
  have hc : ContinuousOn (z a) (Icc 1 (k : ℝ)) := by
    unfold z
    refine continuousOn_id.div (continuousOn_const.mul (H_continuousOn ha k)) fun x hx ↦ ?_
    exact (mul_pos ha (H_pos ha hx.1)).ne'
  obtain ⟨x, hx, h⟩ := intermediate_value_Icc hk' hc ⟨(z_one ha).le.trans hw, hkw⟩
  exact ⟨x, hx.1, h⟩

/-! ### Curvature at stationary points -/

variable {n N : ℕ}

private theorem category {a : ℝ} (ha : 0 < a) {F : ℝ → ℝ} (hF : ConcaveOn ℝ (Ici 1) F)
    (hz : ∀ x ≥ 1, F (z a x) = height a x) (k : Fin n → ℕ) (hS : 0 < ∑ i, harm (k i) a) :
    0 < ∑ i, harm2 (k i) a ∧ 1 ≤ (∑ i, (k i : ℝ)) / (a * ∑ i, harm (k i) a) ∧
      (∑ i, harm (k i) a) / (a * ∑ i, harm2 (k i) a) ≤
        F ((∑ i, (k i : ℝ)) / (a * ∑ i, harm (k i) a)) := by
  set S := ∑ i, harm (k i) a with hSdef
  set T := Finset.univ.filter fun i ↦ 0 < k i with hT
  have hT0 {f : ℕ → ℝ} (hf : f 0 = 0) : ∑ i ∈ T, f (k i) = ∑ i, f (k i) := by
    refine Finset.sum_subset (Finset.subset_univ _) fun i _ hi ↦ ?_
    have : k i = 0 := by simpa [hT] using hi
    rw [this, hf]
  have hTk {i} (hi : i ∈ T) : 0 < k i := by simpa [hT] using hi
  have e1 : ∑ i ∈ T, harm (k i) a = S := hT0 (f := fun k ↦ harm k a) (by simp [harm])
  have e2 : ∑ i ∈ T, harm2 (k i) a = ∑ i, harm2 (k i) a :=
    hT0 (f := fun k ↦ harm2 k a) (by simp [harm2])
  have e3 : ∑ i ∈ T, (k i : ℝ) = ∑ i, (k i : ℝ) := hT0 (f := fun k ↦ (k : ℝ)) (by simp)
  have hne : T.Nonempty := by
    by_contra h
    rw [Finset.not_nonempty_iff_eq_empty] at h
    rw [h] at e1; simp at e1; linarith
  have hU : 0 < ∑ i, harm2 (k i) a := by
    rw [← e2]; exact Finset.sum_pos (fun i hi ↦ harm2_pos (hTk hi) ha) hne
  have hz1 (i) (hi : i ∈ T) : z a (k i) ∈ Ici (1 : ℝ) := by
    rw [mem_Ici, z, H_nat ha, one_le_div (mul_pos ha (harm_pos (hTk hi) ha))]
    exact mul_harm_le _ ha
  refine ⟨hU, ?_, ?_⟩
  · rw [one_le_div (mul_pos ha hS), hSdef, Finset.mul_sum]
    exact Finset.sum_le_sum fun i _ ↦ mul_harm_le _ ha
  have hJ := hF.le_map_sum (t := T) (w := fun i ↦ harm (k i) a / S) (p := fun i ↦ z a (k i))
    (fun i _ ↦ div_nonneg (harm_nonneg _ ha) hS.le)
    (by rw [← Finset.sum_div, e1, div_self hS.ne']) hz1
  have e4 : ∑ i ∈ T, (harm (k i) a / S) • z a (k i) = (∑ i, (k i : ℝ)) / (a * S) := by
    rw [← e3, Finset.sum_div]
    refine Finset.sum_congr rfl fun i hi ↦ ?_
    have := harm_pos (hTk hi) ha
    rw [z, H_nat ha, smul_eq_mul]; field_simp
  have e5 : ∑ i ∈ T, (harm (k i) a / S) • F (z a (k i)) =
      (∑ i ∈ T, harm (k i) a ^ 2 / harm2 (k i) a) / (a * S) := by
    rw [Finset.sum_div]
    refine Finset.sum_congr rfl fun i hi ↦ ?_
    have := harm2_pos (hTk hi) ha
    have h1 : (1 : ℝ) ≤ k i := by exact_mod_cast hTk hi
    rw [hz _ h1, height, H_nat ha, J_nat ha, smul_eq_mul]; field_simp
  rw [e4, e5] at hJ
  refine le_trans ?_ hJ
  have hC := Finset.sq_sum_div_le_sum_sq_div T (fun i ↦ harm (k i) a)
    (g := fun i ↦ harm2 (k i) a) fun i hi ↦ harm2_pos (hTk hi) ha
  rw [e1, e2] at hC
  calc S / (a * ∑ i, harm2 (k i) a) = (S ^ 2 / ∑ i, harm2 (k i) a) / (a * S) := by field_simp
    _ ≤ _ := div_le_div_of_nonneg_right hC (by positivity)

/-- The local step: from the two halves of the interpolation lemma, every stationary point of a
nonempty sample at size `N ≥ 2` has a negative definite Hessian. -/
theorem stationaryCurvature_of_halves (hc : ConcaveHalf) (hm : MonotoneHalf) (hN : 2 ≤ N)
    (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ N) : StationaryCurvature N x := by
  intro a b ha hb hA hB
  have ht : 0 < a + b := add_pos ha hb
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hC := harm_pos (k := N) (by omega) ht
  have hD := harm2_pos (k := N) (by omega) ht
  set t := a + b with htdef
  set C := harm N t with hCdef
  set D := harm2 N t with hDdef
  have hnC : 0 < n * C := mul_pos hn' hC
  obtain ⟨Fa, hFa, hza⟩ := hc a ha
  obtain ⟨Fb, hFb, hzb⟩ := hc b hb
  obtain ⟨Ft, hFt, hzt⟩ := hc t ht
  obtain ⟨hU, h1, h2⟩ := category ha hFa.concaveOn hza x (hA ▸ hnC)
  obtain ⟨hV, h3, h4⟩ := category hb hFb.concaveOn hzb (fun i ↦ N - x i) (hB ▸ hnC)
  rw [hA] at h1 h2
  rw [hB] at h3 h4
  set U := ∑ i, harm2 (x i) a
  set V := ∑ i, harm2 (N - x i) b
  set z1 := (∑ i, (x i : ℝ)) / (a * (n * C)) with hz1
  set z2 := (∑ i, ((N - x i : ℕ) : ℝ)) / (b * (n * C)) with hz2
  have hsum : a * z1 + b * z2 = N / C := by
    have : ∑ i, (x i : ℝ) + ∑ i, ((N - x i : ℕ) : ℝ) = n * N := by
      rw [← Finset.sum_add_distrib]
      calc _ = ∑ _i : Fin n, (N : ℝ) := Finset.sum_congr rfl fun i _ ↦ by
            rw [Nat.cast_sub (hx i)]; ring
        _ = _ := by simp
    rw [hz1, hz2]
    field_simp
    linarith
  -- comparison of the shapes at a fixed coordinate
  have cmp {c : ℝ} (hc0 : 0 < c) (hct : c < t) {F : ℝ → ℝ}
      (hz : ∀ x ≥ 1, F (z c x) = height c x) {w : ℝ} (hw : 1 ≤ w) :
      F w ≤ Ft w ∧ (1 < w → F w < Ft w) := by
    have hlt : 1 < w → F w < Ft w := fun h ↦ by
      obtain ⟨u, hu, eu⟩ := exists_z_eq hc0 hw
      obtain ⟨v, hv, ev⟩ := exists_z_eq ht hw
      have := hm c t u v hc0 hct hu hv (eu.trans ev.symm) (eu ▸ h)
      rwa [← hz u hu, ← hzt v hv, eu, ev] at this
    refine ⟨?_, hlt⟩
    rcases hw.eq_or_lt with h | h
    · have e1 := hz 1 le_rfl
      have e2 := hzt 1 le_rfl
      rw [z_one hc0, height_one hc0] at e1
      rw [z_one ht, height_one ht] at e2
      rw [← h, e1, e2]
    · exact (hlt h).le
  have c1 := cmp ha (by linarith) hza h1
  have c2 := cmp hb (by linarith) hzb h3
  have hbig : t < a * z1 + b * z2 := by
    rw [hsum, lt_div_iff₀ hC]
    exact mul_harm_lt hN ht
  have hstrict : a * Fa z1 + b * Fb z2 < a * Ft z1 + b * Ft z2 := by
    rcases h1.eq_or_lt with h | h
    · have : 1 < z2 := by
        by_contra h'
        have : z2 = 1 := le_antisymm (not_lt.mp h') h3
        rw [← h, this] at hbig; linarith
      have := mul_lt_mul_of_pos_left (c2.2 this) hb
      have := mul_le_mul_of_nonneg_left c1.1 ha.le
      linarith
    · have := mul_lt_mul_of_pos_left (c1.2 h) ha
      have := mul_le_mul_of_nonneg_left c2.1 hb.le
      linarith
  have hjen : a * Ft z1 + b * Ft z2 ≤ C / D := by
    have := hFt.concaveOn.2 (mem_Ici.mpr h1) (mem_Ici.mpr h3) (div_nonneg ha.le ht.le)
      (div_nonneg hb.le ht.le) (by rw [← add_div, div_self ht.ne'])
    simp only [smul_eq_mul] at this
    have e : a / t * z1 + b / t * z2 = z t N := by
      rw [z, H_nat ht, ← hCdef]
      calc _ = (a * z1 + b * z2) / t := by ring
        _ = _ := by rw [hsum]; field_simp
    have hN1 : (1 : ℝ) ≤ N := by exact_mod_cast (by omega : 1 ≤ N)
    rw [e, hzt _ hN1, height, H_nat ht, J_nat ht, ← hCdef, ← hDdef] at this
    calc _ = t * (a / t * Ft z1 + b / t * Ft z2) := by field_simp
      _ ≤ t * (C / (t * D)) := mul_le_mul_of_nonneg_left this ht.le
      _ = _ := by field_simp
  have hfin : n * C / U + n * C / V < C / D := by
    refine lt_of_le_of_lt ?_ (hstrict.trans_le hjen)
    have i1 := mul_le_mul_of_nonneg_left h2 ha.le
    have i2 := mul_le_mul_of_nonneg_left h4 hb.le
    have j1 : a * (n * C / (a * U)) = n * C / U := by field_simp
    have j2 : b * (n * C / (b * V)) = n * C / V := by field_simp
    linarith
  rw [div_add_div _ _ hU.ne' hV.ne', div_lt_div_iff₀ (mul_pos hU hV) hD] at hfin
  have : C * (n * D * (U + V)) < C * (U * V) := by linarith
  exact lt_of_mul_lt_mul_left this hC.le

/-! ### Dependence on the shape

With `L w = (1 - e^{-w})/w`, write `phi = -w (log L)'` and `chi = w phi'`. The logarithmic
derivative `rho = w chi'/chi` is strictly decreasing. -/

private noncomputable def phi (w : ℝ) : ℝ := 1 - w / (exp w - 1)

private noncomputable def chi (w : ℝ) : ℝ := w * (w * exp w - exp w + 1) / (exp w - 1) ^ 2

private noncomputable def rho (w : ℝ) : ℝ :=
  1 + w * (exp w - 1) / (w * exp w - exp w + 1) - w * (exp w + 1) / (exp w - 1)

private noncomputable def lam (w : ℝ) : ℝ := log ((1 - exp (-w)) / w)

private theorem E_pos {w : ℝ} (hw : 0 < w) : 0 < exp w - 1 := by
  linarith [add_one_lt_exp hw.ne']

private theorem N_pos {w : ℝ} (hw : 0 < w) : 0 < w * exp w - exp w + 1 := by
  have h := add_one_lt_exp (neg_ne_zero.mpr hw.ne')
  have h1 := mul_lt_mul_of_pos_right h (exp_pos w)
  rw [← exp_add, neg_add_cancel, exp_zero] at h1
  linarith

private theorem chi_pos {w : ℝ} (hw : 0 < w) : 0 < chi w :=
  div_pos (mul_pos hw (N_pos hw)) (pow_pos (E_pos hw) 2)

private theorem phi_pos {w : ℝ} (hw : 0 < w) : 0 < phi w := by
  unfold phi
  rw [sub_pos, div_lt_one (E_pos hw)]
  linarith [add_one_lt_exp hw.ne']

private theorem phi_deriv {w : ℝ} (hw : 0 < w) : HasDerivAt phi (chi w / w) w := by
  have hE := E_pos hw
  have h := ((hasDerivAt_id' w).div ((hasDerivAt_exp w).sub_const 1) hE.ne').const_sub 1
  refine h.congr_deriv ?_
  unfold chi
  field_simp
  ring

private theorem chi_deriv {w : ℝ} (hw : 0 < w) : HasDerivAt chi (rho w * chi w / w) w := by
  have hE := E_pos hw
  have hN := N_pos hw
  have h0 := (((hasDerivAt_id' w).mul (hasDerivAt_exp w)).sub (hasDerivAt_exp w)).add_const 1
  have h := ((hasDerivAt_id' w).mul h0).div (((hasDerivAt_exp w).sub_const 1).pow 2)
    (pow_pos hE 2).ne'
  have e : rho w * chi w / w = ((w * exp w - exp w + 1) + w * (exp w - 1) -
      w * (exp w + 1) * (w * exp w - exp w + 1) / (exp w - 1)) / (exp w - 1) ^ 2 := by
    unfold chi rho
    generalize w * exp w - exp w + 1 = d at hN ⊢
    field_simp
  refine h.congr_deriv ?_
  rw [e]
  simp only [Pi.mul_apply, Pi.sub_apply, Pi.pow_apply]
  field_simp
  ring

private theorem lam_deriv {w : ℝ} (hw : 0 < w) : HasDerivAt lam (-phi w / w) w := by
  have hE := E_pos hw
  have h1 := one_sub_exp_pos hw
  have h := (((((hasDerivAt_id' w).neg.exp).const_sub 1).div (hasDerivAt_id' w) hw.ne').log
    (div_pos h1 hw).ne')
  refine h.congr_deriv ?_
  unfold phi
  simp only [Pi.neg_apply, Pi.div_apply]
  rw [exp_neg] at h1 ⊢
  have := exp_pos w
  have h2 : 1 - (exp w)⁻¹ = (exp w - 1) / exp w := by field_simp
  rw [h2]
  field_simp
  ring

private theorem rho_strictAnti : StrictAntiOn rho (Ioi 0) := by
  have hd {w : ℝ} (hw : 0 < w) : HasDerivAt rho
      ((w ^ 2 * exp w - (exp w - 1) ^ 2) / (w * exp w - exp w + 1) ^ 2 -
        (exp w ^ 2 - 1 - 2 * w * exp w) / (exp w - 1) ^ 2) w := by
    have hE := E_pos hw
    have hN := N_pos hw
    have h0 := (((hasDerivAt_id' w).mul (hasDerivAt_exp w)).sub (hasDerivAt_exp w)).add_const 1
    have h1 := ((hasDerivAt_id' w).mul ((hasDerivAt_exp w).sub_const 1)).div h0 hN.ne'
    have h2 := ((hasDerivAt_id' w).mul ((hasDerivAt_exp w).add_const 1)).div
      ((hasDerivAt_exp w).sub_const 1) hE.ne'
    refine ((h1.const_add 1).sub h2).congr_deriv ?_
    simp only [Pi.mul_apply, Pi.sub_apply]
    congr 1
    · congr 1; ring
    · congr 1; ring
  apply strictAntiOn_of_deriv_neg (convex_Ioi 0)
  · exact fun w hw ↦ (hd hw).continuousAt.continuousWithinAt
  · intro w hw
    rw [interior_Ioi] at hw
    have hw : 0 < w := hw
    rw [(hd hw).deriv]
    have hE := E_pos hw
    have hN := N_pos hw
    have a1 : w ^ 2 * exp w ≤ (exp w - 1) ^ 2 := by
      have h := self_lt_sinh_iff.mpr (half_pos hw)
      rw [sinh_eq] at h
      have hh := exp_pos (w / 2)
      have e1 : exp w = exp (w / 2) ^ 2 := by rw [← exp_nat_mul]; congr 1; push_cast; ring
      have e2 : exp (-(w / 2)) * exp (w / 2) = 1 := by rw [← exp_add]; simp
      have h3 : w * exp (w / 2) ≤ exp w - 1 := by rw [e1]; nlinarith
      calc _ = (w * exp (w / 2)) ^ 2 := by rw [e1]; ring
        _ ≤ _ := pow_le_pow_left₀ (by positivity) h3 2
    have a2 : 0 < exp w ^ 2 - 1 - 2 * w * exp w := by
      have h := self_lt_sinh_iff.mpr hw
      rw [sinh_eq] at h
      have e2 : exp (-w) * exp w = 1 := by rw [← exp_add]; simp
      nlinarith [exp_pos w]
    have b1 := div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr a1) (pow_pos hN 2).le
    have b2 := div_pos a2 (pow_pos hE 2)
    linarith

private theorem lam_strictAnti : StrictAntiOn lam (Ioi 0) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioi 0)
  · exact fun w hw ↦ (lam_deriv hw).continuousAt.continuousWithinAt
  · intro w hw
    rw [interior_Ioi] at hw
    rw [(lam_deriv hw).deriv]
    exact div_neg_of_neg_of_pos (neg_neg_of_pos (phi_pos hw)) hw

private theorem lam_tendsto {k : ℝ} (hk : 0 < k) :
    Tendsto (fun s ↦ lam (k * s)) (𝓝[>] 0) (𝓝 0) := by
  have h1 : Tendsto (fun w : ℝ ↦ (1 - exp (-w)) / w) (𝓝[>] 0) (𝓝 1) := by
    have hd : HasDerivAt (fun w : ℝ ↦ 1 - exp (-w)) 1 0 := by
      simpa using ((hasDerivAt_id' (0 : ℝ)).neg.exp).const_sub 1
    have := (hasDerivAt_iff_tendsto_slope_zero.mp hd).mono_left
      (nhdsWithin_mono 0 (fun _ h ↦ ne_of_gt h : Ioi (0 : ℝ) ⊆ {0}ᶜ))
    refine this.congr fun w ↦ ?_
    simp [div_eq_inv_mul]
  have h2 : Tendsto lam (𝓝[>] 0) (𝓝 0) := by
    have := h1.log one_ne_zero
    rw [log_one] at this
    exact this
  refine h2.comp (tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩)
  · have : Tendsto (fun s ↦ k * s) (𝓝 0) (𝓝 (k * 0)) := (continuous_const_mul k).tendsto 0
    rw [mul_zero] at this
    exact this.mono_left nhdsWithin_le_nhds
  · filter_upwards [self_mem_nhdsWithin] with s hs
    exact mul_pos hk hs

private noncomputable def tee (e p q r s : ℝ) : ℝ :=
  phi (p * s) + phi (q * s) - phi (e * s) - phi (r * s)

private noncomputable def gee (e p q r s : ℝ) : ℝ :=
  lam (r * s) + lam (e * s) - lam (p * s) - lam (q * s)

private theorem scale_deriv {f f' : ℝ → ℝ} (h : ∀ w > 0, HasDerivAt f (f' w / w) w) {k s : ℝ}
    (hk : 0 < k) (hs : 0 < s) : HasDerivAt (fun s ↦ f (k * s)) (f' (k * s) / s) s := by
  have := (h (k * s) (mul_pos hk hs)).comp s ((hasDerivAt_id' s).const_mul k)
  refine this.congr_deriv ?_
  field_simp

private theorem tee_deriv {e p q r s : ℝ} (he : 0 < e) (hp : 0 < p) (hq : 0 < q) (hr : 0 < r)
    (hs : 0 < s) : HasDerivAt (tee e p q r)
      ((chi (p * s) + chi (q * s) - chi (e * s) - chi (r * s)) / s) s := by
  have H {k : ℝ} (hk : 0 < k) := scale_deriv (f := phi) (f' := chi) (fun _ ↦ phi_deriv) hk hs
  refine ((((H hp).add (H hq)).sub (H he)).sub (H hr)).congr_deriv ?_
  ring

private theorem gee_deriv {e p q r s : ℝ} (he : 0 < e) (hp : 0 < p) (hq : 0 < q) (hr : 0 < r)
    (hs : 0 < s) : HasDerivAt (gee e p q r) (tee e p q r s / s) s := by
  have H {k : ℝ} (hk : 0 < k) :=
    scale_deriv (f := lam) (f' := fun w ↦ -phi w) (fun _ ↦ lam_deriv) hk hs
  refine ((((H hr).add (H he)).sub (H hp)).sub (H hq)).congr_deriv ?_
  unfold tee
  ring

private theorem chi_sub {u v : ℝ} (hu : 0 < u) (huv : u < v) :
    ∃ c ∈ Ioo u v, chi v - chi u = rho c * (phi v - phi u) := by
  obtain ⟨c, hc, h⟩ := exists_ratio_hasDerivAt_eq_ratio_slope chi (fun w ↦ rho w * chi w / w) huv
    (fun w hw ↦ (chi_deriv (hu.trans_le hw.1)).continuousAt.continuousWithinAt)
    (fun w hw ↦ chi_deriv (hu.trans hw.1)) phi (fun w ↦ chi w / w)
    (fun w hw ↦ (phi_deriv (hu.trans_le hw.1)).continuousAt.continuousWithinAt)
    (fun w hw ↦ phi_deriv (hu.trans hw.1))
  refine ⟨c, hc, ?_⟩
  have hc0 : 0 < c := hu.trans hc.1
  have hp : 0 < chi c / c := div_pos (chi_pos hc0) hc0
  apply mul_right_cancel₀ hp.ne'
  rw [← h]; ring

private theorem phi_strictMono : StrictMonoOn phi (Ioi 0) := by
  apply strictMonoOn_of_deriv_pos (convex_Ioi 0)
  · exact fun w hw ↦ (phi_deriv hw).continuousAt.continuousWithinAt
  · intro w hw
    rw [interior_Ioi] at hw
    rw [(phi_deriv hw).deriv]
    exact div_pos (chi_pos hw) hw

/-- Every zero of `tee` is a strict upward crossing. -/
private theorem tee_cross {e p q r s : ℝ} (he : 0 < e) (hep : e < p) (hpq : p ≤ q) (hqr : q < r)
    (hs : 0 < s) (h0 : tee e p q r s = 0) :
    0 < (chi (p * s) + chi (q * s) - chi (e * s) - chi (r * s)) / s := by
  have h1 : e * s < p * s := mul_lt_mul_of_pos_right hep hs
  have h2 : p * s ≤ q * s := mul_le_mul_of_nonneg_right hpq hs.le
  have h3 : q * s < r * s := mul_lt_mul_of_pos_right hqr hs
  have hes : 0 < e * s := mul_pos he hs
  obtain ⟨c, hc, ec⟩ := chi_sub hes h1
  obtain ⟨d, hd, ed⟩ := chi_sub (by linarith : 0 < q * s) h3
  have hr : rho d < rho c := rho_strictAnti (mem_Ioi.mpr (hes.trans hc.1))
    (mem_Ioi.mpr (by linarith [hd.1])) (by linarith [hc.2, hd.1])
  have hA : 0 < phi (p * s) - phi (e * s) :=
    sub_pos.mpr (phi_strictMono hes (hes.trans h1) h1)
  have hB : phi (r * s) - phi (q * s) = phi (p * s) - phi (e * s) := by
    unfold tee at h0; linarith
  rw [hB] at ed
  apply div_pos _ hs
  have : chi (p * s) + chi (q * s) - chi (e * s) - chi (r * s) =
      (rho c - rho d) * (phi (p * s) - phi (e * s)) := by linear_combination ec - ed
  rw [this]
  exact mul_pos (sub_pos.mpr hr) hA

private theorem tee_up {e p q r c s : ℝ} (he : 0 < e) (hep : e < p) (hpq : p ≤ q) (hqr : q < r)
    (hc : 0 < c) (h0 : 0 ≤ tee e p q r c) (hs : c < s) : 0 < tee e p q r s := by
  have hd {t : ℝ} (ht : 0 < t) := tee_deriv (e := e) (p := p) (q := q) (r := r) he
    (he.trans hep) (by linarith) (by linarith) ht
  have hx {t : ℝ} (ht : 0 < t) := tee_cross (s := t) he hep hpq hqr ht
  have hnn : ∀ t ∈ Icc c (s + 1), 0 ≤ tee e p q r t := by
    apply image_le_of_deriv_right_lt_deriv_boundary' (f := fun _ ↦ 0) (f' := fun _ ↦ 0)
      continuousOn_const (fun t _ ↦ hasDerivWithinAt_const _ _ _) h0
      (fun t ht ↦ (hd (hc.trans_le ht.1)).continuousAt.continuousWithinAt)
      (fun t ht ↦ (hd (hc.trans_le ht.1)).hasDerivWithinAt)
      (fun t ht h ↦ hx (hc.trans_le ht.1) h.symm)
  refine lt_of_le_of_ne (hnn s ⟨hs.le, by linarith⟩) fun h ↦ ?_
  have hs0 := hc.trans hs
  have hmin : IsLocalMin (tee e p q r) s := by
    filter_upwards [Ioo_mem_nhds hs (lt_add_one s)] with t ht
    rw [← h]; exact hnn t ⟨ht.1.le, ht.2.le⟩
  exact (hx hs0 h.symm).ne' (hmin.hasDerivAt_eq_zero (hd hs0))

private theorem gee_up {e p q r c s : ℝ} (he : 0 < e) (hep : e < p) (hpq : p ≤ q)
    (hqr : q < r) (hc : 0 < c) (h0 : 0 ≤ gee e p q r c) (hs : c < s) :
    0 < gee e p q r s := by
  have hp : 0 < p := he.trans hep
  have hq : 0 < q := by linarith
  have hr : 0 < r := by linarith
  have hd {t : ℝ} (ht : 0 < t) := gee_deriv (e := e) (p := p) (q := q) (r := r) he hp hq hr ht
  have hlim : Tendsto (gee e p q r) (𝓝[>] 0) (𝓝 0) := by
    have := (((lam_tendsto hr).add (lam_tendsto he)).sub (lam_tendsto hp)).sub (lam_tendsto hq)
    simp only [add_zero, sub_zero] at this
    exact this
  obtain ⟨b, hb, h⟩ := exists_ratio_hasDerivAt_eq_ratio_slope' (gee e p q r)
    (fun t ↦ tee e p q r t / t) hc (fun t : ℝ ↦ t) (fun _ ↦ 1)
    (fun t ht ↦ hd ht.1) (fun t _ ↦ hasDerivAt_id' t) hlim
    (tendsto_id.mono_left nhdsWithin_le_nhds)
    ((hd hc).continuousAt.tendsto.mono_left nhdsWithin_le_nhds)
    (tendsto_id.mono_left nhdsWithin_le_nhds)
  have hTb : 0 ≤ tee e p q r b := by
    by_contra hneg
    have := mul_neg_of_pos_of_neg hc (div_neg_of_neg_of_pos (not_le.mp hneg) hb.1)
    simp only [sub_zero, mul_one] at h
    linarith
  have hmono : StrictMonoOn (gee e p q r) (Icc c s) := by
    apply strictMonoOn_of_deriv_pos (convex_Icc c s)
    · exact fun t ht ↦ (hd (hc.trans_le ht.1)).continuousAt.continuousWithinAt
    · intro t ht
      rw [interior_Icc] at ht
      have ht0 := hc.trans ht.1
      rw [(hd ht0).deriv]
      exact div_pos (tee_up he hep hpq hqr hb.1 hTb (hb.2.trans ht.1)) ht0
  exact h0.trans_lt (hmono (left_mem_Icc.mpr hs.le) (right_mem_Icc.mpr hs.le) hs)

/-- Single crossing in any order of the inner scales. -/
private theorem gee_single {e p q r c s : ℝ} (he : 0 < e) (hep : e < p) (heq : e < q)
    (hpr : p < r) (hc : 0 < c) (h0 : 0 ≤ gee e p q r c) (hs : c < s) :
    0 < gee e p q r s := by
  have hs0 := hc.trans hs
  rcases lt_or_ge q r with h | h
  · rcases le_total p q with h' | h'
    · exact gee_up he hep h' h hc h0 hs
    · have hsw (t : ℝ) : gee e p q r t = gee e q p r t := by unfold gee; ring
      rw [hsw] at h0 ⊢
      exact gee_up he heq h' hpr hc h0 hs
  · have h1 : lam (p * s) < lam (e * s) := lam_strictAnti (mem_Ioi.mpr (mul_pos he hs0))
      (mem_Ioi.mpr (mul_pos (he.trans hep) hs0)) (mul_lt_mul_of_pos_right hep hs0)
    have h2 : lam (q * s) ≤ lam (r * s) := lam_strictAnti.antitoneOn
      (mem_Ioi.mpr (mul_pos (by linarith) hs0)) (mem_Ioi.mpr (mul_pos (he.trans heq) hs0))
      (mul_le_mul_of_nonneg_right h hs0.le)
    unfold gee; linarith

private theorem integral_pos_tail {f : ℝ → ℝ} (hf : IntegrableOn f (Ioi 0)) {c : ℝ} (hc : 0 ≤ c)
    (h0 : ∀ s > 0, 0 ≤ f s) (h1 : ∀ s > c, 0 < f s) : 0 < ∫ s in Ioi (0 : ℝ), f s := by
  rw [setIntegral_pos_iff_support_of_nonneg_ae _ hf]
  · refine lt_of_lt_of_le ?_ (measure_mono (s := Ioi c) fun s hs ↦
      ⟨(h1 s hs).ne', mem_Ioi.mpr (hc.trans_lt hs)⟩)
    simp
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with s hs using h0 s hs

/-- Equal masses and a single upward crossing order the first moments. -/
private theorem moment_lt {k l : ℝ → ℝ} (hk : IntegrableOn k (Ioi 0))
    (hl : IntegrableOn l (Ioi 0)) (hk1 : IntegrableOn (fun s ↦ s * k s) (Ioi 0))
    (hl1 : IntegrableOn (fun s ↦ s * l s) (Ioi 0))
    (he : ∫ s in Ioi (0 : ℝ), k s = ∫ s in Ioi (0 : ℝ), l s)
    (hup : ∀ c > 0, l c ≤ k c → ∀ s > c, l s < k s) :
    ∫ s in Ioi (0 : ℝ), s * l s < ∫ s in Ioi (0 : ℝ), s * k s := by
  set S := {s : ℝ | 0 < s ∧ l s ≤ k s} with hS
  have hne : S.Nonempty := by
    by_contra h
    have h' : ∀ s > 0, 0 < l s - k s := fun s hs ↦ by
      by_contra h2
      exact h ⟨s, hs, by linarith⟩
    have := integral_pos_tail (hl.sub hk) le_rfl (fun s hs ↦ (h' s hs).le) h'
    simp only [Pi.sub_apply] at this
    rw [integral_sub hl hk] at this
    linarith
  have hbd : BddBelow S := ⟨0, fun s hs ↦ hs.1.le⟩
  set c := sInf S
  have hc : 0 ≤ c := le_csInf hne fun s hs ↦ hs.1.le
  have hgt {s : ℝ} (hs : c < s) : l s < k s := by
    obtain ⟨t, ht, hts⟩ := exists_lt_of_csInf_lt hne hs
    exact hup t ht.1 ht.2 s hts
  have hlt {s : ℝ} (hs0 : 0 < s) (hs : s < c) : k s < l s := by
    by_contra h
    exact (csInf_le hbd (show s ∈ S from ⟨hs0, not_lt.mp h⟩)).not_gt hs
  have hint : IntegrableOn (fun s ↦ (s * k s - s * l s) - c * (k s - l s)) (Ioi 0) :=
    (hk1.sub hl1).sub ((hk.sub hl).const_mul c)
  have hpos : ∀ s > c, 0 < (s * k s - s * l s) - c * (k s - l s) := fun s hs ↦ by
    have := mul_pos (sub_pos.mpr hs) (sub_pos.mpr (hgt hs))
    linarith
  have := integral_pos_tail hint hc (fun s hs ↦ by
    rcases lt_trichotomy s c with h | h | h
    · have := mul_pos (sub_pos.mpr h) (sub_pos.mpr (hlt hs h))
      linarith
    · rw [h]; linarith
    · exact (hpos s h).le) hpos
  have e1 := integral_sub (hk1.sub hl1) ((hk.sub hl).const_mul c)
  simp only [Pi.sub_apply] at e1
  rw [e1, integral_sub hk1 hl1, integral_const_mul, integral_sub hk hl, he] at this
  linarith

/-- The scaled integrand `e^{-s} L(xs/a)/L(s/a)`. -/
private noncomputable def ker (a x s : ℝ) : ℝ :=
  exp (-s) * ((1 - exp (-x * (a⁻¹ * s))) / (1 - exp (-(a⁻¹ * s)))) / x

private theorem ker_facts {a x : ℝ} (ha : 0 < a) (hx : 1 ≤ x) :
    IntegrableOn (ker a x) (Ioi 0) ∧ IntegrableOn (fun s ↦ s * ker a x s) (Ioi 0) ∧
      ∫ s in Ioi (0 : ℝ), ker a x s = a * H a x / x ∧
      ∫ s in Ioi (0 : ℝ), s * ker a x s = a ^ 2 * J a x / x := by
  have hx0 : 0 < x := by linarith
  have hi : 0 < a⁻¹ := inv_pos.mpr ha
  set f := fun t ↦ exp (-a * t) * ((1 - exp (-x * t)) / (1 - exp (-t))) with hf
  set g := fun t ↦ t * exp (-a * t) * ((1 - exp (-x * t)) / (1 - exp (-t))) with hg
  have e0 (s : ℝ) : -a * (a⁻¹ * s) = -s := by field_simp
  have e1 : ker a x = fun s ↦ f (a⁻¹ * s) / x := by
    ext s; simp only [ker, hf, e0]
  have e2 : (fun s ↦ s * ker a x s) = fun s ↦ a * g (a⁻¹ * s) / x := by
    ext s; simp only [ker, hg, e0]; field_simp
  have i1 : IntegrableOn (fun s ↦ f (a⁻¹ * s)) (Ioi 0) := by
    rw [integrableOn_Ioi_comp_mul_left_iff _ _ hi, mul_zero]; exact H_int ha hx0.le
  have i2 : IntegrableOn (fun s ↦ g (a⁻¹ * s)) (Ioi 0) := by
    rw [integrableOn_Ioi_comp_mul_left_iff _ _ hi, mul_zero]; exact J_int ha hx0.le
  refine ⟨e1 ▸ i1.div_const x, e2 ▸ (i2.const_mul a).div_const x, ?_, ?_⟩
  · rw [e1, integral_div, integral_comp_mul_left_Ioi f 0 hi, mul_zero, inv_inv, smul_eq_mul]
    rfl
  · rw [e2, integral_div, integral_const_mul, integral_comp_mul_left_Ioi g 0 hi, mul_zero,
      inv_inv, smul_eq_mul]
    change a * (a * J a x) / x = _
    ring

private theorem ker_pos {a x s : ℝ} (ha : 0 < a) (hx : 1 ≤ x) (hs : 0 < s) : 0 < ker a x s := by
  have h : 0 < a⁻¹ * s := mul_pos (inv_pos.mpr ha) hs
  have h1 := one_sub_exp_pos h
  have h2 := one_sub_exp_pos (mul_pos (by linarith : 0 < x) h)
  rw [← neg_mul] at h2
  unfold ker
  have hx0 : 0 < x := by linarith
  positivity

private theorem log_ker {a x s : ℝ} (ha : 0 < a) (hx : 1 ≤ x) (hs : 0 < s) :
    log (ker a x s) = -s + (lam (x * a⁻¹ * s) - lam (a⁻¹ * s)) := by
  have hx0 : 0 < x := by linarith
  have h : 0 < a⁻¹ * s := mul_pos (inv_pos.mpr ha) hs
  have h' : 0 < x * a⁻¹ * s := by rw [mul_assoc]; exact mul_pos hx0 h
  have h1 := one_sub_exp_pos h
  have h2 := one_sub_exp_pos h'
  unfold lam
  rw [← log_div (div_pos h2 h').ne' (div_pos h1 h).ne', ← log_exp (-s),
    ← log_mul (exp_pos _).ne' (by positivity)]
  congr 1
  unfold ker
  rw [show -x * (a⁻¹ * s) = -(x * a⁻¹ * s) by ring]
  field_simp

/-- The monotone half of the interpolation lemma: at a fixed count coordinate above one, the
height increases strictly with the shape. -/
theorem monotoneHalf : MonotoneHalf := by
  intro a c x y ha hac hx hy hz h1
  have hc : 0 < c := ha.trans hac
  have hx1 : 1 < x := lt_of_le_of_ne hx fun h ↦ by
    rw [← h, z_one ha] at h1; exact lt_irrefl _ h1
  have hy1 : 1 < y := lt_of_le_of_ne hy fun h ↦ by
    rw [hz, ← h, z_one hc] at h1; exact lt_irrefl _ h1
  obtain ⟨i1, i2, i3, i4⟩ := ker_facts ha hx
  obtain ⟨j1, j2, j3, j4⟩ := ker_facts hc hy
  have hHa := H_pos ha hx
  have hHc := H_pos hc hy
  have hm : a * H a x / x = c * H c y / y := by
    have := congrArg (·⁻¹) hz
    simpa [z] using this
  have hci : 0 < c⁻¹ := inv_pos.mpr hc
  have hca : c⁻¹ < a⁻¹ := inv_strictAnti₀ ha hac
  have hsign {s : ℝ} (hs : 0 < s) : log (ker a x s) - log (ker c y s) =
      gee c⁻¹ a⁻¹ (y * c⁻¹) (x * a⁻¹) s := by
    rw [log_ker ha hx hs, log_ker hc hy hs]; unfold gee; ring
  have hlt := moment_lt i1 j1 i2 j2 (by rw [i3, j3, hm]) fun b hb hbb s hs ↦ by
    have h0 : 0 ≤ gee c⁻¹ a⁻¹ (y * c⁻¹) (x * a⁻¹) b := by
      rw [← hsign hb, sub_nonneg]; exact log_le_log (ker_pos hc hy hb) hbb
    have := gee_single hci hca (by nlinarith) (by nlinarith [inv_pos.mpr ha]) hb h0 hs
    rw [← hsign (hb.trans hs), sub_pos] at this
    exact (log_lt_log_iff (ker_pos hc hy (hb.trans hs)) (ker_pos ha hx (hb.trans hs))).mp this
  have hJ : 0 < ∫ s in Ioi (0 : ℝ), s * ker c y s :=
    integral_pos_tail j2 le_rfl (fun s hs ↦ (mul_pos hs (ker_pos hc hy hs)).le)
      fun s hs ↦ mul_pos hs (ker_pos hc hy hs)
  have ha' : height a x = (a * H a x / x) / (a ^ 2 * J a x / x) := by
    unfold height; field_simp
  have hc' : height c y = (c * H c y / y) / (c ^ 2 * J c y / y) := by
    unfold height; field_simp
  rw [i4, j4] at hlt
  rw [j4] at hJ
  rw [ha', hc', hm]
  exact div_lt_div_of_pos_left (by positivity) hJ hlt

/-! ### Assembly -/

/-- With the concave half as the only hypothesis, every stationary point of a nonempty sample at
size `N ≥ 2` has a negative definite Hessian. -/
theorem stationaryCurvature (hc : ConcaveHalf) (hN : 2 ≤ N) (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ N) : StationaryCurvature N x :=
  stationaryCurvature_of_halves hc monotoneHalf hN hn x hx

/-- With the concave half as the only hypothesis: at a held size `N ≥ 2`, a finite maximum of the
beta-binomial likelihood is attained exactly when it is unique. -/
theorem attained_iff_existsUnique (hc : ConcaveHalf) (hN : 2 ≤ N) (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ N) :
    let L := fun q : ℝ × ℝ ↦ logLik N x q.1 q.2
    (∃ q ∈ domain, IsMaxOn L domain q) ↔ ∃! q, q ∈ domain ∧ IsMaxOn L domain q :=
  attained_iff_existsUnique_of_curvature hN hn x hx (stationaryCurvature hc hN hn x hx)

/-- The nonempty sample is needed: the curvature inequality is `0 < 0` for an empty one. -/
theorem not_stationaryCurvature_empty (x : Fin 0 → ℕ) : ¬StationaryCurvature N x := by
  intro h
  simpa using h 1 1 one_pos one_pos (by simp) (by simp)

end UnivariateML.AE17BBinomMono
