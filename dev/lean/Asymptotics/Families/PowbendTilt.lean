module

public import Asymptotics.Families.PowbendCutoff
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.Analysis.SpecialFunctions.ExpDeriv

set_option linter.style.header false

/-!
# Differentiating the power-bend series up to zero cutoff

For an observable bounded in absolute value by rank, differentiation
needs one extra power of rank. A common summable bound is available in
a relative neighborhood whenever the exponent exceeds three. The
linear approximation to each atom has a nonnegative error before
multiplication by the observable, by convexity of the exponential.

## Deviations

The derivatives are within the admissible domain. Negative cutoffs
are never assigned a probability distribution.
-/

@[expose] public section

open Set Filter Topology RealInnerProductSpace MeasureTheory ProbabilityTheory
open UnivariateML.Powbend

namespace Asymptotics.Powbend.Joint

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

open Real

def D : Set V := {q | coord q ∈ domain}

def regular (q : V) : Prop := 3 < q 0 ∧ 0 ≤ q 1

theorem valid {q : V} (hq : regular q) : q ∈ D :=
  Boundary.valid (show 1 < q 0 by linarith [hq.1]) hq.2

theorem cutoff_nonneg {q : V} (hq : q ∈ D) : 0 ≤ q 1 :=
  ((mem_domain (p := coord q)).mp hq).1

theorem rank_one (k : ℕ) : 1 ≤ rank k := by
  unfold rank
  exact_mod_cast Nat.succ_pos k

theorem component_bound (k : ℕ) (i : Fin 2) : |statistic k i| ≤ rank k := by
  fin_cases i
  · change |-log (rank k)| ≤ rank k
    rw [abs_neg, abs_of_nonneg (log_nonneg (rank_one k))]
    linarith [log_le_sub_one_of_pos (rank_pos k)]
  · change |-rank k| ≤ rank k
    rw [abs_neg, abs_of_pos (rank_pos k)]

theorem inner_bound (v : V) (k : ℕ) : |⟪statistic k, v⟫| ≤ 2 * rank k * ‖v‖ := by
  have hi (i : Fin 2) : |v i * statistic k i| ≤ ‖v‖ * rank k := by
    rw [abs_mul]
    exact mul_le_mul (PiLp.norm_apply_le v i) (component_bound k i) (abs_nonneg _) (norm_nonneg v)
  simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, Fin.sum_univ_two]
  refine (abs_add_le _ _).trans ?_
  linarith [hi 0, hi 1]

def W (q : V) (k : ℕ) := weight (coord q) k

theorem w_bound {q : V} {c : ℝ} (hs : c ≤ q 0) (hw : 0 ≤ q 1) (k : ℕ) :
    W q k ≤ weight (c, 0) k := by
  unfold W
  rw [weight, weight, exp_le_exp]
  simp only [potential, coord, zero_mul, sub_zero]
  linarith [mul_nonneg hw (rank_pos k).le, mul_le_mul_of_nonneg_right hs (log_nonneg (rank_one k))]

theorem w_exp (q : V) (k : ℕ) : W q k = exp ⟪statistic k, q⟫ := by
  rw [statistic_inner]
  rfl

def raw (a : ℕ → ℝ) (q : V) := ∑' k, W q k * a k

private theorem sum_raw {q : V} (hq : regular q) {a : ℕ → ℝ} (ha : ∀ k, |a k| ≤ rank k) :
    Summable (fun k ↦ W q k * a k) := by
  refine Summable.of_norm_bounded (summable_weight
    (Boundary.valid (show 1 < q 0 - 1 by linarith [hq.1]) le_rfl)) (fun k ↦ ?_)
  rw [Real.norm_eq_abs, abs_mul, abs_of_pos (show 0 < W q k from weight_pos _ _),
    Boundary.lower_power]
  exact mul_le_mul (w_bound (q := q) le_rfl hq.2 k) (ha k) (abs_nonneg _) (weight_pos _ _).le

private theorem sum_linear {q : V} (hq : regular q) {a : ℕ → ℝ}
    (ha : ∀ k, |a k| ≤ rank k) (v : V) :
    Summable (fun k ↦ W q k * a k * ⟪statistic k, v⟫) := by
  refine Summable.of_norm_bounded ((summable_weight
    (Boundary.valid (show 1 < q 0 - 1 - 1 by linarith [hq.1]) le_rfl)).mul_right (2 * ‖v‖))
      (fun k ↦ ?_)
  rw [Real.norm_eq_abs, abs_mul, abs_mul, abs_of_pos (show 0 < W q k from weight_pos _ _),
    Boundary.lower_power, Boundary.lower_power]
  have h := mul_le_mul (w_bound (q := q) le_rfl hq.2 k) (ha k) (abs_nonneg _) (weight_pos _ _).le
  refine (mul_le_mul h (inner_bound v k) (abs_nonneg _)
    (mul_nonneg (weight_pos _ _).le (rank_pos k).le)).trans_eq ?_
  ring

private theorem exp_remainder {u v B : ℝ} (hu : exp u ≤ B) (hv : exp v ≤ B) :
    |exp v - exp u - exp u * (v-u)| ≤ B * |v-u| := by
  have hh : exp u * ((v-u)+1) ≤ exp v := by
    have h := mul_le_mul_of_nonneg_left (add_one_le_exp (v-u)) (exp_pos u).le
    rwa [← exp_add, show u + (v-u) = v by ring] at h
  have hh' : exp v * ((u-v)+1) ≤ exp u := by
    have h := mul_le_mul_of_nonneg_left (add_one_le_exp (u-v)) (exp_pos v).le
    rwa [← exp_add, show v + (u-v) = u by ring] at h
  have hm : |exp v - exp u| ≤ B :=
    abs_le.mpr ⟨by linarith [exp_pos v], by linarith [exp_pos u]⟩
  rw [abs_of_nonneg (show 0 ≤ exp v - exp u - exp u * (v-u) by linarith)]
  calc
    _ ≤ (exp v - exp u) * (v-u) := by linarith
    _ ≤ _ := (le_abs_self _).trans (by
      rw [abs_mul]
      exact mul_le_mul_of_nonneg_right hm (abs_nonneg _))

private def R (p : V) (a : ℕ → ℝ) (q : V) (k : ℕ) :=
  ‖q-p‖⁻¹ * (W q k * a k - W p k * a k - W p k * a k * ⟪statistic k, q-p⟫)

private theorem bounded_R {p q : V} {c : ℝ} (hc : c ≤ p 0) (hc' : c ≤ q 0)
    (hp : 0 ≤ p 1) (hq : 0 ≤ q 1) {a : ℕ → ℝ} (ha : ∀ k, |a k| ≤ rank k) (k : ℕ) :
    ‖R p a q k‖ ≤ weight (c-1-1, 0) k * 2 := by
  have hr : |W q k - W p k - W p k * ⟪statistic k, q-p⟫| ≤
      weight (c, 0) k * |⟪statistic k, q-p⟫| := by
    rw [inner_sub_right, w_exp, w_exp]
    exact exp_remainder (by rw [← w_exp]; exact w_bound (q := p) hc hp k)
      (by rw [← w_exp]; exact w_bound (q := q) hc' hq k)
  have he : R p a q k =
      ‖q-p‖⁻¹ * ((W q k - W p k - W p k * ⟪statistic k, q-p⟫) * a k) := by
    unfold R
    ring
  rw [he, Real.norm_eq_abs, abs_mul, abs_of_nonneg (by positivity : 0 ≤ ‖q-p‖⁻¹),
    abs_mul, Boundary.lower_power, Boundary.lower_power]
  have hl := hr.trans (mul_le_mul_of_nonneg_left (inner_bound _ k) (weight_pos _ _).le)
  by_cases h : q-p = 0
  · simp only [h, norm_zero, inv_zero, zero_mul]
    have hw := weight_pos (c, 0) k
    have hk := rank_pos k
    positivity
  have hw := weight_pos (c, 0) k
  have hk := rank_pos k
  refine (mul_le_mul_of_nonneg_left (mul_le_mul hl (ha k) (abs_nonneg _) (by positivity))
    (by positivity : 0 ≤ ‖q-p‖⁻¹)).trans_eq ?_
  field_simp

private theorem R_limit (p : V) (a : ℕ → ℝ) (k : ℕ) :
    Tendsto (fun q ↦ R p a q k) (𝓝[D] p) (𝓝 0) := by
  let L := innerSL ℝ (statistic k)
  have hd := (L.hasFDerivAt (x := p)).exp.mul_const (a k)
  have ht := (hasFDerivWithinAt_iff_tendsto.mp
    (hd.hasFDerivWithinAt (s := D)))
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  refine ht.congr (fun q ↦ ?_)
  unfold R
  rw [norm_mul, Real.norm_of_nonneg (by positivity : 0 ≤ ‖q-p‖⁻¹), w_exp, w_exp]
  simp only [L, innerSL_apply_apply, smul_apply, smul_eq_mul]
  ring_nf

theorem regular_near {p : V} (hp : regular p) : ∀ᶠ q in 𝓝[D] p, regular q := by
  have hh := ((EuclideanSpace.proj 0).continuous.tendsto p).eventually (Ioi_mem_nhds hp.1)
  filter_upwards [mem_nhdsWithin_of_mem_nhds hh, self_mem_nhdsWithin] with q hq hd
  exact ⟨hq, cutoff_nonneg hd⟩

/-- Differentiate a raw observable sum on the model domain. The linear
map is specified by its projections, so it can be identified directly
with the moment or covariance needed for each application. -/
theorem raw_derivative {p : V} (hp : regular p) {a : ℕ → ℝ}
    (ha : ∀ k, |a k| ≤ rank k) (L : V →L[ℝ] ℝ)
    (hL : ∀ v, L v = ∑' k, W p k * a k * ⟪statistic k, v⟫) :
    HasFDerivWithinAt (raw a) L D p := by
  obtain ⟨c, hc, hc'⟩ := exists_between hp.1
  have hb : ∀ᶠ q in 𝓝[D] p, ∀ k, ‖R p a q k‖ ≤ weight (c-1-1, 0) k * 2 := by
    have hh := ((EuclideanSpace.proj 0).continuous.tendsto p).eventually (Ioi_mem_nhds hc')
    filter_upwards [mem_nhdsWithin_of_mem_nhds hh, self_mem_nhdsWithin] with q hq hd
    exact bounded_R hc'.le (le_of_lt hq) hp.2 (cutoff_nonneg hd) ha
  have ht : Tendsto (fun q ↦ ∑' k, R p a q k) (𝓝[D] p) (𝓝 (∑' _ : ℕ, (0 : ℝ))) :=
    tendsto_tsum_of_dominated_convergence
      ((summable_weight (Boundary.valid (show 1 < c-1-1 by linarith) le_rfl)).mul_right 2)
      (R_limit p a) hb
  rw [tsum_zero] at ht
  apply hasFDerivWithinAt_iff_tendsto.mpr
  refine (tendsto_zero_iff_norm_tendsto_zero.mp ht).congr' ?_
  filter_upwards [regular_near hp] with q hq
  simp only [R, tsum_mul_left]
  rw [((sum_raw hq ha).sub (sum_raw hp ha)).tsum_sub (sum_linear hp ha (q-p)),
    (sum_raw hq ha).tsum_sub (sum_raw hp ha), norm_mul,
    Real.norm_of_nonneg (by positivity : 0 ≤ ‖q-p‖⁻¹), hL]
  rfl

end
end Asymptotics.Powbend.Joint

end
