module

public import UnivariateML.Family.NIGFaces
public import Mathlib.Topology.Algebra.Order.Field

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bounds for concentrating NIG sample traces

The path test retains all exponents, including the exponents at remote
observations. This allows the test to apply to competing rates.
-/

@[expose] public section

namespace UnivariateML.NIG2Contact

open Real Filter Set Finset
open scoped Topology BigOperators
open UnivariateML.NIGBessel UnivariateML.NIGExponent UnivariateML.NIGCollapse

noncomputable section

private theorem q_pos {δ : ℝ} (hd : 0 < δ) (y : ℝ) : 0 < q δ y := by
  unfold q
  positivity

private theorem density_nonneg {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) (y : ℝ) :
    0 ≤ density α β δ y := by
  have ha := (abs_nonneg β).trans_lt hb
  exact mul_nonneg ((by positivity : 0 ≤
    (δ/(π*(q δ y)^2)+√(α*δ^2/(2*π*(q δ y)^3)))/2).trans
      (prefactor_bounds ha hd (q_pos hd y)).1) (exp_nonneg _)

def rawPeak (δ h Q : ℝ) : ℝ :=
  δ/Q^2 + √h/√(Q^3)

private def scaledRemote (α Q : ℝ) : ℝ :=
  (√α*Q^2)⁻¹ + (√(Q^3))⁻¹

/-- The expression in equation (3), with the remote coefficients suppressed. -/
def pathWeight {n : ℕ} (x : Fin n → ℝ) (z α β δ μ : ℝ) : ℝ :=
  (rawPeak δ (α*δ^2) (q δ (z-μ)))^(NIGCollapse.multiplicity x z) *
    (√(α*δ^2))^(n-NIGCollapse.multiplicity x z) *
      exp (-(∑ i, exponent α β δ (x i-μ)))

private theorem prefactor_raw {α δ Q : ℝ} (ha : 0 < α) (hd : 0 < δ) (hq : 0 < Q) :
    min (π⁻¹) (√(2*π))⁻¹ / 2 * rawPeak δ (α*δ^2) Q ≤ prefactor α δ Q ∧
    prefactor α δ Q ≤ max (π⁻¹) (√(2*π))⁻¹ * rawPeak δ (α*δ^2) Q := by
  have hs : √(α*δ^2/(2*π*Q^3)) = (√(2*π))⁻¹*(√(α*δ^2)/√(Q^3)) := by
    rw [sqrt_div (by positivity), sqrt_mul (by positivity : 0 ≤ 2*π)]
    ring
  have hb : δ/(π*Q^2) = π⁻¹*(δ/Q^2) := by ring
  obtain ⟨hl,_,hu⟩ := prefactor_bounds ha hd hq
  rw [hs,hb] at hl hu
  constructor
  · refine le_trans ?_ hl
    unfold rawPeak
    rw [div_mul_eq_mul_div, mul_add]
    gcongr
    · exact min_le_left _ _
    · exact min_le_right _ _
  · refine hu.trans ?_
    unfold rawPeak
    rw [mul_add]
    gcongr
    · exact le_max_left _ _
    · exact le_max_right _ _

private theorem rawRemote {α δ Q : ℝ} (ha : 0 < α) (hd : 0 < δ) (hq : 0 < Q) :
    rawPeak δ (α*δ^2) Q = √(α*δ^2)*scaledRemote α Q := by
  unfold rawPeak scaledRemote
  rw [sqrt_mul ha.le, sqrt_sq hd.le]
  field_simp [ne_of_gt (sqrt_pos.2 ha), ne_of_gt (sqrt_pos.2 (by positivity : 0 < Q^3))]

private theorem card_remote {n : ℕ} (x : Fin n → ℝ) (z : ℝ) :
    (univ.filter (fun i ↦ x i ≠ z)).card = n-NIGCollapse.multiplicity x z := by
  classical
  have h := card_filter_add_card_filter_not (s := (univ : Finset (Fin n))) (fun i ↦ x i = z)
  simp only [card_univ, Fintype.card_fin] at h
  change NIGCollapse.multiplicity x z + (univ.filter (fun i ↦ x i ≠ z)).card = n at h
  omega

private theorem sample_factorization {n : ℕ} (x : Fin n → ℝ) (z : ℝ)
    {α β δ μ : ℝ} (ha : 0 < α) (hd : 0 < δ) :
    (∏ i, rawPeak δ (α*δ^2) (q δ (x i-μ))*exp (-exponent α β δ (x i-μ))) =
      pathWeight x z α β δ μ *
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), scaledRemote α (q δ (x i-μ)) := by
  classical
  rw [prod_mul_distrib, ← exp_sum, sum_neg_distrib,
    ← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
  have h₁ : (∏ i ∈ univ.filter (fun i ↦ x i = z), rawPeak δ (α*δ^2) (q δ (x i-μ))) =
      (rawPeak δ (α*δ^2) (q δ (z-μ)))^(NIGCollapse.multiplicity x z) :=
    (prod_congr rfl fun i hi ↦ by rw [(mem_filter.mp hi).2]).trans (prod_const _)
  have h₂ : (∏ i ∈ univ.filter (fun i ↦ x i ≠ z), rawPeak δ (α*δ^2) (q δ (x i-μ))) =
      (√(α*δ^2))^(n-NIGCollapse.multiplicity x z) *
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), scaledRemote α (q δ (x i-μ)) := by
    simp_rw [rawRemote ha hd (q_pos hd _)]
    rw [prod_mul_distrib, prod_const, card_remote]
  rw [h₁,h₂]
  unfold pathWeight
  ring

private theorem remote_coefficient_limit {ι : Type*} {l : Filter ι}
    {α δ μ : ι → ℝ} {x z : ℝ} (hx : x ≠ z) (hα : Tendsto α l atTop)
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z)) :
    Tendsto (fun k ↦ scaledRemote (α k) (q (δ k) (x-μ k))) l
      (𝓝 (√(|x-z|^3))⁻¹) := by
  have hQ : Tendsto (fun k ↦ q (δ k) (x-μ k)) l (𝓝 |x-z|) := by
    simpa only [q, zero_pow (by decide : 2 ≠ 0), zero_add, sqrt_sq_eq_abs] using
      ((hδ.pow 2).add ((tendsto_const_nhds.sub hμ).pow 2)).sqrt
  have hy := abs_pos.mpr (sub_ne_zero.mpr hx)
  have hα' : Tendsto (fun k ↦ √(α k)) l atTop := tendsto_sqrt_atTop.comp hα
  have h₁ : Tendsto (fun k ↦ (√(α k)*(q (δ k) (x-μ k))^2)⁻¹) l (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (hα'.atTop_mul_pos (by positivity) (hQ.pow 2))
  have h₂ := (hQ.pow 3).sqrt.inv₀ (show √(|x-z|^3) ≠ 0 by positivity)
  simpa only [scaledRemote, zero_add] using h₁.add h₂

/-- Along a large-shape collapse, the exact joint likelihood is eventually between
two positive constant multiples of the path weight in equation (3). -/
theorem pathWeight_comparable {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ}
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    ∃ c C : ℝ, 0 < c ∧ 0 < C ∧ ∀ᶠ k in l,
      c*pathWeight x z (α k) (β k) (δ k) (μ k) ≤ likelihood x (α k) (β k) (δ k) (μ k) ∧
      likelihood x (α k) (β k) (δ k) (μ k) ≤ C*pathWeight x z (α k) (β k) (δ k) (μ k) := by
  classical
  let lo := min (π⁻¹) (√(2*π))⁻¹/2
  let hi := max (π⁻¹) (√(2*π))⁻¹
  let J := univ.filter (fun i ↦ x i ≠ z)
  let R i := (√(|x i-z|^3))⁻¹
  let R₀ := ∏ i ∈ J, R i
  have hlo : 0 < lo := by dsimp [lo]; exact div_pos (lt_min (by positivity) (by positivity)) (by norm_num)
  have hhi : 0 < hi := by dsimp [hi]; exact lt_of_lt_of_le (by positivity : 0 < π⁻¹) (le_max_left _ _)
  have hR₀ : 0 < R₀ := prod_pos fun i hi ↦ by
    have hx := abs_pos.mpr (sub_ne_zero.mpr (mem_filter.mp hi).2)
    dsimp [R]
    positivity
  have hR : Tendsto (fun k ↦ ∏ i ∈ J, scaledRemote (α k) (q (δ k) (x i-μ k))) l (𝓝 R₀) :=
    tendsto_finsetProd _ fun i hi ↦ remote_coefficient_limit (mem_filter.mp hi).2 hα hδ hμ
  refine ⟨lo^n*(R₀/2), hi^n*(2*R₀), by positivity, by positivity, ?_⟩
  filter_upwards [hparam, hR.eventually (eventually_gt_nhds (show R₀/2 < R₀ by linarith)),
    hR.eventually (eventually_lt_nhds (show R₀ < 2*R₀ by linarith))] with k hk hrl hru
  have ha := (abs_nonneg _).trans_lt hk.2
  let A i := rawPeak (δ k) (α k*(δ k)^2) (q (δ k) (x i-μ k)) *
    exp (-exponent (α k) (β k) (δ k) (x i-μ k))
  have hA (i : Fin n) : 0 ≤ A i := by have hd := hk.1; dsimp [A,rawPeak]; positivity
  have hw : 0 ≤ pathWeight x z (α k) (β k) (δ k) (μ k) := by
    have hd := hk.1
    unfold pathWeight rawPeak
    positivity
  have he := sample_factorization x z (β := β k) (μ := μ k) ha hk.1
  have hl : lo^n * (∏ i, A i) ≤ likelihood x (α k) (β k) (δ k) (μ k) := by
    have hprod : (∏ _ : Fin n, lo) = lo^n := by simp
    rw [← hprod, ← prod_mul_distrib]
    refine Finset.prod_le_prod₀ (fun i _ ↦ mul_nonneg hlo.le (hA i)) fun i _ ↦ ?_
    unfold A density
    rw [← mul_assoc]
    exact mul_le_mul_of_nonneg_right (prefactor_raw ha hk.1 (q_pos hk.1 _)).1 (exp_nonneg _)
  have hu : likelihood x (α k) (β k) (δ k) (μ k) ≤ hi^n * (∏ i, A i) := by
    have hprod : (∏ _ : Fin n, hi) = hi^n := by simp
    rw [← hprod, ← prod_mul_distrib]
    refine Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg hk.1 hk.2 _) fun i _ ↦ ?_
    unfold A density
    rw [← mul_assoc]
    exact mul_le_mul_of_nonneg_right (prefactor_raw ha hk.1 (q_pos hk.1 _)).2 (exp_nonneg _)
  change (∏ i, A i) = _ at he
  rw [he] at hl hu
  constructor
  · refine le_trans ?_ hl
    rw [mul_assoc, mul_comm (R₀/2)]
    gcongr
  · refine hu.trans ?_
    rw [mul_assoc, mul_comm (2*R₀)]
    gcongr

/-- The competitive-path test in equation (3) in eventual lower-bound form. -/
theorem competitive_iff_pathWeight {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ}
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    (∃ ε > (0:ℝ), ∀ᶠ k in l, ε ≤ likelihood x (α k) (β k) (δ k) (μ k)) ↔
      ∃ ε > (0:ℝ), ∀ᶠ k in l, ε ≤ pathWeight x z (α k) (β k) (δ k) (μ k) := by
  obtain ⟨c,C,hc,hC,h⟩ := pathWeight_comparable x hα hδ hμ hparam
  constructor
  · rintro ⟨ε,hε,hl⟩
    refine ⟨ε/C, div_pos hε hC, ?_⟩
    filter_upwards [h,hl] with k hk hL
    exact (div_le_iff₀ hC).mpr (by simpa only [mul_comm C] using hL.trans hk.2)
  · rintro ⟨ε,hε,hl⟩
    refine ⟨c*ε, mul_pos hc hε, ?_⟩
    filter_upwards [h,hl] with k hk hW
    exact (mul_le_mul_of_nonneg_left hW hc.le).trans hk.1

/-- Below half mass, bounded-shape small-scale traces tend to zero, including
when the limiting location is absent from the data. -/
theorem bounded_shape_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {a b z : ℝ}
    (hm : 2*NIGCollapse.multiplicity x z < n) (ha : 0 ≤ a)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  classical
  let m := NIGCollapse.multiplicity x z
  let J := univ.filter (fun i ↦ x i = z)
  let K := univ.filter (fun i ↦ x i ≠ z)
  let A k := 1+((z-μ k)/δ k)^2
  let D k i := density (α k) (β k) (δ k) (x i-μ k)
  let F k i := if x i = z then δ k*A k*D k i else D k i/δ k
  let N i := if x i = z then 1/π else remoteHalf a b (x i-z)
  have hF (i : Fin n) : Tendsto (fun k ↦ F k i) l (𝓝 (N i)) := by
    by_cases hi : x i = z
    · simpa [F,N,A,D,hi] using half_contact_factors ha hα hβ hδ hμ hparam (x i)
    · simpa [F,N,D,hi] using half_contact_factors ha hα hβ hδ hμ hparam (x i)
  have hg := tendsto_finsetProd (s := (univ : Finset (Fin n))) (fun i _ ↦ hF i)
  have hex : 0 < n-2*m := by dsimp [m]; omega
  have hu := (hδ.pow (n-2*m)).mul hg
  rw [zero_pow hex.ne', zero_mul] at hu
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu ?_ ?_
  · filter_upwards [hparam] with k hk
    exact prod_nonneg (fun i _ ↦ density_nonneg hk.1 hk.2 _)
  · filter_upwards [hparam] with k hk
    have hk₀ := hk.1
    have hA : 1 ≤ A k := by dsimp [A]; nlinarith only [sq_nonneg ((z-μ k)/δ k)]
    have hAp : 1 ≤ (A k)^m := one_le_pow₀ hA
    have hcard : K.card = (n-2*m)+m := by
      change (univ.filter (fun i ↦ x i ≠ z)).card = _
      rw [card_remote]
      dsimp [m] at *
      omega
    have hprod : (δ k)^(n-2*m)*(∏ i, F k i) = (A k)^m*(∏ i, D k i) := by
      have h₁ : (∏ i ∈ J, F k i) = (δ k*A k)^m * ∏ i ∈ J, D k i := by
        calc
          _ = ∏ i ∈ J, δ k*A k*D k i :=
            prod_congr rfl fun i hi ↦ ite_eq_left (mem_filter.mp hi).2
          _ = _ := by rw [prod_mul_distrib, prod_const]; rfl
      have h₂ : (∏ i ∈ K, F k i) = (∏ i ∈ K, D k i)/(δ k)^((n-2*m)+m) := by
        calc
          _ = ∏ i ∈ K, D k i/δ k :=
            prod_congr rfl fun i hi ↦ ite_eq_right (mem_filter.mp hi).2
          _ = _ := by simp only [prod_div_distrib, prod_const, hcard]
      rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
      change (δ k)^(n-2*m)*((∏ i ∈ J, F k i)*(∏ i ∈ K, F k i)) = _
      rw [h₁,h₂, mul_pow, pow_add]
      have hD : (∏ i, D k i) = (∏ i ∈ J, D k i)*(∏ i ∈ K, D k i) :=
        (prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z) (D k)).symm
      rw [hD]
      field_simp
    change (∏ i, D k i) ≤ (δ k)^(n-2*m)*(∏ i, F k i)
    rw [hprod]
    exact le_mul_of_one_le_left (prod_nonneg (fun i _ ↦ density_nonneg hk.1 hk.2 _)) hAp

/-- Every limit at the half-mass contact is bounded by the zero-offset value
at the limiting shape and tilt. -/
theorem half_contact_limit_le {ι : Type*} {l : Filter ι} [NeBot l] {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {a b z L : ℝ}
    (hm : n = 2*NIGCollapse.multiplicity x z) (ha : 0 ≤ a)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hL : Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 L)) :
    L ≤ (1/π)^(NIGCollapse.multiplicity x z)*
      ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), remoteHalf a b (x i-z) := by
  refine le_of_tendsto_of_tendsto hL
    (half_contact_likelihood x hm ha hα hβ hδ hμ hparam) ?_
  filter_upwards [hparam] with k hk
  have hA : 1 ≤ 1+((z-μ k)/δ k)^2 := by nlinarith only [sq_nonneg ((z-μ k)/δ k)]
  exact le_mul_of_one_le_left (prod_nonneg fun i _ ↦ density_nonneg hk.1 hk.2 _) (one_le_pow₀ hA)

/-- At fixed limiting shape, the maximizing tilt for the half-contact remote
product is the signed boundary determined by the sum of remote residuals. -/
theorem half_remote_best_tilt {n : ℕ} (x : Fin n → ℝ) (z : ℝ) {a b : ℝ}
    (ha : 0 ≤ a) (hb : |b| ≤ a) :
    let J := univ.filter (fun i ↦ x i ≠ z)
    let S := ∑ i ∈ J, (x i-z)
    let b₀ := if 0 ≤ S then a else -a
    |b₀| ≤ a ∧
      (∏ i ∈ J, remoteHalf a b (x i-z)) ≤ ∏ i ∈ J, remoteHalf a b₀ (x i-z) := by
  classical
  dsimp only
  let J := univ.filter (fun i ↦ x i ≠ z)
  let S := ∑ i ∈ J, (x i-z)
  let b₀ := if 0 ≤ S then a else -a
  change |b₀| ≤ a ∧ (∏ i ∈ J, remoteHalf a b (x i-z)) ≤
    ∏ i ∈ J, remoteHalf a b₀ (x i-z)
  have hremote (v : ℝ) :
      (∏ i ∈ J, remoteHalf a v (x i-z)) =
        (∏ i ∈ J, remoteHalf a 0 (x i-z))*exp (v*S) := by
    have he (y : ℝ) : remoteHalf a v y = remoteHalf a 0 y*exp (v*y) := by
      simp only [remoteHalf, zero_mul, sub_zero, neg_sub]
      rw [show v*y-a*|y| = -(a*|y|)+v*y by ring, exp_add]
      ring
    simp_rw [he, prod_mul_distrib, ← exp_sum, ← mul_sum, S]
  constructor
  · dsimp [b₀]; split <;> simp [abs_of_nonneg ha]
  rw [hremote b,hremote b₀]
  apply mul_le_mul_of_nonneg_left
  · apply exp_le_exp.mpr
    dsimp [b₀]
    split_ifs with hs
    · exact mul_le_mul_of_nonneg_right (le_abs_self b |>.trans hb) hs
    · exact mul_le_mul_of_nonpos_right ((abs_le.mp hb).1) (le_of_not_ge hs)
  · refine prod_nonneg fun i _ ↦ ?_
    unfold remoteHalf
    exact mul_nonneg (div_nonneg
      (le_trans zero_le_one (scaled_small_bounds (mul_nonneg ha (abs_nonneg _))).1)
      (by positivity)) (exp_nonneg _)

private theorem q_bounds {δ : ℝ} (hd : 0 < δ) (y : ℝ) :
    δ ≤ q δ y ∧ |y| ≤ q δ y ∧ q δ y ≤ δ+|y| := by
  unfold q
  refine ⟨?_, ?_, ?_⟩
  · rw [le_sqrt hd.le (by positivity)]
    nlinarith only [sq_nonneg y]
  · rw [le_sqrt (abs_nonneg _) (by positivity), sq_abs]
    nlinarith only [sq_nonneg δ]
  · rw [sqrt_le_left (by positivity)]
    nlinarith only [sq_abs y, mul_nonneg hd.le (abs_nonneg y)]

/-- The two lower bounds on the penalty in the small-scale chart. -/
theorem exponent_side_bounds {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) (y : ℝ) :
    let h := α*δ^2
    let t := α-|β|
    t*|y|-√(2*h*t) ≤ exponent α β δ y ∧
      h/(2*q δ y)-√(2*h*t) ≤ exponent α β δ y := by
  dsimp only
  let h := α*δ^2
  let t := α-|β|
  have ha := (abs_nonneg _).trans_lt hb
  have ht : 0 < t := sub_pos.mpr hb
  have hQ := q_pos hd y
  have hqy := (q_bounds hd y).2.1
  have hg : δ*√(α^2-β^2) ≤ √(2*h*t) := by
    rw [← sqrt_sq hd.le, ← sqrt_mul (sq_nonneg δ)]
    apply sqrt_le_sqrt
    have he := sq_abs β
    have ht' : t^2 = α^2-2*α*|β|+β^2 := by dsimp [t]; rw [sub_sq, sq_abs]
    change δ^2*(α^2-β^2) ≤ 2*h*t
    dsimp [h]
    nlinarith only [mul_nonneg (sq_nonneg δ) (sq_nonneg t), congrArg (fun v ↦ δ^2*v) ht',
      show 2*(α*δ^2)*t = 2*(α*δ^2)*(α-|β|) by rfl]
  have hb' : β*y ≤ |β| * |y| := by rw [← abs_mul]; exact le_abs_self _
  have hpen : α*(q δ y-|y|) = h/(q δ y+|y|) := by
    have hQ2 : (q δ y)^2 = δ^2+y^2 := sq_sqrt (by positivity)
    rw [eq_div_iff (by positivity)]
    dsimp [h]
    linear_combination α*(hQ2-(sq_abs y))
  have hq2 : h/(2*q δ y) ≤ h/(q δ y+|y|) :=
    div_le_div_of_nonneg_left (by dsimp [h]; positivity) (by positivity) (by linarith)
  unfold exponent
  constructor
  · have h1 := mul_le_mul_of_nonneg_left hqy ha.le
    linarith only [h1, hb', hg]
  · rw [← hpen] at hq2
    have h1 := mul_le_mul_of_nonneg_right hb.le (abs_nonneg y)
    linarith only [hq2,h1,hb',hg]

/-- A polynomial form of the uniform height bound. Its power two suffices
for exclusions by an exponential penalty. -/
theorem density_uniform_height {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) (y : ℝ) :
    density α β δ y ≤
      (128*max (π⁻¹) (√(2*π))⁻¹)*(1+√(2*(α*δ^2)*(α-|β|)))^2/(α*δ^2) := by
  let h := α*δ^2
  let Q := q δ y
  let v := √(2*h*(α-|β|))
  let u := h/Q
  let E := exponent α β δ y
  let C := max (π⁻¹) (√(2*π))⁻¹
  have ha := (abs_nonneg _).trans_lt hb
  have hh : 0 < h := by dsimp [h]; positivity
  have hQ : 0 < Q := q_pos hd y
  have hu : 0 < u := by dsimp [u]; positivity
  have hv : 0 ≤ v := sqrt_nonneg _
  have hC : 0 ≤ C := (by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _)
  have he₀ : 0 ≤ E := exponent_nonneg hd hb y
  have he : u/2-v ≤ E := by
    have he := (exponent_side_bounds hd hb y).2
    change h/(2*Q)-v ≤ E at he
    have hu : u/2 = h/(2*Q) := by dsimp [u]; ring
    rwa [hu]
  have hshape : h*rawPeak δ h Q ≤ u+u*√u := by
    have h1 : δ/Q^2 ≤ (1:ℝ)/Q := by
      have hh : δ ≤ Q := (q_bounds hd y).1
      apply (div_le_div_iff₀ (by positivity) hQ).2
      nlinarith [mul_le_mul_of_nonneg_right hh hQ.le]
    have h2 : h*(√h/√(Q^3)) = u*√u := by
      have hq3 : √(Q^3) = Q*√Q := by
        rw [show Q^3 = Q^2*Q by ring, sqrt_mul (sq_nonneg Q), sqrt_sq hQ.le]
      rw [hq3]
      dsimp [u]
      rw [sqrt_div hh.le]
      ring
    rw [rawPeak, mul_add, h2]
    gcongr
    dsimp [u]
    simpa only [mul_one_div] using mul_le_mul_of_nonneg_left h1 hh.le
  have hpoly : u+u*√u ≤ 2*(1+u)^2 := by
    have hs : √u ≤ 1+u := by
      rw [sqrt_le_left (by positivity)]
      nlinarith [sq_nonneg u]
    nlinarith only [mul_le_mul_of_nonneg_left hs hu.le, hu.le, sq_nonneg u]
  have hheight : (u+u*√u)*exp (-E) ≤ 128*(1+v)^2 := by
    by_cases hl : u ≤ 4*(1+v)
    · have hlin : 1+u ≤ 5*(1+v) := by linarith
      have hsq := pow_le_pow_left₀ (by positivity : 0 ≤ 1+u) hlin 2
      have hex : exp (-E) ≤ 1 := exp_le_one_iff.mpr (neg_nonpos.mpr he₀)
      calc
        _ ≤ (u+u*√u)*1 := mul_le_mul_of_nonneg_left hex (by positivity)
        _ ≤ 128*(1+v)^2 := by nlinarith only [hpoly, hsq, sq_nonneg (1+v)]
    · have hE : u/4 ≤ E := by linarith
      have hlin : 1+u ≤ 8*exp (u/8) := by
        linarith only [add_one_le_exp (u/8)]
      have hsq := pow_le_pow_left₀ (by positivity : 0 ≤ 1+u) hlin 2
      have h' : 2*(1+u)^2 ≤ 128*exp (u/4) := by
        have hE : (exp (u/8))^2 = exp (u/4) := by
          rw [sq, ← exp_add]
          congr 1
          ring
        rw [mul_pow,hE] at hsq
        linarith
      calc
        _ ≤ (128*exp (u/4))*exp (-(u/4)) := by
          gcongr
          · exact hpoly.trans h'
        _ = 128 := by rw [mul_assoc, ← exp_add, add_neg_cancel, exp_zero, mul_one]
        _ ≤ _ := by nlinarith [sq_nonneg v]
  apply (le_div_iff₀ hh).mpr
  change (prefactor α δ Q*exp (-E))*h ≤ 128*C*(1+v)^2
  have hp := (prefactor_raw ha hd hQ).2
  calc
    _ ≤ (C*rawPeak δ h Q*exp (-E))*h :=
      mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hp (exp_nonneg _)) hh.le
    _ = C*((h*rawPeak δ h Q)*exp (-E)) := by ring
    _ ≤ C*((u+u*√u)*exp (-E)) := by gcongr
    _ ≤ _ := by rw [mul_comm (128:ℝ) C, mul_assoc]; exact mul_le_mul_of_nonneg_left hheight hC

/-- When there is no atom at the limiting location, the large-shape,
vanishing-`h` collapse gives zero joint likelihood. -/
theorem large_shape_no_atom_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) (hn : 0 < n) {α β δ μ : ι → ℝ} {z : ℝ}
    (hm : ∀ i, x i ≠ z) (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  classical
  obtain ⟨c,C,hc,hC,hL⟩ := pathWeight_comparable x hα hδ hμ hparam
  have hm₀ : NIGCollapse.multiplicity x z = 0 := by
    simp [NIGCollapse.multiplicity, hm]
  have hlim := (hh.sqrt.pow n).const_mul C
  rw [sqrt_zero, zero_pow hn.ne', mul_zero] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim ?_ ?_
  · filter_upwards [hparam] with k hk
    exact prod_nonneg (fun i _ ↦ density_nonneg hk.1 hk.2 _)
  · filter_upwards [hL,hparam] with k hk hp
    apply hk.2.trans
    unfold pathWeight
    simp only [hm₀,pow_zero,Nat.sub_zero,one_mul]
    have hs : 0 ≤ ∑ i, exponent (α k) (β k) (δ k) (x i-μ k) :=
      sum_nonneg fun i _ ↦ exponent_nonneg hp.1 hp.2 _
    have he : exp (-(∑ i, exponent (α k) (β k) (δ k) (x i-μ k))) ≤ 1 :=
      exp_le_one_iff.mpr (neg_nonpos.mpr hs)
    gcongr
    simpa only [mul_one] using mul_le_mul_of_nonneg_left he
      (pow_nonneg (sqrt_nonneg _) _)

/-- The unnormalized contact factor is at most `(1+√a)/δ` in the
vanishing-`a` sector. -/
private theorem rawPeak_small_a_bound {α δ y : ℝ} (ha : 0 < α) (hd : 0 < δ) :
    δ*rawPeak δ (α*δ^2) (q δ y) ≤ 1+√(α*δ) := by
  have hq := (q_bounds hd y).1
  have hq₀ := q_pos hd y
  have h₁ : δ*(δ/(q δ y)^2) ≤ 1 := by
    rw [← mul_div_assoc, div_le_one (by positivity), ← sq]
    gcongr
  have h₂ : δ*(√(α*δ^2)/√((q δ y)^3)) ≤ √(α*δ) := by
    have he : δ*√(α*δ^2) = √(α*δ)*√(δ^3) := by
      calc
        δ*√(α*δ^2) = √(δ^2)*√(α*δ^2) := by rw [sqrt_sq hd.le]
        _ = _ := by
          rw [← sqrt_mul (sq_nonneg δ), ← sqrt_mul (by positivity : 0 ≤ α*δ)]
          congr 1
          ring
    rw [← mul_div_assoc, he]
    apply (div_le_iff₀ (by positivity)).2
    gcongr
  unfold rawPeak
  rw [mul_add]
  exact add_le_add h₁ h₂

/-- At or below one third mass, the `a → 0` sector has vanishing likelihood
provided there is a remote observation. -/
theorem small_a_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ}
    (hm : 3*NIGCollapse.multiplicity x z ≤ n)
    (hn : NIGCollapse.multiplicity x z < n)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (ha : Tendsto (fun k ↦ α k*δ k) l (𝓝 0))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  classical
  let m := NIGCollapse.multiplicity x z
  let L k := likelihood x (α k) (β k) (δ k) (μ k)
  let w k := pathWeight x z (α k) (β k) (δ k) (μ k)
  let a k := α k*δ k
  obtain ⟨c,C,hc,hC,hL⟩ := pathWeight_comparable x hα hδ hμ hparam
  have hn₀ : n-m ≠ 0 := by dsimp [m]; omega
  have hbound : ∀ᶠ k in l, (L k)^2 ≤ (C^2*2^(2*m))*(a k)^(n-m) := by
    filter_upwards [hL,hparam, hδ.eventually (eventually_lt_nhds (show (0:ℝ)<1 by norm_num)),
      ha.eventually (eventually_lt_nhds (show (0:ℝ)<1 by norm_num))] with k hk hp hd ha₁
    have hα₀ := (abs_nonneg _).trans_lt hp.2
    have hd₀ := hp.1
    have hpk := rawPeak_small_a_bound (y := z-μ k) hα₀ hd₀
    have ha₀ : 0 < a k := mul_pos hα₀ hd₀
    have hs : √(a k) ≤ 1 := by rw [sqrt_le_left zero_le_one]; simpa using ha₁.le
    have hpeak : rawPeak (δ k) (α k*(δ k)^2) (q (δ k) (z-μ k)) ≤ 2/(δ k) := by
      apply (le_div_iff₀ hd₀).2
      rw [mul_comm]
      change √(α k*δ k) ≤ 1 at hs
      linarith
    have he : exp (-(∑ i, exponent (α k) (β k) (δ k) (x i-μ k))) ≤ 1 :=
      exp_le_one_iff.mpr (neg_nonpos.mpr (sum_nonneg fun i _ ↦ exponent_nonneg hp.1 hp.2 _))
    have hw : w k ≤ (2/(δ k))^m*(√(α k*(δ k)^2))^(n-m) := by
      unfold w pathWeight
      calc
        _ ≤ (rawPeak (δ k) (α k*(δ k)^2) (q (δ k) (z-μ k)))^m *
            (√(α k*(δ k)^2))^(n-m)*1 := by
          exact mul_le_mul_of_nonneg_left he (by unfold rawPeak; positivity)
        _ ≤ _ := by
          rw [mul_one]
          gcongr
          unfold rawPeak
          positivity
    have hLn : 0 ≤ L k := prod_nonneg fun i _ ↦ density_nonneg hp.1 hp.2 _
    have hsq : (L k)^2 ≤ (C*((2/(δ k))^m*(√(α k*(δ k)^2))^(n-m)))^2 :=
      pow_le_pow_left₀ hLn (hk.2.trans (mul_le_mul_of_nonneg_left hw hC.le)) 2
    refine hsq.trans ?_
    have hpow : n-m = (n-3*m)+2*m := by dsimp [m] at *; omega
    have hsqroot : ((√(α k*(δ k)^2))^(n-m))^2 = (α k*(δ k)^2)^(n-m) := by
      rw [← pow_mul, mul_comm (n-m) 2, pow_mul,
        sq_sqrt (show 0 ≤ α k*(δ k)^2 by positivity)]
    rw [mul_pow, mul_pow, hsqroot, ← pow_mul, div_pow]
    have heq : α k*(δ k)^2 = a k*δ k := by dsimp [a]; ring
    rw [heq, mul_pow, show (δ k)^(n-m) = (δ k)^(n-3*m)*(δ k)^(2*m) by
      rw [← pow_add, ← hpow]]
    have hδpower : (δ k)^(n-3*m) ≤ 1 := pow_le_one₀ hd₀.le hd.le
    calc
      _ = (C^2*2^(2*m))*(a k)^(n-m)*(δ k)^(n-3*m) := by
        have he : m*2 = 2*m := by omega
        simp_rw [he]
        field_simp
      _ ≤ _ := le_of_le_of_eq (mul_le_mul_of_nonneg_left hδpower (by positivity)) (mul_one _)
  have hlim := ((ha.pow (n-m)).const_mul (C^2*2^(2*m))).sqrt
  rw [zero_pow hn₀, mul_zero, sqrt_zero] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim ?_ ?_
  · filter_upwards [hparam] with k hk
    exact prod_nonneg (fun i _ ↦ density_nonneg hk.1 hk.2 _)
  · filter_upwards [hparam,hbound] with k hk hb
    have hLn : 0 ≤ L k := prod_nonneg fun i _ ↦ density_nonneg hk.1 hk.2 _
    simpa only [sqrt_sq hLn] using sqrt_le_sqrt hb

/-- A finite positive limiting `a` cannot sustain a contact when the
absolute offset in scale units diverges. -/
theorem finite_a_escaping_offset_vanishes {ι : Type*} {l : Filter ι}
    {α β δ y : ι → ℝ} {a₀ : ℝ}
    (ha : Tendsto (fun k ↦ α k*δ k) l (𝓝 a₀))
    (hu : Tendsto (fun k ↦ |y k/δ k|) l atTop)
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (β k) (δ k) (y k)) l (𝓝 0) := by
  apply NIGFaces.scaled_face_vanish_at_infinite_offset hparam
  have hl := ha.mul (tendsto_inv_atTop_zero.comp hu)
  rw [mul_zero] at hl
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl ?_ ?_
  · filter_upwards [hparam] with k hk
    have hα := (abs_nonneg _).trans_lt hk.2
    exact div_nonneg (by positivity) (q_pos hk.1 _).le
  · filter_upwards [hparam, hu.eventually (eventually_gt_atTop (0:ℝ))] with k hk hu₀
    have hp : 0 < |y k| := by
      rwa [abs_div, abs_of_pos hk.1, div_pos_iff_of_pos_right hk.1] at hu₀
    dsimp only [Function.comp_apply]
    rw [abs_div, abs_of_pos hk.1, inv_div]
    have he : α k*δ k*(δ k/|y k|) = (α k*(δ k)^2)/|y k| := by ring
    rw [he]
    exact div_le_div_of_nonneg_left (by
      have hα := (abs_nonneg _).trans_lt hk.2
      positivity) hp (q_bounds hk.1 _).2.1

private theorem tilt_term_tendsto_zero {ι : Type*} {l : Filter ι}
    {α δ t : ι → ℝ} {T : ℝ}
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : Tendsto t l (𝓝 T))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |α k-t k| < α k) :
    Tendsto (fun k ↦ δ k*√((α k)^2-(α k-t k)^2)) l (𝓝 0) := by
  have hlim := ((hh.const_mul 2).mul ht).sqrt
  simp only [mul_zero,sqrt_zero,zero_mul] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim ?_ ?_
  · filter_upwards [hp] with k hk
    have hd := hk.1
    positivity
  · filter_upwards [hp] with k hk
    have hd := hk.1
    rw [show δ k*√((α k)^2-(α k-t k)^2) =
        √((δ k)^2*((α k)^2-(α k-t k)^2)) by
      rw [sqrt_mul (sq_nonneg (δ k)),sqrt_sq hd.le]]
    apply sqrt_le_sqrt
    nlinarith only [mul_nonneg (sq_nonneg (δ k)) (sq_nonneg (t k))]

/-- At bounded `t`, a zero offset in `h` units has zero normalized
contact when `a` diverges. -/
theorem large_a_zero_offset_vanishes {ι : Type*} {l : Filter ι}
    {α δ t y : ι → ℝ} {T : ℝ}
    (ha : Tendsto (fun k ↦ α k*δ k) l atTop)
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : Tendsto t l (𝓝 T))
    (hw : Tendsto (fun k ↦ y k/(α k*(δ k)^2)) l (𝓝 0))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |α k-t k| < α k) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (α k-t k) (δ k) (y k)) l (𝓝 0) := by
  let h k := α k*(δ k)^2
  have hrad : Tendsto (fun k ↦ q (δ k) (y k)/h k) l (𝓝 0) := by
    have hlim := (((tendsto_inv_atTop_zero.comp ha).pow 2).add (hw.pow 2)).sqrt
    simp only [zero_pow (by decide : 2 ≠ 0),zero_add,sqrt_zero] at hlim
    refine hlim.congr' ?_
    filter_upwards [hp] with k hk
    have hα := (abs_nonneg _).trans_lt hk.2
    have hd := hk.1
    have hh₀ : 0 < h k := by dsimp [h]; positivity
    have he : (α k*δ k)⁻¹ = δ k/h k := by dsimp [h]; field_simp
    change √(((α k*δ k)⁻¹)^2+(y k/h k)^2) = q (δ k) (y k)/h k
    rw [he, div_pow,div_pow,← add_div,sqrt_div (by positivity),sqrt_sq hh₀.le]
    rfl
  have hratio : Tendsto (fun k ↦ h k/q (δ k) (y k)) l atTop := by
    have hpos : ∀ᶠ k in l, 0 < q (δ k) (y k)/h k := by
      filter_upwards [hp] with k hk
      have hα := (abs_nonneg _).trans_lt hk.2
      have hd := hk.1
      exact div_pos (q_pos hd _) (by dsimp [h]; positivity)
    have hl := tendsto_inv_nhdsGT_zero.comp (tendsto_nhdsWithin_iff.mpr ⟨hrad,hpos⟩)
    exact hl.congr (fun k ↦ inv_div _ _)
  exact NIGFaces.scaled_face_vanish_at_pole hp hratio (tilt_term_tendsto_zero hh ht hp)

/-- At bounded `t`, a finite negative offset in `h` units is on the
wrong side and has zero normalized contact when `a` diverges. -/
theorem large_a_negative_offset_vanishes {ι : Type*} {l : Filter ι}
    {α δ t y : ι → ℝ} {T w : ℝ} (hw₀ : w < 0)
    (ha : Tendsto (fun k ↦ α k*δ k) l atTop)
    (hα : Tendsto α l atTop)
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : Tendsto t l (𝓝 T))
    (hw : Tendsto (fun k ↦ y k/(α k*(δ k)^2)) l (𝓝 w))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |α k-t k| < α k) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (α k-t k) (δ k) (y k)) l (𝓝 0) := by
  let h k := α k*(δ k)^2
  let u k := h k / q (δ k) (y k)
  let E k := exponent (α k) (α k-t k) (δ k) (y k)
  have hv : Tendsto (fun k ↦ α k*|y k|) l atTop := by
    have hl := (ha.atTop_pow₀ (by decide : 2 ≠ 0)).atTop_mul_pos (abs_pos.mpr hw₀.ne) hw.abs
    refine hl.congr' ?_
    filter_upwards [hp] with k hk
    have hα := (abs_nonneg _).trans_lt hk.2
    have hd := hk.1
    rw [abs_div, abs_of_pos (show 0 < α k*(δ k)^2 by positivity)]
    field_simp
  have hE : Tendsto E l atTop := by
    have hl := hv.atTop_add (tilt_term_tendsto_zero hh ht hp).neg
    refine tendsto_atTop_mono' l ?_ hl
    have hβ : Tendsto (fun k ↦ α k-t k) l atTop := hα.atTop_add ht.neg
    filter_upwards [hp, hβ.eventually (eventually_ge_atTop (0:ℝ)),
      hw.eventually (eventually_lt_nhds hw₀)] with k hk hbk hwk
    have hα := (abs_nonneg _).trans_lt hk.2
    have hd := hk.1
    have hy : y k < 0 := by
      by_contra! hy
      exact (div_nonneg hy (by positivity)).not_gt hwk
    unfold E exponent
    have hq := mul_le_mul_of_nonneg_left (q_bounds hd (y k)).2.1 hα.le
    linarith only [hq,mul_nonpos_of_nonneg_of_nonpos hbk hy.le]
  have hr : Tendsto (fun k ↦ q (δ k) (y k)/h k) l (𝓝 |w|) := by
    have hl := (((tendsto_inv_atTop_zero.comp ha).pow 2).add (hw.pow 2)).sqrt
    simp only [zero_pow (by decide : 2 ≠ 0), zero_add, sqrt_sq_eq_abs] at hl
    refine hl.congr' ?_
    filter_upwards [hp] with k hk
    have hα := (abs_nonneg _).trans_lt hk.2
    have hd := hk.1
    have hh₀ : 0 < h k := by dsimp [h]; positivity
    have he : (α k*δ k)⁻¹ = δ k/h k := by dsimp [h]; field_simp
    change √(((α k*δ k)⁻¹)^2+(y k/h k)^2) = q (δ k) (y k)/h k
    rw [he, div_pow,div_pow,← add_div,sqrt_div (by positivity),sqrt_sq hh₀.le]
    rfl
  have hu : Tendsto u l (𝓝 |w|⁻¹) :=
    (hr.inv₀ (abs_ne_zero.mpr hw₀.ne)).congr fun k ↦ inv_div _ _
  let C := max (π⁻¹) (√(2*π))⁻¹
  have hC : 0 ≤ C := (by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _)
  have hlim := (((hu.add (hu.mul hu.sqrt)).const_mul C).mul
    (tendsto_exp_neg_atTop_nhds_zero.comp hE))
  rw [mul_zero] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim ?_ ?_
  · filter_upwards [hp] with k hk
    have hα := (abs_nonneg _).trans_lt hk.2
    exact mul_nonneg (by positivity) (density_nonneg hk.1 hk.2 _)
  · filter_upwards [hp] with k hk
    have hα := (abs_nonneg _).trans_lt hk.2
    have hd := hk.1
    have hh₀ : 0 < h k := by dsimp [h]; positivity
    have hQ := q_pos hd (y k)
    have hraw : h k*rawPeak (δ k) (h k) (q (δ k) (y k)) ≤ u k+u k*√(u k) := by
      have h₁ : δ k/(q (δ k) (y k))^2 ≤ 1/q (δ k) (y k) := by
        apply (div_le_div_iff₀ (by positivity) hQ).2
        nlinarith only [mul_le_mul_of_nonneg_right (q_bounds hd (y k)).1 hQ.le]
      have h₂ : √(q (δ k) (y k)^3) = q (δ k) (y k)*√(q (δ k) (y k)) := by
        rw [show q (δ k) (y k)^3 = q (δ k) (y k)^2*q (δ k) (y k) by ring,
          sqrt_mul (sq_nonneg _), sqrt_sq hQ.le]
      unfold rawPeak
      rw [mul_add,h₂]
      have he : h k*(√(h k)/(q (δ k) (y k)*√(q (δ k) (y k)))) = u k*√(u k) := by
        dsimp [u]
        rw [sqrt_div hh₀.le]
        ring
      rw [he]
      exact add_le_add_left (by simpa only [mul_one_div] using
        mul_le_mul_of_nonneg_left h₁ hh₀.le) _
    change h k*(prefactor (α k) (δ k) (q (δ k) (y k))*exp (-E k)) ≤
      C*(u k+u k*√(u k))*exp (-E k)
    rw [← mul_assoc]
    apply mul_le_mul_of_nonneg_right _ (exp_nonneg _)
    calc
      _ ≤ h k*(C*rawPeak (δ k) (h k) (q (δ k) (y k))) :=
        mul_le_mul_of_nonneg_left (prefactor_raw hα hd hQ).2 hh₀.le
      _ = C*(h k*rawPeak (δ k) (h k) (q (δ k) (y k))) := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_left hraw hC

private theorem remote_upper {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ}
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    ∃ C > 0, ∀ᶠ k in l,
      likelihood x (α k) (β k) (δ k) (μ k) ≤
        C*(density (α k) (β k) (δ k) (z-μ k))^(NIGCollapse.multiplicity x z) *
          (√(α k*(δ k)^2))^(n-NIGCollapse.multiplicity x z) *
          exp (-(∑ i ∈ univ.filter (fun i ↦ x i ≠ z),
            exponent (α k) (β k) (δ k) (x i-μ k))) := by
  classical
  let J := univ.filter (fun i ↦ x i ≠ z)
  let m := NIGCollapse.multiplicity x z
  let Z := max (π⁻¹) (√(2*π))⁻¹
  let R i := (√(|x i-z|^3))⁻¹
  let R₀ := ∏ i ∈ J, R i
  have hZ : 0 < Z := (by positivity : 0 < π⁻¹).trans_le (le_max_left _ _)
  have Rpos : 0 ≤ R₀ := prod_nonneg fun i _ ↦ by dsimp [R]; positivity
  have hR : Tendsto (fun k ↦ ∏ i ∈ J, scaledRemote (α k) (q (δ k) (x i-μ k))) l (𝓝 R₀) :=
    tendsto_finsetProd _ fun i hi ↦ remote_coefficient_limit (mem_filter.mp hi).2 hα hδ hμ
  refine ⟨Z^(n-m)*(R₀+1), by positivity, ?_⟩
  filter_upwards [hp,hR.eventually (eventually_lt_nhds (lt_add_one R₀))] with k hk hRb
  have ha := (abs_nonneg _).trans_lt hk.2
  have hd := hk.1
  let D i := density (α k) (β k) (δ k) (x i-μ k)
  let E i := exponent (α k) (β k) (δ k) (x i-μ k)
  let Rk i := scaledRemote (α k) (q (δ k) (x i-μ k))
  let r := √(α k*(δ k)^2)
  let P := density (α k) (β k) (δ k) (z-μ k)
  have hprod : likelihood x (α k) (β k) (δ k) (μ k) = P^m*∏ i ∈ J, D i := by
    unfold likelihood
    rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
    congr 1
    exact (prod_congr rfl fun i hi ↦ by rw [(mem_filter.mp hi).2]).trans (prod_const _)
  have hremote : (∏ i ∈ J, D i) ≤ (Z*r)^(n-m)*(∏ i ∈ J, Rk i)*exp (-(∑ i ∈ J,E i)) := by
    calc
      _ ≤ ∏ i ∈ J, (Z*r)*Rk i*exp (-E i) := by
        apply Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg hd hk.2 _)
        intro i _
        unfold density
        refine mul_le_mul_of_nonneg_right ?_ (exp_nonneg _)
        have h := (prefactor_raw ha hd (q_pos hd (x i-μ k))).2
        rw [rawRemote ha hd (q_pos hd (x i-μ k)), ← mul_assoc] at h
        exact h
      _ = _ := by
        rw [prod_mul_distrib, prod_mul_distrib, prod_const, ← exp_sum, sum_neg_distrib]
        have hJ : J.card = n-m := card_remote x z
        rw [hJ]
  have hP : 0 ≤ P := density_nonneg hd hk.2 _
  rw [hprod]
  refine (mul_le_mul_of_nonneg_left hremote (pow_nonneg hP _)).trans ?_
  have he : P^m*((Z*r)^(n-m)*(∏ i ∈ J, Rk i)*exp (-(∑ i ∈ J,E i))) =
      Z^(n-m)*(∏ i ∈ J, Rk i)*P^m*r^(n-m)*exp (-(∑ i ∈ J,E i)) := by
    rw [mul_pow]
    ring
  rw [he]
  have hr : 0 ≤ r := sqrt_nonneg _
  exact mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hRb.le (pow_nonneg hZ.le _))
        (pow_nonneg hP _)) (pow_nonneg hr _)) (exp_nonneg _)

private theorem tendsto_power_penalty {ι : Type*} {l : Filter ι}
    {r : ι → ℝ} (hr : Tendsto r l atTop) (C e : ℝ) (he : 0 < e) (N : ℕ) :
    Tendsto (fun k ↦ C*(r k)^N*exp (-(e*r k))) l (𝓝 0) := by
  have hh := ((tendsto_pow_mul_exp_neg_atTop_nhds_zero N).comp
    (hr.const_mul_atTop he)).const_mul (C/e^N)
  rw [mul_zero] at hh
  refine hh.congr (fun k ↦ ?_)
  change C/e^N*((e*r k)^N*exp (-(e*r k))) = _
  rw [mul_pow]
  field_simp [he.ne']

private theorem contact_uniform_normalized {α β δ : ℝ}
    (hd : 0 < δ) (hb : |β| < α) (hh : α*δ^2 ≤ 1) (y : ℝ) :
    α*δ^2*density α β δ y ≤
      (128*max (π⁻¹) (√(2*π))⁻¹)*(2+(α-|β|))^2 := by
  let t := α-|β|
  have ht : 0 < t := sub_pos.mpr hb
  have ha := (abs_nonneg _).trans_lt hb
  have hh₀ : 0 < α*δ^2 := by positivity
  have hroot : √(2*(α*δ^2)*t) ≤ 1+t := by
    rw [sqrt_le_left (by positivity)]
    nlinarith only [mul_nonneg (sub_nonneg.mpr hh) ht.le, sq_nonneg t]
  have h := (le_div_iff₀ hh₀).1 (density_uniform_height hd hb y)
  rw [mul_comm (density α β δ y)] at h
  refine h.trans ?_
  have hz : 0 ≤ max (π⁻¹) (√(2*π))⁻¹ :=
    (by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _)
  apply mul_le_mul_of_nonneg_left _ (mul_nonneg (by norm_num) hz)
  apply pow_le_pow_left₀ (by positivity)
  linarith only [hroot]

/-- In the large-shape small-scale collapse with bounded rate, a mass strictly
below one third gives zero likelihood. -/
theorem bounded_rate_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z T : ℝ}
    (hm : 3*NIGCollapse.multiplicity x z < n)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : ∀ᶠ k in l, α k-|β k| ≤ T)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  classical
  let m := NIGCollapse.multiplicity x z
  let h k := α k*(δ k)^2
  let D := 128*max (π⁻¹) (√(2*π))⁻¹
  let U := D*(2+|T|)^2
  have hD : 0 ≤ D := mul_nonneg (by norm_num)
    ((by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _))
  obtain ⟨C,hC,hR⟩ := remote_upper x hα hδ hμ hp
  have hn : n-m = 2*m+(n-3*m) := by dsimp [m] at *; omega
  have hk₀ : n-3*m ≠ 0 := by dsimp [m] at *; omega
  have hl := (hh.sqrt.pow (n-3*m)).const_mul (C*U^m)
  rw [sqrt_zero,zero_pow hk₀,mul_zero] at hl
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl ?_ ?_
  · filter_upwards [hp] with k hk
    exact prod_nonneg fun i _ ↦ density_nonneg hk.1 hk.2 _
  · filter_upwards [hR,hp,ht,hh.eventually (eventually_lt_nhds zero_lt_one)] with k hk hpar htk hhk
    let P := density (α k) (β k) (δ k) (z-μ k)
    let S := ∑ i ∈ univ.filter (fun i ↦ x i ≠ z), exponent (α k) (β k) (δ k) (x i-μ k)
    have hP : 0 ≤ P := density_nonneg hpar.1 hpar.2 _
    have hα₀ := (abs_nonneg _).trans_lt hpar.2
    have hd := hpar.1
    have hh₀ : 0 ≤ h k := by dsimp [h]; positivity
    have hB : h k*P ≤ U := (contact_uniform_normalized hd hpar.2 hhk.le _).trans (by
      have ht₀ := sub_pos.mpr hpar.2
      have ht' := htk.trans (le_abs_self T)
      unfold U
      gcongr)
    have hex : exp (-S) ≤ 1 := exp_le_one_iff.mpr
      (neg_nonpos.mpr (sum_nonneg fun i _ ↦ exponent_nonneg hd hpar.2 _))
    have he : C*P^m*(√(h k))^(n-m)*exp (-S) =
        C*(h k*P)^m*(√(h k))^(n-3*m)*exp (-S) := by
      rw [hn, pow_add, pow_mul, sq_sqrt hh₀, mul_pow]
      ring
    change likelihood x (α k) (β k) (δ k) (μ k) ≤ C*U^m*(√(h k))^(n-3*m)
    exact hk.trans (he.le.trans (by
      calc
        _ ≤ C*U^m*(√(h k))^(n-3*m)*1 := by
          gcongr
        _ = _ := mul_one _))

/-- In the large-shape small-scale chart, an exploding rate forces zero
likelihood at and below one third mass. -/
theorem exploding_rate_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ} {i : Fin n}
    (hi : x i ≠ z) (hm : 3*NIGCollapse.multiplicity x z ≤ n)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (ht : Tendsto (fun k ↦ α k-|β k|) l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  classical
  let m := NIGCollapse.multiplicity x z
  let h k := α k*(δ k)^2
  let t k := α k-|β k|
  let D := 128*max (π⁻¹) (√(2*π))⁻¹
  let d := |x i-z|/2
  have hd₀ : 0 < d := by dsimp [d]; exact div_pos (abs_pos.mpr (sub_ne_zero.mpr hi)) (by norm_num)
  have hD : 0 ≤ D := mul_nonneg (by norm_num)
    ((by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _))
  obtain ⟨C,hC,hR⟩ := remote_upper x hα hδ hμ hp
  have hn : n-m = 2*m+(n-3*m) := by dsimp [m] at *; omega
  have hu := tendsto_power_penalty ht (C*(9*D)^m) (d/2) (by positivity) (2*m)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu ?_ ?_
  · filter_upwards [hp] with k hk
    exact prod_nonneg fun j _ ↦ density_nonneg hk.1 hk.2 _
  · have hdist := (tendsto_const_nhds.sub hμ (f := fun _ ↦ x i)).abs
    filter_upwards [hR,hp,hh.eventually (eventually_lt_nhds zero_lt_one),
      ht.eventually (eventually_ge_atTop (max 1 (8/d^2))),
      hdist.eventually (eventually_gt_nhds (show d < |x i-z| by dsimp [d] at *; linarith))] with
      k hk hpar hhk htk hdistk
    let P := density (α k) (β k) (δ k) (z-μ k)
    let S := ∑ j ∈ univ.filter (fun j ↦ x j ≠ z), exponent (α k) (β k) (δ k) (x j-μ k)
    have hP : 0 ≤ P := density_nonneg hpar.1 hpar.2 _
    have hd := hpar.1
    have ht₁ : 1 ≤ t k := (le_max_left _ _).trans htk
    have ht₀ : 0 ≤ t k := zero_le_one.trans ht₁
    have hα₀ := (abs_nonneg _).trans_lt hpar.2
    have hh₀ : 0 ≤ h k := by dsimp [h]; positivity
    have hB : h k*P ≤ (9*D)*(t k)^2 :=
      (contact_uniform_normalized hd hpar.2 hhk.le _).trans (by
        have he : 2+t k ≤ 3*t k := by linarith
        calc
          _ ≤ D*(3*t k)^2 := by gcongr
          _ = _ := by ring)
    have hroot : √(2*h k*t k) ≤ d*t k/2 := by
      rw [sqrt_le_left (by positivity)]
      have htd : 8 ≤ d^2*t k := by
        have hb : 8/d^2 ≤ t k := (le_max_right _ _).trans htk
        rw [mul_comm]
        exact (div_le_iff₀ (by positivity)).1 hb
      nlinarith only [mul_nonneg (sub_nonneg.mpr hhk.le) ht₀,
        mul_nonneg (sub_nonneg.mpr htd) ht₀]
    have hE : d/2*t k ≤ exponent (α k) (β k) (δ k) (x i-μ k) := by
      have hpen := (exponent_side_bounds hd hpar.2 (x i-μ k)).1
      have hdist' := mul_le_mul_of_nonneg_left hdistk.le ht₀
      change t k*|x i-μ k|-√(2*h k*t k) ≤ _ at hpen
      linarith only [hpen,hdist',hroot]
    have hES : d/2*t k ≤ S := hE.trans (single_le_sum
      (f := fun j ↦ exponent (α k) (β k) (δ k) (x j-μ k))
      (fun j _ ↦ exponent_nonneg hd hpar.2 _) (mem_filter.mpr ⟨mem_univ _,hi⟩))
    have hpow : (√(h k))^(n-3*m) ≤ 1 := pow_le_one₀ (sqrt_nonneg _)
      (by rw [sqrt_le_left zero_le_one]; simpa using hhk.le)
    have he : C*P^m*(√(h k))^(n-m)*exp (-S) =
        C*(h k*P)^m*(√(h k))^(n-3*m)*exp (-S) := by
      rw [hn, pow_add, pow_mul, sq_sqrt hh₀, mul_pow]
      ring
    apply hk.trans (he.le.trans ?_)
    calc
      _ ≤ C*((9*D)*(t k)^2)^m*1*exp (-(d/2*t k)) := by
        have hx := exp_le_exp.mpr (neg_le_neg hES)
        gcongr
      _ = _ := by rw [mul_one,mul_pow,← pow_mul]; ring


/-- A remote observation on the wrong side forces zero likelihood when the
contact has at most half the sample mass, even for a very fast scale collapse. -/
theorem wrong_side_subcritical_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {z : ℝ} {i : Fin n}
    (hi : x i ≠ z) (hm : 2*NIGCollapse.multiplicity x z ≤ n)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0))
    (hμ : Tendsto μ l (𝓝 z))
    (hside : ∀ᶠ k in l, β k*(x i-μ k) ≤ 0)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  classical
  let m := NIGCollapse.multiplicity x z
  let d := |x i-z|/2
  let D := max (π⁻¹) (√(2*π))⁻¹
  have hD : 0 ≤ D := (by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _)
  have hd₀ : 0 < d := by dsimp [d]; exact div_pos (abs_pos.mpr (sub_ne_zero.mpr hi)) (by norm_num)
  obtain ⟨C,hC,hR⟩ := remote_upper x hα hδ hμ hp
  have hn : n-m = m+(n-2*m) := by dsimp [m] at *; omega
  have hsum : m+(n-m) = n := by dsimp [m] at *; omega
  have hu := tendsto_power_penalty hα (C*(2*D)^m) (d/2) (by positivity) n
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu ?_ ?_
  · filter_upwards [hp] with k hk
    exact prod_nonneg fun j _ ↦ density_nonneg hk.1 hk.2 _
  · have hdist := (tendsto_const_nhds.sub hμ (f := fun _ ↦ x i)).abs
    filter_upwards [hR,hp,hside,hα.eventually (eventually_ge_atTop (1:ℝ)),
      hδ.eventually (eventually_lt_nhds (lt_min zero_lt_one (by positivity : 0 < d/2))),
      hdist.eventually (eventually_gt_nhds (show d < |x i-z| by dsimp [d] at *; linarith))] with
      k hk hpar hsg hak hdk hdistk
    let Q := q (δ k) (z-μ k)
    let P := density (α k) (β k) (δ k) (z-μ k)
    let S := ∑ j ∈ univ.filter (fun j ↦ x j ≠ z), exponent (α k) (β k) (δ k) (x j-μ k)
    have hP : 0 ≤ P := density_nonneg hpar.1 hpar.2 _
    have hd := hpar.1
    have hα₀ := (abs_nonneg _).trans_lt hpar.2
    have hδ₁ := hdk.le.trans (min_le_left _ _)
    have hδ₂ := hdk.le.trans (min_le_right _ _)
    have hq := q_pos hd (z-μ k)
    have hroot : √(α k*δ k) ≤ α k := by
      rw [sqrt_le_left hα₀.le]
      nlinarith only [mul_le_mul_of_nonneg_left (hδ₁.trans hak) hα₀.le]
    have hraw : δ k*rawPeak (δ k) (α k*(δ k)^2) Q ≤ 2*α k :=
      (rawPeak_small_a_bound hα₀ hd).trans (by linarith only [hak,hroot])
    have hB : δ k*P ≤ (2*D)*α k := by
      let E := exponent (α k) (β k) (δ k) (z-μ k)
      have he : exp (-E) ≤ 1 :=
        exp_le_one_iff.mpr (neg_nonpos.mpr (exponent_nonneg hd hpar.2 _))
      have hpref := (prefactor_raw hα₀ hd hq).2
      have hpref₀ : 0 ≤ prefactor (α k) (δ k) Q :=
        (by
          have hz : 0 ≤ min (π⁻¹) (√(2*π))⁻¹ := le_min (by positivity) (by positivity)
          unfold rawPeak
          positivity : 0 ≤ min (π⁻¹) (√(2*π))⁻¹/2 * rawPeak (δ k) (α k*(δ k)^2) Q).trans
          (prefactor_raw hα₀ hd hq).1
      change δ k*(prefactor (α k) (δ k) Q*exp (-E)) ≤ _
      calc
        _ ≤ δ k*prefactor (α k) (δ k) Q := mul_le_mul_of_nonneg_left
          (by simpa only [mul_one] using mul_le_mul_of_nonneg_left he hpref₀) hd.le
        _ ≤ δ k*(D*rawPeak (δ k) (α k*(δ k)^2) Q) :=
          mul_le_mul_of_nonneg_left hpref hd.le
        _ = D*(δ k*rawPeak (δ k) (α k*(δ k)^2) Q) := by ring
        _ ≤ _ := by linarith only [mul_le_mul_of_nonneg_left hraw hD]
    have hγ : √((α k)^2-(β k)^2) ≤ α k := by
      rw [sqrt_le_left hα₀.le]
      linarith only [sq_nonneg (β k)]
    have hE : d/2*α k ≤ exponent (α k) (β k) (δ k) (x i-μ k) := by
      have hqᵢ := hdistk.le.trans (q_bounds hd (x i-μ k)).2.1
      have hpen := mul_le_mul_of_nonneg_left hqᵢ hα₀.le
      have htilt := (mul_le_mul_of_nonneg_left hγ hd.le).trans
        (mul_le_mul_of_nonneg_right hδ₂ hα₀.le)
      unfold exponent
      nlinarith only [hpen,htilt,hsg]
    have hES : d/2*α k ≤ S := hE.trans (single_le_sum
      (f := fun j ↦ exponent (α k) (β k) (δ k) (x j-μ k))
      (fun j _ ↦ exponent_nonneg hd hpar.2 _) (mem_filter.mpr ⟨mem_univ _,hi⟩))
    have hαroot : √(α k) ≤ α k := by
      rw [sqrt_le_left hα₀.le]
      simpa only [one_mul, sq] using mul_le_mul_of_nonneg_right hak hα₀.le
    have hδpow : (δ k)^(n-2*m) ≤ 1 := pow_le_one₀ hd.le hδ₁
    have he : C*P^m*(√(α k*(δ k)^2))^(n-m)*exp (-S) =
        C*((δ k)*P)^m*(√(α k))^(n-m)*(δ k)^(n-2*m)*exp (-S) := by
      rw [sqrt_mul hα₀.le,sqrt_sq hd.le,mul_pow,mul_pow,
        show (δ k)^(n-m) = (δ k)^m*(δ k)^(n-2*m) by rw [← pow_add, ← hn]]
      ring
    apply hk.trans (he.le.trans ?_)
    calc
      _ ≤ C*((2*D)*α k)^m*(α k)^(n-m)*1*exp (-(d/2*α k)) := by
        have hx := exp_le_exp.mpr (neg_le_neg hES)
        gcongr
      _ = _ := by
        rw [mul_one,mul_pow]
        have hpow : (α k)^m*(α k)^(n-m) = (α k)^n := by rw [← pow_add, hsum]
        calc
          _ = C*(2*D)^m*((α k)^m*(α k)^(n-m))*exp (-(d/2*α k)) := by ring
          _ = _ := by rw [hpow]

/-- An offset diverging in absolute value in the `h` chart has zero
normalized contact. -/
theorem large_a_escaping_offset_vanishes {ι : Type*} {l : Filter ι}
    {α β δ y : ι → ℝ}
    (hw : Tendsto (fun k ↦ |y k/(α k*(δ k)^2)|) l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (β k) (δ k) (y k)) l (𝓝 0) := by
  apply NIGFaces.scaled_face_vanish_at_infinite_offset hp
  have ht := tendsto_inv_atTop_zero.comp hw
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht ?_ ?_
  · filter_upwards [hp] with k hk
    have ha := (abs_nonneg _).trans_lt hk.2
    exact div_nonneg (by positivity) (q_pos hk.1 _).le
  · filter_upwards [hp,hw.eventually (eventually_gt_atTop (0:ℝ))] with k hk hwk
    have ha := (abs_nonneg _).trans_lt hk.2
    have hn : 0 < α k*(δ k)^2 := mul_pos ha (pow_pos hk.1 _)
    have hy : 0 < |y k| := by rwa [abs_div,abs_of_pos hn,div_pos_iff_of_pos_right hn] at hwk
    dsimp only [Function.comp_apply]
    rw [abs_div, abs_of_pos hn, inv_div]
    exact div_le_div_of_nonneg_left hn.le hy (q_bounds hk.1 _).2.1


private theorem density_split_penalty {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) (y : ℝ) :
    density α β δ y ≤
      ((1024*max (π⁻¹) (√(2*π))⁻¹)*(1+√(2*(α*δ^2)*(α-|β|)))^2/(α*δ^2)) *
        exp (-(exponent α β δ y/2)) := by
  let Q := q δ y
  let h := α*δ^2
  let t := α-|β|
  let Z := max (π⁻¹) (√(2*π))⁻¹
  have ha := (abs_nonneg _).trans_lt hb
  have hQ := q_pos hd y
  have hZ : 0 ≤ Z := (by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _)
  have ht : 0 < t := sub_pos.mpr hb
  have hc : |β/2| < α/2 := by rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)]; linarith
  have hE : exponent (α/2) (β/2) δ y = exponent α β δ y/2 := by
    have hg : √((α/2)^2-(β/2)^2) = √(α^2-β^2)/2 := by
      rw [show (α/2)^2-(β/2)^2 = (1/2:ℝ)^2*(α^2-β^2) by ring,
        sqrt_mul (sq_nonneg _), sqrt_sq (by norm_num)]
      ring
    unfold exponent
    rw [hg]
    ring
  have hP : prefactor α δ Q ≤ 4*prefactor (α/2) δ Q := by
    have h₁ := (prefactor_bounds ha hd hQ).2.2
    have h₂ := (prefactor_bounds (half_pos ha) hd hQ).1
    have hs : √(α*δ^2/(2*π*Q^3)) ≤ 2*√((α/2)*δ^2/(2*π*Q^3)) := by
      rw [← sqrt_sq (show (0:ℝ) ≤ 2 by norm_num), ← sqrt_mul (sq_nonneg (2:ℝ))]
      apply sqrt_le_sqrt
      nlinarith only [show 0 ≤ α*δ^2/(2*π*Q^3) by positivity,
        show (2:ℝ)^2*(α/2*δ^2/(2*π*Q^3)) = 2*(α*δ^2/(2*π*Q^3)) by ring]
    linarith only [h₁,h₂,hs,show 0 ≤ δ/(π*Q^2) by positivity]
  have hr : √(2*(α/2*δ^2)*(α/2-|β/2|)) ≤ √(2*h*t) := by
    rw [abs_div, abs_of_pos (by norm_num : (0:ℝ)<2)]
    rw [show α/2-|β|/2 = t/2 by dsimp [t]; ring]
    apply sqrt_le_sqrt
    have he : 2*(α/2*δ^2)*(t/2) = (2*h*t)/4 := by dsimp [h]; ring
    rw [he]
    linarith only [show 0 ≤ 2*h*t by dsimp [h]; positivity]
  have hHt : 4*density (α/2) (β/2) δ y ≤ (1024*Z)*(1+√(2*h*t))^2/h := by
    have he := mul_le_mul_of_nonneg_left (density_uniform_height hd hc y) (by norm_num : (0:ℝ) ≤ 4)
    refine he.trans ?_
    calc
      _ ≤ 4*((128*Z)*(1+√(2*h*t))^2/(α/2*δ^2)) := by gcongr
      _ = _ := by dsimp [h]; ring
  calc
    _ ≤ (4*density (α/2) (β/2) δ y)*exp (-(exponent α β δ y/2)) := by
      unfold density
      rw [hE]
      have he : exp (-(exponent α β δ y)) =
          exp (-(exponent α β δ y/2))*exp (-(exponent α β δ y/2)) := by
        rw [← exp_add]
        congr 1
        ring
      rw [he]
      refine (mul_le_mul_of_nonneg_right hP (mul_nonneg (exp_nonneg _) (exp_nonneg _))).trans_eq ?_
      ring
    _ ≤ _ := mul_le_mul_of_nonneg_right hHt (exp_nonneg _)

private theorem sample_split_penalty {n : ℕ} (x : Fin n → ℝ) {α β δ μ P J : ℝ}
    (hd : 0 < δ) (hb : |β| < α)
    (hP : (1024*max (π⁻¹) (√(2*π))⁻¹)*(1+√(2*(α*δ^2)*(α-|β|)))^2/(α*δ^2) ≤ P)
    (hJ : J ≤ ∑ i, exponent α β δ (x i-μ)) :
    likelihood x α β δ μ ≤ P^n*exp (-(J/2)) := by
  have ha := (abs_nonneg _).trans_lt hb
  have hZ : 0 ≤ max (π⁻¹) (√(2*π))⁻¹ := (by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _)
  have hP₀ : 0 ≤ P := (by positivity : 0 ≤
    (1024*max (π⁻¹) (√(2*π))⁻¹)*(1+√(2*(α*δ^2)*(α-|β|)))^2/(α*δ^2)).trans hP
  calc
    _ ≤ ∏ i, P*exp (-(exponent α β δ (x i-μ)/2)) := by
      apply Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg hd hb _)
      intro i _
      exact (density_split_penalty hd hb _).trans (mul_le_mul_of_nonneg_right hP (exp_nonneg _))
    _ = P^n*exp (-(∑ i, exponent α β δ (x i-μ))/2) := by
      simp only [prod_mul_distrib, prod_const, card_univ, Fintype.card_fin, ← exp_sum,
        sum_neg_distrib, ← sum_div, neg_div]
    _ ≤ _ := mul_le_mul_of_nonneg_left (exp_le_exp.mpr (by linarith)) (pow_nonneg hP₀ _)

private theorem bounded_radius_sum_penalty {n : ℕ} (x : Fin n → ℝ)
    {α β δ μ M : ℝ} {i j : Fin n} (hij : x i < x j)
    (hd : 0 < δ) (hb : |β| < α) (hδ : δ ≤ M) (hμ : |μ| ≤ M) (_hM : 0 < M) :
    (α*δ^2/(2*M+max |x i| |x j|)^3)*(x j-x i)^2/4 ≤
      ∑ a, exponent α β δ (x a-μ) := by
  classical
  let R := 2*M+max |x i| |x j|
  have hR : 0 < R := by dsimp [R]; linarith [(abs_nonneg (x i)).trans (le_max_left |x i| |x j|)]
  have ha := (abs_nonneg _).trans_lt hb
  have hcur (u : ℝ) (hu : u ∈ Icc (x i-μ) (x j-μ)) : α*δ^2/R^3 ≤ α*δ^2/(q δ u)^3 := by
    have hus : |u+μ| ≤ max |x i| |x j| := by
      apply abs_le.mpr
      exact ⟨by linarith only [hu.1,(neg_le_neg (le_max_left |x i| |x j|)).trans (neg_abs_le _)],
        by linarith only [hu.2,(le_abs_self (x j)).trans (le_max_right |x i| |x j|)]⟩
    have hU : |u| ≤ |u+μ|+|μ| := by
      have hh := abs_sub_le u (u+μ) 0
      rw [sub_zero, sub_zero, show u-(u+μ) = -μ by ring, abs_neg, add_comm |μ|] at hh
      exact hh
    have hq : q δ u ≤ R := by dsimp [R]; linarith only [(q_bounds hd u).2.2, hus,hU,hδ,hμ]
    exact div_le_div_of_nonneg_left (by positivity) (pow_pos (q_pos hd u) _)
      (pow_le_pow_left₀ (q_pos hd u).le hq _)
  have hc := exponent_midpoint (α := α) (β := β) hd (sub_le_sub_right hij.le μ) hcur
  have h₀ := exponent_nonneg hd hb (((x i-μ)+(x j-μ))/2)
  have hne : i ≠ j := by intro he; subst j; exact hij.false
  have hs := sum_le_sum_of_subset_of_nonneg (f := fun a ↦ exponent α β δ (x a-μ))
    (subset_univ ({i,j} : Finset (Fin n))) (fun a _ _ ↦ exponent_nonneg hd hb _)
  simp only [sum_insert (notMem_singleton.mpr hne),sum_singleton] at hs
  rw [show x j-μ-(x i-μ) = x j-x i by ring] at hc
  linarith only [hs,hc,h₀]

/-- At bounded scale and location, exploding `h` with bounded `t/h`
forces zero joint likelihood by the curvature bound. -/
theorem exploding_h_bounded_ratio_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ι → ℝ} {M T : ℝ}
    (hM : 0 < M) (hT : 0 ≤ T)
    (hbounded : ∀ᶠ k in l, δ k ≤ M ∧ |μ k| ≤ M)
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l atTop)
    (ht : ∀ᶠ k in l, (α k-|β k|)/(α k*(δ k)^2) ≤ T)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  let R := 2*M+max |x i| |x j|
  let G := √(2*T)
  let D := (1024*max (π⁻¹) (√(2*π))⁻¹)*(1+G)^2
  let e := (x j-x i)^2/(8*R^3)
  let h k := α k*(δ k)^2
  have hR : 0 < R := by dsimp [R]; linarith [(abs_nonneg (x i)).trans (le_max_left |x i| |x j|)]
  have he : 0 < e := by dsimp [e]; have := sub_pos.mpr hij; positivity
  have hG : 0 ≤ G := sqrt_nonneg _
  have hZ : 0 ≤ max (π⁻¹) (√(2*π))⁻¹ := (by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _)
  have hu := tendsto_power_penalty hh (D^n) e he n
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu ?_ ?_
  · filter_upwards [hp] with k hk
    exact prod_nonneg fun a _ ↦ density_nonneg hk.1 hk.2 _
  · filter_upwards [hp,hbounded,ht,hh.eventually (eventually_ge_atTop (1:ℝ))] with k hk hbd htk hhk
    have ha := (abs_nonneg _).trans_lt hk.2
    have hδ := hk.1
    have hh₀ : 0 < h k := by dsimp [h]; positivity
    have ht₀ := sub_pos.mpr hk.2
    have h1 : α k-|β k| ≤ T*h k := (div_le_iff₀ hh₀).1 htk
    have hv : √(2*h k*(α k-|β k|)) ≤ G*h k := by
      rw [sqrt_le_left (by positivity),mul_pow,show G^2 = 2*T from sq_sqrt (by positivity)]
      nlinarith only [mul_le_mul_of_nonneg_left h1 (show 0 ≤ 2*h k by positivity)]
    have hpref : (1024*max (π⁻¹) (√(2*π))⁻¹)*(1+√(2*(α k*(δ k)^2)*(α k-|β k|)))^2/
        (α k*(δ k)^2) ≤ D*h k := by
      have hv' : 1+√(2*h k*(α k-|β k|)) ≤ (1+G)*h k := by
        nlinarith only [hhk,hv]
      apply (div_le_iff₀ hh₀).2
      convert mul_le_mul_of_nonneg_left
        (pow_le_pow_left₀ (by positivity) hv' 2)
        (show 0 ≤ 1024*max (π⁻¹) (√(2*π))⁻¹ by positivity) using 1
      unfold D
      ring
    have hsum := bounded_radius_sum_penalty x hij hk.1 hk.2 hbd.1 hbd.2 hM
    have hsum' : 2*(e*h k) ≤ ∑ i, exponent (α k) (β k) (δ k) (x i-μ k) := by
      convert hsum using 1
      change 2*((x j-x i)^2/(8*R^3)*h k) = h k/R^3*(x j-x i)^2/4
      field_simp [hR.ne']
      ring
    refine (sample_split_penalty x hk.1 hk.2 hpref hsum').trans_eq ?_
    rw [mul_pow]
    congr 2
    ring


/-- If `h` stays bounded below and `t/h` diverges, the observation
away from the location forces zero joint likelihood. -/
theorem exploding_rate_ratio_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ι → ℝ} {h₀ : ℝ}
    (hh₀ : 0 < h₀) (hh : ∀ᶠ k in l, h₀ ≤ α k*(δ k)^2)
    (ht : Tendsto (fun k ↦ (α k-|β k|)/(α k*(δ k)^2)) l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  let h k := α k*(δ k)^2
  let t k := α k-|β k|
  let d := (x j-x i)/4
  let Z := max (π⁻¹) (√(2*π))⁻¹
  let M := 9216*Z/h₀
  have hd : 0 < d := by dsimp [d]; linarith
  have hZ : 0 ≤ Z := (by positivity : 0 ≤ π⁻¹).trans (le_max_left _ _)
  have ht' : Tendsto t l atTop := by
    refine tendsto_atTop_mono' l ?_ (ht.const_mul_atTop hh₀)
    filter_upwards [hh,hp] with k hhk hpk
    have hpos : 0 < h k := hh₀.trans_le hhk
    have ht₀ : 0 < t k := sub_pos.mpr hpk.2
    change h₀*(t k/h k) ≤ t k
    calc
      _ ≤ h k*(t k/h k) := mul_le_mul_of_nonneg_right hhk (by positivity)
      _ = _ := by field_simp
  have hu := tendsto_power_penalty ht' (M^n) (d/2) (by positivity) (2*n)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu ?_ ?_
  · filter_upwards [hp] with k hk
    exact prod_nonneg fun a _ ↦ density_nonneg hk.1 hk.2 _
  · filter_upwards [hp,hh,ht'.eventually (eventually_ge_atTop (1:ℝ)),
      ht.eventually (eventually_ge_atTop (max 1 (2/d^2)))] with k hk hhk ht₁ htk
    have hpos : 0 < h k := hh₀.trans_le hhk
    have ht₀ : 0 < t k := sub_pos.mpr hk.2
    have hD₁ : h k ≤ t k := by
      have hle : 1 ≤ t k/h k := (le_max_left _ _).trans htk
      simpa only [one_mul] using (le_div_iff₀ hpos).1 hle
    have hD₂ : 2*h k ≤ d^2*t k := by
      have hle : 2/d^2 ≤ t k/h k := (le_max_right _ _).trans htk
      have hl := (le_div_iff₀ hpos).1 hle
      have h' : 2*h k/(d^2) ≤ t k := by simpa only [div_mul_eq_mul_div] using hl
      exact (div_le_iff₀ (pow_pos hd _)).1 h' |>.trans_eq (mul_comm _ _)
    have hroot : √(2*h k*t k) ≤ d*t k := by
      rw [sqrt_le_left (by positivity)]
      nlinarith only [mul_le_mul_of_nonneg_right hD₂ ht₀.le]
    have hroot' : √(2*h k*t k) ≤ 2*t k := by
      rw [sqrt_le_left (by positivity)]
      nlinarith only [mul_le_mul_of_nonneg_right hD₁ ht₀.le, sq_nonneg (t k)]
    have hpref : (1024*Z)*(1+√(2*h k*t k))^2/h k ≤ M*(t k)^2 := by
      have hp1 : 1+√(2*h k*t k) ≤ 3*t k := by linarith only [hroot',ht₁]
      calc
        _ ≤ (1024*Z)*(3*t k)^2/h₀ := by gcongr
        _ = _ := by dsimp [M]; ring
    have hsome : ∃ a : Fin n, 2*d ≤ |x a-μ k| := by
      by_cases hv : 2*d ≤ |x i-μ k|
      · exact ⟨i,hv⟩
      · refine ⟨j,?_⟩
        have htr := abs_sub_le (x j) (μ k) (x i)
        rw [abs_of_pos (sub_pos.mpr hij), abs_sub_comm (μ k) (x i)] at htr
        dsimp [d] at *
        linarith only [lt_of_not_ge hv,htr]
    obtain ⟨a,ha⟩ := hsome
    have hpen := (exponent_side_bounds hk.1 hk.2 (x a-μ k)).1
    change t k*|x a-μ k|-√(2*h k*t k) ≤ _ at hpen
    have hE : d*t k ≤ exponent (α k) (β k) (δ k) (x a-μ k) := by
      nlinarith only [hpen,hroot,mul_le_mul_of_nonneg_left ha ht₀.le]
    have hsum : d*t k ≤ ∑ i, exponent (α k) (β k) (δ k) (x i-μ k) := hE.trans
      (single_le_sum (f := fun i ↦ exponent (α k) (β k) (δ k) (x i-μ k))
        (fun i _ ↦ exponent_nonneg hk.1 hk.2 _) (mem_univ a))
    refine (sample_split_penalty x hk.1 hk.2 hpref hsum).trans_eq ?_
    rw [mul_pow, ← pow_mul]
    congr 2
    ring


/-- The normalized bounded-shape collapse likelihood in equation (2),
valid at any atom multiplicity and without bounding the scaled offset. -/
theorem bounded_shape_collapse_normalized {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {a b z : ℝ} (ha : 0 ≤ a)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    let m := NIGCollapse.multiplicity x z
    Tendsto (fun k ↦ (δ k)^m*(1+((z-μ k)/δ k)^2)^m*
      likelihood x (α k) (β k) (δ k) (μ k)/(δ k)^(n-m)) l
      (𝓝 ((1/π)^m*∏ i ∈ univ.filter (fun i ↦ x i ≠ z), remoteHalf a b (x i-z))) := by
  classical
  let m := NIGCollapse.multiplicity x z
  let J := univ.filter (fun i ↦ x i = z)
  let K := univ.filter (fun i ↦ x i ≠ z)
  let A k := 1+((z-μ k)/δ k)^2
  let D k i := density (α k) (β k) (δ k) (x i-μ k)
  let F k i := if x i = z then δ k*A k*D k i else D k i/δ k
  let N i := if x i = z then 1/π else remoteHalf a b (x i-z)
  have hF (i : Fin n) : Tendsto (fun k ↦ F k i) l (𝓝 (N i)) := by
    by_cases hi : x i = z
    · simpa [F,N,A,D,hi] using half_contact_factors ha hα hβ hδ hμ hp (x i)
    · simpa [F,N,D,hi] using half_contact_factors ha hα hβ hδ hμ hp (x i)
  have hN : (∏ i, N i) = (1/π)^m*∏ i ∈ K, remoteHalf a b (x i-z) := by
    rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
    congr 1
    · exact (prod_congr rfl fun i hi ↦ ite_eq_left (mem_filter.mp hi).2).trans
        (prod_const _)
    · exact prod_congr rfl fun i hi ↦ ite_eq_right (mem_filter.mp hi).2
  have h := tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ hF i
  rw [hN] at h
  refine h.congr ?_
  intro k
  have h₁ : (∏ i ∈ J, F k i) = (δ k*A k)^m*∏ i ∈ J, D k i := by
    calc
      _ = ∏ i ∈ J, δ k*A k*D k i :=
        prod_congr rfl fun i hi ↦ ite_eq_left (mem_filter.mp hi).2
      _ = _ := by rw [prod_mul_distrib,prod_const]; rfl
  have h₂ : (∏ i ∈ K, F k i) = (∏ i ∈ K, D k i)/(δ k)^(n-m) := by
    calc
      _ = ∏ i ∈ K, D k i/δ k :=
        prod_congr rfl fun i hi ↦ ite_eq_right (mem_filter.mp hi).2
      _ = _ := by
        have hK : K.card = n-m := card_remote x z
        simp only [prod_div_distrib,prod_const,hK]
  rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
  change (∏ i ∈ J, F k i)*(∏ i ∈ K, F k i) = (δ k)^m*(A k)^m*(∏ i, D k i)/(δ k)^(n-m)
  rw [h₁,h₂,mul_pow, ← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z) (D k)]
  ring


/-- In either concentrating chart every point away from the limiting atom
has vanishing density. -/
theorem concentrating_density_vanishes_away {ι : Type*} {l : Filter ι}
    {α β δ μ : ι → ℝ} {x z : ℝ} (hx : x ≠ z)
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hchart : (∃ a ≥ 0, ∃ b : ℝ, Tendsto α l (𝓝 a) ∧ Tendsto β l (𝓝 b)) ∨
      (Tendsto α l atTop ∧ Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))) :
    Tendsto (fun k ↦ density (α k) (β k) (δ k) (x-μ k)) l (𝓝 0) := by
  rcases hchart with ⟨a,ha,b,hα,hβ⟩ | ⟨hα,hh⟩
  · have h := half_contact_factors ha hα hβ hδ hμ hp x
    rw [ite_eq_right hx] at h
    have h := h.mul hδ
    rw [mul_zero] at h
    refine h.congr' ?_
    filter_upwards [hp] with k hk
    exact div_mul_cancel₀ _ hk.1.ne'
  · simpa only [likelihood, Finset.prod_const, Finset.card_univ, Fintype.card_fin,pow_one]
      using large_shape_no_atom_vanishes (fun _ : Fin 1 ↦ x) (by decide) (fun _ ↦ hx)
        hα hδ hμ hh hp

end
end UnivariateML.NIG2Contact
end
