module

public import Mathlib.Algebra.Order.BigOperators.GroupWithZero.Finset
public import UnivariateML.Generic.NIGBessel
public import UnivariateML.Family.NIGExponent

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Explicit concentrating paths for the NIG likelihood

## Deviations

The extreme witness uses the report's fixed-`a` held-location path with
`a = 1` and `h = r²`. It is also available in the free-location model.
-/

@[expose] public section

namespace UnivariateML.NIGCollapse

open Finset Real Filter
open scoped Topology
open UnivariateML.NIGExponent UnivariateML.NIGBessel

noncomputable section

def density (α β δ y : ℝ) : ℝ :=
  prefactor α δ (q δ y) * exp (-exponent α β δ y)

def likelihood {n : ℕ} (x : Fin n → ℝ) (α β δ μ : ℝ) : ℝ :=
  ∏ i, density α β δ (x i-μ)

def multiplicity {n : ℕ} (x : Fin n → ℝ) (z : ℝ) : ℕ :=
  (univ.filter fun i ↦ x i = z).card

private theorem qpos {δ : ℝ} (hδ : 0 < δ) (y : ℝ) : 0 < q δ y := by
  unfold q
  positivity

private theorem q_bounds {δ : ℝ} (hδ : 0 < δ) (y : ℝ) :
    |y| ≤ q δ y ∧ q δ y ≤ δ+|y| := by
  unfold q
  constructor
  · calc
      |y| = √(y^2) := (sqrt_sq_eq_abs y).symm
      _ ≤ _ := sqrt_le_sqrt (le_add_of_nonneg_left (sq_nonneg δ))
  · rw [sqrt_le_left (by positivity)]
    nlinarith only [sq_abs y, mul_nonneg hδ.le (abs_nonneg y)]

private theorem density_lower {α β δ : ℝ} (hα : 0 < α) (hδ : 0 < δ)
    (y : ℝ) :
    δ/(π*(q δ y)^2)*exp (-exponent α β δ y) ≤ density α β δ y ∧
    √(α*δ^2/(2*π*(q δ y)^3))*exp (-exponent α β δ y) ≤ density α β δ y := by
  have hq := qpos hδ y
  let D := δ/(π*(q δ y)^2)
  have hD : 0 ≤ D := by dsimp [D]; positivity
  have hs := scaled_small_bounds (mul_pos hα hq).le
  have hj := scaled_jensen_bounds (mul_pos hα hq)
  have hH : √(α*δ^2/(2*π*(q δ y)^3)) = D*(√π/2*√(2*(α*q δ y))) := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
    dsimp [D]
    rw [← sq, mul_pow, mul_pow, div_pow, div_pow, sq_sqrt pi_pos.le,
      sq_sqrt (by positivity : 0 ≤ 2*(α*q δ y))]
    field_simp [pi_ne_zero, hq.ne']
  unfold density
  have he : prefactor α δ (q δ y) = D*scaled (α*q δ y) := by
    unfold prefactor D
    ring
  rw [he, hH]
  exact ⟨mul_le_mul_of_nonneg_right (by
    simpa only [mul_one] using mul_le_mul_of_nonneg_left hs.1 hD) (exp_nonneg _),
    mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hj.1 hD) (exp_nonneg _)⟩

private theorem product_diverges {n : ℕ} (x : Fin n → ℝ) (z : ℝ)
    (F : ℝ → Fin n → ℝ) (C : Fin n → ℝ) (k : ℕ)
    (hC : ∀ i, 0 < C i) (hm : n < (k+1)*multiplicity x z)
    (hF : ∀ r, 0 < r → r < 1 → ∀ i,
      C i*(if x i = z then (r^k)⁻¹ else r) ≤ F r i)
    (B : ℝ) : ∃ r ∈ Set.Ioo (0:ℝ) 1, B < ∏ i, F r i := by
  classical
  let m := multiplicity x z
  let D := ∏ i, C i
  have hD : 0 < D := prod_pos (fun i _ ↦ hC i)
  let r := min (1/2) (D/(|B|+1))
  have hr : 0 < r := lt_min (by norm_num) (by positivity)
  have hr1 : r < 1 := (min_le_left _ _).trans_lt (by norm_num)
  have hrB : B < D/r := by
    have h : r*(|B|+1) ≤ D := (le_div_iff₀ (show 0 < |B|+1 by positivity)).1 (min_le_right _ _)
    have h' : |B|+1 ≤ D/r := (le_div_iff₀ hr).2 (by linarith only [h])
    linarith only [h', le_abs_self B]
  have hcard : (univ.filter fun i ↦ x i ≠ z).card = n-m := by
    have h := card_filter_add_card_filter_not (s := (univ : Finset (Fin n)))
      (fun i ↦ x i = z)
    simp only [card_univ, Fintype.card_fin] at h
    change multiplicity x z + _ = n at h
    change _ = n-m
    change m + (univ.filter fun i ↦ x i ≠ z).card = n at h
    omega
  have hmn : m ≤ n := by
    unfold m multiplicity
    simpa using (card_filter_le (s := (univ : Finset (Fin n))) (fun i ↦ x i = z))
  have hdiff : n-m+1 ≤ k*m := by
    change n < (k+1)*m at hm
    rw [add_mul, one_mul] at hm
    omega
  refine ⟨r, ⟨hr, hr1⟩, hrB.trans_le ?_⟩
  calc
    D/r ≤ D*((r^k)⁻¹^m*r^(n-m)) := by
      apply mul_le_mul_of_nonneg_left _ hD.le
      rw [inv_pow, ← pow_mul, inv_mul_eq_div]
      rw [← one_div, div_le_div_iff₀ hr (pow_pos hr _), one_mul, ← pow_succ]
      exact pow_le_pow_of_le_one hr.le hr1.le hdiff
    _ = ∏ i, C i*(if x i = z then (r^k)⁻¹ else r) := by
      rw [prod_mul_distrib]
      congr 1
      rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
      congr 1
      · exact ((prod_congr rfl (fun i hi ↦ ite_eq_left (mem_filter.mp hi).2)).trans (prod_const _)).symm
      · rw [← hcard]
        exact ((prod_congr rfl (fun i hi ↦ ite_eq_right (mem_filter.mp hi).2)).trans
          (prod_const _)).symm
    _ ≤ _ := prod_le_prod₀ (fun i _ ↦ mul_nonneg (hC i).le (by split <;> positivity))
      (fun i _ ↦ hF r hr hr1 i)

theorem half_mass_collapse {n : ℕ} (x : Fin n → ℝ) (z α β : ℝ)
    (hβ : |β| < α) (hm : n < 2*multiplicity x z) (B : ℝ) :
    ∃ δ ∈ Set.Ioo (0:ℝ) 1, B < likelihood x α β δ z := by
  classical
  have ha := (abs_nonneg β).trans_lt hβ
  let C (i : Fin n) :=
    exp (-(α*(1+|x i-z|)+|β| * |x i-z|))/(π*(1+|x i-z|)^2)
  apply product_diverges x z (fun r i ↦ density α β r (x i-z)) C 1
    (fun i ↦ by dsimp [C]; positivity) hm
  intro r hr hr1 i
  let y := x i-z
  have hq := qpos hr y
  have hqu : q r y ≤ 1+|y| := (q_bounds hr y).2.trans (by linarith)
  have hb : -(β*y) ≤ |β| * |y| := by
    rw [← abs_mul]
    exact neg_le_abs _
  have he : exponent α β r y ≤ α*(1+|y|)+|β| * |y| := by
    unfold exponent
    linarith only [mul_le_mul_of_nonneg_left hqu ha.le,
      mul_nonneg hr.le (sqrt_nonneg (α^2-β^2)), hb]
  have hE : exp (-(α*(1+|y|)+|β| * |y|)) ≤ exp (-exponent α β r y) :=
    exp_le_exp.mpr (neg_le_neg he)
  have hf := (mul_le_mul_of_nonneg_left hE
    (show 0 ≤ r/(π*(q r y)^2) by positivity)).trans ((density_lower ha hr y).1)
  refine le_trans ?_ hf
  dsimp [C]
  by_cases hi : x i = z
  · have hy : y = 0 := sub_eq_zero.mpr hi
    simp only [ite_eq_left hi, pow_one]
    change exp (-(α*(1+|y|)+|β| * |y|))/(π*(1+|y|)^2)*r⁻¹ ≤ _
    rw [hy, abs_zero, q, add_zero, zero_pow (by decide : 2 ≠ 0), add_zero,
      sqrt_sq hr.le]
    field_simp [hr.ne', pi_ne_zero]
    ring_nf
    exact le_rfl
  · rw [ite_eq_right hi]
    change exp (-(α*(1+|y|)+|β| * |y|))/(π*(1+|y|)^2)*r ≤ _
    rw [show ∀ e Q : ℝ, e/(π*Q^2)*r = r/(π*Q^2)*e by intros; ring]
    apply mul_le_mul_of_nonneg_right _ (exp_nonneg _)
    apply div_le_div_of_nonneg_left hr.le (by positivity)
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hq.le hqu _) pi_pos.le

theorem extreme_mass_collapse {n : ℕ} (x : Fin n → ℝ) (z s : ℝ)
    (hs : s = 1 ∨ s = -1) (hx : ∀ i, 0 ≤ s*(x i-z))
    (hm : n < 3*multiplicity x z) (B : ℝ) :
    ∃ r ∈ Set.Ioo (0:ℝ) 1, |s*((r^2)⁻¹-r^2)| < (r^2)⁻¹ ∧
      B < likelihood x (r^2)⁻¹ (s*((r^2)⁻¹-r^2)) (r^2) z := by
  classical
  have hsabs : |s| = 1 := by rcases hs with rfl | rfl <;> norm_num
  let C (i : Fin n) := if x i = z then exp (-1)/π else
    √((2*π*(1+|x i-z|)^3)⁻¹)*exp (-(|x i-z|⁻¹+|x i-z|))
  have hC (i : Fin n) : 0 < C i := by
    dsimp [C]
    split <;> positivity
  have hparam (r : ℝ) (hr : 0 < r) (hr1 : r < 1) :
      |s*((r^2)⁻¹-r^2)| < (r^2)⁻¹ := by
    have h : r^2 < 1 := by nlinarith only [mul_pos hr (sub_pos.mpr hr1), hr1]
    have hh : 1 < (r^2)⁻¹ := by
      rw [← one_div, lt_div_iff₀ (by positivity), one_mul]
      exact h
    rw [abs_mul, hsabs, one_mul, abs_of_pos (sub_pos.mpr (h.trans hh))]
    exact sub_lt_self _ (by positivity)
  obtain ⟨r, hr, hB⟩ := product_diverges x z
    (fun r i ↦ density (r^2)⁻¹ (s*((r^2)⁻¹-r^2)) (r^2) (x i-z)) C 2 hC hm
    (by
      intro r hr hr1 i
      let h := r^2
      let α := h⁻¹
      let β := s*(α-h)
      let y := x i-z
      let d := |y|
      have hh : 0 < h := by dsimp [h]; positivity
      have hh1 : h < 1 := by
        dsimp [h]
        nlinarith only [mul_pos hr (sub_pos.mpr hr1), hr1]
      have ha : 0 < α := inv_pos.mpr hh
      have hq := qpos hh y
      have hqu := (q_bounds hh y).2.trans (show h+d ≤ 1+d by linarith)
      have hl := density_lower (β := β) ha hh y
      by_cases hi : x i = z
      · have hy : y = 0 := sub_eq_zero.mpr hi
        have hq0 : q h y = h := by rw [hy]; simp [q, sqrt_sq hh.le]
        have he : exponent α β h y ≤ 1 := by
          unfold exponent
          rw [hq0, hy, mul_zero, sub_zero, inv_mul_cancel₀ hh.ne']
          exact sub_le_self _ (by positivity)
        change C i*(if x i = z then h⁻¹ else r) ≤ density α β h y
        simp only [C, ite_eq_left hi]
        apply le_trans _ hl.1
        rw [hq0, show exp (-1)/π*h⁻¹ = h/(π*h^2)*exp (-1) by
          field_simp [hh.ne', pi_ne_zero]]
        exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (by linarith)) (by positivity)
      · have hy : y ≠ 0 := sub_ne_zero.mpr hi
        have hd : 0 < d := abs_pos.mpr hy
        have hsd : s*y = d := by
          rcases hs with hss | hss
          · have hp := hx i
            change 0 ≤ s*y at hp
            rw [hss, one_mul] at hp ⊢
            exact (abs_of_nonneg hp).symm
          · have hp := hx i
            change 0 ≤ s*y at hp
            rw [hss, neg_one_mul] at hp ⊢
            exact (abs_of_nonpos (by linarith)).symm
        have hb : β*y = (α-h)*d := by dsimp only [β]; linear_combination (α-h)*hsd
        have hq2 : (q h y)^2 = h^2+d^2 := by
          unfold q
          rw [sq_sqrt (by positivity), sq_abs]
        have hp : 0 < q h y+d := add_pos hq hd
        have hqd : α*(q h y-d) = h/(q h y+d) := by
          dsimp only [α]
          field_simp [hh.ne', hp.ne']
          linear_combination hq2
        have he : exponent α β h y ≤ d⁻¹+d := by
          have heq : exponent α β h y = α*(q h y-d)+h*d-h*√(α^2-β^2) := by
            unfold exponent
            rw [hb]
            ring
          rw [heq, hqd]
          have hdiv : h/(q h y+d) ≤ d⁻¹ := by
            rw [← one_div, div_le_div_iff₀ hp hd, one_mul]
            nlinarith only [mul_le_mul_of_nonneg_right hh1.le hd.le, hq]
          linarith only [hdiv, mul_le_mul_of_nonneg_right hh1.le hd.le,
            mul_nonneg hh.le (sqrt_nonneg (α^2-β^2))]
        change C i*(if x i = z then h⁻¹ else r) ≤ density α β h y
        simp only [C, ite_eq_right hi]
        apply le_trans _ hl.2
        rw [show α*h^2 = h by dsimp only [α]; field_simp [hh.ne']]
        have hrad : h*(2*π*(1+d)^3)⁻¹ ≤ h/(2*π*(q h y)^3) := by
          rw [← div_eq_mul_inv]
          apply div_le_div_of_nonneg_left hh.le (by positivity)
          exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hq.le hqu 3) (by positivity)
        have hsqrt := sqrt_le_sqrt hrad
        rw [sqrt_mul hh.le, show √h = r by exact sqrt_sq hr.le] at hsqrt
        rw [show √((2*π*(1+d)^3)⁻¹)*exp (-(d⁻¹+d))*r =
          (r*√((2*π*(1+d)^3)⁻¹))*exp (-(d⁻¹+d)) by ring]
        exact mul_le_mul hsqrt (exp_le_exp.mpr (by linarith)) (exp_nonneg _) (sqrt_nonneg _))
    B
  exact ⟨r, hr, hparam r hr.1 hr.2, hB⟩

theorem constant_collapse {n : ℕ} (hn : 0 < n) (z α β : ℝ)
    (hβ : |β| < α) (B : ℝ) :
    ∃ δ ∈ Set.Ioo (0:ℝ) 1, B < likelihood (fun _ : Fin n ↦ z) α β δ z := by
  apply half_mass_collapse _ _ _ _ hβ _ B
  simp [multiplicity]
  omega

theorem two_level_unbounded {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {a b : ℝ}
    (hab : a < b) (hx : ∀ i, x i = a ∨ x i = b) (B : ℝ) :
    ∃ α β δ μ : ℝ, 0 < δ ∧ |β| < α ∧ B < likelihood x α β δ μ := by
  classical
  have hp : multiplicity x a + multiplicity x b = n := by
    have h := card_filter_add_card_filter_not (s := (univ : Finset (Fin n)))
      (fun i ↦ x i = a)
    have he : (univ.filter fun i ↦ x i ≠ a) = univ.filter (fun i ↦ x i = b) := by
      ext i
      simp only [mem_filter, mem_univ, true_and]
      exact ⟨fun h ↦ (hx i).resolve_left h, fun h e ↦ hab.ne (e.symm.trans h)⟩
    rw [he] at h
    simpa [multiplicity] using h
  by_cases hm : n < 3*multiplicity x a
  · obtain ⟨r, hr, hf, hB⟩ := extreme_mass_collapse x a 1 (Or.inl rfl)
      (fun i ↦ by rcases hx i with h | h <;> rw [h] <;> linarith) hm B
    exact ⟨_, _, _, _, sq_pos_of_pos hr.1, hf, hB⟩
  · have hm' : n < 3*multiplicity x b := by omega
    obtain ⟨r, hr, hf, hB⟩ := extreme_mass_collapse x b (-1) (Or.inr rfl)
      (fun i ↦ by rcases hx i with h | h <;> rw [h, neg_one_mul] <;> linarith) hm' B
    exact ⟨_, _, _, _, sq_pos_of_pos hr.1, hf, hB⟩

theorem constant_fixed_scale_unbounded {n : ℕ} (hn : 0 < n) (z μ : ℝ)
    {δ : ℝ} (hd : 0 < δ) (B : ℝ) :
    ∃ α β : ℝ, |β| < α ∧ B < likelihood (fun _ : Fin n ↦ z) α β δ μ := by
  let y := z-μ
  let Q := q δ y
  have hQ : 0 < Q := qpos hd y
  have hQ2 : Q^2 = δ^2+y^2 := sq_sqrt (by positivity)
  let M := |B|+1
  have hM : 0 < M := by dsimp [M]; positivity
  let α := M^2*(2*π*Q^3)/δ^2
  let β := α*y/Q
  have hα : 0 < α := by dsimp [α]; positivity
  have hy : |y| < Q := by
    by_contra! h
    have hp := pow_le_pow_left₀ hQ.le h 2
    nlinarith only [hp, hQ2, sq_abs y, sq_pos_of_pos hd]
  have hβ : |β| < α := by
    dsimp [β]
    rw [abs_div, abs_mul, abs_of_pos hα, abs_of_pos hQ, div_lt_iff₀ hQ]
    exact mul_lt_mul_of_pos_left hy hα
  have hg : √(α^2-β^2) = α*δ/Q := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
    dsimp only [β]
    field_simp [hQ.ne']
    linear_combination -hQ2
  have he : exponent α β δ y = 0 := by
    unfold exponent
    rw [hg]
    dsimp only [β]
    change α*Q-α*y/Q*y-δ*(α*δ/Q) = 0
    field_simp [hQ.ne']
    linear_combination α*hQ2
  have hl := (density_lower (β := β) hα hd y).2
  rw [he, neg_zero, exp_zero, mul_one] at hl
  have hrad : α*δ^2/(2*π*Q^3) = M^2 := by
    dsimp only [α]
    field_simp [hd.ne', hQ.ne', pi_ne_zero]
  change √(α*δ^2/(2*π*Q^3)) ≤ density α β δ y at hl
  rw [hrad, sqrt_sq hM.le] at hl
  refine ⟨α,β,hβ,?_⟩
  simp only [likelihood, prod_const, card_univ, Fintype.card_fin]
  exact (show B < M by dsimp [M]; linarith [le_abs_self B]).trans_le
    (hl.trans (le_self_pow₀ (by dsimp [M] at hl; linarith [abs_nonneg B]) hn.ne'))

theorem constant_fixed_scale_tilt_unbounded {n : ℕ} (hn : 0 < n) (z β : ℝ)
    {δ : ℝ} (hd : 0 < δ) (B : ℝ) :
    ∃ α : ℝ, |β| < α ∧ B < likelihood (fun _ : Fin n ↦ z) α β δ z := by
  let M := |B|+1
  let T := M*exp (δ*|β|)
  have hM : 0 < M := by dsimp [M]; positivity
  have hT : 0 < T := mul_pos hM (exp_pos _)
  let α := |β|+1+2*π*δ*T^2
  have hβ : |β| < α := by dsimp [α]; linarith [show 0 ≤ 2*π*δ*T^2 by positivity]
  have hα := (abs_nonneg β).trans_lt hβ
  have hg : α-|β| ≤ √(α^2-β^2) := by
    rw [le_sqrt (sub_nonneg.mpr hβ.le) (by
      nlinarith only [pow_le_pow_left₀ (abs_nonneg β) hβ.le 2, sq_abs β])]
    nlinarith only [mul_nonneg (abs_nonneg β) (sub_nonneg.mpr hβ.le), sq_abs β]
  have he : exponent α β δ 0 ≤ δ*|β| := by
    simp only [exponent, q, zero_pow (by decide : 2 ≠ 0),
      add_zero, sqrt_sq hd.le, mul_zero, sub_zero]
    nlinarith only [mul_le_mul_of_nonneg_left hg hd.le]
  have hl := (density_lower (β := β) hα hd 0).2
  have hQ : q δ 0 = δ := by simp [q, sqrt_sq hd.le]
  rw [hQ] at hl
  have hrad : T^2 ≤ α*δ^2/(2*π*δ^3) := by
    rw [le_div_iff₀ (by positivity)]
    dsimp only [α]
    nlinarith only [mul_nonneg (abs_nonneg β) (sq_nonneg δ), sq_nonneg δ]
  have hl' := (mul_le_mul (sqrt_le_sqrt hrad) (exp_le_exp.mpr (neg_le_neg he))
    (exp_nonneg _) (sqrt_nonneg _)).trans hl
  rw [sqrt_sq hT.le, show T*exp (-(δ*|β|)) = M by
    dsimp only [T]; rw [mul_assoc, ← exp_add, add_neg_cancel, exp_zero, mul_one]] at hl'
  refine ⟨α,hβ,?_⟩
  simp only [likelihood, sub_self, prod_const, card_univ, Fintype.card_fin]
  exact (show B < M by dsimp [M]; linarith [le_abs_self B]).trans_le
    (hl'.trans (le_self_pow₀ (by dsimp [M] at hl'; linarith [abs_nonneg B]) hn.ne'))

/-- The remote coefficient, continuous at the Cauchy endpoint `α = 0`. -/
def remoteHalf (α β y : ℝ) : ℝ :=
  scaled (α*|y|)/(π*|y|^2)*exp (-(α*|y|-β*y))

private theorem exp_tendsto {ι : Type*} {l : Filter ι} {f : ι → ℝ} {a : ℝ}
    (h : Tendsto f l (𝓝 a)) : Tendsto (fun k ↦ exp (f k)) l (𝓝 (exp a)) :=
  continuous_exp.continuousAt.tendsto.comp h

private theorem scaled_tendsto {ι : Type*} {l : Filter ι} {f : ι → ℝ} {a : ℝ}
    (ha : 0 ≤ a) (hf : Tendsto f l (𝓝 a)) (hp : ∀ᶠ k in l, 0 ≤ f k) :
    Tendsto (fun k ↦ scaled (f k)) l (𝓝 (scaled a)) :=
  (scaled_continuousOn a ha).tendsto.comp (tendsto_nhdsWithin_iff.mpr ⟨hf,hp⟩)

theorem half_contact_factors {ι : Type*} {l : Filter ι} {α β δ μ : ι → ℝ}
    {a b z : ℝ} (ha : 0 ≤ a) (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) (x : ℝ) :
    (if x = z then
      Tendsto (fun k ↦ δ k*(1+((z-μ k)/δ k)^2)*density (α k) (β k) (δ k) (z-μ k))
        l (𝓝 (1/π))
    else
      Tendsto (fun k ↦ density (α k) (β k) (δ k) (x-μ k)/δ k)
        l (𝓝 (remoteHalf a b (x-z)))) := by
  classical
  let y (k : ι) := x-μ k
  let Q (k : ι) := q (δ k) (y k)
  let E (k : ι) := exponent (α k) (β k) (δ k) (y k)
  have hy : Tendsto y l (𝓝 (x-z)) := tendsto_const_nhds.sub hμ
  have hQ : Tendsto Q l (𝓝 |x-z|) := by
    simpa only [Q, q, zero_pow (by decide : 2 ≠ 0), zero_add, sqrt_sq_eq_abs] using
      ((hδ.pow 2).add (hy.pow 2)).sqrt
  have hE : Tendsto E l (𝓝 (a*|x-z|-b*(x-z))) := by
    have hh := (hα.mul hQ).sub (hβ.mul hy) |>.sub
      (hδ.mul (((hα.pow 2).sub (hβ.pow 2)).sqrt))
    simpa only [E, exponent, zero_mul, sub_zero] using hh
  have hA := hα.mul hQ
  have hp : ∀ᶠ k in l, 0 ≤ α k*Q k := hparam.mono fun k hk ↦
    mul_nonneg ((abs_nonneg _).trans hk.2.le) (sqrt_nonneg _)
  have hsc := scaled_tendsto (mul_nonneg ha (abs_nonneg _)) hA hp
  have hex := exp_tendsto hE.neg
  by_cases hx : x = z
  · subst x
    rw [ite_eq_left rfl]
    have h' : Tendsto (fun k ↦ scaled (α k*Q k)/π*exp (-E k)) l (𝓝 (1/π)) := by
      have hsc' := hsc.div_const π
      simpa only [sub_self, abs_zero, mul_zero, sub_zero, scaled_zero, neg_zero,
        exp_zero, mul_one] using hsc'.mul hex
    refine h'.congr' ?_
    filter_upwards [hparam] with k hk
    have hQ2 : Q k^2 = (δ k)^2+(z-μ k)^2 := sq_sqrt (by positivity)
    have hQp : 0 < Q k := qpos hk.1 _
    change scaled (α k*Q k)/π*exp (-E k) =
      δ k*(1+((z-μ k)/δ k)^2)*
        (δ k*scaled (α k*Q k)/(π*(Q k)^2)*exp (-E k))
    field_simp [hk.1.ne', hQp.ne', pi_ne_zero]
    linear_combination scaled (α k*Q k)*hQ2
  · rw [ite_eq_right hx]
    have hy' := abs_pos.mpr (sub_ne_zero.mpr hx)
    have h' := (hsc.div ((hQ.pow 2).const_mul π) (by positivity)).mul hex
    change Tendsto _ l (𝓝 (remoteHalf a b (x-z))) at h'
    refine h'.congr' ?_
    filter_upwards [hparam] with k hk
    have hQp : 0 < Q k := qpos hk.1 _
    change scaled (α k*Q k)/(π*(Q k)^2)*exp (-E k) =
      (δ k*scaled (α k*Q k)/(π*(Q k)^2)*exp (-E k))/δ k
    field_simp [hk.1.ne', hQp.ne', pi_ne_zero]

theorem density_eq_normalized {α β δ y : ℝ} (ha : 0 < α) (hd : 0 < δ) :
    density α β δ y =
      √(α*δ^2/(2*π*(q δ y)^3))*exp (-exponent α β δ y)*normalized (α*q δ y) := by
  let Q := q δ y
  have hQ := qpos hd y
  have hB : 0 < √π/2*√(2*(α*Q)) := by positivity
  have hD : √(α*δ^2/(2*π*Q^3)) =
      (δ/(π*Q^2))*(√π/2*√(2*(α*Q))) := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
    rw [← sq, mul_pow, mul_pow, div_pow, div_pow, sq_sqrt pi_pos.le,
      sq_sqrt (by positivity : 0 ≤ 2*(α*Q))]
    field_simp [pi_ne_zero, hQ.ne']
  let S := scaled (α*Q)
  let C := √π/2*√(2*(α*Q))
  let e := exp (-exponent α β δ y)
  change δ*S/(π*Q^2)*e = √(α*δ^2/(2*π*Q^3))*e*(S/C)
  rw [hD]
  change δ*S/(π*Q^2)*e = (δ/(π*Q^2)*C)*e*(S/C)
  have hC : C ≠ 0 := hB.ne'
  calc
    _ = δ/(π*Q^2)*e*S := by ring
    _ = _ := by
      rw [show δ/(π*Q^2)*C*e*(S/C) = δ/(π*Q^2)*e*(C*(S/C)) by ring]
      rw [mul_div_cancel₀ _ hC]

theorem density_reflect (α β δ y : ℝ) : density α (-β) δ (-y) = density α β δ y := by
  simp only [density, exponent, q, neg_sq, neg_mul_neg]

private theorem gamma_scaled {α t δ : ℝ} (hδ : 0 < δ) :
    δ*√(α^2-(α-t)^2) = √(2*(α*δ^2)*t-δ^2*t^2) := by
  calc
    _ = √(δ^2*(α^2-(α-t)^2)) := by rw [sqrt_mul (sq_nonneg δ), sqrt_sq hδ.le]
    _ = _ := by congr 1; ring

private theorem right_exponent {α t δ y : ℝ} (hδ : 0 < δ) (hy : 0 < y) :
    exponent α (α-t) δ y = (α*δ^2)/(q δ y+y)+t*y-
      √(2*(α*δ^2)*t-δ^2*t^2) := by
  have hQ : 0 < q δ y+y := add_pos (qpos hδ y) hy
  have hQ2 : (q δ y)^2 = δ^2+y^2 := sq_sqrt (by positivity)
  unfold exponent
  rw [gamma_scaled hδ]
  field_simp [hQ.ne']
  linear_combination α*hQ2

/-- The normalized factor at an observation strictly on the favored side,
including the one-third collapse (`h₀ = 0`) and regular IG/Lévy (`h₀ > 0`). -/
theorem favored_side_factor {ι : Type*} {l : Filter ι} {α δ t y : ι → ℝ}
    {h₀ t₀ d : ℝ} (hd : 0 < d) (hα : Tendsto α l atTop)
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 h₀)) (hy : Tendsto y l (𝓝 d))
    (hparam : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ density (α k) (α k-t k) (δ k) (y k)/√(α k*(δ k)^2))
      l (𝓝 (√(1/(2*π*d^3))*exp (-(h₀/(2*d)+t₀*d-√(2*h₀*t₀))))) := by
  let Q k := q (δ k) (y k)
  let h k := α k*(δ k)^2
  have hQ : Tendsto Q l (𝓝 d) := by
    simpa only [Q, q, zero_pow (by decide : 2 ≠ 0), zero_add, sqrt_sq hd.le] using
      ((hδ.pow 2).add (hy.pow 2)).sqrt
  have hz : Tendsto (fun k ↦ α k*Q k) l atTop :=
    hα.atTop_mul_pos hd hQ
  have hE : Tendsto (fun k ↦ h k/(Q k+y k)+t k*y k-
      √(2*h k*t k-(δ k)^2*(t k)^2))
      l (𝓝 (h₀/(2*d)+t₀*d-√(2*h₀*t₀))) := by
    have he := (hh.div (hQ.add hy) (by positivity)).add (ht.mul hy)
    have hg := (((hh.const_mul 2).mul ht).sub ((hδ.pow 2).mul (ht.pow 2))).sqrt
    simpa only [h, Pi.div_apply, zero_pow (by decide : 2 ≠ 0), zero_mul, sub_zero, ← two_mul] using he.sub hg
  have hP : Tendsto (fun k ↦ √(1/(2*π*(Q k)^3))) l (𝓝 (√(1/(2*π*d^3)))) :=
    (tendsto_const_nhds.div ((hQ.pow 3).const_mul (2*π)) (by positivity)).sqrt
  have hlim := (hP.mul (exp_tendsto hE.neg)).mul (normalized_tendsto_one.comp hz)
  rw [mul_one] at hlim
  apply hlim.congr'
  filter_upwards [hparam, hα.eventually_gt_atTop (0:ℝ), hy.eventually
    (Ioi_mem_nhds hd)] with k hk hak hyk
  have hp : 0 < h k := by dsimp only [h]; positivity
  have hQk := qpos hk (y k)
  dsimp only [Function.comp_apply]
  rw [density_eq_normalized hak hk, right_exponent hk hyk,
    sqrt_div hp.le, sqrt_div (by norm_num : (0:ℝ) ≤ 1), sqrt_one]
  let P := √(2*π*(Q k)^3)
  let e := exp (-(h k/(Q k+y k)+t k*y k-√(2*h k*t k-(δ k)^2*(t k)^2)))
  let J := normalized (α k*Q k)
  change 1/P*e*J = (√(h k)/P)*e*J/√(h k)
  have hP' : P ≠ 0 := by dsimp [P]; positivity
  field_simp [hP', (sqrt_pos.2 hp).ne']

/-- Critical one-third peak at finite nonzero `a` and finite scaled offset. -/
theorem third_finite_contact_factor {ι : Type*} {l : Filter ι} {α δ t y : ι → ℝ}
    {a u t₀ : ℝ} (ha : 0 < a)
    (hA : Tendsto (fun k ↦ α k*δ k) l (𝓝 a))
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hu : Tendsto (fun k ↦ y k/δ k) l (𝓝 u)) (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ (α k*(δ k)^2)*density (α k) (α k-t k) (δ k) (y k))
      l (𝓝 (a^2/(π*√(1+u^2))*K1 (a*√(1+u^2))*exp (a*u))) := by
  let A k := α k*δ k
  let U k := y k/δ k
  let Q u := √(1+u^2)
  let H k := α k*(δ k)^2
  have hH : Tendsto H l (𝓝 0) := by
    have he : H = fun k ↦ A k*δ k := funext fun i ↦ by dsimp only [H,A]; ring
    rw [he]
    simpa only [mul_zero] using hA.mul hδ
  have hQ : Tendsto (fun k ↦ Q (U k)) l (𝓝 (Q u)) :=
    ((hu.pow 2).const_add 1).sqrt
  have hQp : 0 < Q u := by dsimp only [Q]; positivity
  have hApos : ∀ᶠ k in l, 0 < A k := hA.eventually (Ioi_mem_nhds ha)
  have hS := scaled_tendsto (mul_pos ha hQp).le (hA.mul hQ)
    (hApos.mono fun k hk ↦ mul_nonneg (le_of_lt hk) (sqrt_nonneg _))
  have he : Tendsto (fun k ↦ A k*Q (U k)-A k*U k+δ k*t k*U k-
      √(2*H k*t k-(δ k)^2*(t k)^2)) l (𝓝 (a*Q u-a*u)) := by
    have h := ((hA.mul hQ).sub (hA.mul hu)).add ((hδ.mul ht).mul hu) |>.sub
      (((hH.const_mul 2).mul ht).sub ((hδ.pow 2).mul (ht.pow 2))).sqrt
    simpa only [mul_zero, zero_mul, add_zero, sub_zero, sqrt_zero,
      zero_pow (by decide : 2 ≠ 0)] using h
  have hp := hA.div ((hQ.pow 2).const_mul π) (by positivity)
  have hlim := (hp.mul hS).mul (exp_tendsto he.neg)
  have hval : a/(π*(Q u)^2)*scaled (a*Q u)*exp (-(a*Q u-a*u)) =
      a^2/(π*√(1+u^2))*K1 (a*√(1+u^2))*exp (a*u) := by
    change _ = a^2/(π*Q u)*K1 (a*Q u)*exp (a*u)
    rw [K1, neg_sub, sub_eq_add_neg, add_comm (a*u), exp_add]
    field_simp [ha.ne', hQp.ne', pi_ne_zero]
  rw [hval] at hlim
  apply hlim.congr'
  filter_upwards [hδpos] with k hk
  have hQk : 0 < Q (U k) := by dsimp only [Q]; positivity
  have hq : q (δ k) (y k) = δ k*Q (U k) := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (mul_pos hk hQk)).2
    rw [← sq, mul_pow, sq_sqrt (by positivity : 0 ≤ 1+(U k)^2)]
    dsimp only [U]
    field_simp [hk.ne']
  have hE : exponent (α k) (α k-t k) (δ k) (y k) =
      A k*Q (U k)-A k*U k+δ k*t k*U k-
        √(2*H k*t k-(δ k)^2*(t k)^2) := by
    unfold exponent
    rw [gamma_scaled hk,hq]
    dsimp only [A,U,H]
    field_simp [hk.ne']
    ring
  rw [density, prefactor, hE, hq]
  change A k/(π*(Q (U k))^2)*scaled (A k*Q (U k))*_ =
    H k*(δ k*scaled (α k*(δ k*Q (U k)))/(π*(δ k*Q (U k))^2)*_)
  rw [← mul_assoc (α k) (δ k), show α k*δ k = A k from rfl]
  dsimp only [H,A]
  field_simp [hk.ne', hQk.ne', pi_ne_zero]

/-- Critical one-third peak at infinite `a` and positive offset in `h` units. -/
theorem third_large_contact_factor {ι : Type*} {l : Filter ι} {α δ t y : ι → ℝ}
    {w t₀ : ℝ} (hw : 0 < w)
    (hA : Tendsto (fun k ↦ α k*δ k) l atTop)
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hy : Tendsto (fun k ↦ y k/(α k*(δ k)^2)) l (𝓝 w))
    (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ (α k*(δ k)^2)*density (α k) (α k-t k) (δ k) (y k))
      l (𝓝 (√(1/(2*π*w^3))*exp (-(1/(2*w))))) := by
  let H k := α k*(δ k)^2
  let A k := α k*δ k
  let W k := y k/H k
  let R k := √((A k)⁻¹^2+(W k)^2)
  have hR : Tendsto R l (𝓝 w) := by
    have h := (((tendsto_inv_atTop_zero.comp hA).pow 2).add (hy.pow 2)).sqrt
    simpa only [R,A,W,H,Function.comp_apply,zero_pow (by decide : 2 ≠ 0), zero_add, sqrt_sq hw.le] using h
  have harg : Tendsto (fun k ↦ (A k*A k)*R k) l atTop :=
    (hA.atTop_mul_atTop₀ hA).atTop_mul_pos hw hR
  have hP : Tendsto (fun k ↦ √(1/(2*π*(R k)^3))) l (𝓝 (√(1/(2*π*w^3)))) :=
    (tendsto_const_nhds.div ((hR.pow 3).const_mul (2*π)) (by positivity)).sqrt
  have hE : Tendsto (fun k ↦ 1/(R k+W k)+t k*H k*W k-
      √(2*H k*t k-(δ k)^2*(t k)^2)) l (𝓝 (1/(2*w))) := by
    have hconst : Tendsto (fun _ : ι ↦ (1:ℝ)) l (𝓝 1) := tendsto_const_nhds
    have h := (hconst.div (hR.add hy) (by positivity)).add
      ((ht.mul hh).mul hy) |>.sub
        (((hh.const_mul 2).mul ht).sub ((hδ.pow 2).mul (ht.pow 2))).sqrt
    simpa only [H,W,Pi.div_apply,mul_zero, zero_mul, add_zero, sub_zero, sqrt_zero,
      zero_pow (by decide : 2 ≠ 0), ← two_mul] using h
  have hlim := (hP.mul (exp_tendsto hE.neg)).mul (normalized_tendsto_one.comp harg)
  rw [mul_one] at hlim
  apply hlim.congr'
  filter_upwards [hδpos, hA.eventually_gt_atTop (0:ℝ), hy.eventually (Ioi_mem_nhds hw)]
    with k hk hAk hWk
  have ha : 0 < α k := pos_of_mul_pos_left hAk hk.le
  have hH : 0 < H k := by dsimp only [H]; positivity
  have hW : 0 < W k := hWk
  have hRk : 0 < R k := by dsimp only [R]; positivity
  have hyk : y k = H k*W k := by dsimp only [W]; field_simp [hH.ne']
  have hq : q (δ k) (y k) = H k*R k := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (mul_pos hH hRk)).2
    rw [← sq, mul_pow, show (R k)^2 = (A k)⁻¹^2+(W k)^2 from sq_sqrt (by positivity)]
    dsimp only [H,A,W]
    field_simp [ha.ne', hk.ne']
  have hb : α k*(H k*R k) = (A k*A k)*R k := by dsimp only [H,A]; ring
  have hX : 0 < y k := hyk ▸ mul_pos hH hW
  have he : H k/(H k*R k+y k) = 1/(R k+W k) := by
    rw [hyk, ← mul_add, div_mul_cancel_left₀ hH.ne', one_div]
  have hs : H k*√(H k/(2*π*(H k*R k)^3)) = √(1/(2*π*(R k)^3)) := by
    calc
      _ = √((H k)^2)*√(H k/(2*π*(H k*R k)^3)) := by rw [sqrt_sq hH.le]
      _ = _ := by
        rw [← sqrt_mul (sq_nonneg (H k))]
        congr 1
        field_simp [hH.ne', hRk.ne', pi_ne_zero]
  dsimp only [Function.comp_apply]
  rw [density_eq_normalized ha hk, right_exponent hk hX, hq, hb]
  change _ = H k*(√(H k/(2*π*(H k*R k)^3))*exp
    (-(H k/(H k*R k+y k)+t k*y k-√(2*H k*t k-(δ k)^2*(t k)^2)))*_)
  rw [he, show t k*y k = t k*H k*W k by rw [hyk]; ring]
  rw [← hs]
  ring

/-- The finite-product step for the critical mass laws. The contact factors
are multiplied by `r^k`, and remote factors divided by `r`. -/
theorem critical_product_limit {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) (z : ℝ) (k : ℕ) {r : ι → ℝ}
    (hr : ∀ᶠ j in l, 0 < r j) (hm : n = (k+1)*multiplicity x z)
    (F : ι → Fin n → ℝ) (L : Fin n → ℝ)
    (hF : ∀ i, Tendsto (fun j ↦ if x i = z then (r j)^k*F j i else F j i/r j)
      l (𝓝 (L i))) :
    Tendsto (fun j ↦ ∏ i, F j i) l (𝓝 (∏ i, L i)) := by
  classical
  let G (j : ι) (i : Fin n) := if x i = z then (r j)^k*F j i else F j i/r j
  have hh (S : Finset (Fin n)) :
      Tendsto (fun j ↦ ∏ i ∈ S, G j i) l (𝓝 (∏ i ∈ S, L i)) := by
    induction S using Finset.induction_on with
    | empty => simpa using tendsto_const_nhds
    | insert i S hi ih =>
      simpa only [prod_insert hi] using (hF i).mul ih
  apply (hh univ).congr'
  filter_upwards [hr] with j hj
  let m := multiplicity x z
  have hcard : (univ.filter fun i ↦ x i ≠ z).card = k*m := by
    have h := card_filter_add_card_filter_not (s := (univ : Finset (Fin n)))
      (fun i ↦ x i = z)
    simp only [card_univ, Fintype.card_fin] at h
    change m + (univ.filter fun i ↦ x i ≠ z).card = n at h
    have hp : n = k*m+m := by
      change n = (k+1)*m at hm
      simpa only [add_mul, one_mul] using hm
    omega
  have hG : G j = fun i ↦ (if x i = z then (r j)^k else (r j)⁻¹)*F j i := by
    funext i
    by_cases hi : x i = z <;> simp [G, hi, div_eq_mul_inv, mul_comm]
  rw [hG, prod_mul_distrib]
  have hP : (∏ i, if x i = z then (r j)^k else (r j)⁻¹) = 1 := by
    rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
    have h₁ : (∏ i ∈ univ.filter (fun i ↦ x i = z),
        if x i = z then (r j)^k else (r j)⁻¹) = ((r j)^k)^m :=
      (prod_congr rfl fun i hi ↦ ite_eq_left (mem_filter.mp hi).2).trans (prod_const _)
    have h₂ : (∏ i ∈ univ.filter (fun i ↦ x i ≠ z),
        if x i = z then (r j)^k else (r j)⁻¹) = ((r j)⁻¹)^(k*m) := by
      rw [← hcard]
      exact (prod_congr rfl fun i hi ↦ ite_eq_right (mem_filter.mp hi).2).trans (prod_const _)
    rw [h₁,h₂,← pow_mul,inv_pow,mul_inv_cancel₀ (pow_ne_zero _ hj.ne')]
  rw [hP, one_mul]

theorem half_contact_likelihood {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α β δ μ : ι → ℝ} {a b z : ℝ} (hm : n = 2*multiplicity x z)
    (ha : 0 ≤ a) (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 0)) (hμ : Tendsto μ l (𝓝 z))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ (1+((z-μ k)/δ k)^2)^(multiplicity x z)*
      likelihood x (α k) (β k) (δ k) (μ k)) l
      (𝓝 ((1/π)^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), remoteHalf a b (x i-z))) := by
  classical
  let A k := 1+((z-μ k)/δ k)^2
  let D k i := density (α k) (β k) (δ k) (x i-μ k)
  let F k i := (if x i = z then A k else 1)*D k i
  let L i := if x i = z then 1/π else remoteHalf a b (x i-z)
  have hlim := critical_product_limit x z 1 (hparam.mono fun _ h ↦ h.1) hm F L (by
    intro i
    have h := half_contact_factors ha hα hβ hδ hμ hparam (x i)
    by_cases hi : x i = z
    · rw [ite_eq_left hi] at h
      simpa only [ite_eq_left hi, pow_one, F,D,L,A,← mul_assoc, hi, ite_true] using h
    · simp only [ite_eq_right hi, F,D,L,one_mul] at *
      exact h)
  have hprod : (∏ i, L i) = (1/π)^(multiplicity x z)*
      ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), remoteHalf a b (x i-z) := by
    rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
    congr 1
    · exact (prod_congr rfl fun i hi ↦ ite_eq_left (mem_filter.mp hi).2).trans
        (prod_const _)
    · exact prod_congr rfl fun i hi ↦ ite_eq_right (mem_filter.mp hi).2
  rw [hprod] at hlim
  apply hlim.congr
  intro k
  change (∏ i, (if x i = z then A k else 1)*D k i) = (A k)^_*(∏ i, D k i)
  rw [prod_mul_distrib]
  congr 1
  rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
  have h1 : (∏ i ∈ univ.filter (fun i ↦ x i = z), if x i = z then A k else 1) =
      (A k)^(multiplicity x z) :=
    (prod_congr rfl fun i hi ↦ ite_eq_left (mem_filter.mp hi).2).trans (prod_const _)
  have h2 : (∏ i ∈ univ.filter (fun i ↦ x i ≠ z), if x i = z then A k else 1) = 1 :=
    (prod_congr rfl fun i hi ↦ ite_eq_right (mem_filter.mp hi).2).trans prod_const_one
  rw [h1,h2,mul_one]

def thirdRemote (t d : ℝ) : ℝ := √(1/(2*π*d^3))*exp (-(t*d))

private theorem third_contact_likelihood_of_peak {ι : Type*} {l : Filter ι}
    {n : ℕ} (x : Fin n → ℝ) {α δ t μ : ι → ℝ} {z t₀ M : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z)
    (hα : Tendsto α l atTop) (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (hδpos : ∀ᶠ k in l, 0 < δ k)
    (hpeak : Tendsto (fun k ↦ (α k*(δ k)^2)*
      density (α k) (α k-t k) (δ k) (z-μ k)) l (𝓝 M)) :
    Tendsto (fun k ↦ likelihood x (α k) (α k-t k) (δ k) (μ k)) l
      (𝓝 (M^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote t₀ (x i-z))) := by
  classical
  let r k := √(α k*(δ k)^2)
  let F k i := density (α k) (α k-t k) (δ k) (x i-μ k)
  let L i := if x i = z then M else thirdRemote t₀ (x i-z)
  have hr : ∀ᶠ k in l, 0 < r k := by
    filter_upwards [hδpos,hα.eventually_gt_atTop (0:ℝ)] with k hd ha
    exact sqrt_pos.2 (by positivity)
  have hlim := critical_product_limit x z 2 hr hm F L (by
    intro i
    by_cases hi : x i = z
    · simp only [ite_eq_left hi, F,L,hi,ite_true]
      apply hpeak.congr'
      filter_upwards [hδpos,hα.eventually_gt_atTop (0:ℝ)] with k hd ha
      rw [show (r k)^2 = α k*(δ k)^2 from sq_sqrt (by positivity)]
    · simp only [ite_eq_right hi, F,L]
      have hd : 0 < x i-z := sub_pos.mpr (lt_of_le_of_ne (hside i) (Ne.symm hi))
      have hy : Tendsto (fun k ↦ x i-μ k) l (𝓝 (x i-z)) := tendsto_const_nhds.sub hμ
      simpa only [thirdRemote,r,zero_div,zero_add,zero_mul,mul_zero,sqrt_zero,sub_zero] using
        favored_side_factor hd hα hδ ht hh hy hδpos)
  have hprod : (∏ i, L i) = M^(multiplicity x z)*
      ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote t₀ (x i-z) := by
    rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
    congr 1
    · exact (prod_congr rfl fun i hi ↦ ite_eq_left (mem_filter.mp hi).2).trans
        (prod_const _)
    · exact prod_congr rfl fun i hi ↦ ite_eq_right (mem_filter.mp hi).2
  rw [hprod] at hlim
  exact hlim

theorem third_finite_contact_likelihood {ι : Type*} {l : Filter ι}
    {n : ℕ} (x : Fin n → ℝ) {α δ t μ : ι → ℝ} {z a u t₀ : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z) (ha : 0 < a)
    (hα : Tendsto α l atTop) (hA : Tendsto (fun k ↦ α k*δ k) l (𝓝 a))
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hμ : Tendsto μ l (𝓝 z)) (hu : Tendsto (fun k ↦ (z-μ k)/δ k) l (𝓝 u))
    (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ likelihood x (α k) (α k-t k) (δ k) (μ k)) l
      (𝓝 ((a^2/(π*√(1+u^2))*K1 (a*√(1+u^2))*exp (a*u))^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote t₀ (x i-z))) := by
  have hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0) := by
    have h := (hA.mul hδ)
    rw [mul_zero] at h
    apply h.congr
    intro k
    ring
  exact third_contact_likelihood_of_peak x hside hm hα hδ ht hμ hh hδpos
    (third_finite_contact_factor ha hA hδ ht hu hδpos)

theorem third_large_contact_likelihood {ι : Type*} {l : Filter ι}
    {n : ℕ} (x : Fin n → ℝ) {α δ t μ : ι → ℝ} {z w t₀ : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z) (hw : 0 < w)
    (hα : Tendsto α l atTop) (hA : Tendsto (fun k ↦ α k*δ k) l atTop)
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hμ : Tendsto μ l (𝓝 z)) (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 0))
    (hw' : Tendsto (fun k ↦ (z-μ k)/(α k*(δ k)^2)) l (𝓝 w))
    (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ likelihood x (α k) (α k-t k) (δ k) (μ k)) l
      (𝓝 ((√(1/(2*π*w^3))*exp (-(1/(2*w))))^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote t₀ (x i-z))) :=
  third_contact_likelihood_of_peak x hside hm hα hδ ht hμ hh hδpos
    (third_large_contact_factor hw hA hh hδ ht hw' hδpos)

/-- The free-location construction attains the sharp one-third contact value. -/
theorem sharp_third_contact_path {n : ℕ} (x : Fin n → ℝ) {z : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z) :
    (∀ᶠ a : ℝ in atTop, 0 < (a⁻¹)^2 ∧ |a^3-a⁻¹| < a^3) ∧
    Tendsto (fun a : ℝ ↦ likelihood x (a^3) (a^3-a⁻¹) ((a⁻¹)^2) (z-a⁻¹/3))
      atTop (𝓝 ((√(27*exp (-3)/(2*π)))^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote 0 (x i-z))) := by
  have hp : ∀ᶠ a : ℝ in atTop, 1 < a := eventually_gt_atTop 1
  have ha : ∀ᶠ a : ℝ in atTop, 0 < a := hp.mono fun _ h ↦ zero_lt_one.trans h
  have hinv : Tendsto (fun a : ℝ ↦ a⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
  have hd : Tendsto (fun a : ℝ ↦ (a⁻¹)^2) atTop (𝓝 0) := by
    simpa only [zero_pow (by decide : 2 ≠ 0)] using hinv.pow 2
  constructor
  · filter_upwards [hp] with a ha'
    have hap : 0 < a := zero_lt_one.trans ha'
    have hx : a⁻¹ < 1 := by
      rw [← one_div, div_lt_iff₀ hap, one_mul]
      exact ha'
    have hy := pow_lt_pow_left₀ ha' zero_le_one (by decide : 3 ≠ 0)
    have hz : a⁻¹ < a^3 := hx.trans (by simpa only [one_pow] using hy)
    rw [abs_of_pos (sub_pos.mpr hz)]
    exact ⟨sq_pos_of_pos (inv_pos.mpr hap), sub_lt_self _ (inv_pos.mpr hap)⟩
  · have h₁ : Tendsto (fun a : ℝ ↦ a^3) atTop atTop := tendsto_pow_atTop (by decide)
    have hA : Tendsto (fun a : ℝ ↦ a^3*(a⁻¹)^2) atTop atTop := by
      refine tendsto_id.congr' ?_
      filter_upwards [ha] with a h
      dsimp only [id_eq]
      field_simp [h.ne']
    have hH : Tendsto (fun a : ℝ ↦ a^3*((a⁻¹)^2)^2) atTop (𝓝 0) := by
      refine tendsto_inv_atTop_zero.congr' ?_
      filter_upwards [ha] with a h
      field_simp [h.ne']
    have hμ : Tendsto (fun a : ℝ ↦ z-a⁻¹/3) atTop (𝓝 z) := by
      simpa only [zero_div,sub_zero] using
        tendsto_const_nhds.sub (tendsto_inv_atTop_zero.div_const (3:ℝ))
    have hw : Tendsto (fun a : ℝ ↦ (z-(z-a⁻¹/3))/(a^3*((a⁻¹)^2)^2))
        atTop (𝓝 (1/3)) := by
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [ha] with a h
      field_simp [h.ne']
      ring
    have h := third_large_contact_likelihood x hside hm (by norm_num : (0:ℝ)<1/3)
      h₁ hA hd tendsto_inv_atTop_zero hμ hH hw
      (ha.mono fun _ h ↦ sq_pos_of_pos (inv_pos.mpr h))
    have he : √(1/(2*π*(1/3)^3))*exp (-(1/(2*(1/3:ℝ)))) =
        √(27*exp (-3)/(2*π)) := by
      have hs : exp (-(1/(2*(1/3:ℝ)))) = √(exp (-3)) := by
        symm
        apply (sqrt_eq_iff_mul_self_eq_of_pos (exp_pos _)).2
        rw [← exp_add]
        norm_num
      rw [hs, ← sqrt_mul (by positivity)]
      congr 1
      ring
    rwa [he] at h

theorem likelihood_reflect {n : ℕ} (x : Fin n → ℝ) (α β δ μ : ℝ) :
    likelihood (fun i ↦ -x i) α (-β) δ (-μ) = likelihood x α β δ μ := by
  unfold likelihood
  apply prod_congr rfl
  intro i _
  rw [show -x i - -μ = -(x i-μ) by ring, density_reflect]

theorem held_third_contact_path {n : ℕ} (x : Fin n → ℝ) {z a : ℝ}
    (hside : ∀ i, z ≤ x i) (hm : n = 3*multiplicity x z) (ha : 0 < a) :
    (∀ᶠ r : ℝ in atTop, 0 < (a*r)⁻¹ ∧ |a^2*r-r⁻¹| < a^2*r) ∧
    Tendsto (fun r : ℝ ↦ likelihood x (a^2*r) (a^2*r-r⁻¹) ((a*r)⁻¹) z)
      atTop (𝓝 ((a^2*K1 a/π)^(multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote 0 (x i-z))) := by
  have hR : Tendsto id (atTop : Filter ℝ) atTop := tendsto_id
  have hD := (hR.const_mul_atTop ha).inv_tendsto_atTop
  have hα := hR.const_mul_atTop (sq_pos_of_pos ha)
  have hA : Tendsto (fun r : ℝ ↦ a^2*r*(a*r)⁻¹) atTop (𝓝 a) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with r hr
    field_simp [ha.ne', hr.ne']
  have hp : ∀ᶠ r : ℝ in atTop, 0 < (a*r)⁻¹ ∧ |a^2*r-r⁻¹| < a^2*r := by
    filter_upwards [eventually_gt_atTop (1:ℝ), hα.eventually_gt_atTop (1:ℝ)] with r hr hα'
    have hr' := zero_lt_one.trans hr
    have hl : r⁻¹ < 1 := by rw [← one_div,div_lt_iff₀ hr',one_mul]; exact hr
    have ha' : 1 < a^2*r := hα'
    rw [abs_of_pos (sub_pos.mpr (hl.trans ha'))]
    exact ⟨inv_pos.mpr (mul_pos ha hr'), sub_lt_self _ (inv_pos.mpr hr')⟩
  refine ⟨hp,?_⟩
  have hU : Tendsto (fun r : ℝ ↦ (z-z)/(a*r)⁻¹) atTop (𝓝 0) := by simp
  have h := third_finite_contact_likelihood x hside hm ha hα hA hD
    tendsto_inv_atTop_zero tendsto_const_nhds hU (hp.mono fun _ p ↦ p.1)
  have he : a^2/(π*√(1+(0:ℝ)^2))*K1 (a*√(1+(0:ℝ)^2))*exp (a*0) =
      a^2*K1 a/π := by
    simp only [zero_pow (by decide : 2 ≠ 0),add_zero,sqrt_one,mul_one,mul_zero,exp_zero]
    ring
  rwa [he] at h

end
end UnivariateML.NIGCollapse
end
