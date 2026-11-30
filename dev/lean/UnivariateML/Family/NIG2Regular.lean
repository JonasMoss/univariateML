module

public import UnivariateML.Family.NIGNormalFace
public import UnivariateML.Family.NIGFaces
public import Mathlib.Topology.Instances.EReal.Lemmas
public import Mathlib.Topology.Sequences

import Mathlib.Tactic

set_option linter.style.header false

/-! Curvature bounds for nondegenerate competitive NIG traces. -/

@[expose] public section

namespace UnivariateML.NIG2Regular

open Real Set Filter Finset
open scoped Topology BigOperators
open UnivariateML.NIGBessel UnivariateML.NIGExponent UnivariateML.NIGCollapse

noncomputable section

private theorem qsq (δ y : ℝ) : (q δ y)^2 = δ^2+y^2 := sq_sqrt (by positivity)

private theorem qpos {δ : ℝ} (hd : 0 < δ) (y : ℝ) : 0 < q δ y := by
  unfold q
  positivity

private theorem abs_le_q (δ y : ℝ) : |y| ≤ q δ y := by
  unfold q
  rw [le_sqrt (abs_nonneg _) (by positivity), sq_abs]
  nlinarith [sq_nonneg δ]

private theorem scale_le_q {δ : ℝ} (hd : 0 < δ) (y : ℝ) : δ ≤ q δ y := by
  unfold q
  rw [le_sqrt hd.le (by positivity)]
  nlinarith [sq_nonneg y]

private theorem q_triangle (δ u v : ℝ) : q δ (u+v) ≤ q δ u+|v| := by
  unfold q at ⊢
  rw [sqrt_le_left (by positivity)]
  change δ^2+(u+v)^2 ≤ (q δ u+|v|)^2
  have h := abs_le_q δ u
  have huv : u*v ≤ |u| * |v| := by rw [← abs_mul]; exact le_abs_self _
  nlinarith only [qsq δ u, sq_abs v, huv, mul_le_mul_of_nonneg_right h (abs_nonneg v)]

private theorem radius_comparison {ι : Type*} {l : Filter ι} {δ μ : ι → ℝ}
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop) (M : ℝ) :
    ∀ᶠ k in l, ∀ y : ℝ, |y| ≤ M →
      q (δ k) (μ k)/2 ≤ q (δ k) (y-μ k) ∧
      q (δ k) (y-μ k) ≤ 2*q (δ k) (μ k) := by
  filter_upwards [hQ.eventually (eventually_ge_atTop (2*M))] with k hk
  intro y hy
  have h₁ := q_triangle (δ k) (-μ k) y
  have h₂ := q_triangle (δ k) (y-μ k) (-y)
  have he₁ : q (δ k) (-μ k) = q (δ k) (μ k) := by simp [q]
  have he₂ : q (δ k) ((y-μ k)+(-y)) = q (δ k) (μ k) := by
    rw [show (y-μ k)+(-y) = -μ k by ring, he₁]
  rw [add_comm (-μ k), ← sub_eq_add_neg, he₁] at h₁
  rw [he₂, abs_neg] at h₂
  constructor <;> linarith [sqrt_nonneg ((δ k)^2+(μ k)^2)]

private theorem pref_nonneg {α δ y : ℝ} (ha : 0 < α) (hd : 0 < δ) :
    0 ≤ prefactor α δ (q δ y) :=
  (by positivity : 0 ≤ (δ/(π*(q δ y)^2)+√(α*δ^2/(2*π*(q δ y)^3)))/2).trans
    (prefactor_bounds ha hd (qpos hd y)).1

private theorem radius_prefactor {α δ μ x : ℝ} (ha : 0 < α) (hd : 0 < δ)
    (hq : q δ μ/2 ≤ q δ (x-μ)) :
    prefactor α δ (q δ (x-μ)) ≤
      √((4/π)*(α*δ^2/(q δ μ)^3)+6/(π*(q δ μ)^2)) := by
  let Q := q δ μ
  let V := q δ (x-μ)
  have hQ := qpos hd μ
  have hV := qpos hd (x-μ)
  have hδ := scale_le_q hd μ
  have hq' : Q ≤ 2*V := by change Q/2 ≤ V at hq; linarith
  refine (prefactor_bounds ha hd hV).2.1.trans (sqrt_le_sqrt (add_le_add ?_ ?_))
  · have h := pow_le_pow_left₀ hQ.le hq' 3
    have hdiv : α*δ^2/(2*π*V^3) ≤ α*δ^2/(2*π*(Q/2)^3) :=
      div_le_div_of_nonneg_left (by positivity) (by positivity) (by gcongr)
    convert hdiv using 1
    ring
  · have h1 : 3*δ^2/(8*π*V^4) ≤ 3*Q^2/(8*π*V^4) := by gcongr
    have h2 : 3*Q^2/(8*π*V^4) ≤ 3*Q^2/(8*π*(Q/2)^4) := by
      exact div_le_div_of_nonneg_left (by positivity) (by positivity) (by gcongr)
    refine h1.trans (h2.trans_eq ?_)
    change 3*Q^2/(8*π*(Q/2)^4) = 6/(π*Q^2)
    field_simp [hQ.ne']
    ring

private theorem likelihood_factorization {n : ℕ} (x : Fin n → ℝ) (α β δ μ : ℝ) :
    likelihood x α β δ μ =
      (∏ i, prefactor α δ (q δ (x i-μ)))*exp (-(∑ i, exponent α β δ (x i-μ))) := by
  simp only [likelihood, density, prod_mul_distrib, ← exp_sum, sum_neg_distrib]

private theorem likelihood_nonnegative {n : ℕ} (x : Fin n → ℝ)
    {α β δ μ : ℝ} (hd : 0 < δ) (hb : |β| < α) :
    0 ≤ likelihood x α β δ μ := by
  rw [likelihood_factorization]
  exact mul_nonneg (prod_nonneg (fun i _ ↦ pref_nonneg ((abs_nonneg _).trans_lt hb) hd))
    (exp_nonneg _)

private theorem exponent_sum_curvature {n : ℕ} (x : Fin n → ℝ)
    {i j : Fin n} (hij : x i < x j) {α β δ μ k : ℝ}
    (hd : 0 < δ) (hb : |β| < α)
    (hk : ∀ u ∈ Icc (x i) (x j), k ≤ α*δ^2/(q δ (u-μ))^3) :
    k*(x j-x i)^2/4 ≤ ∑ a, exponent α β δ (x a-μ) := by
  classical
  have h := exponent_midpoint (α := α) (β := β) hd
    (sub_le_sub_right hij.le μ) (k := k) (fun u hu ↦ by
      have ht := hk (u+μ) ⟨by linarith [hu.1], by linarith [hu.2]⟩
      rwa [add_sub_cancel_right] at ht)
  have hum := exponent_nonneg hd hb (((x i-μ)+(x j-μ))/2)
  have he : i ≠ j := by intro h; subst j; exact (lt_irrefl _ hij)
  have hs : exponent α β δ (x i-μ)+exponent α β δ (x j-μ) ≤
      ∑ a, exponent α β δ (x a-μ) := by
    have hsum := sum_le_sum_of_subset_of_nonneg (f := fun a ↦ exponent α β δ (x a-μ))
      (subset_univ ({i,j} : Finset (Fin n))) (fun a _ _ ↦ exponent_nonneg hd hb _)
    simpa [he] using hsum
  have heq : x j-μ-(x i-μ) = x j-x i := by ring
  rw [heq] at h
  linarith only [h,hum,hs]

private theorem likelihood_le_exponential {n : ℕ} (x : Fin n → ℝ) {α β δ μ P E : ℝ}
    (hd : 0 < δ) (hb : |β| < α)
    (hP : ∀ i, prefactor α δ (q δ (x i-μ)) ≤ P)
    (hE : E ≤ ∑ i, exponent α β δ (x i-μ)) :
    likelihood x α β δ μ ≤ P^n*exp (-E) := by
  have ha := (abs_nonneg _).trans_lt hb
  rw [likelihood_factorization]
  have hprod := Finset.prod_le_prod₀ (s := (univ : Finset (Fin n)))
    (fun i _ ↦ pref_nonneg (y := x i-μ) ha hd) (fun i _ ↦ hP i)
  have hpos : 0 ≤ ∏ i, prefactor α δ (q δ (x i-μ)) :=
    prod_nonneg (fun i _ ↦ pref_nonneg ha hd)
  have hex : exp (-(∑ i, exponent α β δ (x i-μ))) ≤ exp (-E) :=
    exp_le_exp.mpr (neg_le_neg hE)
  exact (mul_le_mul_of_nonneg_left hex hpos).trans
    (mul_le_mul_of_nonneg_right (by simpa using hprod) (exp_nonneg _))

private theorem polynomial_penalty_vanishes {ι : Type*} {l : Filter ι}
    {f r : ι → ℝ} (hr : Tendsto r l atTop)
    {D e : ℝ} (he : 0 < e) (n : ℕ)
    (hf : ∀ᶠ k in l, 0 ≤ f k ∧ f k ≤ (D*r k)^n*exp (-(e*r k))) :
    Tendsto f l (𝓝 0) := by
  have ht := ((tendsto_pow_mul_exp_neg_atTop_nhds_zero n).comp
    (hr.const_mul_atTop he)).const_mul ((D/e)^n)
  simp only [mul_zero] at ht
  have hlim : Tendsto (fun k ↦ (D*r k)^n*exp (-(e*r k))) l (𝓝 0) := by
    refine ht.congr (fun k ↦ ?_)
    change (D/e)^n*((e*r k)^n*exp (-(e*r k))) = _
    rw [← mul_assoc, ← mul_pow, show D/e*(e*r k) = D*r k by field_simp]
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (hf.mono fun _ hk ↦ hk.1) (hf.mono fun _ hk ↦ hk.2)

private theorem radius_curvature {ι : Type*} {l : Filter ι} {α δ μ : ι → ℝ}
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop)
    (hpos : ∀ᶠ k in l, 0 < α k ∧ 0 < δ k) {a b : ℝ} :
    ∀ᶠ k in l, ∀ u ∈ Icc a b,
      α k*(δ k)^2/(q (δ k) (μ k))^3/8 ≤ α k*(δ k)^2/(q (δ k) (u-μ k))^3 := by
  filter_upwards [hpos,radius_comparison hQ (max |a| |b|)] with k hk hrad
  intro u hu
  have habs : |u| ≤ max |a| |b| := by
    apply abs_le.mpr
    have ha := le_max_left |a| |b|
    have hb := le_max_right |a| |b|
    exact ⟨(neg_le_neg ha).trans ((neg_abs_le a).trans hu.1),
      hu.2.trans ((le_abs_self b).trans hb)⟩
  have h := (hrad u habs).2
  have hα := hk.1
  have hq := qpos hk.2 (u-μ k)
  have hdiv : α k*(δ k)^2/(2*q (δ k) (μ k))^3 ≤
      α k*(δ k)^2/(q (δ k) (u-μ k))^3 :=
    div_le_div_of_nonneg_left (by positivity) (by positivity) (by gcongr)
  convert hdiv using 1
  ring

private theorem radius_uniform_prefactor {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {α δ μ : ι → ℝ}
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop)
    (hpos : ∀ᶠ k in l, 0 < α k ∧ 0 < δ k) :
    ∀ᶠ k in l, ∀ i, prefactor (α k) (δ k) (q (δ k) (x i-μ k)) ≤
      √((4/π)*(α k*(δ k)^2/(q (δ k) (μ k))^3)+6/(π*(q (δ k) (μ k))^2)) := by
  let M := ∑ i, |x i|
  filter_upwards [hpos,radius_comparison hQ M] with k hk hr
  intro i
  have hx : |x i| ≤ M := single_le_sum (f := fun j ↦ |x j|) (fun j _ ↦ abs_nonneg _) (mem_univ i)
  exact radius_prefactor hk.1 hk.2 (hr _ hx).1

/-- Vanishing curvature in the escaping-radius chart forces zero likelihood. -/
theorem vanishing_curvature_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) (hn : 0 < n) {α β δ μ : ι → ℝ}
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop)
    (hκ : Tendsto (fun k ↦ α k*(δ k)^2/(q (δ k) (μ k))^3) l (𝓝 0))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  have hpos : ∀ᶠ k in l, 0 < α k ∧ 0 < δ k := hp.mono (fun _ hk ↦ ⟨(abs_nonneg _).trans_lt hk.2,hk.1⟩)
  have hinv := tendsto_inv_atTop_zero.comp (hQ.atTop_pow₀ (by decide : 2 ≠ 0))
  have hinv := hinv.const_mul (6/π)
  have hi : Tendsto (fun k ↦ 6/(π*(q (δ k) (μ k))^2)) l (𝓝 0) := by
    rw [mul_zero] at hinv
    refine hinv.congr (fun k ↦ ?_)
    dsimp
    ring
  have hlim := (((hκ.const_mul (4/π)).add hi).sqrt).pow n
  simp only [mul_zero,zero_add,sqrt_zero,zero_pow hn.ne'] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim ?_ ?_
  · exact hp.mono fun k hk ↦ likelihood_nonnegative x hk.1 hk.2
  · filter_upwards [hp,radius_uniform_prefactor x hQ hpos] with k hk hP
    have hex := likelihood_le_exponential x (E := 0) hk.1 hk.2 hP
      (sum_nonneg fun i _ ↦ exponent_nonneg hk.1 hk.2 _)
    simpa only [neg_zero,exp_zero,mul_one] using hex

/-- Exploding curvature in the escaping-radius chart forces zero likelihood
on every nonconstant sample. -/
theorem exploding_curvature_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ι → ℝ}
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop)
    (hκ : Tendsto (fun k ↦ α k*(δ k)^2/(q (δ k) (μ k))^3) l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  let Q k := q (δ k) (μ k)
  let r k := α k*(δ k)^2/(Q k)^3
  have he : 0 < (x j-x i)^2/32 := by have := sub_pos.mpr hij; positivity
  refine polynomial_penalty_vanishes hκ (D := 1+10/π) he n ?_
  have hpos : ∀ᶠ k in l, 0 < α k ∧ 0 < δ k := hp.mono (fun _ hk ↦ ⟨(abs_nonneg _).trans_lt hk.2,hk.1⟩)
  filter_upwards [hp, radius_uniform_prefactor x hQ hpos,
    radius_curvature hQ hpos (a := x i) (b := x j),
    hQ.eventually (eventually_ge_atTop (1:ℝ)), hκ.eventually (eventually_ge_atTop (1:ℝ))]
    with k hk hP hcur hq hr
  change 1 ≤ Q k at hq
  change 1 ≤ r k at hr
  refine ⟨likelihood_nonnegative x hk.1 hk.2, likelihood_le_exponential x hk.1 hk.2 ?_ ?_⟩
  · intro i
    refine (hP i).trans ?_
    change √((4/π)*r k+6/(π*(Q k)^2)) ≤ (1+10/π)*r k
    have hs : 6/(π*(Q k)^2) ≤ 6/π := by
      refine div_le_div_of_nonneg_left (by norm_num) pi_pos ?_
      have hQ2 : 1 ≤ (Q k)^2 := one_le_pow₀ hq
      nlinarith only [mul_le_mul_of_nonneg_left hQ2 pi_pos.le]
    have hsum : (4/π)*r k+6/(π*(Q k)^2) ≤ (10/π)*r k := by
      calc
        _ ≤ (4/π)*r k + 6/π := add_le_add (le_refl _) hs
        _ ≤ (4/π)*r k + (6/π)*r k := add_le_add (le_refl _)
          (by simpa only [mul_one] using mul_le_mul_of_nonneg_left hr (by positivity : 0 ≤ 6/π))
        _ = _ := by ring
    apply (sqrt_le_sqrt hsum).trans
    have hnr : 0 ≤ (10/π)*r k := by positivity
    have hstep : √((10/π)*r k) ≤ 1+(10/π)*r k := by
      rw [sqrt_le_left (by positivity)]
      nlinarith only [sq_nonneg ((10/π)*r k), hnr]
    exact hstep.trans (by rw [add_mul, one_mul]; linarith only [hr])
  · have h := exponent_sum_curvature x hij hk.1 hk.2 hcur
    convert h using 1
    ring

private def center (β δ μ γ : ℝ) : ℝ := μ+δ*β/γ

private theorem center_bounds {α β δ μ : ℝ} (hd : 0 < δ) (hb : |β| < α) (x : ℝ) :
    let γ := √(α^2-β^2)
    let c := center β δ μ γ
    β = α*(c-μ)/q δ (c-μ) ∧
      α*δ^2*(x-c)^2 ≤ 2*q δ (x-μ)*(q δ (c-μ))^2*exponent α β δ (x-μ) := by
  dsimp only
  let γ := √(α^2-β^2)
  let c := center β δ μ γ
  let U := q δ (x-μ)
  let V := q δ (c-μ)
  let D := δ^2+(x-μ)*(c-μ)
  have ha := (abs_nonneg _).trans_lt hb
  have hg₂ : 0 < α^2-β^2 := by
    have h := pow_lt_pow_left₀ hb (abs_nonneg β) (by decide : 2 ≠ 0)
    simpa only [sq_abs,sub_pos] using h
  have hg : 0 < γ := sqrt_pos.2 hg₂
  have hg' : γ^2 = α^2-β^2 := sq_sqrt hg₂.le
  have hU : 0 < U := qpos hd _
  have hV : 0 < V := qpos hd _
  have hU₂ : U^2 = δ^2+(x-μ)^2 := qsq _ _
  have hV₂ : V^2 = δ^2+(c-μ)^2 := qsq _ _
  have hc : c-μ = δ*β/γ := by dsimp [c,center]; ring
  have hV' : V = δ*α/γ := by
    change √(δ^2+(c-μ)^2) = δ*α/γ
    apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos (mul_pos hd ha) hg)).2
    rw [hc]
    field_simp [hg.ne']
    linarith only [hg']
  have hb' : β = α*(c-μ)/V := by rw [hc,hV']; field_simp
  have hγ : δ*γ = α*δ^2/V := by rw [hV']; field_simp
  have he : exponent α β δ (x-μ) = α*(U*V-D)/V := by
    unfold exponent
    change α*U-β*(x-μ)-δ*γ = _
    rw [hγ]
    nth_rw 1 [hb']
    dsimp [D]
    field_simp [hV.ne']
    ring
  have hdet : (U*V-D)*(U*V+D) = δ^2*(x-c)^2 := by
    dsimp [D]
    linear_combination V^2*hU₂+(δ^2+(x-μ)^2)*hV₂
  have hnon := exponent_nonneg hd hb (x-μ)
  rw [he] at hnon
  have hdot : D ≤ U*V := by
    have h := mul_nonneg hnon hV.le
    rw [div_mul_cancel₀ _ hV.ne'] at h
    by_contra! hd'
    exact (mul_neg_of_pos_of_neg ha (sub_neg.mpr hd')).not_ge h
  change β = α*(c-μ)/V ∧ α*δ^2*(x-c)^2 ≤ 2*U*V^2*exponent α β δ (x-μ)
  refine ⟨hb', ?_⟩
  rw [he]
  calc
    _ = α*((U*V-D)*(U*V+D)) := by rw [hdet]; ring
    _ ≤ α*((U*V-D)*(2*U*V)) := by gcongr; linarith
    _ = _ := by field_simp

private theorem abs_residual_le {δ μ x c E K Q B : ℝ}
    (hδ : 0 < δ) (hK : 0 < K) (hQ : 0 < Q) (hB : 0 ≤ B)
    (hQeq : Q = q δ μ)
    (hU : q δ (x-μ) ≤ 2*Q)
    (hE : 0 ≤ E ∧ E ≤ B)
    (hpen : K*Q^3*(x-c)^2 ≤ 2*q δ (x-μ)*(q δ (c-μ))^2*E) :
    |x-c| ≤ √(4*B/K)*(1+|c|/Q) := by
  have hV : q δ (c-μ) ≤ Q+|c| := by
    have h := q_triangle δ (-μ) c
    rw [add_comm (-μ), ← sub_eq_add_neg, show q δ (-μ) = q δ μ by simp [q], ← hQeq] at h
    exact h
  have hs : K*Q^3*(x-c)^2 ≤ 4*Q*(Q+|c|)^2*B := hpen.trans (by
    have hV₀ := qpos hδ (c-μ)
    have hU₀ := qpos hδ (x-μ)
    calc
      _ ≤ 2*(2*Q)*(Q+|c|)^2*B := by
        have hE₀ := hE.1
        gcongr
        exact hE.2
      _ = _ := by ring)
  have hs' : (x-c)^2 ≤ (4*B/K)*(1+|c|/Q)^2 := by
    apply (le_of_mul_le_mul_left ?_ (by positivity : 0 < K*Q^3))
    convert hs using 1
    field_simp
  have hlin : 0 ≤ 1+|c|/Q := by positivity
  have hh := sqrt_le_sqrt hs'
  rw [sqrt_sq_eq_abs, sqrt_mul (by positivity : 0 ≤ 4*B/K), sqrt_sq hlin] at hh
  exact hh

/-- Positive limiting curvature and a positive lower likelihood bound force
the NIG center to stay in a bounded interval when the radius diverges. -/
theorem competitive_center_bounded {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) (i : Fin n) {α β δ μ : ι → ℝ} {κ₀ ε : ℝ}
    (he : 0 < ε) (hk₀ : 0 < κ₀)
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) l atTop)
    (hκ : Tendsto (fun k ↦ α k*(δ k)^2/(q (δ k) (μ k))^3) l (𝓝 κ₀))
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hL : ∀ᶠ k in l, ε ≤ likelihood x (α k) (β k) (δ k) (μ k)) :
    ∃ M > 0, ∀ᶠ k in l, |μ k+δ k*β k/√((α k)^2-(β k)^2)| ≤ M := by
  let P := √((4/π)*(κ₀+1)+6/π)
  let B := max 0 (log (P^n/ε))
  let G := √(4*B/(κ₀/2))
  let M := 2*(|x i|+G)+1
  have hB : 0 ≤ B := le_max_left _ _
  have hG : 0 ≤ G := sqrt_nonneg _
  have hP : 0 < P := by dsimp [P]; positivity
  have hpos : ∀ᶠ k in l, 0 < α k ∧ 0 < δ k :=
    hp.mono (fun _ hk ↦ ⟨(abs_nonneg _).trans_lt hk.2,hk.1⟩)
  refine ⟨M, by dsimp [M]; positivity, ?_⟩
  filter_upwards [hp, hL, hQ.eventually (eventually_ge_atTop (max 1 (2*G))),
    hκ.eventually (eventually_gt_nhds (show κ₀/2 < κ₀ by linarith)),
    hκ.eventually (eventually_lt_nhds (lt_add_one κ₀)),
    radius_uniform_prefactor x hQ hpos, radius_comparison hQ |x i|]
    with k hk hLk hQk hkL hkU hPref hRad
  let Q := q (δ k) (μ k)
  let E := exponent (α k) (β k) (δ k) (x i-μ k)
  let c := center (β k) (δ k) (μ k) (√((α k)^2-(β k)^2))
  have hq₁ : 1 ≤ Q := (le_max_left _ _).trans hQk
  have hq₀ : 0 < Q := zero_lt_one.trans_le hq₁
  have hE₀ : 0 ≤ E := exponent_nonneg hk.1 hk.2 _
  have hE : E ≤ B := by
    have hSum : E ≤ ∑ j, exponent (α k) (β k) (δ k) (x j-μ k) :=
      single_le_sum (f := fun j ↦ exponent (α k) (β k) (δ k) (x j-μ k))
        (fun j _ ↦ exponent_nonneg hk.1 hk.2 _) (mem_univ i)
    have hPc (j : Fin n) : prefactor (α k) (δ k) (q (δ k) (x j-μ k)) ≤ P := by
      refine (hPref j).trans (sqrt_le_sqrt (add_le_add ?_ ?_))
      · exact mul_le_mul_of_nonneg_left hkU.le (by positivity)
      · refine div_le_div_of_nonneg_left (by norm_num) pi_pos ?_
        nlinarith only [mul_le_mul_of_nonneg_left (one_le_pow₀ hq₁ (n := 2)) pi_pos.le]
    have h := hLk.trans (likelihood_le_exponential x hk.1 hk.2 hPc hSum)
    have he' : exp E ≤ P^n/ε := by
      rw [exp_neg, ← div_eq_mul_inv] at h
      apply (le_div_iff₀ he).2
      linarith only [(le_div_iff₀ (exp_pos E)).1 h]
    exact ((le_log_iff_exp_le (by positivity)).2 he').trans (le_max_right _ _)
  have hpen := (center_bounds (μ := μ k) hk.1 hk.2 (x i)).2
  change α k*(δ k)^2*(x i-c)^2 ≤ 2*q (δ k) (x i-μ k)*(q (δ k) (c-μ k))^2*E at hpen
  have hpen' : (κ₀/2)*Q^3*(x i-c)^2 ≤
      2*q (δ k) (x i-μ k)*(q (δ k) (c-μ k))^2*E := by
    refine le_trans ?_ hpen
    exact mul_le_mul_of_nonneg_right ((le_div_iff₀ (by positivity : 0 < Q^3)).1 hkL.le)
      (sq_nonneg _)
  have hdist := abs_residual_le hk.1 (by positivity : 0 < κ₀/2) hq₀ hB
    rfl (hRad _ (le_refl _)).2 ⟨hE₀,hE⟩ hpen'
  have hdist : |x i-c| ≤ G*(1+|c|/Q) := hdist
  have hGQ : G/Q ≤ 1/2 := (div_le_iff₀ hq₀).2
    (by linarith only [(le_max_right (1:ℝ) (2*G)).trans hQk])
  have hhalf : G*(1+|c|/Q) ≤ G+|c|/2 := by
    calc
      _ = G+|c| * (G/Q) := by ring
      _ ≤ _ := by
        have h := mul_le_mul_of_nonneg_left hGQ (abs_nonneg c)
        apply add_le_add (le_refl _)
        convert h using 1
        ring
  have htriangle : |c| ≤ |x i|+|x i-c| := by
    have h := abs_sub_le c (x i) 0
    rwa [sub_zero, sub_zero, abs_sub_comm c (x i), add_comm] at h
  change |c| ≤ M
  dsimp [M]
  linarith only [htriangle,hdist,hhalf]


/-- Every competitive, diverging-radius sequence on nonconstant data has a
subsequence converging pointwise to a normal density with finite center and
strictly positive curvature. -/
theorem competitive_escaping_radius_normal {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ℕ → ℝ} {ε : ℝ}
    (he : 0 < ε)
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) atTop atTop)
    (hp : ∀ᶠ k in atTop, 0 < δ k ∧ |β k| < α k)
    (hL : ∀ᶠ k in atTop, ε ≤ likelihood x (α k) (β k) (δ k) (μ k)) :
    ∃ κ > 0, ∃ c : ℝ, ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ∀ u : ℝ, Tendsto (fun k ↦ density (α (φ k)) (β (φ k)) (δ (φ k)) (u-μ (φ k)))
        atTop (𝓝 (√(κ/(2*π))*exp (-(κ*(u-c)^2/2)))) := by
  let K k := α k*(δ k)^2/(q (δ k) (μ k))^3
  let c k := center (β k) (δ k) (μ k) (√((α k)^2-(β k)^2))
  have hpos : 0 ≤ᶠ[atTop] K := by
    filter_upwards [hp] with k hk
    have ha := (abs_nonneg _).trans_lt hk.2
    exact div_nonneg (by positivity) (pow_nonneg (sqrt_nonneg _) _)
  obtain ⟨r,φ,hφ,hr⟩ := CompactSpace.tendsto_subseq (fun k ↦ (K k : EReal))
  have hf := hφ.tendsto_atTop
  have hQφ := hQ.comp hf
  have hPφ := hf.eventually hp
  have hLφ := hf.eventually hL
  have not_zero :
      ¬ Tendsto (fun k ↦ likelihood x (α (φ k)) (β (φ k)) (δ (φ k)) (μ (φ k)))
        atTop (𝓝 0) := fun h ↦ he.not_ge (ge_of_tendsto h hLφ)
  induction r using EReal.rec with
  | bot =>
    have hbad : Tendsto (fun k ↦ K (φ k)) atTop atBot := EReal.tendsto_coe_nhds_bot_iff.mp hr
    obtain ⟨k,hk,hk₀⟩ := ((hf.eventually hpos).and (hbad.eventually (eventually_lt_atBot (0:ℝ)))).exists
    exact (hk₀.not_ge hk).elim
  | top =>
    have ht : Tendsto (fun k ↦ K (φ k)) atTop atTop := EReal.tendsto_coe_nhds_top_iff.mp hr
    exact (not_zero (exploding_curvature_vanishes x hij hQφ ht hPφ)).elim
  | coe κ =>
    have hκ : Tendsto (fun k ↦ K (φ k)) atTop (𝓝 κ) := EReal.tendsto_coe.mp hr
    have hκ₀ : 0 ≤ κ := ge_of_tendsto hκ (hf.eventually hpos)
    have hκpos : 0 < κ := by
      by_contra! hh
      have hz : κ = 0 := le_antisymm hh hκ₀
      rw [hz] at hκ
      exact not_zero (vanishing_curvature_vanishes x i.isLt.pos hQφ hκ hPφ)
    obtain ⟨M,hM,hb⟩ := competitive_center_bounded x i he hκpos hQφ hκ hPφ hLφ
    have hc : ∀ᶠ k in atTop, c (φ k) ∈ Icc (-M) M := hb.mono
      fun _ hk ↦ abs_le.mp hk
    obtain ⟨c₀,_,ψ,hψ,hc₀⟩ := isCompact_Icc.tendsto_subseq' hc.frequently
    have hψt := hψ.tendsto_atTop
    have hcone := (hf.comp hψt).eventually hp
    have hcent : ∀ᶠ k in atTop, 0 < δ ((φ ∘ ψ) k) ∧ |β ((φ ∘ ψ) k)| < α ((φ ∘ ψ) k) ∧
        β ((φ ∘ ψ) k) = α ((φ ∘ ψ) k)*(c ((φ ∘ ψ) k)-μ ((φ ∘ ψ) k))/
          q (δ ((φ ∘ ψ) k)) (c ((φ ∘ ψ) k)-μ ((φ ∘ ψ) k)) :=
      hcone.mono fun _ hk ↦ ⟨hk.1,hk.2,(center_bounds hk.1 hk.2 (x i)).1⟩
    exact ⟨κ,hκpos,c₀,φ ∘ ψ,hφ.comp hψ,fun u ↦
      NIGNormalFace.normal_escaping_radius_face hκpos u (hQφ.comp hψt)
        (hκ.comp hψt) hc₀ hcent⟩

private theorem q_shift_le (δ μ x : ℝ) : q δ (x-μ) ≤ q δ μ+|x| := by
  have h := q_triangle δ (-μ) x
  rwa [add_comm (-μ), ← sub_eq_add_neg, show q δ (-μ) = q δ μ by simp [q]] at h

/-- At bounded radius and scale bounded away from zero, exploding shape
forces zero joint likelihood on every nonconstant sample. -/
theorem bounded_radius_exploding_shape_vanishes {ι : Type*} {l : Filter ι} {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ι → ℝ}
    {d M : ℝ} (hd : 0 < d) (hM : 0 < M)
    (hQ : ∀ᶠ k in l, q (δ k) (μ k) ≤ M)
    (hδ : ∀ᶠ k in l, d ≤ δ k)
    (hα : Tendsto α l atTop)
    (hp : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) l (𝓝 0) := by
  let A := M^2/(2*π*d^3)
  let B := 3*M^2/(8*π*d^4)
  let R := M + max |x i| |x j|
  let K := d^2/R^3
  have hR : 0 < R := lt_of_lt_of_le hM
    (by dsimp [R]; linarith only [(abs_nonneg (x i)).trans (le_max_left |x i| |x j|)])
  have hK : 0 < K := by dsimp [K]; positivity
  have he : 0 < K*(x j-x i)^2/4 := by have := sub_pos.mpr hij; positivity
  refine polynomial_penalty_vanishes hα (D := 1+A+B) he n ?_
  filter_upwards [hp,hQ,hδ,hα.eventually (eventually_ge_atTop (1:ℝ))] with k hk hQk hδk hak
  have ha := (abs_nonneg _).trans_lt hk.2
  have hd₀ := hk.1
  have hδU : δ k ≤ M := (scale_le_q hd₀ _).trans hQk
  have hA : 0 ≤ A := by dsimp [A]; positivity
  have hB : 0 ≤ B := by dsimp [B]; positivity
  refine ⟨likelihood_nonnegative x hk.1 hk.2, likelihood_le_exponential x hk.1 hk.2 ?_ ?_⟩
  · intro a
    let Q := q (δ k) (x a-μ k)
    have hq₀ : 0 < Q := qpos hd₀ _
    have hq := hδk.trans (scale_le_q hd₀ (x a-μ k))
    have h₁ : α k*(δ k)^2/(2*π*Q^3) ≤ A*α k := by
      calc
        _ ≤ α k*M^2/(2*π*d^3) := by gcongr
        _ = _ := by dsimp [A]; ring
    have h₂ : 3*(δ k)^2/(8*π*Q^4) ≤ B := by dsimp [B]; gcongr
    refine (prefactor_bounds ha hd₀ hq₀).2.1.trans ((sqrt_le_sqrt (add_le_add h₁ h₂)).trans ?_)
    have hU : √(A*α k+B) ≤ 1+(A*α k+B) := by
      rw [sqrt_le_left (by positivity)]
      nlinarith only [sq_nonneg (A*α k+B), show 0 ≤ A*α k+B by positivity]
    exact hU.trans (by
      nlinarith only [hak,mul_nonneg hB (sub_nonneg.mpr hak)])
  · have hcur : ∀ u ∈ Icc (x i) (x j), (K*α k) ≤ α k*(δ k)^2/(q (δ k) (u-μ k))^3 := by
      intro u hu
      have hU : |u| ≤ max |x i| |x j| := by
        apply abs_le.mpr
        exact ⟨(neg_le_neg (le_max_left |x i| |x j|)).trans ((neg_abs_le _).trans hu.1),
          hu.2.trans ((le_abs_self _).trans (le_max_right |x i| |x j|))⟩
      have hq := qpos hd₀ (u-μ k)
      have hqR : q (δ k) (u-μ k) ≤ R :=
        (q_shift_le _ _ _).trans (add_le_add hQk hU)
      calc
        _ = α k*d^2/R^3 := by dsimp [K]; ring
        _ ≤ _ := by gcongr
    have h := exponent_sum_curvature x hij hd₀ hk.2 hcur
    convert h using 1
    ring

end
end UnivariateML.NIG2Regular
end
