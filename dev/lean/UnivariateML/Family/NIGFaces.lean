module

public import UnivariateML.Family.NIGCollapse
public import Mathlib.Analysis.SpecialFunctions.Exp
public import Mathlib.Topology.Order.Compact

import Mathlib.Tactic

set_option linter.style.header false

/-!
# NIG face limits and attainment

## Deviations

The limits concern pointwise densities, including the moving-threshold support
boundary. The compact-superlevel criterion takes the NIG escape compactness
and the bound from reachable faces as hypotheses.
-/

@[expose] public section

namespace UnivariateML.NIGFaces

open Real Set Filter
open scoped Topology
open UnivariateML.NIGExponent UnivariateML.NIGBessel UnivariateML.NIGCollapse

noncomputable section

private theorem exp_limit {ι : Type*} {l : Filter ι} {f : ι → ℝ} {a : ℝ}
    (h : Tendsto f l (𝓝 a)) : Tendsto (fun k ↦ exp (f k)) l (𝓝 (exp a)) :=
  continuous_exp.continuousAt.tendsto.comp h

private theorem q_pos {δ : ℝ} (hδ : 0 < δ) (y : ℝ) : 0 < q δ y := by
  unfold q
  positivity

def cauchyDensity (δ y : ℝ) : ℝ := δ/(π*(δ^2+y^2))

def igDensity (h t y : ℝ) : ℝ :=
  if 0 < y then √(h/(2*π*y^3))*exp (√(2*h*t)-h/(2*y)-t*y) else 0

theorem bounded_shape_face {ι : Type*} {l : Filter ι} {α β δ y : ι → ℝ}
    {a b d u : ℝ} (ha : 0 ≤ a) (hd : 0 < d)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 b))
    (hδ : Tendsto δ l (𝓝 d)) (hy : Tendsto y l (𝓝 u))
    (hcone : ∀ᶠ k in l, 0 ≤ α k) :
    Tendsto (fun k ↦ density (α k) (β k) (δ k) (y k)) l (𝓝 (density a b d u)) := by
  let Q k := q (δ k) (y k)
  have hQ : Tendsto Q l (𝓝 (q d u)) := ((hδ.pow 2).add (hy.pow 2)).sqrt
  have hden : 0 < q d u := q_pos hd _
  have hS : Tendsto (fun k ↦ scaled (α k*Q k)) l (𝓝 (scaled (a*q d u))) :=
    (scaled_continuousOn _ (mul_nonneg ha hden.le)).tendsto.comp
      (tendsto_nhdsWithin_iff.mpr ⟨hα.mul hQ,
        hcone.mono fun k hk ↦ mul_nonneg hk (sqrt_nonneg _)⟩)
  have hP := (hδ.mul hS).div ((hQ.pow 2).const_mul π) (by positivity)
  have hE := ((hα.mul hQ).sub (hβ.mul hy)).sub
    (hδ.mul (((hα.pow 2).sub (hβ.pow 2)).sqrt))
  exact hP.mul (exp_limit hE.neg)

theorem cauchy_face {ι : Type*} {l : Filter ι} {α β δ y : ι → ℝ}
    {d u : ℝ} (hd : 0 < d) (hα : Tendsto α l (𝓝 0))
    (hδ : Tendsto δ l (𝓝 d)) (hy : Tendsto y l (𝓝 u))
    (hcone : ∀ᶠ k in l, |β k| < α k) :
    Tendsto (fun k ↦ density (α k) (β k) (δ k) (y k)) l (𝓝 (cauchyDensity d u)) := by
  have hβ : Tendsto β l (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (by simpa using hα.neg) hα
    · exact hcone.mono fun _ h ↦ (abs_lt.mp h).1.le
    · exact hcone.mono fun _ h ↦ (abs_lt.mp h).2.le
  have he : density 0 0 d u = cauchyDensity d u := by
    unfold density prefactor exponent q cauchyDensity
    simp [scaled_zero, sq_sqrt (by positivity : 0 ≤ d^2+u^2)]
  simpa only [he] using bounded_shape_face le_rfl hd hα hβ hδ hy
    (hcone.mono fun _ h ↦ (abs_nonneg _).trans h.le)

theorem skew_cauchy_face {ι : Type*} {l : Filter ι} {α β δ y : ι → ℝ}
    {a d u s : ℝ} (ha : 0 < a) (hd : 0 < d) (hs : s = 1 ∨ s = -1)
    (hα : Tendsto α l (𝓝 a)) (hβ : Tendsto β l (𝓝 (s*a)))
    (hδ : Tendsto δ l (𝓝 d)) (hy : Tendsto y l (𝓝 u))
    (hcone : ∀ᶠ k in l, 0 ≤ α k) :
    Tendsto (fun k ↦ density (α k) (β k) (δ k) (y k)) l
      (𝓝 (prefactor a d (q d u)*exp (-(a*q d u-s*a*u)))) := by
  have he : density a (s*a) d u = prefactor a d (q d u)*exp (-(a*q d u-s*a*u)) := by
    have hs2 : s^2 = 1 := by rcases hs with rfl | rfl <;> norm_num
    simp [density, exponent, mul_pow, hs2]
  simpa only [he] using bounded_shape_face ha.le hd hα hβ hδ hy hcone

private theorem gamma_limit {ι : Type*} {l : Filter ι} {α δ t : ι → ℝ}
    {h₀ t₀ : ℝ} (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 h₀))
    (hδpos : ∀ᶠ k in l, 0 < δ k) :
    Tendsto (fun k ↦ δ k*√((α k)^2-(α k-t k)^2)) l (𝓝 (√(2*h₀*t₀))) := by
  have h := (((hh.const_mul 2).mul ht).sub ((hδ.pow 2).mul (ht.pow 2))).sqrt
  simp only [zero_pow (by decide : 2 ≠ 0), zero_mul, sub_zero] at h
  apply h.congr'
  filter_upwards [hδpos] with k hk
  rw [← sqrt_sq hk.le, ← sqrt_mul (sq_nonneg (δ k))]
  congr 1
  simp only [sq_sqrt (sq_nonneg (δ k))]
  ring

private theorem exponent_lower {α β δ y : ℝ} (hδ : 0 < δ) (hβ : |β| < α) :
    α*δ^2/(2*q δ y)-δ*√(α^2-β^2) ≤ exponent α β δ y := by
  let Q := q δ y
  let d := |y|
  have hQ := q_pos hδ y
  have hQ2 : Q^2 = δ^2+d^2 := by dsimp only [d]; rw [sq_abs]; exact sq_sqrt (by positivity)
  have hd : d ≤ Q := by
    dsimp only [d,Q,q]
    calc
      |y| = √(y^2) := (sqrt_sq_eq_abs y).symm
      _ ≤ _ := sqrt_le_sqrt (le_add_of_nonneg_left (sq_nonneg δ))
  have hQd : 0 < Q+d := add_pos_of_pos_of_nonneg hQ (abs_nonneg y)
  have he : α*(Q-d) = α*δ^2/(Q+d) := by
    field_simp [hQd.ne']
    linear_combination α*hQ2
  have ha := (abs_nonneg β).trans_lt hβ
  have h := div_le_div_of_nonneg_left (show 0 ≤ α*δ^2 by positivity) hQd
    (show Q+d ≤ 2*Q by linarith)
  have hb : β*y ≤ α*d := calc
    β*y ≤ |β*y| := le_abs_self _
    _ = |β| * d := abs_mul _ _
    _ ≤ α*d := mul_le_mul_of_nonneg_right hβ.le (abs_nonneg _)
  unfold exponent
  change α*δ^2/(2*Q)-_ ≤ α*Q-β*y-_
  rw [← he] at h
  linarith only [h,hb, mul_sub α Q d]

private theorem density_scaled_upper {α β δ y : ℝ} (hα : 0 < α) (hδ : 0 < δ) :
    let h := α*δ^2
    let r := h/q δ y
    h*density α β δ y ≤ (r/π+√(r^3/(2*π)))*exp (-exponent α β δ y) := by
  let h := α*δ^2
  let Q := q δ y
  let r := h/Q
  have hh : 0 < h := by dsimp [h]; positivity
  have hQ := q_pos hδ y
  have hδQ : δ ≤ Q := by
    dsimp only [Q,q]
    calc
      δ = √(δ^2) := (sqrt_sq hδ.le).symm
      _ ≤ _ := sqrt_le_sqrt (le_add_of_nonneg_right (sq_nonneg y))
  have hb := (prefactor_bounds hα hδ hQ).2.2
  have he : h*√(h/(2*π*Q^3)) = √(r^3/(2*π)) := by
    calc
      _ = √(h^2)*√(h/(2*π*Q^3)) := by rw [sqrt_sq hh.le]
      _ = _ := by
        rw [← sqrt_mul (sq_nonneg h)]
        congr 1
        unfold r
        field_simp [hQ.ne', pi_ne_zero]
  have hd : h*(δ/(π*Q^2)) ≤ r/π := by
    have hi : h*(δ/(π*Q^2)) = (h/(π*Q^2))*δ := by ring
    have hu : r/π = (h/(π*Q^2))*Q := by
      dsimp only [r]
      field_simp [hQ.ne', pi_ne_zero]
    rw [hi,hu]
    exact mul_le_mul_of_nonneg_left hδQ (by positivity)
  have hp := mul_le_mul_of_nonneg_left hb hh.le
  rw [mul_add, he] at hp
  have hbound := hp.trans (add_le_add hd le_rfl)
  change h*(prefactor α δ Q*exp (-exponent α β δ y)) ≤
    (r/π+√(r^3/(2*π)))*exp (-exponent α β δ y)
  rw [← mul_assoc]
  exact mul_le_mul_of_nonneg_right hbound (exp_nonneg _)

private theorem density_nonneg {α β δ y : ℝ} (hα : 0 < α) (hδ : 0 < δ) :
    0 ≤ density α β δ y := by
  unfold density
  have h := (prefactor_bounds hα hδ (q_pos hδ y)).1
  have hp : 0 ≤ (δ/(π*(q δ y)^2)+√(α*δ^2/(2*π*(q δ y)^3)))/2 := by
    have hQ := q_pos hδ y
    positivity
  exact mul_nonneg (hp.trans h) (exp_nonneg _)

theorem scaled_face_vanish_at_pole {ι : Type*} {l : Filter ι} {α β δ y : ι → ℝ}
    {G : ℝ}
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hr : Tendsto (fun k ↦ α k*(δ k)^2/q (δ k) (y k)) l atTop)
    (hg : Tendsto (fun k ↦ δ k*√((α k)^2-(β k)^2)) l (𝓝 G)) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (β k) (δ k) (y k)) l (𝓝 0) := by
  let r k := α k*(δ k)^2/q (δ k) (y k)
  let g k := δ k*√((α k)^2-(β k)^2)
  have hr₂ : Tendsto (fun k ↦ r k/2) l atTop := hr.atTop_div_const (by norm_num)
  have ht₁ := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).comp hr₂
  have ht₂ := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 2).comp hr₂
  have ht : Tendsto (fun k ↦ ((r k)/π+(r k)^2/√(2*π))*exp (-(r k/2))) l (𝓝 0) := by
    have h := (ht₁.const_mul (2/π)).add (ht₂.const_mul (4/√(2*π)))
    simp only [mul_zero, add_zero] at h
    apply h.congr
    intro k
    simp only [Function.comp_apply]
    ring
  let U k := (r k/π+(r k)^2/√(2*π))*exp (-(r k/2))*exp (g k)
  have hu : Tendsto U l (𝓝 0) := by simpa only [zero_mul] using ht.mul (exp_limit hg)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
  · exact hparam.mono fun k hk ↦ mul_nonneg (by positivity [(abs_nonneg _).trans hk.2.le])
      (density_nonneg ((abs_nonneg _).trans_lt hk.2) hk.1)
  · filter_upwards [hparam, hr.eventually_ge_atTop (1:ℝ)] with k hk hrk
    have hα := (abs_nonneg _).trans_lt hk.2
    have hr' : 0 < r k := zero_lt_one.trans_le hrk
    have he := exponent_lower (y := y k) hk.1 hk.2
    have hE : exp (-exponent (α k) (β k) (δ k) (y k)) ≤
        exp (-(r k/2))*exp (g k) := by
      rw [← exp_add]
      apply exp_le_exp.mpr
      have hq : α k*(δ k)^2/(2*q (δ k) (y k)) = r k/2 := by dsimp [r]; ring
      rw [hq] at he
      linarith only [he]
    have hp : √((r k)^3/(2*π)) ≤ (r k)^2/√(2*π) := by
      rw [sqrt_div (by positivity), div_le_div_iff_of_pos_right (by positivity)]
      rw [sqrt_le_left (by positivity)]
      have h := mul_le_mul_of_nonneg_right hrk (show 0 ≤ (r k)^3 by positivity)
      nlinarith only [h]
    have h := density_scaled_upper (β := β k) (y := y k) hα hk.1
    refine h.trans ?_
    change _ ≤ U k
    unfold U
    rw [mul_assoc]
    exact mul_le_mul (add_le_add le_rfl hp) hE (exp_nonneg _) (by positivity)

theorem scaled_face_vanish_at_infinite_offset {ι : Type*} {l : Filter ι}
    {α β δ y : ι → ℝ}
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |β k| < α k)
    (hr : Tendsto (fun k ↦ α k*(δ k)^2/q (δ k) (y k)) l (𝓝 0)) :
    Tendsto (fun k ↦ α k*(δ k)^2*density (α k) (β k) (δ k) (y k)) l (𝓝 0) := by
  let r k := α k*(δ k)^2/q (δ k) (y k)
  have h : Tendsto (fun k ↦ r k/π+√((r k)^3/(2*π))) l (𝓝 0) := by
    simpa only [zero_div, zero_pow (by decide : 3 ≠ 0), sqrt_zero, add_zero] using
      (hr.div_const π).add (((hr.pow 3).div_const (2*π)).sqrt)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
  · filter_upwards [hparam] with k hk
    have hα := (abs_nonneg _).trans_lt hk.2
    exact mul_nonneg (by positivity) (density_nonneg hα hk.1)
  · filter_upwards [hparam] with k hk
    have hα := (abs_nonneg _).trans_lt hk.2
    have hr' : 0 < r k := by dsimp [r]; exact div_pos (mul_pos hα (sq_pos_of_pos hk.1)) (q_pos hk.1 _)
    refine (density_scaled_upper (β := β k) (y := y k) hα hk.1).trans ?_
    exact mul_le_of_le_one_right (by positivity)
      (exp_le_one_iff.mpr (neg_nonpos.mpr (exponent_nonneg hk.1 hk.2 _)))

theorem regular_ig_face {ι : Type*} {l : Filter ι} {α δ t y : ι → ℝ}
    {h₀ t₀ d : ℝ} (hh₀ : 0 < h₀) (hα : Tendsto α l atTop)
    (hδ : Tendsto δ l (𝓝 0)) (ht : Tendsto t l (𝓝 t₀))
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) l (𝓝 h₀)) (hy : Tendsto y l (𝓝 d))
    (hparam : ∀ᶠ k in l, 0 < δ k ∧ |α k-t k| < α k) :
    Tendsto (fun k ↦ density (α k) (α k-t k) (δ k) (y k)) l (𝓝 (igDensity h₀ t₀ d)) := by
  have hδpos := hparam.mono fun _ hk ↦ hk.1
  let Q k := q (δ k) (y k)
  let H k := α k*(δ k)^2
  let G k := δ k*√((α k)^2-(α k-t k)^2)
  have hG : Tendsto G l (𝓝 (√(2*h₀*t₀))) := gamma_limit hδ ht hh hδpos
  have hQ : Tendsto Q l (𝓝 |d|) := by
    simpa only [Q,q,zero_pow (by decide : 2 ≠ 0),zero_add,sqrt_sq_eq_abs] using
      ((hδ.pow 2).add (hy.pow 2)).sqrt
  by_cases hd : 0 < d
  · have h := (favored_side_factor hd hα hδ ht hh hy hδpos).mul hh.sqrt
    have he : √(1/(2*π*d^3))*exp (-(h₀/(2*d)+t₀*d-√(2*h₀*t₀)))*√h₀ =
        igDensity h₀ t₀ d := by
      rw [igDensity, ite_eq_left hd, show -(h₀/(2*d)+t₀*d-√(2*h₀*t₀)) =
        √(2*h₀*t₀)-h₀/(2*d)-t₀*d by ring]
      rw [mul_right_comm, ← sqrt_mul (by positivity)]
      congr 2
      ring
    rw [he] at h
    apply h.congr'
    filter_upwards [hδpos,hα.eventually_gt_atTop (0:ℝ)] with k hd' ha'
    have hp : 0 < √(α k*(δ k)^2) := by positivity
    exact div_mul_cancel₀ _ hp.ne'
  · rw [igDensity, ite_eq_right hd]
    rcases eq_or_lt_of_le (le_of_not_gt hd) with rfl | hd'
    · simp only [abs_zero] at hQ
      have hQpos : ∀ᶠ k in l, 0 < Q k := hδpos.mono fun _ hk ↦ q_pos hk _
      have hQ' : Tendsto Q l (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hQ,hQpos⟩
      have hr : Tendsto (fun k ↦ H k/Q k) l atTop := by
        simpa only [H, div_eq_mul_inv, Function.comp_apply] using
          Filter.Tendsto.pos_mul_atTop hh₀ hh (tendsto_inv_nhdsGT_zero.comp hQ')
      have h := (scaled_face_vanish_at_pole hparam hr hG).div hh hh₀.ne'
      simp only [zero_div] at h
      apply h.congr'
      filter_upwards [hα.eventually_gt_atTop (0:ℝ), hδpos] with k a b
      have hp : H k ≠ 0 := by dsimp [H]; positivity
      change H k*density (α k) (α k-t k) (δ k) (y k)/H k = _
      exact mul_div_cancel_left₀ _ hp
    · have hdp : 0 < |d| := abs_pos.mpr hd'.ne
      have hgap : 0 < |d|-d := by rw [abs_of_neg hd']; linarith
      have he : Tendsto (fun k ↦ α k*(Q k-y k)+ (t k*y k-G k)) l atTop :=
        (Filter.Tendsto.atTop_mul_pos hgap hα (hQ.sub hy)).atTop_add ((ht.mul hy).sub hG)
      have hE := tendsto_exp_neg_atTop_nhds_zero.comp he
      have hP := (hh.div ((hQ.pow 3).const_mul (2*π)) (by positivity)).sqrt
      have hz := Filter.Tendsto.atTop_mul_pos hdp hα hQ
      have hh' := (hP.mul hE).mul (normalized_tendsto_one.comp hz)
      simp only [mul_zero,zero_mul] at hh'
      apply hh'.congr'
      filter_upwards [hδpos,hα.eventually_gt_atTop (0:ℝ)] with k hd'' ha
      rw [density_eq_normalized ha hd'']
      have heq : α k*(Q k-y k)+(t k*y k-G k) = exponent (α k) (α k-t k) (δ k) (y k) := by
        dsimp [Q,G,exponent]
        ring
      simp only [Function.comp_apply,heq,Pi.div_apply,Q]

/-- Pointwise strict inward improvement from the Lévy endpoint along the IG face. -/
theorem levy_improves {h y : ℝ} (hh : 0 < h) (hy : 0 < y) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, igDensity h 0 y < igDensity h (ε^2) y := by
  have hp : 0 < √(2*h) := by positivity
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (div_pos hp hy))] with ε
    (hε : 0 < ε) (hlt : ε < √(2*h)/y)
  simp only [igDensity,ite_eq_left hy,mul_zero,sqrt_zero,zero_mul,sub_zero,zero_sub]
  apply mul_lt_mul_of_pos_left _ (by positivity)
  apply exp_lt_exp.mpr
  rw [sqrt_mul (by positivity : 0 ≤ 2*h), sqrt_sq hε.le]
  have he := (lt_div_iff₀ hy).1 hlt
  nlinarith only [mul_pos hε (sub_pos.mpr he)]

/-- Retreat from the skew-Cauchy face by decreasing the positive tilt. Reflection
gives the negative orientation. -/
theorem skew_cauchy_improves_free_tilt {a δ : ℝ} (ha : 0 < a) (hδ : 0 < δ) (y : ℝ) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, |a-ε^2| < a ∧ density a a δ y < density a (a-ε^2) δ y := by
  let M := δ*√a/(1+|y|)
  have hM : 0 < M := by dsimp [M]; positivity
  have hA : 0 < √a := by positivity
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hA),
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hM)] with ε
    (he : 0 < ε) (hea : ε < √a) (heM : ε < M)
  have hε2 : ε^2 < a := (lt_sqrt he.le).1 hea
  have hp : 0 < a-ε^2 := sub_pos.mpr hε2
  refine ⟨by rw [abs_of_pos hp]; exact sub_lt_self _ (sq_pos_of_pos he), ?_⟩
  have hγ : √(a^2-(a-ε^2)^2) = ε*√(2*a-ε^2) := by
    rw [show a^2-(a-ε^2)^2 = ε^2*(2*a-ε^2) by ring,sqrt_mul (sq_nonneg ε),
      sqrt_sq he.le]
  have hs : 0 < prefactor a δ (q δ y) := by
    have hQ := q_pos hδ y
    have hp : 0 < (δ/(π*(q δ y)^2)+√(a*δ^2/(2*π*(q δ y)^3)))/2 := by positivity
    exact hp.trans_le (prefactor_bounds ha hδ hQ).1
  unfold density exponent
  apply mul_lt_mul_of_pos_left _ hs
  apply exp_lt_exp.mpr
  rw [sub_self, sqrt_zero, mul_zero, sub_zero, hγ]
  have hroot : √a ≤ √(2*a-ε^2) := sqrt_le_sqrt (by linarith)
  have hm := (lt_div_iff₀ (show 0 < 1+|y| by positivity)).1 heM
  change ε*(1+|y|) < δ*√a at hm
  have hle : ε*y ≤ ε*(1+|y|) := by
    have hp' := le_abs_self y
    gcongr
    linarith only [hp']
  have ht := (hle.trans_lt hm).trans_le (mul_le_mul_of_nonneg_left hroot hδ.le)
  nlinarith only [mul_pos he (sub_pos.mpr ht)]

theorem skew_cauchy_improves_fixed_tilt {a δ : ℝ} (ha : 0 < a) (hδ : 0 < δ) (y : ℝ) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, |a| < a+ε^2 ∧ density a a δ y < density (a+ε^2) a δ y := by
  let Q := q δ y
  have hQ : 0 < Q := q_pos hδ _
  let M := δ*√(2*a)/Q
  have hM : 0 < M := by dsimp [M]; positivity
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hM)]
    with ε (hε : 0 < ε) (hlt : ε < M)
  have hlt' : a < a+ε^2 := lt_add_of_pos_right _ (sq_pos_of_pos hε)
  refine ⟨by simpa only [abs_of_pos ha] using hlt', ?_⟩
  have h := scaled_mono
    (show a*Q ∈ Ici 0 from mul_nonneg ha.le hQ.le)
    (show (a+ε^2)*Q ∈ Ici 0 from mul_nonneg (ha.trans hlt').le hQ.le)
    (mul_le_mul_of_nonneg_right hlt'.le hQ.le)
  have hP : prefactor a δ Q ≤ prefactor (a+ε^2) δ Q := by
    unfold prefactor
    exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left h hδ.le) (by positivity)
  have hγ : √((a+ε^2)^2-a^2) = ε*√(2*a+ε^2) := by
    rw [show (a+ε^2)^2-a^2 = ε^2*(2*a+ε^2) by ring, sqrt_mul (sq_nonneg ε),
      sqrt_sq hε.le]
  have he : exp (-exponent a a δ y) < exp (-exponent (a+ε^2) a δ y) := by
    apply exp_lt_exp.mpr
    unfold exponent
    rw [sub_self, sqrt_zero, mul_zero, sub_zero, hγ]
    have he' := (lt_div_iff₀ hQ).1 hlt
    have hroot : √(2*a) ≤ √(2*a+ε^2) := sqrt_le_sqrt (le_add_of_nonneg_right (sq_nonneg ε))
    have h₁ := he'.trans_le (mul_le_mul_of_nonneg_left hroot hδ.le)
    change ε*Q < δ*√(2*a+ε^2) at h₁
    change -(a*Q-a*y) < -((a+ε^2)*Q-a*y-δ*(ε*√(2*a+ε^2)))
    nlinarith only [mul_pos hε (sub_pos.mpr h₁)]
  have hBase : 0 < prefactor a δ Q := by
    have hb : 0 < (δ/(π*Q^2)+√(a*δ^2/(2*π*Q^3)))/2 := by positivity
    exact hb.trans_le (prefactor_bounds ha hδ hQ).1
  exact (mul_lt_mul_of_pos_left he hBase).trans_le
    (mul_le_mul_of_nonneg_right hP (exp_nonneg _))

theorem cauchy_improves {δ : ℝ} (hδ : 0 < δ) (y : ℝ) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, cauchyDensity δ y < density ε 0 δ y := by
  let Q := q δ y
  have hQ : 0 < Q := q_pos hδ _
  let F (ε : ℝ) := scaled (ε*Q)*exp (ε*(δ-Q))
  have hlin : HasDerivWithinAt (fun ε : ℝ ↦ ε*Q) Q (Ioi 0) 0 := by
    simpa using ((hasDerivAt_id (0:ℝ)).mul_const Q).hasDerivWithinAt (s := Ioi 0)
  have hS : HasDerivWithinAt (fun ε ↦ scaled (ε*Q)) Q (Ioi 0) 0 := by
    have h := scaled_right_derivative.comp_of_eq 0 hlin
      (fun x hx ↦ show 0 < x*Q from mul_pos hx hQ) (by simp)
    simpa only [Function.comp_def, one_mul] using h
  have hE : HasDerivWithinAt (fun ε ↦ exp (ε*(δ-Q))) (δ-Q) (Ioi 0) 0 := by
    simpa using (((hasDerivAt_id (0:ℝ)).mul_const (δ-Q)).exp).hasDerivWithinAt (s := Ioi 0)
  have hF : HasDerivWithinAt F δ (Ioi 0) 0 := by
    convert hS.mul hE using 1
    simp [scaled_zero]
  have hsl := (hasDerivWithinAt_iff_tendsto_slope' (by simp : (0:ℝ) ∉ Ioi 0)).1 hF
  filter_upwards [hsl.eventually (Ioi_mem_nhds hδ), self_mem_nhdsWithin] with ε hε
    (hp : 0 < ε)
  change 0 < slope F 0 ε at hε
  rw [slope_def_field, sub_zero] at hε
  have hF₀ : F 0 = 1 := by simp [F,scaled_zero]
  rw [hF₀] at hε
  have hlt : 1 < F ε := sub_pos.mp ((div_pos_iff_of_pos_right hp).1 hε)
  have hd : density ε 0 δ y = cauchyDensity δ y*F ε := by
    unfold density prefactor exponent cauchyDensity
    change δ*scaled (ε*Q)/(π*Q^2)*exp (-(ε*Q-0*y-δ*√(ε^2-0^2))) = _
    have hQ2 : Q^2 = δ^2+y^2 := sq_sqrt (by positivity)
    rw [zero_mul,zero_pow (by decide : 2 ≠ 0),sub_zero,sub_zero,sqrt_sq hp.le,hQ2]
    have he : -(ε*Q-δ*ε) = ε*(δ-Q) := by ring
    unfold F
    rw [he]
    ring
  have hc : 0 < cauchyDensity δ y := by unfold cauchyDensity; positivity
  calc
    cauchyDensity δ y = cauchyDensity δ y*1 := by rw [mul_one]
    _ < cauchyDensity δ y*F ε := mul_lt_mul_of_pos_left hlt hc
    _ = _ := hd.symm


private theorem density_pos {α β δ y : ℝ} (hα : 0 < α) (hδ : 0 < δ) :
    0 < density α β δ y := by
  have hQ := q_pos hδ y
  have hp : 0 < (δ/(π*(q δ y)^2)+√(α*δ^2/(2*π*(q δ y)^3)))/2 := by positivity
  exact mul_pos (hp.trans_le (prefactor_bounds hα hδ hQ).1) (exp_pos _)

theorem cauchy_likelihood_improves {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (μ : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0, 0 < ε ∧
      (∏ i, cauchyDensity δ (x i-μ)) < likelihood x ε 0 δ μ := by
  let : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  have he := eventually_all.2 (fun i ↦ cauchy_improves hδ (x i-μ))
  filter_upwards [self_mem_nhdsWithin,he] with ε hε hh
  refine ⟨hε, Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ ?_) (fun i _ ↦ hh i)
    Finset.univ_nonempty⟩
  unfold cauchyDensity
  positivity

theorem skew_cauchy_likelihood_improves {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (μ : ℝ) {a δ s : ℝ} (ha : 0 < a) (hδ : 0 < δ) (hs : s = 1 ∨ s = -1) :
    ∀ᶠ ε : ℝ in 𝓝[>] 0,
      (|s*(a-ε^2)| < a ∧ likelihood x a (s*a) δ μ < likelihood x a (s*(a-ε^2)) δ μ) ∧
      (|s*a| < a+ε^2 ∧ likelihood x a (s*a) δ μ < likelihood x (a+ε^2) (s*a) δ μ) := by
  let i₀ : Fin n := ⟨0,hn⟩
  let : Nonempty (Fin n) := ⟨i₀⟩
  have ht := eventually_all.2 (fun i ↦ skew_cauchy_improves_free_tilt ha hδ (s*(x i-μ)))
  have hA := eventually_all.2 (fun i ↦ skew_cauchy_improves_fixed_tilt ha hδ (s*(x i-μ)))
  filter_upwards [ht,hA] with ε ht' hA'
  have hsabs : |s| = 1 := by rcases hs with rfl | rfl <;> norm_num
  have he (α β y : ℝ) : density α (s*β) δ y = density α β δ (s*y) := by
    rcases hs with rfl | rfl
    · simp
    · simp only [neg_one_mul]
      simpa only [neg_neg] using density_reflect α β δ (-y)
  have habs (b : ℝ) : |s*b| = |b| := by rw [abs_mul,hsabs,one_mul]
  refine ⟨⟨by rw [habs]; exact (ht' i₀).1, ?_⟩,
    ⟨by rw [habs]; exact (hA' i₀).1, ?_⟩⟩
  all_goals unfold likelihood; simp only [he]
  · exact Finset.prod_lt_prod_of_nonempty₀ (fun _ _ ↦ density_pos ha hδ)
      (fun i _ ↦ (ht' i).2) Finset.univ_nonempty
  · exact Finset.prod_lt_prod_of_nonempty₀ (fun _ _ ↦ density_pos ha hδ)
      (fun i _ ↦ (hA' i).2) Finset.univ_nonempty

/-- An explicit feasible right-oriented path to a regular IG density. -/
theorem ig_face_path {h t : ℝ} (hh : 0 < h) (ht : 0 < t) (y : ℝ) :
    (∀ᶠ a : ℝ in atTop, 0 < √(h/a) ∧ |a-t| < a) ∧
    Tendsto (fun a : ℝ ↦ density a (a-t) (√(h/a)) y) atTop (𝓝 (igDensity h t y)) := by
  have hp : ∀ᶠ a : ℝ in atTop, 0 < √(h/a) ∧ |a-t| < a := by
    filter_upwards [eventually_gt_atTop t] with a ha
    have hA := ht.trans ha
    exact ⟨sqrt_pos.2 (div_pos hh hA), by
      rw [abs_of_pos (sub_pos.mpr ha)]
      exact sub_lt_self _ ht⟩
  have hδ : Tendsto (fun a : ℝ ↦ √(h/a)) atTop (𝓝 0) := by
    simpa only [sqrt_zero,id_eq] using
      ((tendsto_id : Tendsto id atTop (atTop : Filter ℝ)).const_div_atTop h).sqrt
  have hH : Tendsto (fun a : ℝ ↦ a*√(h/a)^2) atTop (𝓝 h) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with a ha
    rw [sq_sqrt (div_nonneg hh.le ha.le)]
    exact (mul_div_cancel₀ h ha.ne').symm
  exact ⟨hp, regular_ig_face hh tendsto_id hδ tendsto_const_nhds hH tendsto_const_nhds hp⟩

theorem levy_likelihood_improves {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (μ : ℝ) {h : ℝ} (hh : 0 < h) :
    ∃ α β δ : ℝ, 0 < δ ∧ |β| < α ∧
      (∏ i, igDensity h 0 (x i-μ)) < likelihood x α β δ μ := by
  let : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  by_cases hy : ∀ i, 0 < x i-μ
  · have hε := eventually_all.2 (fun i ↦ levy_improves hh (hy i))
    have hf : ∀ᶠ e : ℝ in 𝓝[>] 0, 0 < e := self_mem_nhdsWithin
    obtain ⟨e,hp,he⟩ := (hf.and hε).exists
    let t := e^2
    have ht : 0 < t := sq_pos_of_pos hp
    have hb : (∏ i, igDensity h 0 (x i-μ)) < (∏ i, igDensity h t (x i-μ)) := by
      apply Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ ?_) (fun i _ ↦ he i)
        Finset.univ_nonempty
      unfold igDensity
      have hpos := hy i
      rw [ite_eq_left hpos]
      positivity
    have hF (S : Finset (Fin n)) :
        Tendsto (fun a : ℝ ↦ ∏ i ∈ S, density a (a-t) (√(h/a)) (x i-μ))
          atTop (𝓝 (∏ i ∈ S, igDensity h t (x i-μ))) := by
      induction S using Finset.induction_on with
      | empty => simp
      | insert i S hni ih =>
        simpa only [Finset.prod_insert hni] using ((ig_face_path hh ht (x i-μ)).2.mul ih)
    have hL := (hF Finset.univ).eventually (Ioi_mem_nhds hb)
    obtain ⟨a,ha,hLa⟩ := ((ig_face_path hh ht 0).1.and hL).exists
    exact ⟨a,a-t,√(h/a),ha.1,ha.2,hLa⟩
  · push Not at hy
    obtain ⟨i,hi⟩ := hy
    have he : (∏ j, igDensity h 0 (x j-μ)) = 0 := by
      apply Finset.prod_eq_zero (Finset.mem_univ i)
      simp only [igDensity, ite_eq_right (not_lt.mpr hi)]
    refine ⟨1,0,1,by norm_num,by norm_num,?_⟩
    rw [he]
    exact Finset.prod_pos fun _ _ ↦ density_pos zero_lt_one zero_lt_one


/-- Exact attainment criterion once strict superlevels above the boundary value
have been proved compact, and that value is bounded by the supremum of the interior. -/
theorem compact_superlevel_attainment_iff {Θ : Type*} [TopologicalSpace Θ]
    (L : Θ → ℝ) (D : Set Θ) (b : ℝ)
    (hD : D.Nonempty) (hL : ContinuousOn L D)
    (hreach : b ≤ sSup (L '' D))
    (hK : ∀ c > b, IsCompact {θ ∈ D | c ≤ L θ}) :
    (∃ θ ∈ D, IsMaxOn L D θ) ↔ ∃ θ ∈ D, b ≤ L θ := by
  constructor
  · rintro ⟨θ,hθ,hm⟩
    have hs : sSup (L '' D) ≤ L θ := csSup_le (hD.image L) (by
      rintro _ ⟨u,hu,rfl⟩
      exact hm hu)
    exact ⟨θ,hθ,hreach.trans hs⟩
  · rintro ⟨θ,hθ,hbθ⟩
    by_cases h : ∀ u ∈ D, L u ≤ L θ
    · exact ⟨θ,hθ,h⟩
    · push Not at h
      obtain ⟨u,hu,hlt⟩ := h
      let C := {v ∈ D | L u ≤ L v}
      have hc := hK (L u) (hbθ.trans_lt hlt)
      have hC : u ∈ C := ⟨hu,le_rfl⟩
      obtain ⟨v,hv,hmax⟩ := hc.exists_isMaxOn ⟨u,hC⟩
        (hL.mono (show C ⊆ D from fun _ h ↦ h.1))
      refine ⟨v,hv.1,?_⟩
      intro w hw
      by_cases hw' : L u ≤ L w
      · exact hmax ⟨hw,hw'⟩
      · exact (le_of_not_ge hw').trans hv.2

end
end UnivariateML.NIGFaces
end
