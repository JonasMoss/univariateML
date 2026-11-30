module

public import Mathlib.Analysis.Convex.Function
public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Analysis.Real.Sqrt
public import Mathlib.Analysis.SpecialFunctions.Trigonometric.Basic

import Mathlib.Tactic

set_option linter.style.header false

/-! Fixed-tilt and fixed-threshold likelihood profiles for NIG and its IG face. -/

@[expose] public section

namespace UnivariateML.NIGProfile

open Finset Set Real

noncomputable section

def average {n : ℕ} (x : Fin n → ℝ) : ℝ := (∑ i, x i) / n

def tilt (n : ℕ) (α δ y β : ℝ) : ℝ :=
  n * (δ * √(α ^ 2 - β ^ 2) + y * β)

private theorem radicand {α β : ℝ} (_ha : 0 < α) (hb : β ∈ Ioo (-α) α) :
    0 < α ^ 2 - β ^ 2 := by
  have h := mul_pos (sub_pos.mpr hb.2) (show 0 < α + β by linarith [hb.1])
  nlinarith

theorem tilt_strictConcave {n : ℕ} (hn : 0 < n) {α δ : ℝ}
    (ha : 0 < α) (hd : 0 < δ) (y : ℝ) :
    StrictConcaveOn ℝ (Ioo (-α) α) (tilt n α δ y) := by
  refine ⟨convex_Ioo _ _, ?_⟩
  intro x hx z hz hxz a b ha' hb' hab
  simp only [smul_eq_mul]
  have hm := (convex_Ioo (-α) α) hx hz ha'.le hb'.le hab
  have hxq := sq_sqrt (radicand ha hx).le
  have hzq := sq_sqrt (radicand ha hz).le
  have hmq := sq_sqrt (radicand ha hm).le
  simp only [smul_eq_mul] at hmq
  have heq :
      (√(α ^ 2 - (a*x+b*z)^2))^2 -
          (a*√(α^2-x^2)+b*√(α^2-z^2))^2 =
        a*b*((x-z)^2+(√(α^2-x^2)-√(α^2-z^2))^2) := by
    rw [hmq]
    linear_combination -a*(a+b)*hxq - b*(a+b)*hzq -
      α^2*(a+b+1)*hab
  have hp : 0 < (x-z)^2 := sq_pos_of_ne_zero (sub_ne_zero.mpr hxz)
  have hs : a*√(α^2-x^2)+b*√(α^2-z^2) < √(α^2-(a*x+b*z)^2) := by
    have hh := mul_pos (mul_pos ha' hb') (add_pos_of_pos_of_nonneg hp
      (sq_nonneg (√(α^2-x^2)-√(α^2-z^2))))
    nlinarith [sqrt_nonneg (α^2-(a*x+b*z)^2)]
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hh := mul_pos (mul_pos hn' hd) (sub_pos.mpr hs)
  unfold tilt
  linarith only [show (n : ℝ)*δ*(√(α^2-(a*x+b*z)^2) -
      (a*√(α^2-x^2)+b*√(α^2-z^2))) =
    (n : ℝ)*(δ*√(α^2-(a*x+b*z)^2)+y*(a*x+b*z)) -
      (a*(n*(δ*√(α^2-x^2)+y*x))+b*(n*(δ*√(α^2-z^2)+y*z))) by ring, hh]

theorem tilt_unique {n : ℕ} (hn : 0 < n) {α δ : ℝ} (ha : 0 < α)
    (hd : 0 < δ) (y : ℝ) :
    let q := √(δ ^ 2 + y ^ 2)
    let β₀ := α * y / q
    β₀ ∈ Ioo (-α) α ∧ tilt n α δ y β₀ = n * α * q ∧
      ∀ β ∈ Ioo (-α) α, β ≠ β₀ → tilt n α δ y β < tilt n α δ y β₀ := by
  dsimp only
  let q := √(δ ^ 2 + y ^ 2)
  change α*y/q ∈ Ioo (-α) α ∧ tilt n α δ y (α*y/q) = n*α*q ∧ _
  have hq : 0 < q := sqrt_pos.2 (by positivity)
  have hq2 : q^2 = δ^2+y^2 := sq_sqrt (by positivity)
  have hy : |y| < q := by
    nlinarith [sq_abs y, abs_nonneg y, sq_pos_of_pos hd]
  have hb : α*y/q ∈ Ioo (-α) α := by
    have h := abs_lt.mp hy
    exact ⟨(lt_div_iff₀ hq).2 (by nlinarith [mul_pos ha (show 0 < y+q by linarith)]),
      (div_lt_iff₀ hq).2 (by nlinarith [mul_pos ha (sub_pos.mpr h.2)])⟩
  have hs : √(α^2-(α*y/q)^2) = α*δ/q := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
    field_simp
    nlinarith [congrArg (fun v : ℝ ↦ α^2*v) hq2]
  have hv : tilt n α δ y (α*y/q) = n*α*q := by
    rw [tilt, hs]
    field_simp
    linarith only [hq2]
  refine ⟨hb, hv, ?_⟩
  intro β hβ hne
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hbound : ∀ b ∈ Ioo (-α) α, tilt n α δ y b ≤ n*α*q := by
    intro b hb'
    have he : (α*q)^2-(δ*√(α^2-b^2)+y*b)^2 =
        (δ*b-y*√(α^2-b^2))^2 := by
      linear_combination α^2*hq2 -
        (δ^2+y^2)*sq_sqrt (radicand ha hb').le
    rw [tilt, mul_assoc (n : ℝ)]
    apply mul_le_mul_of_nonneg_left _ hn'.le
    by_contra! h
    nlinarith [mul_pos ha hq, sq_nonneg (δ*b-y*√(α^2-b^2))]
  apply lt_of_le_of_ne ((hbound β hβ).trans_eq hv.symm)
  intro heq
  have hm := (tilt_strictConcave hn ha hd y).2 hβ hb hne
    (show (0:ℝ)<1/2 by norm_num) (show (0:ℝ)<1/2 by norm_num)
    (show (1:ℝ)/2+1/2=1 by norm_num)
  have hmem := (convex_Ioo (-α) α) hβ hb
    (show (0:ℝ)≤1/2 by norm_num) (show (0:ℝ)≤1/2 by norm_num)
    (show (1:ℝ)/2+1/2=1 by norm_num)
  have hh := hbound _ hmem
  rw [heq, hv] at hm
  simp only [smul_eq_mul] at hm hh
  linarith

def igMeanLog {n : ℕ} (y : Fin n → ℝ) (h t : ℝ) : ℝ :=
  (1/2 : ℝ)*log (h/(2*π)) - (3/2 : ℝ)*average (fun i ↦ log (y i)) +
    √(2*h*t) - h/2*average (fun i ↦ (y i)⁻¹) - t*average y

private theorem average_pos {n : ℕ} (hn : 0 < n) {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) : 0 < average y := by
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  exact div_pos (sum_pos (fun i _ ↦ hy i) univ_nonempty) (by exact_mod_cast hn)

private theorem reciprocal_gap {n : ℕ} (hn : 0 < n) {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) :
    average (fun i ↦ (y i)⁻¹) - (average y)⁻¹ =
      average (fun i ↦ (y i-average y)^2/y i)/(average y)^2 := by
  let m := average y
  have hm := average_pos hn hy
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have he : ∀ i, (y i-m)^2/y i = y i-2*m+m^2*(y i)⁻¹ := by
    intro i
    field_simp [(hy i).ne']
    ring
  change average (fun i ↦ (y i)⁻¹) - m⁻¹ =
    average (fun i ↦ (y i-m)^2/y i)/m^2
  simp only [he, average, sum_add_distrib, sum_sub_distrib, ← mul_sum,
    sum_const, card_univ, Fintype.card_fin, nsmul_eq_mul]
  have hs : ∑ i, y i = m*n := ((div_eq_iff hn').mp (show (∑ i, y i) / n = m from rfl))
  rw [hs]
  field_simp [hn', show m ≠ 0 from hm.ne']
  ring

theorem threshold_ig_profile {n : ℕ} (hn : 0 < n) (d : Fin n → ℝ) {g : ℝ}
    (hg : 0 < g) (hd : ∀ i, 0 ≤ d i) (hne : ∃ i j, d i ≠ d j) :
    let y := fun i ↦ d i + g
    let m := average y
    let h₀ := (average (fun i ↦ (y i)⁻¹) - m⁻¹)⁻¹
    let t₀ := h₀/(2*m^2)
    0 < h₀ ∧ 0 < t₀ ∧
      h₀ = m^2 / average (fun i ↦ (d i-average d)^2/(d i+g)) ∧
      √(h₀/(2*t₀)) = m ∧
      igMeanLog y h₀ t₀ =
        (1/2 : ℝ)*(log (h₀/(2*π))-1)-(3/2 : ℝ)*average (fun i ↦ log (d i+g)) ∧
      ∀ h t : ℝ, 0 < h → 0 < t → (h,t) ≠ (h₀,t₀) →
        igMeanLog y h t < igMeanLog y h₀ t₀ := by
  dsimp only
  let y := fun i ↦ d i + g
  let m := average y
  let k := average (fun i ↦ (y i)⁻¹) - m⁻¹
  let h₀ := k⁻¹
  let t₀ := h₀/(2*m^2)
  have hy : ∀ i, 0 < y i := fun i ↦ add_pos_of_nonneg_of_pos (hd i) hg
  have hm : 0 < m := average_pos hn hy
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hgapeq : k = average (fun i ↦ (y i-m)^2/y i)/m^2 :=
    reciprocal_gap hn hy
  have hw : ∃ i, y i ≠ m := by
    obtain ⟨i,j,hij⟩ := hne
    by_contra! h
    exact hij (add_right_cancel ((h i).trans (h j).symm))
  have hvar : 0 < average (fun i ↦ (y i-m)^2/y i) := by
    obtain ⟨i, hi⟩ := hw
    exact div_pos (sum_pos' (fun j _ ↦ div_nonneg (sq_nonneg _) (hy j).le)
      ⟨i, mem_univ _, div_pos (sq_pos_of_ne_zero (sub_ne_zero.mpr hi)) (hy i)⟩) hn'
  have hk : 0 < k := by rw [hgapeq]; positivity
  have hh₀ : 0 < h₀ := inv_pos.mpr hk
  have ht₀ : 0 < t₀ := by exact div_pos hh₀ (by positivity)
  have hmean : m = average d+g := by
    simp only [m, y, average, sum_add_distrib, sum_const, card_univ,
      Fintype.card_fin, nsmul_eq_mul]
    field_simp
  have hshape : h₀ = m^2 / average (fun i ↦ (d i-average d)^2/(d i+g)) := by
    have he : (fun i ↦ (y i-m)^2/y i) =
        (fun i ↦ (d i-average d)^2/(d i+g)) := by
      funext i
      dsimp [y]
      rw [hmean]
      ring
    change k⁻¹ = _
    rw [hgapeq, he, inv_div]
  have hmt : h₀/(2*t₀) = m^2 := by
    dsimp [t₀]
    field_simp [hm.ne', hh₀.ne']
  have hhk : h₀*k = 1 := inv_mul_cancel₀ hk.ne'
  have hdecomp (h t : ℝ) (hh : 0 < h) (ht : 0 < t) :
      igMeanLog y h t =
        (1/2 : ℝ)*(log (h/(2*π))-h*k) -
          (3/2 : ℝ)*average (fun i ↦ log (y i)) -
          m*(√t-√h/(√2*m))^2 := by
    have hs : √(2*h*t) = √2*√h*√t := by
      rw [sqrt_mul (mul_nonneg (by norm_num : (0:ℝ) ≤ 2) hh.le), sqrt_mul (by norm_num : (0:ℝ) ≤ 2)]
    unfold igMeanLog
    rw [hs]
    change _ - _ + _ - _ - t*m = _
    dsimp [k]
    field_simp [hm.ne', show √(2:ℝ) ≠ 0 by positivity]
    ring_nf
    rw [sq_sqrt ht.le, sq_sqrt hh.le, show √(2:ℝ)^3 = 2*√2 by rw [pow_succ, sq_sqrt (by norm_num : (0:ℝ) ≤ 2)], sq_sqrt (by norm_num : (0:ℝ) ≤ 2)]
    ring
  have hts : √t₀ = √h₀/(√2*m) := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
    dsimp [t₀]
    field_simp
    linear_combination -h₀ * (sq_sqrt (by norm_num : (0:ℝ) ≤ 2))
      + 2 * (sq_sqrt hh₀.le)
  have hprof := hdecomp h₀ t₀ hh₀ ht₀
  rw [hts, sub_self, zero_pow (by decide : 2 ≠ 0), mul_zero, sub_zero, hhk] at hprof
  change 0 < h₀ ∧ 0 < t₀ ∧ _ ∧ √(h₀/(2*t₀)) = m ∧ _ ∧ _
  refine ⟨hh₀, ht₀, hshape, by rw [hmt, sqrt_sq hm.le], hprof, ?_⟩
  intro h t hh ht hpair
  change igMeanLog y h t < igMeanLog y h₀ t₀
  rw [hdecomp h t hh ht, hprof]
  have hratio : 0 < h/h₀ := div_pos hh hh₀
  have hlog : log (h/h₀) = log (h/(2*π))-log (h₀/(2*π)) := by
    rw [log_div hh.ne' hh₀.ne', log_div hh.ne' (by positivity),
      log_div hh₀.ne' (by positivity)]
    ring
  have hr : h/h₀ = h*k := by simp [h₀, div_eq_mul_inv]
  by_cases he : h = h₀
  · subst h
    have htne : t ≠ t₀ := fun e ↦ hpair (by rw [e])
    have hsne : √t-√h₀/(√2*m) ≠ 0 := by
      rw [← hts]
      intro e
      apply htne
      exact (sqrt_inj ht.le ht₀.le).mp (sub_eq_zero.mp e)
    have hp := mul_pos hm (sq_pos_of_ne_zero hsne)
    linarith only [hhk, hp, congrArg (fun v : ℝ ↦ v/2) hhk]
  · have hl := log_lt_sub_one_of_pos hratio (by
      intro e
      exact he ((div_eq_iff hh₀.ne').mp e |>.trans (one_mul h₀)))
    rw [hlog, hr] at hl
    have hp := mul_nonneg hm.le (sq_nonneg (√t-√h/(√2*m)))
    linarith only [hl, hp]

theorem threshold_ig_constant_unbounded {n : ℕ} (hn : 0 < n) {m : ℝ}
    (hm : 0 < m) (B : ℝ) :
    ∃ h t : ℝ, 0 < h ∧ 0 < t ∧ B < igMeanLog (fun _ : Fin n ↦ m) h t := by
  let h := 2*π*exp (2*B+3*log m+2)
  have hp : 0 < h := by dsimp [h]; positivity
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hav (a : ℝ) : average (fun _ : Fin n ↦ a) = a := by
    simp [average, hn']
  have ht : 0 < h/(2*m^2) := by positivity
  refine ⟨h, h/(2*m^2), hp, ht, ?_⟩
  have hs : √(2*h*(h/(2*m^2))) = h/m := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos hp hm)).2
    field_simp
  have hl : h/(2*π) = exp (2*B+3*log m+2) := by
    dsimp [h]
    field_simp [pi_ne_zero]
  simp only [igMeanLog, hav, hs, hl, log_exp]
  field_simp [hm.ne']
  nlinarith only [hm]

theorem tilt_is_sample_log_term {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (α δ μ β : ℝ) :
    tilt n α δ (average (fun i ↦ x i-μ)) β =
      n*δ*√(α^2-β^2) + β*∑ i, (x i-μ) := by
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  unfold tilt average
  field_simp [hn']

end
end UnivariateML.NIGProfile
end
