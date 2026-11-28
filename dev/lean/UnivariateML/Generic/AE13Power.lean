module

public import Mathlib.Analysis.SpecialFunctions.Pow.Real
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
public import Mathlib.Data.Finset.Card
public import Mathlib.Data.Fintype.Card

import Mathlib.Tactic.ByContra
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity

set_option linter.style.header false

@[expose] public section

open Real

namespace UnivariateML.AE13Power

/-- The joined power score is injective over the entire line at superunit
shape, even when a comparison crosses its own join. -/
theorem strictAnti_joined_score {c a b p : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hp : 1 < p) :
    StrictAnti (fun x : ℝ ↦
      a * (max (c-x) 0) ^ (p-1) - b * (max (x-c) 0) ^ (p-1)) := by
  intro x y hxy
  have hd := sub_pos.mpr hp
  have hr {u v : ℝ} (hu : 0 ≤ u) (huv : u < v) : u ^ (p-1) < v ^ (p-1) :=
    strictMonoOn_rpow_Ici_of_exponent_pos hd hu (hu.trans huv.le) huv
  have hL : max (c-y) 0 ≤ max (c-x) 0 := max_le_max (by linarith) le_rfl
  have hR : max (x-c) 0 ≤ max (y-c) 0 := max_le_max (by linarith) le_rfl
  by_cases hy : y ≤ c
  · have hl : max (c-y) 0 < max (c-x) 0 := by
      rw [max_eq_left (sub_nonneg.mpr hy), max_eq_left (by linarith : 0 ≤ c-x)]
      linarith
    dsimp only
    linarith only [mul_lt_mul_of_pos_left (hr (le_max_right _ _) hl) ha,
      mul_le_mul_of_nonneg_left (rpow_le_rpow (le_max_right _ _) hR hd.le) hb.le]
  · have hr' : max (x-c) 0 < max (y-c) 0 := by
      rw [max_eq_left (sub_nonneg.mpr (le_of_not_ge hy))]
      exact max_lt (by linarith) (sub_pos.mpr (lt_of_not_ge hy))
    dsimp only
    linarith only [mul_le_mul_of_nonneg_left (rpow_le_rpow (le_max_right _ _) hL hd.le) ha.le,
      mul_lt_mul_of_pos_left (hr (le_max_right _ _) hr') hb]

/-- An injective score cannot coincide with a two-valued score on every
level of a four-level chart even after removing one contact coordinate. -/
theorem differs_off_contact {n : ℕ} (hn : 4 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) {f : ℝ → ℝ} (hf : Function.Injective f)
    (g : Fin n → ℝ) (j : Fin n) (a b : ℝ)
    (hg : ∀ i ≠ j, g i = a ∨ g i = b) : ∃ i ≠ j, f (x i) ≠ g i := by
  classical
  by_contra! h
  let S := Finset.univ.erase j
  have hsub : S.image (f ∘ x) ⊆ ({a,b} : Finset ℝ) := by
    intro z hz
    obtain ⟨i,hi,rfl⟩ := Finset.mem_image.mp hz
    have hij := (Finset.mem_erase.mp hi).1
    simpa only [Function.comp_apply, h i hij, Finset.mem_insert, Finset.mem_singleton] using hg i hij
  have hc := Finset.card_le_card hsub
  rw [Finset.card_image_of_injective _ (hf.comp hx)] at hc
  have hS := Finset.card_erase_add_one (s := Finset.univ) (Finset.mem_univ j)
  have hab : ({a,b} : Finset ℝ).card ≤ 2 := by
    calc
      _ ≤ ({b} : Finset ℝ).card + 1 := Finset.card_insert_le a {b}
      _ = 2 := by simp
  change S.card + 1 = _ at hS
  rw [Finset.card_univ, Fintype.card_fin] at hS
  omega

open Filter Set
open scoped Topology

/-- The profiled positive-power cost at a subunit contact has an unbounded
one-sided derivative, with or without other residuals on that side. -/
theorem subunit_profile_slope {A k p q : ℝ} (hA : 0 ≤ A) (hk : 0 < k)
    (hp : 0 < p) (hp' : p < 1) (hq : 0 < q) (hq' : q ≤ 1) :
    Tendsto (deriv (fun r : ℝ ↦ (A + k*r^p)^q)) (𝓝[>] 0) atTop := by
  have hbase : 0 < A+k := add_pos_of_nonneg_of_pos hA hk
  have hc : 0 < q*k*p*(A+k)^(q-1) := by positivity
  have ht := (tendsto_rpow_neg_nhdsGT_zero (sub_neg.mpr hp')).const_mul_atTop hc
  refine tendsto_atTop_mono' _ ?_ ht
  filter_upwards [Ioo_mem_nhdsGT (show (0 : ℝ) < 1 from zero_lt_one)] with r hr
  have hS : 0 < A+k*r^p := add_pos_of_nonneg_of_pos hA (mul_pos hk (rpow_pos_of_pos hr.1 _))
  have hinner := ((hasDerivAt_rpow_const (x := r) (p := p) (Or.inl hr.1.ne')).const_mul k).const_add A
  have hd := hinner.rpow_const (p := q) (Or.inl hS.ne')
  have hbound : A+k*r^p ≤ A+k := by
    have h := rpow_le_one hr.1.le hr.2.le hp.le
    nlinarith only [mul_le_mul_of_nonneg_left h hk.le]
  have hpow := rpow_le_rpow_of_nonpos hS hbound (sub_nonpos.mpr hq')
  have hcoef : 0 ≤ q*k*p*r^(p-1) := mul_nonneg (by positivity) (rpow_nonneg hr.1.le _)
  have h := mul_le_mul_of_nonneg_left hpow hcoef
  rw [hd.deriv]
  convert h using 1 <;> ring

/-- At a common exterior of two distinct joins, a fixed subunit power
allows equality of their two nonzero score magnitudes at most once. -/
theorem subunit_exterior_unique {d a b p r s : ℝ} (hd : 0 < d) (ha : 0 < a) (_hb : 0 < b)
    (hp : p < 1) (hr : 0 < r) (hs : 0 < s)
    (h₁ : a*r^(p-1) = b*(r+d)^(p-1)) (h₂ : a*s^(p-1) = b*(s+d)^(p-1)) :
    r = s := by
  have hl (t : ℝ) (ht : 0 < t) (h : a*t^(p-1) = b*(t+d)^(p-1)) :
      (t/(t+d))^(p-1) = b/a := by
    rw [div_rpow ht.le (by positivity : 0 ≤ t+d)]
    have hh := rpow_pos_of_pos (add_pos ht hd) (p-1)
    field_simp [ha.ne',hh.ne']
    simpa only [mul_comm] using h
  have h := (hl r hr h₁).trans (hl s hs h₂).symm
  have hpos (t : ℝ) (ht : 0 < t) : 0 < t/(t+d) := div_pos ht (add_pos ht hd)
  have e := strictAntiOn_rpow_Ioi_of_exponent_neg (sub_neg.mpr hp) |>.injOn
    (hpos r hr) (hpos s hs) h
  have he := (div_eq_div_iff (add_pos hr hd).ne' (add_pos hs hd).ne').mp e
  have hz : (r-s)*d = 0 := by linear_combination he
  exact sub_eq_zero.mp ((mul_eq_zero.mp hz).resolve_right hd.ne')

end UnivariateML.AE13Power

end
