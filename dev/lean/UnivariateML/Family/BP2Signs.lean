module

public import UnivariateML.Family.BP2Representation
public import UnivariateML.Family.BP2Stieltjes

import Mathlib.Algebra.Order.Floor.Semiring
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Sign separators of the binomial kernel

Before the final unit interval the kernel has at most one downward crossing.
The final unit interval contains at most one possible downward jump. Each
affine piece there gives at most one upward crossing.
-/

@[expose] public section

open Finset Set MeasureTheory Filter

namespace UnivariateML.BP2

open BinomialSize (mean)

noncomputable section

variable {n : ℕ} {x : Fin n → ℕ}

private theorem tail_nonneg (a y : ℝ) : 0 ≤ tail a y := by
  by_cases h : y ∈ Ico 0 a <;> simp [tail, h]

private theorem tail_le_one (a y : ℝ) : tail a y ≤ 1 := by
  by_cases h : y ∈ Ico 0 a <;> simp [tail, h]

private theorem survival_nonneg (x : Fin n → ℕ) (y : ℝ) : 0 ≤ survival x y :=
  div_nonneg (sum_nonneg fun _ _ ↦ tail_nonneg _ _) (Nat.cast_nonneg _)

private theorem survival_le_one (hn : 0 < n) (x : Fin n → ℕ) (y : ℝ) :
    survival x y ≤ 1 := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  apply (div_le_iff₀ hn').mpr
  simpa using sum_le_sum (s := univ) (g := fun _ : Fin n ↦ (1 : ℝ))
    (fun i _ ↦ tail_le_one (x i) y)

private theorem survival_anti (x : Fin n → ℕ) {y z : ℝ} (hy : 0 ≤ y) (hyz : y ≤ z) :
    survival x z ≤ survival x y := by
  unfold survival
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg _)
  apply sum_le_sum
  intro i _
  by_cases hz : z < (x i : ℝ)
  · simp [tail, hy, hy.trans hyz, hz, hyz.trans_lt hz]
  · simpa [tail, hz] using tail_nonneg (x i) y

private theorem survival_zero (x : Fin n → ℕ) {y : ℝ} (hy : (maxCount x : ℝ) ≤ y) :
    survival x y = 0 := by
  have h (i : Fin n) : ¬ y < (x i : ℝ) :=
    not_lt_of_ge ((by exact_mod_cast le_maxCount x i : (x i : ℝ) ≤ maxCount x).trans hy)
  simp [survival, tail, h]

private theorem survival_zero_le_mean (x : Fin n → ℕ) : survival x 0 ≤ mean x := by
  unfold survival mean
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg _)
  apply sum_le_sum
  intro i _
  by_cases h : x i = 0
  · simp [tail, h]
  · exact (tail_le_one _ _).trans (by exact_mod_cast (show 1 ≤ x i by omega))

private theorem survival_eq_in_cell (x : Fin n → ℕ) {k : ℕ} {y z : ℝ}
    (hyk : (k : ℝ) ≤ y) (hy : y < (k : ℝ) + 1)
    (hzk : (k : ℝ) ≤ z) (hz : z < (k : ℝ) + 1) :
    survival x y = survival x z := by
  unfold survival
  congr 1
  apply sum_congr rfl
  intro i _
  have hy0 : 0 ≤ y := (Nat.cast_nonneg k).trans hyk
  have hz0 : 0 ≤ z := (Nat.cast_nonneg k).trans hzk
  by_cases hi : x i ≤ k
  · have h : (x i : ℝ) ≤ k := by exact_mod_cast hi
    simp [tail, not_lt_of_ge (h.trans hyk), not_lt_of_ge (h.trans hzk)]
  · have h : (k : ℝ) + 1 ≤ x i := by
      exact_mod_cast (show k + 1 ≤ x i by omega)
    simp [tail, hy0, hz0, hy.trans_le h, hz.trans_le h]

private theorem initial_formula (x : Fin n → ℕ) {y : ℝ} (hy : 0 ≤ y) (h1 : y < 1) :
    kernel x y = survival x 0 - min y (mean x) := by
  have hs : survival x y = survival x 0 :=
    survival_eq_in_cell x (k := 0) (by simpa using hy) (by simpa using h1)
      (by norm_num) (by norm_num)
  rw [kernel_formula x hy, hs, max_eq_right (by linarith : 0 ≤ 1 - y)]
  by_cases h : y ≤ mean x
  · rw [min_eq_left h, max_eq_right (by linarith : 0 ≤ mean x + 1 - y),
      min_eq_left (by linarith)]
    ring
  · rw [min_eq_right (le_of_not_ge h),
      max_eq_right (by linarith [mean_nonneg x] : 0 ≤ mean x + 1 - y),
      min_eq_right (by linarith)]
    ring

private theorem kernel_nonpos_middle (hn : 0 < n) {y : ℝ} (hy : survival x 0 ≤ y)
    (hyA : y < max 1 (mean x)) : kernel x y ≤ 0 := by
  have hy0 : 0 ≤ y := (survival_nonneg x 0).trans hy
  by_cases h1 : y < 1
  · rw [initial_formula x hy0 h1]
    exact sub_nonpos.mpr (le_min hy (survival_zero_le_mean x))
  · have h1' : 1 ≤ y := le_of_not_gt h1
    have hμ : y < mean x := lt_of_not_ge fun h ↦ hyA.not_ge (max_le h1' h)
    rw [kernel_formula x hy0, max_eq_left (by linarith : 1 - y ≤ 0),
      max_eq_right (by linarith : 0 ≤ mean x + 1 - y), min_eq_left (by linarith), add_zero]
    exact sub_nonpos.mpr (survival_le_one hn x y)

private theorem late_formula (x : Fin n → ℕ) {y : ℝ} (hy : max 1 (mean x) ≤ y)
    (hu : y ≤ mean x + 1) : kernel x y = y - (mean x + 1 - survival x y) := by
  have h1 := (le_max_left 1 (mean x)).trans hy
  have hm := (le_max_right 1 (mean x)).trans hy
  rw [kernel_formula x (by linarith), max_eq_left (by linarith : 1 - y ≤ 0),
    max_eq_right (sub_nonneg.mpr hu), min_eq_right (by linarith)]
  ring

private theorem kernel_nonneg_late (x : Fin n → ℕ) {y : ℝ} (hy : mean x + 1 ≤ y) :
    0 ≤ kernel x y := by
  have h := mean_nonneg x
  rw [kernel_formula x (by linarith), max_eq_left (by linarith : 1 - y ≤ 0),
    max_eq_left (sub_nonpos.mpr hy), min_eq_right zero_le_one, add_zero, sub_zero]
  exact survival_nonneg x y

private theorem kernel_sign_regions (x : Fin n → ℕ) (hn : 0 < n) :
    ∃ p b c d : ℝ, p ≤ b ∧ b ≤ c ∧ c ≤ d ∧
      (∀ y, 0 ≤ y → y < p → 0 ≤ kernel x y) ∧
      (∀ y, p ≤ y → y < b → kernel x y ≤ 0) ∧
      (∀ y, b ≤ y → y < c → 0 ≤ kernel x y) ∧
      (∀ y, c ≤ y → y < d → kernel x y ≤ 0) ∧
      (∀ y, d ≤ y → 0 ≤ kernel x y) ∧
      ((maxCount x : ℝ) < mean x + 1 → ∀ y, c ≤ y → kernel x y ≤ 0) ∧
      ((maxCount x : ℝ) = mean x + 1 → c = d) := by
  let p := survival x 0
  let A := max 1 (mean x)
  let k := ⌊mean x⌋₊
  let c : ℝ := (k : ℝ) + 1
  let U := mean x + 1
  let b := min c (U - survival x A)
  let d := max c (U - survival x c)
  have hμ := mean_nonneg x
  have hk : (k : ℝ) ≤ mean x := Nat.floor_le hμ
  have hcμ : mean x < c := Nat.lt_floor_add_one _
  have hc1 : 1 ≤ c := by
    dsimp [c]
    linarith [Nat.cast_nonneg (α := ℝ) k]
  have hAc : A ≤ c := max_le hc1 hcμ.le
  have hcU : c ≤ U := by dsimp [c, U]; linarith
  have hp1 : p ≤ 1 := survival_le_one hn x 0
  have hpμ : p ≤ mean x := survival_zero_le_mean x
  have hAb : A ≤ U - survival x A := by
    apply max_le
    · have hs : survival x A ≤ p :=
        survival_anti x le_rfl (zero_le_one.trans (le_max_left 1 (mean x)))
      dsimp [U]
      linarith
    · have hs := survival_le_one hn x A
      dsimp [U]
      linarith
  have hAb' : A ≤ b := le_min hAc hAb
  have hbc : b ≤ c := min_le_left _ _
  have hcd : c ≤ d := le_max_left _ _
  have hdU : d ≤ U := max_le hcU (sub_le_self _ (survival_nonneg x c))
  have hpb : p ≤ b := hp1.trans ((le_max_left _ _).trans hAb')
  have hfirst (y : ℝ) (hy : A ≤ y) (hyc : y < c) :
      kernel x y = y - (U - survival x A) := by
    rw [late_formula x hy (hyc.le.trans hcU), survival_eq_in_cell x
      (hk.trans ((le_max_right 1 (mean x)).trans hy)) hyc
      (hk.trans (le_max_right 1 (mean x))) (hy.trans_lt hyc)]
  have hsecond (y : ℝ) (hy : c ≤ y) (hyU : y < U) :
      kernel x y = y - (U - survival x c) := by
    have hnext : U ≤ ((k + 1 : ℕ) : ℝ) + 1 := by push_cast; dsimp [U, c] at hcμ ⊢; linarith
    have hc' : (↑(k + 1) : ℝ) = c := by push_cast; rfl
    rw [late_formula x (hAc.trans hy) hyU.le, survival_eq_in_cell x (k := k + 1)
      (hc'.le.trans hy) (hyU.trans_le hnext) hc'.le (by rw [hc']; linarith)]
  refine ⟨p, b, c, d, hpb, hbc, hcd, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · intro y hy hyp
    rw [initial_formula x hy (hyp.trans_le hp1), min_eq_left (hyp.le.trans hpμ)]
    exact sub_nonneg.mpr hyp.le
  · intro y hyp hyb
    by_cases hyA : y < A
    · exact kernel_nonpos_middle hn hyp hyA
    · rw [hfirst y (le_of_not_gt hyA) (hyb.trans_le hbc)]
      exact sub_nonpos.mpr (hyb.le.trans (min_le_right _ _))
  · intro y hyb hyc
    rw [hfirst y (hAb'.trans hyb) hyc]
    apply sub_nonneg.mpr
    by_contra! h
    exact (not_lt_of_ge hyb) (lt_min hyc h)
  · intro y hyc hyd
    rw [hsecond y hyc (hyd.trans_le hdU)]
    apply sub_nonpos.mpr
    by_contra! h
    exact (not_lt_of_ge (max_le hyc h.le)) hyd
  · intro y hyd
    by_cases hyU : y < U
    · rw [hsecond y (hcd.trans hyd) hyU]
      exact sub_nonneg.mpr ((le_max_right _ _).trans hyd)
    · exact kernel_nonneg_late x (le_of_not_gt hyU)
  · intro hm y hyc
    have hmc : (maxCount x : ℝ) ≤ c := by
      by_contra! h
      have hcast : ((k + 1 : ℕ) : ℝ) < (maxCount x : ℝ) := by simpa [c] using h
      have h' : k + 1 < maxCount x := by exact_mod_cast hcast
      have h'' : (k : ℝ) + 2 ≤ maxCount x := by
        exact_mod_cast (show k + 2 ≤ maxCount x by omega)
      dsimp [c, U] at hcμ
      linarith
    have hs := survival_zero x (hmc.trans hyc)
    by_cases hyU : y ≤ U
    · rw [late_formula x (hAc.trans hyc) hyU, hs, sub_zero]
      exact sub_nonpos.mpr hyU
    · rw [kernel_formula x (by linarith [hμ]), hs,
        max_eq_left (by dsimp [U] at hyU; linarith : 1 - y ≤ 0),
        max_eq_left (by dsimp [U] at hyU; linarith : mean x + 1 - y ≤ 0)]
      norm_num
  · intro hm
    have hk' : (maxCount x - 1 : ℕ) = k := by
      have hmpos : 0 < maxCount x := by
        have h : 0 < (maxCount x : ℝ) := by linarith
        exact_mod_cast h
      have he : ((maxCount x - 1 : ℕ) : ℝ) = mean x := by
        rw [Nat.cast_sub (by omega), Nat.cast_one]
        linarith
      exact le_antisymm (Nat.le_floor he.le)
        (by exact_mod_cast (show (k : ℝ) ≤ (↑(maxCount x - 1) : ℝ) by rw [he]; exact hk))
    have he : c = U := by
      have hmpos : 1 ≤ maxCount x := by
        have h : (1 : ℝ) ≤ (maxCount x : ℝ) := by linarith
        exact_mod_cast h
      dsimp [c, U]
      rw [← hk', Nat.cast_sub hmpos, Nat.cast_one]
      linarith
    exact le_antisymm hcd (hdU.trans_eq he.symm)

private theorem four_factor_sign {p b c d y f : ℝ}
    (hpb : p ≤ b) (hbc : b ≤ c) (hcd : c ≤ d)
    (hp : y < p → 0 ≤ f) (hb : p ≤ y → y < b → f ≤ 0)
    (hc : b ≤ y → y < c → 0 ≤ f) (hd : c ≤ y → y < d → f ≤ 0)
    (he : d ≤ y → 0 ≤ f) :
    0 ≤ (y - p) * ((y - b) * ((y - c) * (y - d))) * f := by
  by_cases hyp : y < p
  · have hyb := hyp.le.trans hpb
    have hyc := hyb.trans hbc
    have hyd := hyc.trans hcd
    exact mul_nonneg (mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr hyp.le)
      (mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hyb)
        (mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr hyc) (sub_nonpos.mpr hyd)))) (hp hyp)
  · have hpy := le_of_not_gt hyp
    by_cases hyb : y < b
    · have hyc := hyb.le.trans hbc
      have hyd := hyc.trans hcd
      exact mul_nonneg_of_nonpos_of_nonpos (mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hpy)
        (mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hyb.le)
          (mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr hyc) (sub_nonpos.mpr hyd)))) (hb hpy hyb)
    · have hby := le_of_not_gt hyb
      by_cases hyc : y < c
      · exact mul_nonneg (mul_nonneg (sub_nonneg.mpr hpy)
          (mul_nonneg (sub_nonneg.mpr hby) (mul_nonneg_of_nonpos_of_nonpos
            (sub_nonpos.mpr hyc.le) (sub_nonpos.mpr (hyc.le.trans hcd))))) (hc hby hyc)
      · have hcy := le_of_not_gt hyc
        by_cases hyd : y < d
        · exact mul_nonneg_of_nonpos_of_nonpos (mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hpy)
            (mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hby)
              (mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hcy) (sub_nonpos.mpr hyd.le))))
            (hd hcy hyd)
        · have hdy := le_of_not_gt hyd
          exact mul_nonneg (mul_nonneg (sub_nonneg.mpr hpy)
            (mul_nonneg (sub_nonneg.mpr hby)
              (mul_nonneg (sub_nonneg.mpr hcy) (sub_nonneg.mpr hdy)))) (he hdy)

/-- The binomial kernel has at most four essential sign changes. -/
theorem kernel_four_separators (x : Fin n → ℕ) (hn : 0 < n) :
    ∃ s : List ℝ, s.length ≤ 4 ∧ Stieltjes.SignSeparated (kernel x) 0 (upper x) s := by
  obtain ⟨p, b, c, d, hpb, hbc, hcd, hp, hb, hc, hd, he, _, _⟩ := kernel_sign_regions x hn
  refine ⟨[p, b, c, d], Nat.le_refl _, 1, one_ne_zero, ?_⟩
  filter_upwards [ae_restrict_mem measurableSet_Icc] with y (hy : y ∈ Icc 0 (upper x))
  simpa only [Stieltjes.signProduct, List.map_cons, List.map_nil, List.prod_cons,
    List.prod_nil, mul_one, one_mul] using four_factor_sign hpb hbc hcd (hp y hy.1)
      (hb y) (hc y) (hd y) (he y)

/-- The kernel has at most three essential sign changes when the maximum
lies below the end of the final unit interval. -/
theorem kernel_three_separators (x : Fin n → ℕ) (hn : 0 < n)
    (hm : (maxCount x : ℝ) < mean x + 1) :
    ∃ s : List ℝ, s.length ≤ 3 ∧ Stieltjes.SignSeparated (kernel x) 0 (upper x) s := by
  obtain ⟨p, b, c, _, hpb, hbc, _, hp, hb, hc, _, _, hf, _⟩ := kernel_sign_regions x hn
  refine ⟨[p, b, c], Nat.le_refl _, -1, by norm_num, ?_⟩
  filter_upwards [ae_restrict_mem measurableSet_Icc] with y (hy : y ∈ Icc 0 (upper x))
  simp only [Stieltjes.signProduct, List.map_cons, List.map_nil, List.prod_cons,
    List.prod_nil, mul_one, neg_mul, one_mul]
  apply neg_nonneg.mpr
  by_cases hyp : y < p
  · have hyb := hyp.le.trans hpb
    have hyc := hyb.trans hbc
    exact mul_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hyp.le)
      (mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr hyb) (sub_nonpos.mpr hyc))) (hp y hy.1 hyp)
  · have hpy := le_of_not_gt hyp
    by_cases hyb : y < b
    · have hyc := hyb.le.trans hbc
      exact mul_nonpos_of_nonneg_of_nonpos (mul_nonneg (sub_nonneg.mpr hpy)
        (mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr hyb.le) (sub_nonpos.mpr hyc)))
        (hb y hpy hyb)
    · have hby := le_of_not_gt hyb
      by_cases hyc : y < c
      · exact mul_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hpy)
          (mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hby) (sub_nonpos.mpr hyc.le)))
          (hc y hby hyc)
      · have hcy := le_of_not_gt hyc
        exact mul_nonpos_of_nonneg_of_nonpos (mul_nonneg (sub_nonneg.mpr hpy)
          (mul_nonneg (sub_nonneg.mpr hby) (sub_nonneg.mpr hcy))) (hf hm y hcy)

/-- At equality the upper interval has no interior integer jump. -/
theorem kernel_two_separators (x : Fin n → ℕ) (hn : 0 < n)
    (hm : (maxCount x : ℝ) = mean x + 1) :
    ∃ s : List ℝ, s.length ≤ 2 ∧ Stieltjes.SignSeparated (kernel x) 0 (upper x) s := by
  obtain ⟨p, b, c, d, hpb, hbc, _, hp, hb, hc, _, he, _, hcd⟩ := kernel_sign_regions x hn
  refine ⟨[p, b], Nat.le_refl _, 1, one_ne_zero, ?_⟩
  filter_upwards [ae_restrict_mem measurableSet_Icc] with y (hy : y ∈ Icc 0 (upper x))
  simp only [Stieltjes.signProduct, List.map_cons, List.map_nil, List.prod_cons,
    List.prod_nil, mul_one, one_mul]
  by_cases hyp : y < p
  · exact mul_nonneg (mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr hyp.le)
      (sub_nonpos.mpr (hyp.le.trans hpb))) (hp y hy.1 hyp)
  · have hpy := le_of_not_gt hyp
    by_cases hyb : y < b
    · exact mul_nonneg_of_nonpos_of_nonpos (mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hpy)
        (sub_nonpos.mpr hyb.le)) (hb y hpy hyb)
    · have hby := le_of_not_gt hyb
      exact mul_nonneg (mul_nonneg (sub_nonneg.mpr hpy) (sub_nonneg.mpr hby))
        (if hyc : y < c then hc y hby hyc else he y ((hcd hm).symm.le.trans (le_of_not_gt hyc)))

end
end UnivariateML.BP2
