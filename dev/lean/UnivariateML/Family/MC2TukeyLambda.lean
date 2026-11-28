module

public import UnivariateML.Family.TL3AllFree

import Mathlib.Analysis.MeanInequalities
import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Analysis.Calculus.InverseFunctionTheorem.FDeriv
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Tactic

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.MC2TukeyLambda

open LocScaleTukeyLambda TLHeldScale

private theorem fitted_weight_bounds {l p : ℝ} (hl : l ≤ 1) (hp : p ∈ Icc 0 1) :
    weight l p ∈ Icc 0 (1/2) := by
  rcases hl.eq_or_lt with rfl | h
  · norm_num [weight]
  · rw [weight,ite_eq_left h]
    let a := p ^ (1-l)
    let b := (1-p) ^ (1-l)
    have ha : a ∈ Icc (0 : ℝ) 1 :=
      ⟨rpow_nonneg hp.1 _,rpow_le_one hp.1 hp.2 (sub_nonneg.mpr h.le)⟩
    have hb : b ∈ Icc (0 : ℝ) 1 := by
      have hn := sub_nonneg.mpr hp.2
      exact ⟨rpow_nonneg hn _,rpow_le_one hn (by linarith [hp.1]) (sub_nonneg.mpr h.le)⟩
    change a*b/(a+b) ∈ Icc (0 : ℝ) (1/2)
    refine ⟨div_nonneg (mul_nonneg ha.1 hb.1) (add_nonneg ha.1 hb.1),?_⟩
    by_cases hz : a+b = 0
    · simp [hz]
    · apply (div_le_iff₀ ((add_nonneg ha.1 hb.1).lt_of_ne (Ne.symm hz))).mpr
      nlinarith [mul_le_mul_of_nonneg_left ha.2 hb.1,
        mul_le_mul_of_nonneg_left hb.2 ha.1]


private theorem graph_fields {n : ℕ} {x : Fin n → ℝ} {l s m : ℝ} {p : Fin n → ℝ}
    (hp : (m,p) ∈ graph x l s) (j : Fin n) :
    p j ∈ Icc 0 1 ∧ m+s*Q l (p j)=x j := by
  rw [graph] at hp
  split at hp
  · exact ⟨Ioo_subset_Icc_self (hp j).1,(hp j).2⟩
  · rename_i hl
    exact ⟨(hp j).1,by simpa only [Q,if_neg (lt_of_not_ge hl).ne'] using (hp j).2⟩

private theorem q_reflect (l p : ℝ) : Q l (1-p) = -Q l p := by
  unfold Q
  rw [show (1 : ℝ)-(1-p)=p by ring]
  split
  · ring
  · unfold quantile
    ring

private theorem q_center (l : ℝ) : Q l (1/2) = 0 := by
  have h := q_reflect l (1/2)
  rw [show (1 : ℝ)-1/2=1/2 by norm_num] at h
  linarith

private theorem weight_reflect (l p : ℝ) : weight l (1-p) = weight l p := by
  unfold weight
  rw [show (1 : ℝ)-(1-p)=p by ring]
  split_ifs <;> ring

private theorem weight_tail_bound {l p : ℝ} (hl : l ≤ 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    0 ≤ weight l p ∧ p^(l-1) * weight l p ≤ 1 := by
  rcases hl.eq_or_lt with rfl | hl
  · norm_num [weight]
  · have hu : 0 < p^(1-l) := rpow_pos_of_pos hp.1 _
    have hv : 0 < (1-p)^(1-l) := rpow_pos_of_pos (sub_pos.mpr hp.2) _
    rw [weight,if_pos hl]
    refine ⟨by positivity,?_⟩
    rw [mul_div_assoc, ← mul_assoc, ← rpow_add hp.1,show l-1+(1-l)=0 by ring,
      rpow_zero,one_mul]
    exact (div_le_one (add_pos hu hv)).mpr (le_add_of_nonneg_left hu.le)

private theorem quantile_bound_lower {d l p : ℝ} (hd : 0 < d)
    (hl : l ∈ Icc (-d) 1) (hp : 0 < p) (hh : p ≤ 1/2) :
    |Q l p| ≤ (d * p^d)^(-((1-l)/(1+d))) := by
  let q := 1-p
  have hpq : p ≤ q := by dsimp [q]; linarith
  have hq : 0 < q := hp.trans_le hpq
  let t := (1-l)/(1+d)
  have ht : 0 ≤ t := div_nonneg (sub_nonneg.mpr hl.2) (by positivity)
  have ht' : t ≤ 1 := (div_le_one (by positivity)).mpr (by linarith [hl.1])
  let b := d * p^d
  have hb : 0 < b := mul_pos hd (rpow_pos_of_pos hp _)
  let c := b ^ (-t)
  have hc : 0 < c := rpow_pos_of_pos hb _
  have hz : (0 : ℝ) ∉ uIcc p q := by
    rw [uIcc_of_le hpq]
    exact fun h ↦ hp.not_ge h.1
  have hI (r : ℝ) : IntervalIntegrable (fun u : ℝ ↦ u ^ r) MeasureTheory.volume p q :=
    (show ContinuousOn (fun u : ℝ ↦ u^r) (uIcc p q) from fun u hu ↦
      (continuousAt_rpow_const u r (.inl fun H ↦ hz (H ▸ hu))).continuousWithinAt).intervalIntegrable
  have hQ : (∫ u in p..q, u ^ (l-1)) = -Q l p := by
    by_cases h : l = 0
    · subst l
      simp only [zero_sub, rpow_neg_one, integral_inv_of_pos hp hq, log_div hq.ne' hp.ne',
        Q, if_true, q]
      ring
    · rw [integral_rpow (r := l-1) (.inr ⟨by intro H; exact h (by linarith), hz⟩), show l-1+1=l by ring,
        Q, if_neg h, quantile]
      dsimp [q]
      ring
  have h2 : (∫ u in p..q, u ^ (-(1+d))) = (p^(-d)-q^(-d))/d := by
    rw [integral_rpow (r := -(1+d)) (.inr ⟨by linarith, hz⟩), show -(1+d)+1 = -d by ring]
    ring
  have hfun (u : ℝ) (hu : u ∈ Icc p q) :
      u ^ (l-1) ≤ c * (1-t) + (c*t*b) * u ^ (-(1+d)) := by
    have hu' : 0 < u := hp.trans_le hu.1
    have H := geom_mean_le_arith_mean2_weighted ht (sub_nonneg.mpr ht')
      (mul_nonneg hb.le (rpow_nonneg hu'.le (-(1+d)))) (zero_le_one (α := ℝ))
      (show t+(1-t)=1 by ring)
    rw [mul_rpow hb.le (rpow_nonneg hu'.le _), ← rpow_mul hu'.le, one_rpow, mul_one,
      show -(1+d)*t=l-1 by dsimp [t]; field_simp; ring] at H
    have H' := mul_le_mul_of_nonneg_left H hc.le
    have he : c * b ^ t = 1 := by dsimp [c]; rw [← rpow_add hb, neg_add_cancel, rpow_zero]
    rw [← mul_assoc, he, one_mul] at H'
    linarith only [H']
  have hInt := intervalIntegral.integral_mono_on hpq (hI (l-1))
    ((intervalIntegrable_const).add ((hI (-(1+d))).const_mul (c*t*b))) hfun
  rw [hQ, intervalIntegral.integral_add intervalIntegrable_const ((hI _).const_mul _),
    intervalIntegral.integral_const, intervalIntegral.integral_const_mul, h2] at hInt
  have hlen : q-p ≤ 1 := by dsimp [q]; linarith
  have htail : b * ((p^(-d)-q^(-d))/d) ≤ 1 := by
    have H : b * ((p^(-d)-q^(-d))/d) = p^d*(p^(-d)-q^(-d)) := by
      dsimp [b]
      field_simp
    rw [H, mul_sub, ← rpow_add hp, add_neg_cancel, rpow_zero]
    linarith [mul_nonneg (rpow_nonneg hp.le d) (rpow_nonneg hq.le (-d))]
  have hbound : -Q l p ≤ c := by
    have H₁ := mul_le_mul_of_nonneg_right hlen (mul_nonneg hc.le (sub_nonneg.mpr ht'))
    have H₂ := mul_le_mul_of_nonneg_left htail (mul_nonneg hc.le ht)
    simp only [smul_eq_mul] at hInt
    linarith only [hInt, H₁, H₂, show c*(1-t)+c*t=c by ring]
  have hnonneg : 0 ≤ -Q l p := by
    rw [← hQ]
    exact intervalIntegral.integral_nonneg hpq fun u hu ↦ rpow_nonneg (hp.le.trans hu.1) _
  rw [← abs_neg, abs_of_nonneg hnonneg]
  exact hbound

private theorem radial_square_lower {l p : ℝ} (hl : l ∈ Icc (-1 : ℝ) 1)
    (hp : 0 < p) (hh : p ≤ 1/2) :
    |Q l p| ^ 2 * weight l p ≤ 1 := by
  have H := quantile_bound_lower one_pos hl hp hh
  norm_num [rpow_one] at H
  have H' := pow_le_pow_left₀ (abs_nonneg (Q l p)) H 2
  have hP : (p ^ (-((1-l)/2)))^2 = p^(l-1) := by
    rw [← rpow_natCast, ← rpow_mul hp.le]
    congr 1
    norm_num <;> ring
  rw [hP] at H'
  have hW := weight_tail_bound hl.2 (show p ∈ Ioo 0 1 from ⟨hp, by linarith⟩)
  exact (mul_le_mul_of_nonneg_right H' hW.1).trans hW.2

private theorem radial_square {l p : ℝ} (hl : l ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) : |Q l p| ^ 2 * weight l p ≤ 1 := by
  rcases hl.2.eq_or_lt with rfl | hl'
  · have H : |Q 1 p| ≤ 1 := by
      simp only [Q, if_neg one_ne_zero, quantile, rpow_one, div_one]
      exact abs_le.mpr ⟨by linarith [hp.1], by linarith [hp.2]⟩
    have H' := pow_le_pow_left₀ (abs_nonneg (Q 1 p)) H 2
    rw [show weight 1 p = (1/2 : ℝ) by norm_num [weight]]
    exact (mul_le_mul_of_nonneg_right H' (by norm_num)).trans (by norm_num)
  rcases hp.1.eq_or_lt with he | hp'
  · have h0 : p = 0 := he.symm
    subst p
    simp [weight, hl', zero_rpow (sub_ne_zero.mpr hl'.ne')]
  rcases hp.2.eq_or_lt with rfl | hp''
  · simp [weight, hl', zero_rpow (sub_ne_zero.mpr hl'.ne')]
  by_cases H : p ≤ 1/2
  · exact radial_square_lower hl hp' H
  · have H' := radial_square_lower hl (sub_pos.mpr hp'') (show 1-p ≤ 1/2 by linarith)
    simpa only [q_reflect, weight_reflect, abs_neg] using H'

private theorem radial_cube_lower {l p : ℝ} (hl : l ∈ Icc (-(1/2) : ℝ) 1)
    (hp : 0 < p) (hh : p ≤ 1/2) :
    |Q l p| ^ 3 * weight l p ≤ 8 := by
  let t := (1-l)/(1+1/2)
  have h := quantile_bound_lower (show 0 < (1/2 : ℝ) by norm_num) hl hp hh
  have hc : ((1/2 * p^(1/2 : ℝ))^(-t))^3 = (1/2 : ℝ)^(-3*t) * p^(l-1) := by
    rw [← rpow_natCast, ← rpow_mul (by positivity), mul_rpow (by norm_num) (by positivity),
      ← rpow_mul hp.le]
    push_cast
    congr 1 <;> dsimp [t] <;> ring
  have ht : t ≤ 1 := (div_le_one (by norm_num : 0 < (1 : ℝ)+1/2)).mpr (by linarith [hl.1])
  have hC : (1/2 : ℝ)^(-3*t) ≤ 8 := by
    calc
      _ ≤ (1/2 : ℝ)^(-3 : ℝ) := rpow_le_rpow_of_exponent_ge (by norm_num)
        (by norm_num) (by linarith)
      _ = 8 := by norm_num [rpow_neg, rpow_natCast]
  have H := pow_le_pow_left₀ (abs_nonneg (Q l p)) h 3
  rw [hc] at H
  have hW := weight_tail_bound hl.2 (show p ∈ Ioo 0 1 from ⟨hp, by linarith⟩)
  exact (mul_le_mul_of_nonneg_right H hW.1).trans (by
    rw [mul_assoc]
    exact (mul_le_of_le_one_right (by positivity) hW.2).trans hC)

private theorem radial_cube {l p : ℝ} (hl : l ∈ Icc (-(1/2) : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) : |Q l p| ^ 3 * weight l p ≤ 8 := by
  rcases hl.2.eq_or_lt with rfl | hl'
  · have H : |Q 1 p| ≤ 1 := by
      simp only [Q, if_neg one_ne_zero, quantile, rpow_one, div_one]
      exact abs_le.mpr ⟨by linarith [hp.1], by linarith [hp.2]⟩
    have H' := pow_le_pow_left₀ (abs_nonneg (Q 1 p)) H 3
    rw [show weight 1 p = (1/2 : ℝ) by norm_num [weight]]
    exact (mul_le_mul_of_nonneg_right H' (by norm_num)).trans (by norm_num)
  rcases hp.1.eq_or_lt with he | hp'
  · have h0 : p = 0 := he.symm
    subst p
    simp [weight, hl', zero_rpow (sub_ne_zero.mpr hl'.ne')]
  rcases hp.2.eq_or_lt with rfl | hp''
  · simp [weight, hl', zero_rpow (sub_ne_zero.mpr hl'.ne')]
  by_cases H : p ≤ 1/2
  · exact radial_cube_lower hl hp' H
  · have H' := radial_cube_lower hl (sub_pos.mpr hp'') (show 1-p ≤ 1/2 by linarith)
    simpa only [q_reflect, weight_reflect, abs_neg] using H'

/-- The explicit upper scale boundary excludes the critical superlevel set. -/
theorem explicit_upper_scale_exclusion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {B l s m : ℝ} {p : Fin n → ℝ} (hB : 0 < B)
    (hl : l ∈ Icc (-1 : ℝ) 1) (hs : B ^ (-(1 : ℝ) / n) ≤ s)
    (hp : (m,p) ∈ graph x l s) :
    graphLikelihood l s (m,p) ≤ B / 2^n ∧ graphLikelihood l s (m,p) < B := by
  let b := B ^ ((1 : ℝ) / n)
  have hb : 0 < b := rpow_pos_of_pos hB _
  have hscale : b⁻¹ ≤ s := by
    simpa only [neg_div, rpow_neg hB.le] using hs
  have hsp : 0 < s := (inv_pos.mpr hb).trans_le hscale
  have hpow : b ^ n = B := by
    dsimp [b]
    rw [← rpow_natCast, ← rpow_mul hB.le, div_mul_cancel₀ _ (by exact_mod_cast hn.ne'), rpow_one]
  have H : graphLikelihood l s (m,p) ≤ (b / 2)^n := by
    change (∏ j, weight l (p j) / s) ≤ _
    rw [show (b / 2)^n = ∏ _ : Fin n, b / 2 by simp only [Finset.prod_const, Finset.card_univ, Fintype.card_fin]]
    apply Finset.prod_le_prod₀
    · intro j _
      exact div_nonneg (fitted_weight_bounds hl.2 (graph_fields hp j).1).1 hsp.le
    · intro j _
      have hw := (fitted_weight_bounds hl.2 (graph_fields hp j).1).2
      calc
        weight l (p j) / s ≤ (1/2) / s := div_le_div_of_nonneg_right hw hsp.le
        _ ≤ (1/2) / b⁻¹ := div_le_div_of_nonneg_left (by norm_num) (inv_pos.mpr hb) hscale
        _ = b / 2 := by rw [div_inv_eq_mul]; ring
  rw [div_pow, hpow] at H
  exact ⟨H, H.trans_lt (div_lt_self hB (one_lt_pow₀ (by norm_num) hn.ne'))⟩

/-- The written location boundary excludes the critical superlevel set
whenever the scale is at most the written upper scale bound. -/
theorem explicit_location_exclusion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {B l s m lo hi : ℝ} {p : Fin n → ℝ} (hB : 0 < B)
    (hx : ∀ j, x j ∈ Icc lo hi) (hl : l ∈ Icc (-1 : ℝ) 1)
    (hs : 0 < s) (hp : (m,p) ∈ graph x l s) :
    let b := B ^ ((1 : ℝ) / n)
    let S := B ^ (-(1 : ℝ) / n)
    let M := sqrt (2*S/b)
    s ≤ S → (m ≤ lo-M ∨ hi+M ≤ m) →
      graphLikelihood l s (m,p) ≤ B / 2^n ∧ graphLikelihood l s (m,p) < B := by
  intro b S M hsS hm
  have hb : 0 < b := rpow_pos_of_pos hB _
  have hS : 0 < S := hs.trans_le hsS
  have hM : 0 < M := sqrt_pos.2 (by positivity)
  have hM2 : M^2 = 2*S/b := sq_sqrt (by positivity)
  have hpow : b ^ n = B := by
    dsimp [b]
    rw [← rpow_natCast, ← rpow_mul hB.le, div_mul_cancel₀ _ (by exact_mod_cast hn.ne'), rpow_one]
  have H : graphLikelihood l s (m,p) ≤ (b / 2)^n := by
    change (∏ j, weight l (p j) / s) ≤ _
    rw [show (b / 2)^n = ∏ _ : Fin n, b / 2 by simp only [Finset.prod_const, Finset.card_univ, Fintype.card_fin]]
    apply Finset.prod_le_prod₀
    · intro j _
      exact div_nonneg (fitted_weight_bounds hl.2 (graph_fields hp j).1).1 hs.le
    · intro j _
      obtain ⟨hj,hQ⟩ := graph_fields hp j
      have hr : M ≤ |x j-m| := by
        rcases hm with hm | hm
        · exact (show M ≤ x j-m by linarith [(hx j).1]).trans (le_abs_self _)
        · exact (show M ≤ -(x j-m) by linarith [(hx j).2]).trans (neg_le_abs _)
      have hR : 0 < |x j-m| := hM.trans_le hr
      have hE : Q l (p j) = (x j-m)/s := (eq_div_iff hs.ne').mpr (by rw [mul_comm]; linarith)
      have h := radial_square hl hj
      rw [hE, abs_div, abs_of_pos hs, div_pow, div_mul_eq_mul_div,
        div_le_one (sq_pos_of_pos hs)] at h
      have hbound : weight l (p j)/s ≤ s/|x j-m|^2 := by
        apply (div_le_div_iff₀ hs (sq_pos_of_pos hR)).mpr
        nlinarith only [h]
      apply hbound.trans
      apply (div_le_iff₀ (sq_pos_of_pos hR)).mpr
      have H₁ := pow_le_pow_left₀ hM.le hr 2
      have H₂ := (eq_div_iff hb.ne').mp hM2
      nlinarith [mul_le_mul_of_nonneg_left H₁ hb.le]
  rw [div_pow, hpow] at H
  exact ⟨H, H.trans_lt (div_lt_self hB (one_lt_pow₀ (by norm_num) hn.ne'))⟩

/-- The written spacing cutoff is strict on the upper part of the
fitted shape interval. Here `δ` is half the minimum spacing, or any
positive lower bound for that quantity. -/
theorem explicit_spacing_exclusion {n k : ℕ} (hk : 0 < k) (hcard : n = 2*k) (x : Fin n → ℝ)
    {B δ l s m : ℝ} {p : Fin n → ℝ}
    (hB : 0 < B) (hδ : 0 < δ)
    (hspacing : ∀ i j, x i ≠ x j → 2*δ ≤ |x i-x j|)
    (hmult : ∀ t, TLCollapse.multiplicity x t ≤ k)
    (hl : l ∈ Icc (-(1/2) : ℝ) 1) (hs : 0 < s)
    (hscale : s ≤ δ^3 * B^((1 : ℝ)/k)/8)
    (hp : (m,p) ∈ graph x l s) :
    graphLikelihood l s (m,p) < B := by
  classical
  let T := Finset.univ.filter (fun j : Fin n ↦ δ ≤ |x j-m|)
  let U := Finset.univ.filter (fun j : Fin n ↦ |x j-m| < δ)
  have hcount : T.card + U.card = n := by
    simpa [T,U,not_le] using Finset.card_filter_add_card_filter_not
      (s := (Finset.univ : Finset (Fin n))) (fun j ↦ δ ≤ |x j-m|)
  have hclose : U.card ≤ k := by
    by_cases hU : U.Nonempty
    · obtain ⟨i, hi⟩ := hU
      have hi' : |x i-m| < δ := (Finset.mem_filter.mp hi).2
      have hsub : U ⊆ Finset.univ.filter (fun j ↦ x j = x i) := by
        intro j hj
        refine Finset.mem_filter.mpr ⟨Finset.mem_univ _, ?_⟩
        by_contra! h
        have H := hspacing j i h
        have hj' : |x j-m| < δ := (Finset.mem_filter.mp hj).2
        have H' := abs_add_le (x j-m) (-(x i-m))
        rw [abs_neg, show x j-m+ -(x i-m)=x j-x i by ring] at H'
        linarith
      exact (Finset.card_le_card hsub).trans (hmult (x i))
    · rw [Finset.not_nonempty_iff_eq_empty.mp hU, Finset.card_empty]
      exact Nat.zero_le _
  obtain ⟨F, hF, hFcard⟩ := Finset.exists_subset_card_eq (s := T) (show k ≤ T.card by omega)
  let G := Finset.univ \ F
  have hGcard : G.card = k := by
    dsimp [G]
    rw [Finset.card_sdiff_of_subset (Finset.subset_univ _), Finset.card_univ,
      Fintype.card_fin, hFcard]
    omega
  have hwt (j : Fin n) := fitted_weight_bounds hl.2 (graph_fields hp j).1
  have hnonneg (j : Fin n) : 0 ≤ weight l (p j)/s :=
    div_nonneg (hwt j).1 hs.le
  have hfar (j : Fin n) (hj : j ∈ F) : weight l (p j)/s ≤ 8*s^2/δ^3 := by
    obtain ⟨hP,hQ⟩ := graph_fields hp j
    have hres : δ ≤ |x j-m| := (Finset.mem_filter.mp (hF hj)).2
    have hRp : 0 < |x j-m| := hδ.trans_le hres
    have he : Q l (p j)=(x j-m)/s := (eq_div_iff hs.ne').mpr (by rw [mul_comm]; linarith)
    have H := radial_cube hl hP
    rw [he, abs_div, abs_of_pos hs, div_pow, div_mul_eq_mul_div] at H
    have H' := (div_le_iff₀ (pow_pos hs 3)).mp H
    calc
      _ ≤ 8*s^2/|x j-m|^3 := (div_le_div_iff₀ hs (pow_pos hRp 3)).mpr (by
        convert H' using 1 <;> ring)
      _ ≤ _ := div_le_div_of_nonneg_left (by positivity) (pow_pos hδ _)
        (pow_le_pow_left₀ hδ.le hres _)
  have hprodF : (∏ j ∈ F, weight l (p j)/s) ≤ (8*s^2/δ^3)^k := by
    rw [← hFcard, ← Finset.prod_const]
    exact Finset.prod_le_prod₀ (fun j _ ↦ hnonneg j) hfar
  have hprodG : (∏ j ∈ G, weight l (p j)/s) ≤ ((1/2)/s)^k := by
    rw [← hGcard, ← Finset.prod_const]
    exact Finset.prod_le_prod₀ (fun j _ ↦ hnonneg j)
      (fun j _ ↦ div_le_div_of_nonneg_right (hwt j).2 hs.le)
  have hprod : graphLikelihood l s (m,p) ≤ (4*s/δ^3)^k := by
    change (∏ j, weight l (p j)/s) ≤ _
    rw [← Finset.prod_sdiff (Finset.subset_univ F), show Finset.univ \ F = G by rfl]
    calc
      _ ≤ ((1/2)/s)^k * (8*s^2/δ^3)^k :=
        mul_le_mul hprodG hprodF (Finset.prod_nonneg (fun j _ ↦ hnonneg j)) (by positivity)
      _ = _ := by rw [← mul_pow]; congr 1; field_simp; ring
  let b := B^((1 : ℝ)/k)
  have hb : 0 < b := rpow_pos_of_pos hB _
  have hpow : b^k = B := by
    dsimp [b]
    rw [← rpow_natCast, ← rpow_mul hB.le, div_mul_cancel₀ _ (by exact_mod_cast hk.ne'), rpow_one]
  have hle : 4*s/δ^3 ≤ b/2 := (div_le_iff₀ (pow_pos hδ _)).mpr (by
    change s ≤ δ^3*b/8 at hscale
    nlinarith only [hscale])
  have hlt : b/2 < b := half_lt_self hb
  exact hprod.trans_lt ((pow_lt_pow_left₀ (hle.trans_lt hlt) (by positivity) hk.ne').trans_eq hpow)

private noncomputable def probSlope (a p : ℝ) : ℝ :=
  let q := 1-p
  let y := -log p
  let v := -log q
  let ρ := p/q
  ((y-1/a)-ρ^a*(v-1/a))/(a*(1+ρ^(a+1)))

private noncomputable def negativeShapeScore (a p : ℝ) : ℝ :=
  let q := 1-p
  let y := -log p
  let v := -log q
  let ρ := p/q;
  -(y+ρ^(a+1)*v)/(1+ρ^(a+1)) +
    ((a+1)*(1-ρ^(a+2))/(1+ρ^(a+1)))*probSlope a p

private theorem probSlope_nonneg {a p : ℝ} (ha : 0 < a)
    (hp : 0 < p) (hh : p ≤ 1/2) : 0 ≤ probSlope a p := by
  let q := 1-p
  let y := -log p
  let v := -log q
  let ρ := p/q
  let z := a*(y-v)
  have hq : 0 < q := by dsimp [q]; linarith
  have hpq : p ≤ q := by dsimp [q]; linarith
  have hv : 0 ≤ v := neg_nonneg.mpr (log_nonpos hq.le (by dsimp [q]; linarith))
  have hyv : v ≤ y := neg_le_neg (log_le_log hp hpq)
  have hz : 0 ≤ z := mul_nonneg ha.le (sub_nonneg.mpr hyv)
  have hρ : 0 < ρ := div_pos hp hq
  have hr : ρ^a = exp (-z) := by
    rw [rpow_def_of_pos hρ]
    congr 1
    dsimp [ρ,z,y,v]
    rw [log_div hp.ne' hq.ne']
    ring
  have hE : 0 ≤ 1-exp (-z) := sub_nonneg.mpr (exp_le_one_iff.mpr (by linarith))
  have hnum : 0 ≤ (y-1/a)-ρ^a*(v-1/a) := by
    apply nonneg_of_mul_nonneg_right _ ha
    rw [hr, show a*((y-1/a)-exp (-z)*(v-1/a)) =
      z-(1-exp (-z))+(1-exp (-z))*(a*v) by dsimp [z]; field_simp; ring]
    linarith [add_one_le_exp (-z), mul_nonneg hE (mul_nonneg ha.le hv)]
  exact div_nonneg hnum (by positivity)

private theorem negativeShapeScore_ge {a p : ℝ} (ha : a ∈ Icc (1/2 : ℝ) 1)
    (hp : 0 < p) (hh : p ≤ 1/2) :
    -4 ≤ negativeShapeScore a p ∧
      (4 ≤ -log p → -log p/2-4 ≤ negativeShapeScore a p) := by
  let q := 1-p
  let y := -log p
  let v := -log q
  let ρ := p/q
  have hq₀ : (1/2 : ℝ) ≤ q := by dsimp [q]; linarith
  have hq : 0 < q := (by norm_num : (0 : ℝ) < 1/2).trans_le hq₀
  have hpq : p ≤ q := hh.trans hq₀
  have hρ : 0 < ρ := div_pos hp hq
  have hρ₁ : ρ ≤ 1 := (div_le_one hq).mpr hpq
  have hva : 0 < a := (by norm_num : (0 : ℝ) < 1/2).trans_le ha.1
  have hpow (t : ℝ) : 0 ≤ ρ^t := rpow_nonneg hρ.le _
  have hy : v ≤ y := neg_le_neg (log_le_log hp hpq)
  have hD : 0 < 1+ρ^(a+1) := by positivity
  have hbase : -y ≤ -(y+ρ^(a+1)*v)/(1+ρ^(a+1)) := by
    rw [le_div_iff₀ hD]
    nlinarith only [mul_le_mul_of_nonneg_left hy (hpow (a+1))]
  have hnon : 0 ≤ (a+1)*(1-ρ^(a+2))/(1+ρ^(a+1)) :=
    div_nonneg (mul_nonneg (by positivity)
      (sub_nonneg.mpr (rpow_le_one hρ.le hρ₁ (by positivity)))) hD.le
  have hweak : -y ≤ negativeShapeScore a p := by
    change -y ≤ -(y+ρ^(a+1)*v)/(1+ρ^(a+1)) +
      ((a+1)*(1-ρ^(a+2))/(1+ρ^(a+1)))*probSlope a p
    linarith only [hbase, mul_nonneg hnon (probSlope_nonneg hva hp hh)]
  have hstrong (hY : 4 ≤ y) : y/2-4 ≤ negativeShapeScore a p := by
    have hE : (32 : ℝ) < exp 4 := by
      have H : (27/10 : ℝ) < exp 1 := lt_trans (by norm_num) exp_one_gt_d9
      have H' := pow_lt_pow_left₀ H (by norm_num) (by decide : 4 ≠ 0)
      rw [← exp_nat_mul] at H'
      norm_num at H'
      linarith
    have hP : p ≤ exp (-4) := by
      rw [← exp_log hp]
      exact exp_le_exp.mpr (by dsimp [y] at hY; linarith)
    have hP' : p ≤ 1/32 := hP.trans (by
      rw [exp_neg, ← one_div]
      exact (one_div_lt_one_div_of_lt (by norm_num) hE).le)
    have hρ' : ρ ≤ 1/16 := (div_le_iff₀ hq).mpr (by linarith)
    have hρp {r : ℝ} (hr : 1 ≤ r) : ρ^r ≤ 1/16 :=
      (rpow_le_self_of_le_one hρ.le hρ₁ hr).trans hρ'
    have hR₁ := hρp (show 1 ≤ a+1 by linarith)
    have hR₂ := hρp (show 1 ≤ a+2 by linarith)
    have hinv : 1 ≤ 1/a := (le_div_iff₀ hva).mpr (by linarith [ha.2])
    have hinv' : 1/a ≤ 2 := (div_le_iff₀ hva).mpr (by linarith [ha.1])
    have hv : v ≤ 1 := by
      have H := neg_le_neg (log_le_log (show (0 : ℝ) < 1/2 by norm_num) hq₀)
      rw [one_div, log_inv] at H
      rw [neg_neg] at H
      exact H.trans (le_of_lt (log_two_lt_d9.trans (by norm_num : (0.6931471808 : ℝ) < 1)))
    have hnum : y-2 ≤ (y-1/a)-ρ^a*(v-1/a) := by
      linarith only [hinv', mul_nonpos_of_nonneg_of_nonpos (hpow a)
        (sub_nonpos.mpr (hv.trans hinv))]
    have hpd : (y-2)/(a*(17/16)) ≤ probSlope a p := by
      change _ ≤ ((y-1/a)-ρ^a*(v-1/a))/(a*(1+ρ^(a+1)))
      exact (div_le_div_of_nonneg_left (by linarith) (mul_pos hva hD)
        (mul_le_mul_of_nonneg_left (by linarith) hva.le)).trans
        (div_le_div_of_nonneg_right hnum (by positivity))
    have hcoef : (a+1)*(15/16)/(17/16) ≤ (a+1)*(1-ρ^(a+2))/(1+ρ^(a+1)) := by
      exact (div_le_div_of_nonneg_left (by positivity) hD (by linarith)).trans
        (div_le_div_of_nonneg_right
          (mul_le_mul_of_nonneg_left (by linarith) (by positivity)) hD.le)
    have hterm := mul_le_mul hcoef hpd
      (div_nonneg (by linarith [hY]) (by positivity)) hnon
    have he : (a+1)*(15/16)/(17/16)*((y-2)/(a*(17/16))) =
        ((a+1)/a) * (240/289) * (y-2) := by ring
    rw [he] at hterm
    have hratio : 2 ≤ (a+1)/a := (le_div_iff₀ hva).mpr (by linarith [ha.2])
    have HH := mul_le_mul_of_nonneg_right hratio (show 0 ≤ (240/289 : ℝ)*(y-2) by nlinarith only [hY])
    change y/2-4 ≤ -(y+ρ^(a+1)*v)/(1+ρ^(a+1)) +
      ((a+1)*(1-ρ^(a+2))/(1+ρ^(a+1)))*probSlope a p
    nlinarith only [hbase, hterm, HH, hY]
  exact ⟨by
    by_cases H : 4 ≤ y
    · linarith only [hstrong H,H]
    · linarith only [hweak,lt_of_not_ge H], hstrong⟩

private theorem q_mono {l : ℝ} (hl : l ≤ 0) :
    StrictMonoOn (Q l) (Ioo 0 1) := by
  intro u hu v hv huv
  have hq : 0 < 1-v := sub_pos.mpr hv.2
  have hp : 0 < 1-u := sub_pos.mpr hu.2
  have h' : 1-v < 1-u := sub_lt_sub_left huv 1
  by_cases h : l = 0
  · simp only [Q,h,ite_true]
    linarith [log_lt_log hu.1 huv,log_lt_log hq h']
  · have hn : l < 0 := lt_of_le_of_ne hl h
    simp only [Q,h,ite_false,quantile]
    rw [← neg_div_neg_eq (u^l-(1-u)^l) l,← neg_div_neg_eq (v^l-(1-v)^l) l]
    apply (div_lt_div_iff_of_pos_right (neg_pos.mpr hn)).mpr
    linarith [rpow_lt_rpow_of_neg hu.1 huv hn,rpow_lt_rpow_of_neg hq h' hn]

open ContinuousLinearMap

private noncomputable def leftQuant (z : ℝ × ℝ) : ℝ :=
  (z.2^(-z.1)-(1-z.2)^(-z.1))/z.1

private theorem leftQuant_eq {a : ℝ} (ha : 0 < a) (p : ℝ) :
    leftQuant (a,p) = -Q (-a) p := by
  simp [leftQuant, Q, quantile, ha.ne', div_neg, neg_neg]

private theorem leftQuant_strictDeriv {a p : ℝ} (ha : 0 < a) (hp : p ∈ Ioo 0 1) :
    let q := 1-p
    let da := ((-log p)*p^(-a) - (-log q)*q^(-a) - leftQuant (a,p))/a
    let dp := -(p^(-a-1)+q^(-a-1))
    HasStrictFDerivAt leftQuant (da • fst ℝ ℝ ℝ + dp • snd ℝ ℝ ℝ) (a,p) := by
  intro q da dp
  have hq : 0 < q := sub_pos.mpr hp.2
  have hF := hasFDerivAt_fst (𝕜 := ℝ) (p := (a,p))
  have hS := hasFDerivAt_snd (𝕜 := ℝ) (p := (a,p))
  have hu := hS.rpow hF.neg hp.1
  have hv := (hS.const_sub 1).rpow hF.neg hq
  have hInv := (hasFDerivAt_inv ha.ne').comp (a,p) hF
  have h := (hu.sub hv).mul hInv
  have hder : HasFDerivAt leftQuant (da • fst ℝ ℝ ℝ + dp • snd ℝ ℝ ℝ) (a,p) := by
    convert h using 1
    · funext z
      simp [leftQuant, div_eq_mul_inv]
    · apply ContinuousLinearMap.ext
      intro w
      simp [da, dp, q, leftQuant, smul_apply, Function.comp_apply, Pi.sub_apply, Pi.neg_apply]
      field_simp
      <;> ring
  have hdiff : ContDiffAt ℝ 1 leftQuant (a,p) := by
    unfold leftQuant
    apply ContDiffAt.div _ contDiffAt_fst ha.ne'
    apply ContDiffAt.sub
    · exact contDiffAt_snd.rpow contDiffAt_fst.neg hp.1.ne'
    · exact (contDiffAt_const.sub contDiffAt_snd).rpow contDiffAt_fst.neg hq.ne'
  exact hdiff.hasStrictFDerivAt hder one_ne_zero

private noncomputable def triangularEquiv (u v : ℝ) (hv : v ≠ 0) :
    (ℝ × ℝ) ≃L[ℝ] (ℝ × ℝ) := by
  let F := (fst ℝ ℝ ℝ).prod (u • fst ℝ ℝ ℝ + v • snd ℝ ℝ ℝ)
  let G := (fst ℝ ℝ ℝ).prod (v⁻¹ • (snd ℝ ℝ ℝ - u • fst ℝ ℝ ℝ))
  exact
    { toLinearEquiv :=
        { toFun := F
          invFun := G
          left_inv := fun z ↦ by
            ext <;> simp [F,G,smul_apply] <;> field_simp <;> ring
          right_inv := fun z ↦ by
            ext <;> simp [F,G,smul_apply] <;> field_simp <;> ring
          map_add' := F.map_add
          map_smul' := F.map_smul }
      continuous_toFun := F.continuous
      continuous_invFun := G.continuous }

private noncomputable def physicalProb (r a : ℝ) : ℝ :=
  if ha : 0 < a then (nonpositive_quantile_surjective (neg_nonpos.mpr ha.le) (-r)).choose else 1/2

private theorem physicalProb_spec {a : ℝ} (ha : 0 < a) (r : ℝ) :
    physicalProb r a ∈ Ioo 0 1 ∧ Q (-a) (physicalProb r a) = -r := by
  simpa only [physicalProb, dif_pos ha] using
    (nonpositive_quantile_surjective (neg_nonpos.mpr ha.le) (-r)).choose_spec

private theorem physicalProb_le_half {a r : ℝ} (ha : 0 < a) (hr : 0 ≤ r) :
    physicalProb r a ≤ 1/2 := by
  by_contra! h
  have H := (q_mono (neg_nonpos.mpr ha.le)) (show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num)
    (physicalProb_spec ha r).1 h
  rw [q_center, (physicalProb_spec ha r).2] at H
  linarith

private theorem physicalProb_deriv {a : ℝ} (ha : 0 < a) (r : ℝ) :
    let p := physicalProb r a
    HasDerivAt (physicalProb r) (p*probSlope a p) a := by
  intro p
  have hp : p ∈ Ioo 0 1 := (physicalProb_spec ha r).1
  let q := 1-p
  have hq : 0 < q := sub_pos.mpr hp.2
  let u := ((-log p)*p^(-a)-(-log q)*q^(-a)-leftQuant (a,p))/a
  let v := -(p^(-a-1)+q^(-a-1))
  have hv : v ≠ 0 := (neg_neg_of_pos (add_pos (rpow_pos_of_pos hp.1 _)
    (rpow_pos_of_pos hq _))).ne
  let J := triangularEquiv u v hv
  let F (z : ℝ × ℝ) := (z.1,leftQuant z)
  have hF : HasStrictFDerivAt F (J : (ℝ × ℝ) →L[ℝ] (ℝ × ℝ)) (a,p) :=
    hasStrictFDerivAt_fst.prodMk (leftQuant_strictDeriv ha hp)
  have hFr : F (a,p) = (a,r) := by
    simp [F, leftQuant_eq ha, (physicalProb_spec ha r).2, p]
  let G := hF.localInverse F J (a,p)
  have hG := hF.to_localInverse.hasFDerivAt
  rw [hFr] at hG
  have hGa : G (a,r) = (a,p) := hFr ▸ hF.localInverse_apply_image
  have hA : HasDerivAt (fun b : ℝ ↦ (b,r)) (1,0) a :=
    (hasDerivAt_id a).prodMk (hasDerivAt_const a r)
  have hC := hG.comp_hasDerivAt_of_eq a hA (show (a,r) = (a,r) from rfl)
  have hD : HasDerivAt (fun b ↦ (G (b,r)).2) (-u/v) a := by
    convert (snd ℝ ℝ ℝ).hasFDerivAt.comp_hasDerivAt a hC using 1
    · rfl
    · change -u/v = v⁻¹*(0-u*1)
      ring
  have hEq : (fun b ↦ (G (b,r)).2) =ᶠ[𝓝 a] physicalProb r := by
    have hlim : Tendsto (fun b : ℝ ↦ (b,r)) (𝓝 a) (𝓝 (a,r)) :=
      continuousAt_id.prodMk continuousAt_const
    have h_inv : ∀ᶠ b in 𝓝 a, F (G (b,r)) = (b,r) :=
      hlim.eventually (hFr ▸ hF.eventually_right_inverse)
    have h_mem : ∀ᶠ b in 𝓝 a, (G (b,r)).2 ∈ Ioo 0 1 :=
      hD.continuousAt.eventually (by
        change Ioo (0 : ℝ) 1 ∈ 𝓝 ((G (a,r)).2)
        rw [hGa]
        exact Ioo_mem_nhds hp.1 hp.2)
    filter_upwards [Ioi_mem_nhds ha, h_inv, h_mem] with b hb h_inv h_mem
    have h1 : (G (b,r)).1 = b := congrArg Prod.fst h_inv
    have h2 : leftQuant (b,(G (b,r)).2) = r := by
      have H := congrArg Prod.snd h_inv
      change leftQuant (G (b,r)) = r at H
      have hPair : (b,(G (b,r)).2) = G (b,r) := Prod.ext h1.symm rfl
      exact (congrArg leftQuant hPair).trans H
    rw [leftQuant_eq hb] at h2
    exact (q_mono (neg_nonpos.mpr hb.le)).injOn h_mem (physicalProb_spec hb r).1
      (by rw [(physicalProb_spec hb r).2]; linarith)
  have he : -u/v = p*probSlope a p := by
    have hA : p^(-a-1) = p^(-a)/p := rpow_sub_one hp.1.ne' _
    have hB : q^(-a-1) = q^(-a)/q := rpow_sub_one hq.ne' _
    have hr : (p/q)^a = q^(-a)/p^(-a) := by
      rw [div_rpow hp.1.le hq.le, rpow_neg hp.1.le, rpow_neg hq.le]
      field_simp [(rpow_pos_of_pos hp.1 a).ne', (rpow_pos_of_pos hq a).ne']
    have hr' : (p/q)^(a+1) = (q^(-a)/p^(-a))*(p/q) := by
      rw [rpow_add (div_pos hp.1 hq),hr,rpow_one]
    change -u/v = p*(((-log p-1/a)-(p/q)^a*(-log q-1/a))/(a*(1+(p/q)^(a+1))))
    dsimp only [u,v,leftQuant]
    rw [show 1-p=q by rfl,hA,hB,hr,hr']
    have hp' := rpow_pos_of_pos hp.1 (-a)
    have hq' := rpow_pos_of_pos hq (-a)
    field_simp [hp.1.ne',hq.ne',hp'.ne',hq'.ne',ha.ne']
    <;> (try positivity) <;> ring
  rw [← he]
  exact hD.congr_of_eventuallyEq hEq.symm

private theorem negative_weight_formula {a p : ℝ} (ha : 0 < a) (hp : p ∈ Ioo 0 1) :
    weight (-a) p = (p^(-a-1)+(1-p)^(-a-1))⁻¹ := by
  have hq : 0 < 1-p := sub_pos.mpr hp.2
  rw [weight, if_pos (show -a < 1 by linarith), show 1-(-a)=a+1 by ring,
    show -a-1=-(a+1) by ring, rpow_neg hp.1.le, rpow_neg hq.le]
  have h₁ : 0 < p^(a+1) := rpow_pos_of_pos hp.1 _
  have h₂ : 0 < (1-p)^(a+1) := rpow_pos_of_pos hq _
  field_simp [h₁.ne', h₂.ne', (add_pos h₁ h₂).ne']
  <;> ring

private theorem log_weight_deriv {a : ℝ} (ha : 0 < a) (r : ℝ) :
    HasDerivAt (fun b ↦ log (weight (-b) (physicalProb r b)))
      (negativeShapeScore a (physicalProb r a)) a := by
  let p := physicalProb r a
  let q := 1-p
  have hp : p ∈ Ioo 0 1 := (physicalProb_spec ha r).1
  have hq : 0 < q := sub_pos.mpr hp.2
  let c := probSlope a p
  have hP : HasDerivAt (physicalProb r) (p*c) a := physicalProb_deriv ha r
  have hb := ((hasDerivAt_id a).neg).sub_const 1
  have h₁ := hP.rpow hb hp.1
  have h₂ := (hP.const_sub 1).rpow hb hq
  have hpos : 0 < p^(-a-1)+q^(-a-1) := add_pos (rpow_pos_of_pos hp.1 _)
    (rpow_pos_of_pos hq _)
  have HD := ((h₁.add h₂).log hpos.ne').neg
  have he : (fun b ↦ -log ((physicalProb r b)^(-b-1)+(1-physicalProb r b)^(-b-1))) =ᶠ[𝓝 a]
      (fun b ↦ log (weight (-b) (physicalProb r b))) := by
    filter_upwards [Ioi_mem_nhds ha] with b hb
    rw [negative_weight_formula hb (physicalProb_spec hb r).1, log_inv]
  apply (HD.congr_of_eventuallyEq he.symm).congr_deriv
  have hρ : 0 < p/q := div_pos hp.1 hq
  have hPow : q^(-a-1) = p^(-a-1)*(p/q)^(a+1) := by
    rw [show -a-1=-(a+1) by ring, rpow_neg hp.1.le, rpow_neg hq.le, div_rpow hp.1.le hq.le]
    field_simp [(rpow_pos_of_pos hp.1 (a+1)).ne', (rpow_pos_of_pos hq (a+1)).ne']
  have hPow₂ : (p/q)^(a+2) = (p/q)^(a+1)*(p/q) := by
    rw [show a+2=(a+1)+1 by ring, rpow_add hρ, rpow_one]
  have h₁' : p^(-a-1-1) = p^(-a-1)/p := rpow_sub_one hp.1.ne' _
  have h₂' : q^(-a-1-1) = q^(-a-1)/q := rpow_sub_one hq.ne' _
  change -((p*c*(-a-1)*p^(-a-1-1)+(-1)*p^(-a-1)*log p
      + (-(p*c)*(-a-1)*q^(-a-1-1)+(-1)*q^(-a-1)*log q)) /
      (p^(-a-1)+q^(-a-1))) =
    -(-log p+(p/q)^(a+1)*(-log q))/(1+(p/q)^(a+1)) +
    ((a+1)*(1-(p/q)^(a+2))/(1+(p/q)^(a+1)))*c
  rw [h₁',h₂',hPow,hPow₂]
  have H : 0 < 1+(p/q)^(a+1) := by positivity
  field_simp [(rpow_pos_of_pos hp.1 (-a-1)).ne', hp.1.ne', hq.ne', H.ne']
  <;> ring

private theorem physicalProb_tail {a r : ℝ} (ha : a ∈ Icc (1/2 : ℝ) 1) :
    r ≤ 2/physicalProb r a := by
  have ha' : 0 < a := (by norm_num : (0 : ℝ) < 1/2).trans_le ha.1
  let p := physicalProb r a
  have hp : p ∈ Ioo 0 1 := (physicalProb_spec ha' r).1
  have h := leftQuant_eq ha' p
  rw [(physicalProb_spec ha' r).2, neg_neg] at h
  have hq : 0 ≤ (1-p)^(-a) := rpow_nonneg (sub_nonneg.mpr hp.2.le) _
  calc
    r = (p^(-a)-(1-p)^(-a))/a := h.symm
    _ ≤ p^(-a)/a := div_le_div_of_nonneg_right (sub_le_self _ hq) ha'.le
    _ ≤ p^(-1 : ℝ)/(1/2) := by
      exact (div_le_div_of_nonneg_right
        (rpow_le_rpow_of_exponent_ge hp.1 hp.2.le (by linarith [ha.2])) ha'.le).trans
        (div_le_div_of_nonneg_left (rpow_nonneg hp.1.le _) (by norm_num) ha.1)
    _ = 2/p := by rw [rpow_neg_one]; field_simp <;> ring

private noncomputable def leftProfile {n : ℕ} (x : Fin n → ℝ) (m s a : ℝ) : ℝ :=
  ∑ i, (log (weight (-a) (physicalProb (|x i-m|/s) a)) - log s)

private theorem leftProfile_strictMono {n : ℕ} (x : Fin n → ℝ) {m s : ℝ} (hs : 0 < s)
    (hfar : ∃ i, 2*exp (8*(n : ℝ)) < |x i-m|/s) :
    StrictMonoOn (leftProfile x m s) (Icc (1/2 : ℝ) 1) := by
  obtain ⟨i, hi⟩ := hfar
  have hder (a : ℝ) (ha : 0 < a) : HasDerivAt (leftProfile x m s)
      (∑ j, negativeShapeScore a (physicalProb (|x j-m|/s) a)) a :=
    HasDerivAt.fun_sum fun j _ ↦ (log_weight_deriv ha (|x j-m|/s)).sub_const (log s)
  apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
    (fun a ha ↦ (hder a ((by norm_num : (0 : ℝ) < 1/2).trans_le ha.1)).continuousAt.continuousWithinAt)
  intro a ha
  rw [interior_Icc] at ha
  have h₀ : 0 < a := (by norm_num : (0 : ℝ) < 1/2).trans ha.1
  have hA : a ∈ Icc (1/2 : ℝ) 1 := Ioo_subset_Icc_self ha
  rw [(hder a h₀).deriv]
  let p (j : Fin n) := physicalProb (|x j-m|/s) a
  have hP (j : Fin n) : 0 < p j := (physicalProb_spec h₀ _).1.1
  have hb (j : Fin n) := negativeShapeScore_ge hA (hP j)
    (physicalProb_le_half h₀ (show 0 ≤ |x j-m|/s by positivity))
  have hbig : 8*(n : ℝ) < -log (p i) := by
    have H := hi.trans_le (physicalProb_tail (r := |x i-m|/s) hA)
    have H' := (lt_div_iff₀ (hP i)).mp H
    have H'' : p i < exp (-(8*(n : ℝ))) := by
      rw [exp_neg, ← one_div, lt_div_iff₀ (exp_pos _)]
      nlinarith only [H']
    have hlog := log_lt_log (hP i) H''
    rw [log_exp] at hlog
    linarith
  have hn : (1 : ℝ) ≤ n := by exact_mod_cast (Nat.succ_le_iff.mpr ((Nat.zero_lt_of_lt i.isLt)))
  have hbig' := (hb i).2 (by linarith [hbig])
  have H := Finset.single_le_sum (f := fun j ↦ negativeShapeScore a (p j)+4)
    (fun j _ ↦ by linarith [(hb j).1]) (Finset.mem_univ i)
  simp only [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul] at H
  change 0 < ∑ j, negativeShapeScore a (p j)
  linarith only [H,hbig,hbig']

private theorem graph_negative_height {n : ℕ} (x : Fin n → ℝ) {m s a : ℝ}
    (hs : 0 < s) (ha : 0 < a) :
    ∃ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s ∧
      ∀ q : Fin n → ℝ, (m,q) ∈ graph x (-a) s →
        graphLikelihood (-a) s (m,q) = exp (leftProfile x m s a) := by
  let u (j : Fin n) := physicalProb (|x j-m|/s) a
  let p (j : Fin n) := if x j ≤ m then u j else 1-u j
  have hP (j : Fin n) : u j ∈ Ioo 0 1 := (physicalProb_spec ha _).1
  have hQ (j : Fin n) : Q (-a) (u j) = -(|x j-m|/s) :=
    (physicalProb_spec ha _).2
  have hp (j : Fin n) : p j ∈ Ioo 0 1 ∧ m+s*Q (-a) (p j)=x j := by
    dsimp [p]
    split_ifs with hj
    · refine ⟨hP j,?_⟩
      rw [hQ, abs_of_nonpos (sub_nonpos.mpr hj)]
      field_simp
      <;> ring
    · refine ⟨⟨sub_pos.mpr (hP j).2, by linarith [(hP j).1]⟩,?_⟩
      rw [q_reflect,hQ,neg_neg,abs_of_pos (sub_pos.mpr (lt_of_not_ge hj))]
      field_simp
      <;> ring
  refine ⟨p, by rw [graph,if_pos (neg_nonpos.mpr ha.le)]; exact hp, ?_⟩
  intro q hq
  rw [graph,if_pos (neg_nonpos.mpr ha.le)] at hq
  have he (j : Fin n) : q j = p j := by
    apply (q_mono (neg_nonpos.mpr ha.le)).injOn (hq j).1 (hp j).1
    apply mul_left_cancel₀ hs.ne'
    linarith [(hq j).2,(hp j).2]
  have hw (j : Fin n) : weight (-a) (q j) = weight (-a) (u j) := by
    rw [he]
    dsimp [p]
    split_ifs <;> simp only [weight_reflect]
  change (∏ j, weight (-a) (q j)/s) = _
  rw [leftProfile,exp_sum]
  apply Finset.prod_congr rfl
  intro j _
  rw [hw j,exp_sub,exp_log hs]
  rw [exp_log]
  rw [negative_weight_formula ha (hP j)]
  exact inv_pos.mpr (add_pos (rpow_pos_of_pos (hP j).1 _)
    (rpow_pos_of_pos (sub_pos.mpr (hP j).2) _))

/-- The explicit range cutoff rules out all highly negative fitted
shapes at the exact-half height. The extreme sample points supply a
residual that forces a strict increase toward shape minus one. -/
theorem explicit_range_exclusion {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    {t a m s : ℝ} {p : Fin n → ℝ}
    (ht : (n : ℝ) = 2*TLCollapse.multiplicity x t)
    (hs : 0 < s) (ha : a ∈ Icc (1/2 : ℝ) 1)
    (hscale : s ≤ (x j-x i)/(8*exp (8*(n : ℝ))))
    (hp : (m,p) ∈ graph x (-a) s) :
    graphLikelihood (-a) s (m,p) <
      ∏ k, if x k=t then weight (-1) (1/2) else 1/|x k-t|^2 := by
  classical
  have hn : 0 < n := (Nat.zero_lt_of_lt i.isLt)
  have hD := (le_div_iff₀ (by positivity : 0 < 8*exp (8*(n : ℝ)))).mp hscale
  have hfar : ∃ i, 2*exp (8*(n : ℝ)) < |x i-m|/s := by
    by_contra! hh
    have hi := (div_le_iff₀ hs).mp (hh i)
    have hj := (div_le_iff₀ hs).mp (hh j)
    have H : x j-x i ≤ |x j-m|+|x i-m| := by
      linarith [le_abs_self (x j-m), neg_le_abs (x i-m)]
    nlinarith [mul_pos hs (exp_pos (8*(n : ℝ)))]
  have hmono := (leftProfile_strictMono x hs hfar).monotoneOn ha (by norm_num) ha.2
  have ha₀ : 0 < a := (by norm_num : (0 : ℝ) < 1/2).trans_le ha.1
  obtain ⟨_,_,hval⟩ := graph_negative_height x hs ha₀
  obtain ⟨q,hq,hfloor⟩ := graph_negative_height x hs zero_lt_one
  rw [hval p hp]
  apply (exp_le_exp.mpr hmono).trans_lt
  rw [← hfloor q hq]
  exact TL3AllFree.half_atom_floor_strict x t m s hn ht hs q hq

/-- The all-free criterion with the written range, spacing and outer
cutoffs. The exact-half branch includes equality at the box maximum. An
empty box has no candidate. -/
theorem all_free_explicit_criterion {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    ((∃ t, n < 2*TLCollapse.multiplicity x t) →
      ∀ H : ℝ, ∃ l ∈ Icc (-1 : ℝ) 1, ∃ s > 0, ∃ m, ∃ p : Fin n → ℝ,
        (m,p) ∈ graph x l s ∧ H < graphLikelihood l s (m,p)) ∧
    ((∀ t, 2*TLCollapse.multiplicity x t < n) → TL3AllFree.FittedAttains x) ∧
    ((∀ t, 2*TLCollapse.multiplicity x t ≤ n) →
      (∃ t, 2*TLCollapse.multiplicity x t = n) →
      let B₀ (t : ℝ) := ∏ j, if x j=t then weight (-1) (1/2) else 1/|x j-t|^2
      ∃ iMin iMax j : Fin n, (∀ v, x iMin ≤ x v ∧ x v ≤ x iMax) ∧
        2*TLCollapse.multiplicity x (x j) = n ∧
        (∀ t, 2*TLCollapse.multiplicity x t = n → B₀ t ≤ B₀ (x j)) ∧
        ∃ δ > 0, (∀ u v, x u ≠ x v → 2*δ ≤ |x u-x v|) ∧
          (∃ u v, x u ≠ x v ∧ 2*δ = |x u-x v|) ∧
          let B := B₀ (x j)
          let k := TLCollapse.multiplicity x (x j)
          let τ := min ((x iMax-x iMin)/(8*exp (8*(n : ℝ)))) (δ^3*B^((1 : ℝ)/k)/8)
          let S := B^(-(1 : ℝ)/n)
          let M := sqrt (2*S/B^((1 : ℝ)/n))
          let X := Icc (x iMin-M) (x iMax+M)
          let Y := Icc τ S
          0 < τ ∧
          (∀ l ∈ Icc (-1 : ℝ) 1, ∀ s > 0, ∀ m (p : Fin n → ℝ),
            (m,p) ∈ graph x l s →
            (s ≤ τ ∨ S ≤ s ∨ m ≤ x iMin-M ∨ x iMax+M ≤ m) →
            graphLikelihood l s (m,p) < B) ∧
          (TL3AllFree.FittedAttains x ↔
            ∃ l ∈ Icc (-1 : ℝ) 1, ∃ s ∈ Y, ∃ m ∈ X, ∃ p : Fin n → ℝ,
              (m,p) ∈ graph x l s ∧ B ≤ graphLikelihood l s (m,p) ∧
              ∀ a ∈ Icc (-1 : ℝ) 1, ∀ t ∈ Y, ∀ u ∈ X, ∀ q : Fin n → ℝ,
                (u,q) ∈ graph x a t →
                graphLikelihood a t (u,q) ≤ graphLikelihood l s (m,p))) := by
  classical
  have hn : 0 < n := (Nat.zero_lt_of_lt i.isLt)
  obtain ⟨_, hsub, hhalf⟩ := TL3AllFree.all_free_criterion x i
  refine ⟨?_,hsub,?_⟩
  · rintro ⟨t, ht⟩ H
    obtain ⟨s,hs,p,hp,hH⟩ := ((TL3AllFree.all_free_failure x i).2.2.1 t).2.1
      (by exact_mod_cast ht) H 1 zero_lt_one
    exact ⟨-1,by norm_num,s,hs.1,t,p,hp.2,hH⟩
  · intro hle heq B₀
    obtain ⟨j, hj, hB, τ₀, hτ₀, S₀, M₀, l₀, hl₀, s₀, hs₀, m₀, hm₀, p₀, hp₀,
      hmax₀, hout₀, hiff₀⟩ := hhalf hle heq
    let B := B₀ (x j)
    let k := TLCollapse.multiplicity x (x j)
    have hk : 0 < k := by dsimp [k]; omega
    have hcard : n = 2*k := hj.symm
    have hmul (t : ℝ) : TLCollapse.multiplicity x t ≤ k := by
      have H := hle t
      omega
    have hBpos : 0 < B := by
      apply Finset.prod_pos
      intro v _
      split_ifs with h
      · norm_num [weight,rpow_two]
      · have D := abs_pos.mpr (sub_ne_zero.mpr h)
        positivity
    obtain ⟨iMin,_,hmin⟩ := Finset.univ.exists_min_image x (⟨i,Finset.mem_univ i⟩)
    obtain ⟨iMax,_,hmax⟩ := Finset.univ.exists_max_image x (⟨i,Finset.mem_univ i⟩)
    have hx (v : Fin n) : x v ∈ Icc (x iMin) (x iMax) :=
      ⟨hmin v (Finset.mem_univ v),hmax v (Finset.mem_univ v)⟩
    have hr : 0 < x iMax-x iMin := by
      by_contra! H
      have hc (v : Fin n) : x v = x iMin := by linarith [(hx v).1,(hx v).2]
      have H' := hle (x iMin)
      simp [TLCollapse.multiplicity,hc] at H'
      omega
    let D := Finset.univ.filter (fun v : Fin n × Fin n ↦ x v.1 ≠ x v.2)
    have hD : D.Nonempty :=
      ⟨(iMin,iMax),Finset.mem_filter.mpr ⟨Finset.mem_univ _, by linarith⟩⟩
    obtain ⟨ab, hab, habmin⟩ := D.exists_min_image (fun v ↦ |x v.1-x v.2|) hD
    let δ := |x ab.1-x ab.2|/2
    have habne : x ab.1 ≠ x ab.2 := (Finset.mem_filter.mp hab).2
    have hδ : 0 < δ := half_pos (abs_pos.mpr (sub_ne_zero.mpr habne))
    have hspacing (u v : Fin n) (huv : x u ≠ x v) : 2*δ ≤ |x u-x v| := by
      have H := habmin (u,v) (Finset.mem_filter.mpr ⟨Finset.mem_univ _,huv⟩)
      dsimp [δ]
      linarith
    refine ⟨iMin,iMax,j,hx,hj,hB,δ,hδ,hspacing,⟨ab.1,ab.2,habne,by dsimp [δ]; ring⟩,?_⟩
    intro B' k' τ S M X Y
    have hτ : 0 < τ := lt_min (div_pos hr (by positivity)) (by positivity)
    have hexterior (l : ℝ) (hl : l ∈ Icc (-1 : ℝ) 1) (s : ℝ) (hs : 0 < s)
        (m : ℝ) (p : Fin n → ℝ) (hp : (m,p) ∈ graph x l s)
        (h : s ≤ τ ∨ S ≤ s ∨ m ≤ x iMin-M ∨ x iMax+M ≤ m) :
        graphLikelihood l s (m,p) < B := by
      by_cases hS : S ≤ s
      · exact (explicit_upper_scale_exclusion hn x hBpos hl hS hp).2
      rcases h with hτ' | hS' | hm
      · by_cases h : -(1/2 : ℝ) ≤ l
        · have hs' := hτ'.trans (min_le_right _ _)
          exact explicit_spacing_exclusion hk hcard x hBpos hδ hspacing hmul
            ⟨h,hl.2⟩ hs hs' hp
        · have hs' := hτ'.trans (min_le_left _ _)
          have H := explicit_range_exclusion x iMin iMax
            (t := x j) (by exact_mod_cast hj.symm) hs
            (a := -l) ⟨by linarith, by linarith [hl.1]⟩ hs'
            (by simpa only [neg_neg] using hp)
          simpa only [neg_neg] using H
      · exact (hS hS').elim
      · exact (explicit_location_exclusion hn x hBpos hx hl hs hp (le_of_not_ge hS) hm).2
    refine ⟨hτ,hexterior,⟨?_,?_⟩⟩
    · rintro ⟨l,hl,s,hs,m,p,hp,hpos,hm⟩
      have H := hiff₀.mp ⟨l,hl,s,hs,m,p,hp,hpos,hm⟩
      have hs₀' : 0 < s₀ := hτ₀.trans_le hs₀.1
      have hL : B ≤ graphLikelihood l s (m,p) :=
        H.trans (hm l₀ hl₀ s₀ hs₀' m₀ p₀ hp₀)
      have hs' : s ∈ Y := by
        constructor
        · by_contra! h
          exact (hexterior l hl s hs m p hp (.inl h.le)).not_ge hL
        · by_contra! h
          exact (hexterior l hl s hs m p hp (.inr (.inl h.le))).not_ge hL
      have hm' : m ∈ X := by
        constructor
        · by_contra! h
          exact (hexterior l hl s hs m p hp (.inr (.inr (.inl h.le)))).not_ge hL
        · by_contra! h
          exact (hexterior l hl s hs m p hp (.inr (.inr (.inr h.le)))).not_ge hL
      exact ⟨l,hl,s,hs',m,hm',p,hp,hL,fun a ha t ht u hu q hq ↦
        hm a ha t (hτ.trans_le ht.1) u q hq⟩
    · rintro ⟨l,hl,s,hs,m,hm,p,hp,hB',hmax⟩
      apply hiff₀.mpr
      have hspos : 0 < s := hτ.trans_le hs.1
      have hs₀' : s ∈ Icc τ₀ S₀ := by
        by_contra h
        exact (hout₀ l hl s hspos m p hp (.inr h)).not_ge hB'
      have hm₀' : m ∈ Icc (-M₀) M₀ := by
        by_contra h
        exact (hout₀ l hl s hspos m p hp (.inl h)).not_ge hB'
      exact hB'.trans (hmax₀ l hl s hs₀' m hm₀' p hp)

end UnivariateML.MC2TukeyLambda
end
