module

public import UnivariateML.Family.TLHeldLocation

import Mathlib.Tactic

set_option linter.style.header false

/-! # Tukey lambda joint collapse and held-location fits

## Deviations

The graph uses closed uniform contacts and interior probabilities at
nonpositive shapes. Boundary heights are stated as uniform neighborhood
upper bounds or as paths exceeding every prescribed height.
-/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.TL3HeldMu

open LocScaleTukeyLambda TLHeldScale TLCollapse

private theorem tie_count {n : ℕ} {x : Fin n → ℝ} {m : ℝ} {i : Fin n}
    (hi : x i = m) : 0 < TLCollapse.multiplicity x m := by
  classical
  exact Finset.card_pos.mpr ⟨i, Finset.mem_filter.mpr ⟨Finset.mem_univ i, hi⟩⟩

private theorem negative_of_critical {n : ℕ} {x : Fin n → ℝ} {m a b : ℝ}
    (ha : 0 < a) (hab : a < b) (hk : 0 < TLCollapse.multiplicity x m)
    (he : ((n : ℝ) - TLCollapse.multiplicity x m) / a - TLCollapse.multiplicity x m ≤ 0) :
    ((n : ℝ) - TLCollapse.multiplicity x m) / b - TLCollapse.multiplicity x m < 0 := by
  have h := (div_le_iff₀ ha).mp (sub_nonpos.mp he)
  have hk' : (0 : ℝ) < TLCollapse.multiplicity x m := by exact_mod_cast hk
  apply sub_neg.mpr
  exact (div_lt_iff₀ (ha.trans hab)).mpr
    (h.trans_lt (mul_lt_mul_of_pos_left hab hk'))

/-- A positive MLE with location held requires all residuals to be nonzero. -/
private theorem held_mu_criterion_necessary {n : ℕ} (x : Fin n → ℝ) (m : ℝ)
    (l s : ℝ) (p : Fin n → ℝ)
    (hmax : ∀ a ≤ 1, ∀ t > 0, ∀ q : Fin n → ℝ, (m,q) ∈ graph x a t →
      graphLikelihood a t (m,q) ≤ graphLikelihood l s (m,p)) :
    ∀ i, x i ≠ m := by
  intro i hi
  obtain ⟨a,_,ha,t,ht,q,hq,hgt⟩ :=
    held_location_tie_corner x m i hi 0 (graphLikelihood l s (m,p)) 1 zero_lt_one
  exact hgt.not_ge (hmax (-a) (by linarith) t ht.1 q hq)

/-- With a tie at the held location, a nonpositive collapse exponent gives
an infinite joint envelope at the corresponding finite negative shape.
The negative-infinite-shape and zero-scale corner also has infinite envelope. -/
private theorem held_mu_divergent_faces {n : ℕ} (x : Fin n → ℝ) (m : ℝ)
    (i : Fin n) (hi : x i = m) :
    (∀ a > 0, ((n : ℝ) - TLCollapse.multiplicity x m) / a - TLCollapse.multiplicity x m ≤ 0 →
      ∀ B : ℝ, ∀ δ > 0, ∃ b ∈ Ioo a (a + δ), ∃ s ∈ Ioo (0 : ℝ) δ,
        ∃ p : Fin n → ℝ, (m,p) ∈ graph x (-b) s ∧ B < graphLikelihood (-b) s (m,p)) ∧
    (∀ A B : ℝ, ∀ δ > 0, ∃ a > A, 0 < a ∧ ∃ s ∈ Ioo (0 : ℝ) δ,
      ∃ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s ∧ B < graphLikelihood (-a) s (m,p)) := by
  refine ⟨?_,held_location_tie_corner x m i hi⟩
  intro a ha he B δ hδ
  let b := a + δ / 2
  have hb : a < b := by dsimp [b]; linarith
  exact ⟨b, ⟨hb, by dsimp [b]; linarith⟩,
    negative_exponent_unbounded x m (ha.trans hb)
      (negative_of_critical ha hb (tie_count hi) he) B δ hδ⟩

private theorem inverse_shape_density {a p : ℝ} (ha : 0 < a)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    a * |Q (-a) p| * weight (-a) p ≤ 1 / 2 := by
  let u := min p (1-p)
  let v := max p (1-p)
  have h := sub_pos.mpr hp.2
  have hu : 0 < u := lt_min hp.1 h
  have hv : 0 < v := hp.1.trans_le (le_max_left _ _)
  have hhalf : u ≤ 1/2 := by
    have h₁ : u ≤ p := min_le_left _ _
    have h₂ : u ≤ 1-p := min_le_right _ _
    linarith
  have hq : a * |Q (-a) p| = u^(-a) - v^(-a) := by
    rw [Q, if_neg (neg_ne_zero.mpr ha.ne'), quantile, abs_div, abs_neg, abs_of_pos ha,
      mul_comm a, div_mul_cancel₀ _ ha.ne']
    rcases le_total p (1-p) with he | he
    · simp only [u,v,min_eq_left he,max_eq_right he]
      exact abs_of_nonneg (sub_nonneg.mpr (rpow_le_rpow_of_nonpos hp.1 he (neg_nonpos.mpr ha.le)))
    · simp only [u,v,min_eq_right he,max_eq_left he]
      rw [abs_of_nonpos (sub_nonpos.mpr (rpow_le_rpow_of_nonpos h he (neg_nonpos.mpr ha.le)))]
      ring
  have hw : weight (-a) p = u^(1+a)*v^(1+a)/(u^(1+a)+v^(1+a)) := by
    rw [weight, if_pos (show -a < 1 by linarith)]
    rcases le_total p (1-p) with he | he
    · simp [u,v,min_eq_left he,max_eq_right he,sub_neg_eq_add]
    · simp only [u,v,min_eq_right he,max_eq_left he,sub_neg_eq_add]
      rw [mul_comm (p^(1+a)), add_comm (p^(1+a))]
  have hpos : 0 < u^(1+a) := rpow_pos_of_pos hu _
  have hvpos : 0 < v^(1+a) := rpow_pos_of_pos hv _
  have hwpos : 0 ≤ weight (-a) p := by rw [hw]; positivity
  have hwle : weight (-a) p ≤ u^(1+a) := by
    rw [hw]
    apply (div_le_iff₀ (add_pos hpos hvpos)).mpr
    nlinarith [sq_nonneg (u^(1+a))]
  calc
    a * |Q (-a) p| * weight (-a) p ≤ u^(-a) * weight (-a) p := by
      rw [hq]
      exact mul_le_mul_of_nonneg_right (sub_le_self _ (rpow_nonneg hv.le _)) hwpos
    _ ≤ u^(-a) * u^(1+a) := mul_le_mul_of_nonneg_left hwle (rpow_nonneg hu.le _)
    _ = u := by rw [← rpow_add hu, show -a+(1+a)=1 by ring, rpow_one]
    _ ≤ 1/2 := hhalf

/-- Negative-infinite shape has zero joint envelope on tie-free samples,
uniformly over every positive scale, including vanishing scale. -/
private theorem held_mu_negative_infinite_vanishes {n : ℕ} (x : Fin n → ℝ) (m : ℝ)
    (hn : 0 < n) (hx : ∀ i, x i ≠ m) :
    ∀ c > 0, ∃ A : ℝ, ∀ a > A, ∀ s > 0, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c := by
  intro c hc
  let C : ℝ := ∏ j, 1 / (2 * |x j-m|)
  have ht : Filter.Tendsto (fun a : ℝ ↦ C * a⁻¹ ^ n) Filter.atTop (𝓝 0) := by
    simpa only [zero_pow hn.ne', mul_zero] using
      ((tendsto_inv_atTop_zero (𝕜 := ℝ)).pow n).const_mul C
  obtain ⟨A,hA⟩ := Filter.eventually_atTop.mp
    ((ht.eventually (Iio_mem_nhds hc)).and (Filter.eventually_gt_atTop (0 : ℝ)))
  refine ⟨A,fun a ha s hs p hp ↦ ?_⟩
  have h := hA a ha.le
  have ha' : 0 < a := h.2
  rw [graph, if_pos (neg_nonpos.mpr ha'.le)] at hp
  have hprod : graphLikelihood (-a) s (m,p) ≤ ∏ j, (1 / (2 * |x j-m|))*a⁻¹ := by
    unfold graphLikelihood
    apply Finset.prod_le_prod₀
    · intro j _
      have hj := (hp j).1.1
      have hj' := sub_pos.mpr (hp j).1.2
      rw [weight, if_pos (show -a < 1 by linarith)]
      positivity
    · intro j _
      have hd : 0 < |x j-m| := abs_pos.mpr (sub_ne_zero.mpr (hx j))
      have he := (hp j).2
      change m+s*Q (-a) (p j)=x j at he
      have hz : Q (-a) (p j) = (x j-m)/s :=
        (eq_div_iff hs.ne').mpr (by linarith only [he, mul_comm (Q (-a) (p j)) s])
      have htail := inverse_shape_density ha' (hp j).1
      rw [hz,abs_div,abs_of_pos hs] at htail
      calc
        weight (-a) (p j)/s ≤ (1/2)/(a*|x j-m|) := by
          apply (le_div_iff₀ (mul_pos ha' hd)).mpr
          convert htail using 1 <;> ring
        _ = _ := by ring
  rw [Finset.prod_mul_distrib,Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  exact hprod.trans_lt h.1

private theorem quantile_deriv {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (Q l) (p^(l-1) + (1-p)^(l-1)) p := by
  by_cases h : l = 0
  · subst l
    have h₁ := (hasDerivAt_id p).log hp.1.ne'
    have h₂ := ((hasDerivAt_id p).const_sub 1).log (sub_pos.mpr hp.2).ne'
    convert h₁.sub h₂ using 1
    · funext y; simp [Q]
    · simp [rpow_neg_one]; ring
  · have h₁ := hasDerivAt_rpow_const (x := p) (p := l) (Or.inl hp.1.ne')
    have h₂ := (hasDerivAt_rpow_const (x := 1-p) (p := l)
      (Or.inl (sub_pos.mpr hp.2).ne')).comp p ((hasDerivAt_id p).const_sub 1)
    convert (h₁.sub h₂).div_const l using 1
    · funext y; simp [Q, h, LocScaleTukeyLambda.quantile]
    · field_simp [h]
      ring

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

private theorem quantile_increment {l u v : ℝ} (hl : l ≤ 1) (hu : 0 < u)
    (huv : u ≤ v) (hv : v ≤ 1/2) :
    |Q l v-Q l u| ≤ 2*u^(l-1)*(v-u) := by
  rcases huv.eq_or_lt with rfl | hlt
  · simp
  · have hI {z : ℝ} (hz : z ∈ Icc u v) : z ∈ Ioo (0 : ℝ) 1 :=
      ⟨hu.trans_le hz.1,hz.2.trans_lt (hv.trans_lt (by norm_num))⟩
    have hC : ContinuousOn (Q l) (Icc u v) :=
      fun z hz ↦ (quantile_deriv (l := l) (hI hz)).continuousAt.continuousWithinAt
    have hD : DifferentiableOn ℝ (Q l) (Ioo u v) :=
      fun z hz ↦ (quantile_deriv (l := l) (hI (Ioo_subset_Icc_self hz))).differentiableAt.differentiableWithinAt
    obtain ⟨z,hz,h⟩ := exists_deriv_eq_slope (Q l) hlt hC hD
    rw [(quantile_deriv (l := l) (hI (Ioo_subset_Icc_self hz))).deriv] at h
    have hq := (eq_div_iff (sub_ne_zero.mpr hlt.ne')).mp h
    rw [← hq,abs_of_nonneg (mul_nonneg
      (add_nonneg (rpow_nonneg (hI (Ioo_subset_Icc_self hz)).1.le _)
        (rpow_nonneg (sub_nonneg.mpr (hI (Ioo_subset_Icc_self hz)).2.le) _))
      (sub_nonneg.mpr hlt.le))]
    apply mul_le_mul_of_nonneg_right _ (sub_nonneg.mpr hlt.le)
    have h₁ := rpow_le_rpow_of_nonpos hu hz.1.le (sub_nonpos.mpr hl)
    have hz' : u ≤ 1-z := by linarith [hz.1,hz.2]
    have h₂ := rpow_le_rpow_of_nonpos hu hz' (sub_nonpos.mpr hl)
    linarith

private theorem lower_half_tail {A l p ε : ℝ} (hA : -A ≤ l) (hl : l ≤ 1)
    (hp : 0 < p) (hh : p ≤ 1/2) (hε : 0 < ε) (hε' : ε ≤ 1/2) :
    |Q l p| *weight l p ≤ 1 ∧
      |Q l p| *weight l p ≤ 2*ε+2*ε^(-A-1)*weight l p := by
  have hw := weight_tail_bound hl ⟨hp,hh.trans_lt (by norm_num)⟩
  have hQ := quantile_increment hl hp hh le_rfl
  rw [q_center,zero_sub,abs_neg] at hQ
  have h₀ : |Q l p| *weight l p ≤ 1 := by
    calc
      _ ≤ (2*(1/2-p))*(p^(l-1)*weight l p) := by
        convert mul_le_mul_of_nonneg_right hQ hw.1 using 1
        ring
      _ ≤ (2*(1/2-p))*1 := mul_le_mul_of_nonneg_left hw.2 (by linarith)
      _ ≤ 1 := by linarith
  have hpow : ε^(l-1) ≤ ε^(-A-1) :=
    rpow_le_rpow_of_exponent_ge hε (hε'.trans (by norm_num)) (by linarith)
  refine ⟨h₀,?_⟩
  by_cases h : p ≤ ε
  · have hfirst := quantile_increment hl hp h hε'
    have hsecond := quantile_increment hl hε hε' le_rfl
    rw [q_center,zero_sub,abs_neg] at hsecond
    have hsplit : |Q l p| ≤ |Q l ε-Q l p|+|Q l ε| := by
      rw [abs_sub_comm (Q l ε) (Q l p)]
      convert abs_add_le (Q l p-Q l ε) (Q l ε) using 2
      ring
    have hfirst' : |Q l ε-Q l p| *weight l p ≤ 2*ε := by
      calc
        _ ≤ (2*(ε-p))*(p^(l-1)*weight l p) := by
          convert mul_le_mul_of_nonneg_right hfirst hw.1 using 1
          ring
        _ ≤ (2*(ε-p))*1 := mul_le_mul_of_nonneg_left hw.2 (by linarith)
        _ ≤ _ := by linarith
    have hsecond' : |Q l ε| *weight l p ≤ 2*ε^(-A-1)*weight l p := by
      apply mul_le_mul_of_nonneg_right _ hw.1
      refine hsecond.trans ?_
      calc
        2*ε^(l-1)*(1/2-ε) ≤ 2*ε^(l-1)*1 :=
          mul_le_mul_of_nonneg_left (by linarith) (by positivity)
        _ ≤ _ := by simpa using mul_le_mul_of_nonneg_left hpow (show (0 : ℝ) ≤ 2 by norm_num)
    linarith [mul_le_mul_of_nonneg_right hsplit hw.1]
  · have hp' := rpow_le_rpow_of_nonpos hε (le_of_not_ge h) (sub_nonpos.mpr hl)
    have hbound : |Q l p| ≤ 2*ε^(-A-1) := by
      calc
        _ ≤ 2*p^(l-1)*(1/2-p) := hQ
        _ ≤ 2*p^(l-1)*1 := mul_le_mul_of_nonneg_left (by linarith) (by positivity)
        _ ≤ _ := by
          simpa using mul_le_mul_of_nonneg_left (hp'.trans hpow) (show (0 : ℝ) ≤ 2 by norm_num)
    linarith [mul_le_mul_of_nonneg_right hbound hw.1]

/-- On a bounded fitted shape interval, the probability-coordinate
density times the absolute quantile is uniformly bounded and has a
uniform vanishing bound at large quantiles. This includes shape zero. -/
private theorem uniform_radial_tail {A l p ε : ℝ} (hA : -A ≤ l) (hl : l ≤ 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hε : 0 < ε) (hε' : ε ≤ 1/2) :
    |Q l p| *weight l p ≤ 1 ∧
      |Q l p| *weight l p ≤ 2*ε+2*ε^(-A-1)*weight l p := by
  by_cases h : p ≤ 1/2
  · exact lower_half_tail hA hl hp.1 h hε hε'
  · have h' := lower_half_tail hA hl (sub_pos.mpr hp.2)
      (show 1-p ≤ 1/2 by linarith) hε hε'
    rwa [q_reflect,abs_neg,weight_reflect] at h'

private theorem radial_likelihood_bound {A l s y p ε : ℝ} (hA : -A ≤ l) (hl : l ≤ 1)
    (hs : 0 < s) (hy : y ≠ 0) (hp : p ∈ Ioo (0 : ℝ) 1) (hq : Q l p = y/s)
    (hε : 0 < ε) (hε' : ε ≤ 1/2) :
    weight l p / s ≤ 2*ε/|y| + 2*ε^(-A-1)*s/|y|^2 := by
  have hd := abs_pos.mpr hy
  obtain ⟨h₁,h₂⟩ := uniform_radial_tail hA hl hp hε hε'
  rw [hq,abs_div,abs_of_pos hs] at h₁ h₂
  have hw : weight l p ≤ s/|y| := by
    apply (le_div_iff₀ hd).mpr
    have h := mul_le_mul_of_nonneg_right h₁ hs.le
    convert h using 1 <;> field_simp [hs.ne'] <;> ring
  have H := mul_le_mul_of_nonneg_left hw (by positivity : 0 ≤ 2*ε^(-A-1))
  refine le_of_mul_le_mul_right ?_ hd
  calc
    (weight l p / s)*|y| = (|y|/s)*weight l p := by ring
    _ ≤ 2*ε+2*ε^(-A-1)*weight l p := h₂
    _ ≤ 2*ε+2*ε^(-A-1)*(s/|y|) := add_le_add_right H _
    _ = (2*ε/|y|+2*ε^(-A-1)*s/|y|^2)*|y| := by
      field_simp [hd.ne']
      <;> ring

private theorem bounded_shape_small_factor {A l s y p b : ℝ}
    (hA : -A ≤ l) (hl : l ≤ 1) (hs : 0 < s) (hy : y ≠ 0) (hb : 0 < b)
    (hp : p ∈ Icc (0 : ℝ) 1) (hq : Q l p = y/s)
    (hS : s < min (|y|/2) (b*|y|^2/(4*(2*(min (1/2) (b*|y|/4))^(-A-1))))) :
    weight l p / s ≤ b := by
  have hd := abs_pos.mpr hy
  by_cases hpi : p ∈ Ioo (0 : ℝ) 1
  · let ε : ℝ := min (1/2) (b*|y|/4)
    have hε : 0 < ε := lt_min (by norm_num) (by positivity)
    have hε₁ : ε ≤ 1/2 := min_le_left _ _
    let C : ℝ := 2*ε^(-A-1)
    have hC : 0 < C := by dsimp [C]; positivity
    have H := radial_likelihood_bound hA hl hs hy hpi hq hε hε₁
    have h₁ : 2*ε/|y| ≤ b/2 := by
      apply (div_le_iff₀ hd).mpr
      have h : ε ≤ b*|y|/4 := min_le_right _ _
      linarith
    have h₂ : C*s/|y|^2 ≤ b/4 := by
      have h : s < b*|y|^2/(4*C) := hS.trans_le (min_le_right _ _)
      apply (div_le_iff₀ (sq_pos_of_pos hd)).mpr
      have ht := (lt_div_iff₀ (by positivity : 0 < 4*C)).mp h
      linarith only [show s*(4*C)=4*(C*s) by ring,ht,
        show b*|y|^2=4*(b/4*|y|^2) by ring]
    change weight l p/s ≤ 2*ε/|y|+C*s/|y|^2 at H
    linarith
  · have hpe : p = 0 ∨ p = 1 := by
      by_contra! h
      exact hpi ⟨hp.1.lt_of_ne h.1.symm,hp.2.lt_of_ne h.2⟩
    rcases hl.eq_or_lt with rfl | hlt
    · have H : |Q 1 p| = 1 := by rcases hpe with rfl | rfl <;> norm_num [Q,quantile]
      rw [hq,abs_div,abs_of_pos hs,div_eq_one_iff_eq hs.ne'] at H
      have hh := hS.trans_le (min_le_left _ _)
      linarith
    · have H : weight l p = 0 := by
        rcases hpe with rfl | rfl <;>
          simp [weight,hlt,zero_rpow (sub_ne_zero.mpr hlt.ne')]
      rw [H,zero_div]
      exact hb.le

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


/-- With no centered observations, collapse to zero scale has zero
likelihood uniformly on every bounded fitted shape interval. -/
private theorem held_mu_bounded_shape_vanishes {n : ℕ} (x : Fin n → ℝ) (m A : ℝ)
    (hn : 0 < n) (hx : ∀ j, x j ≠ m) :
    ∀ c > 0, ∃ δ > 0, ∀ l ∈ Icc (-A) 1, ∀ s ∈ Ioo (0 : ℝ) δ,
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c := by
  intro c hc
  let b := min (1/2) (c/2)
  have hb : 0 < b := lt_min (by norm_num) (half_pos hc)
  let y (j : Fin n) := x j-m
  let cut (j : Fin n) :=
    min (|y j|/2) (b*|y j|^2/(4*(2*(min (1/2) (b*|y j|/4))^(-A-1))))
  have hcut (j : Fin n) : 0 < cut j := by
    have hy : 0 < |y j| := abs_pos.mpr (sub_ne_zero.mpr (hx j))
    unfold cut
    have he : 0 < min (1/2) (b*|y j|/4) := lt_min (by norm_num) (by positivity)
    exact lt_min (by positivity) (by positivity)
  obtain ⟨i,_,hmin⟩ := (Finset.univ : Finset (Fin n)).exists_min_image cut
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  refine ⟨cut i,hcut i,fun l hl s hs p hp ↦ ?_⟩
  have hpart (j : Fin n) : p j ∈ Icc 0 1 ∧ Q l (p j) = y j/s := by
    rw [graph] at hp
    split at hp
    · refine ⟨Ioo_subset_Icc_self (hp j).1, (eq_div_iff hs.1.ne').mpr ?_⟩
      have h := (hp j).2
      change m+s*Q l (p j)=x j at h
      dsimp [y]
      rw [mul_comm]
      linarith
    · refine ⟨(hp j).1, (eq_div_iff hs.1.ne').mpr ?_⟩
      rename_i hpos
      have h := (hp j).2
      change m+s*quantile l (p j)=x j at h
      rw [Q,if_neg (lt_of_not_ge hpos).ne',mul_comm]
      dsimp [y]
      linarith
  have hfac (j : Fin n) : weight l (p j)/s ≤ b :=
    bounded_shape_small_factor hl.1 hl.2 hs.1 (sub_ne_zero.mpr (hx j)) hb
      (hpart j).1 (hpart j).2 (hs.2.trans_le (hmin j (Finset.mem_univ j)))
  have hnonneg (j : Fin n) : 0 ≤ weight l (p j)/s :=
    div_nonneg (fitted_weight_bounds hl.2 (hpart j).1).1 hs.1.le
  have hprod : graphLikelihood l s (m,p) ≤ b^n := by
    unfold graphLikelihood
    simpa only [Finset.prod_const,Finset.card_univ,Fintype.card_fin] using
      (Finset.prod_le_prod₀ (s := Finset.univ) (fun j _ ↦ hnonneg j) (fun j _ ↦ hfac j))
  exact hprod.trans_lt ((pow_le_of_le_one hb.le (by dsimp [b]; exact (min_le_left _ _).trans (by norm_num))
    hn.ne').trans_lt ((min_le_right _ _).trans_lt (half_lt_self hc)))

private theorem q_joint_interior (l p : ℝ) (hp : p ∈ Ioo 0 1) :
    ContinuousAt (fun t : ℝ × ℝ ↦ Q t.1 t.2) (l,p) :=
  (AE4TukeyLambda.quantileExtended_analytic l p hp).continuousAt

private theorem q_joint_positive (l p : ℝ) (hl : 0 < l) :
    ContinuousAt (fun t : ℝ × ℝ ↦ Q t.1 t.2) (l,p) := by
  have ht : ContinuousAt (fun t : ℝ × ℝ ↦ quantile t.1 t.2) (l,p) := by
    unfold quantile
    have hf : Tendsto Prod.fst (𝓝 (l,p)) (𝓝 l) := continuousAt_fst
    have hg : Tendsto Prod.snd (𝓝 (l,p)) (𝓝 p) := continuousAt_snd
    have hq : Tendsto (fun t : ℝ × ℝ ↦ 1-t.2) (𝓝 (l,p)) (𝓝 (1-p)) :=
      tendsto_const_nhds.sub hg
    exact ((hg.rpow hf (Or.inr hl)).sub (hq.rpow hf (Or.inr hl))).div hf hl.ne'
  apply ht.congr
  filter_upwards [continuousAt_fst.eventually (Ioi_mem_nhds hl)] with t ht
  exact (ite_eq_right (show 0 < t.1 from ht).ne').symm

private theorem w_joint (l p : ℝ) (hl : l < 1) (hp : p ∈ Icc 0 1) :
    ContinuousAt (fun t : ℝ × ℝ ↦ weight t.1 t.2) (l,p) := by
  have hf : Tendsto (fun t : ℝ × ℝ ↦ 1-t.1) (𝓝 (l,p)) (𝓝 (1-l)) :=
    tendsto_const_nhds.sub continuousAt_fst
  have hg : Tendsto Prod.snd (𝓝 (l,p)) (𝓝 p) := continuousAt_snd
  have hq : Tendsto (fun t : ℝ × ℝ ↦ 1-t.2) (𝓝 (l,p)) (𝓝 (1-p)) :=
    tendsto_const_nhds.sub hg
  have h₀ := hg.rpow hf (Or.inr (sub_pos.mpr hl))
  have h₁ := hq.rpow hf (Or.inr (sub_pos.mpr hl))
  have hs : p^(1-l)+(1-p)^(1-l) ≠ 0 := by
    rcases hp.2.eq_or_lt with he | he
    · simp [he, zero_rpow (sub_ne_zero.mpr hl.ne')]
    · exact (add_pos_of_nonneg_of_pos (rpow_nonneg hp.1 _)
        (rpow_pos_of_pos (sub_pos.mpr he) _)).ne'
  change Tendsto (fun t : ℝ × ℝ ↦ weight t.1 t.2) (𝓝 (l,p)) (𝓝 (weight l p))
  rw [weight,ite_eq_left hl]
  apply ((h₀.mul h₁).div (h₀.add h₁) hs).congr'
  filter_upwards [continuousAt_fst.eventually (Iio_mem_nhds hl)] with t ht
  exact (ite_eq_left (show t.1 < 1 from ht)).symm

private abbrev Lift (n : ℕ) := ℝ × ℝ × (Fin n → ℝ) × (Fin n → ℝ)

private noncomputable def liftedScore {n : ℕ} (r : Lift n) : ℝ :=
  ∏ j, r.2.2.2 j / r.2.1

private noncomputable def lift {n : ℕ} (l s : ℝ) (p : Fin n → ℝ) : Lift n :=
  (l,s,p,fun j ↦ weight l (p j))

private theorem score_cont {n : ℕ} {r : Lift n} (hs : 0 < r.2.1) :
    ContinuousAt liftedScore r := by
  unfold liftedScore
  simp only [div_eq_mul_inv,Finset.prod_mul_distrib,Finset.prod_const,
    Finset.card_univ,Fintype.card_fin]
  have h : Continuous (fun r : Lift n ↦ ∏ j, r.2.2.2 j) :=
    continuous_finsetProd _ fun j _ ↦ (continuous_apply j).comp
      (continuous_snd.comp (continuous_snd.comp continuous_snd))
  exact h.continuousAt.mul
    (((continuous_fst.comp continuous_snd).continuousAt.inv₀ hs.ne').pow n)

private theorem graph_fields {n : ℕ} {x : Fin n → ℝ} {l s m : ℝ} {p : Fin n → ℝ}
    (hp : (m,p) ∈ graph x l s) (j : Fin n) :
    p j ∈ Icc 0 1 ∧ m+s*Q l (p j)=x j := by
  rw [graph] at hp
  split at hp
  · exact ⟨Ioo_subset_Icc_self (hp j).1,(hp j).2⟩
  · rename_i hl
    exact ⟨(hp j).1,by simpa only [Q,if_neg (lt_of_not_ge hl).ne'] using (hp j).2⟩

private theorem maximize_box {n : ℕ} (x : Fin n → ℝ) (i : Fin n) (M : Set ℝ)
    (hM : IsClosed M) (a d S c : ℝ) (hd : 0 < d) (hc : 0 < c)
    (hw : ∃ m ∈ M, ∃ l ∈ Icc a 1, ∃ s ∈ Icc d S, ∃ p : Fin n → ℝ,
      (m,p) ∈ graph x l s ∧ c ≤ graphLikelihood l s (m,p)) :
    ∃ m ∈ M, ∃ l ∈ Icc a 1, ∃ s ∈ Icc d S, ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
      c ≤ graphLikelihood l s (m,p) ∧ ∀ u ∈ M, ∀ b ∈ Icc a 1, ∀ t ∈ Icc d S,
        ∀ q : Fin n → ℝ, (u,q) ∈ graph x b t →
          graphLikelihood b t (u,q) ≤ graphLikelihood l s (m,p) := by
  let T : Set (Lift n) := {r | ∃ m ∈ M, ∃ l ∈ Icc a 1, ∃ s ∈ Icc d S, ∃ p : Fin n → ℝ,
    (m,p) ∈ graph x l s ∧ c ≤ graphLikelihood l s (m,p) ∧ lift l s p = r}
  let K : Set (Lift n) := Icc a 1 ×ˢ Icc d S ×ˢ
    Set.pi univ (fun _ ↦ Icc 0 1) ×ˢ Set.pi univ (fun _ ↦ Icc 0 (1/2))
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod
    ((isCompact_univ_pi fun _ ↦ isCompact_Icc).prod (isCompact_univ_pi fun _ ↦ isCompact_Icc)))
  have hTK : T ⊆ K := by
    rintro _ ⟨m,hm,l,hl,s,hs,p,hp,_,rfl⟩
    exact ⟨hl,hs,fun j _ ↦ (graph_fields hp j).1,
      fun j _ ↦ fitted_weight_bounds hl.2 (graph_fields hp j).1⟩
  have hsub : closure T ⊆ K := closure_minimal hTK hK.isClosed
  have hcompact : IsCompact (closure T) := hK.of_isClosed_subset isClosed_closure hsub
  have hne : (closure T).Nonempty := by
    obtain ⟨m,hm,l,hl,s,hs,p,hp,hc⟩ := hw
    exact ⟨lift l s p,subset_closure ⟨m,hm,l,hl,s,hs,p,hp,hc,rfl⟩⟩
  obtain ⟨r,hr,hm⟩ := hcompact.exists_isMaxOn hne
    (fun r hr ↦ (score_cont (hd.trans_le (hsub hr).2.1.1)).continuousWithinAt)
  have hKr := hsub hr
  have hs := hd.trans_le hKr.2.1.1
  obtain ⟨u,hu,ht⟩ := mem_closure_iff_seq_limit.mp hr
  choose m hmM l hl s hsc p hp hscore he using hu
  have hL : Tendsto (fun k ↦ (u k).1) atTop (𝓝 r.1) :=
    continuous_fst.continuousAt.tendsto.comp ht
  have hS : Tendsto (fun k ↦ (u k).2.1) atTop (𝓝 r.2.1) :=
    (continuous_fst.comp continuous_snd).continuousAt.tendsto.comp ht
  have hP (j : Fin n) : Tendsto (fun k ↦ (u k).2.2.1 j) atTop (𝓝 (r.2.2.1 j)) :=
    ((continuous_apply j).comp (continuous_fst.comp
      (continuous_snd.comp continuous_snd))).continuousAt.tendsto.comp ht
  have hW (j : Fin n) : Tendsto (fun k ↦ (u k).2.2.2 j) atTop (𝓝 (r.2.2.2 j)) :=
    ((continuous_apply j).comp (continuous_snd.comp
      (continuous_snd.comp continuous_snd))).continuousAt.tendsto.comp ht
  have hcr : c ≤ liftedScore r :=
    ge_of_tendsto ((score_cont hs).tendsto.comp ht) (.of_forall fun k ↦ by
      change c ≤ liftedScore (u k)
      rw [← he k]
      exact hscore k)
  have hprob (j : Fin n) : r.2.2.1 j ∈ Icc 0 1 := hKr.2.2.1 j (mem_univ j)
  have hweight (j : Fin n) : r.2.2.2 j ∈ Icc 0 (1/2) := hKr.2.2.2 j (mem_univ j)
  have hweight_pos (j : Fin n) : 0 < r.2.2.2 j := by
    refine (hweight j).1.lt_of_ne fun hz ↦ ?_
    have he : liftedScore r = 0 := Finset.prod_eq_zero (Finset.mem_univ j)
      (by rw [← hz,zero_div])
    exact hc.not_ge (he ▸ hcr)
  have hwlim (h : r.1 < 1) (j : Fin n) : r.2.2.2 j = weight r.1 (r.2.2.1 j) := by
    apply tendsto_nhds_unique (hW j)
    exact ((w_joint r.1 _ h (hprob j)).tendsto.comp (hL.prodMk_nhds (hP j))).congr
      (fun k ↦ by change weight (u k).1 ((u k).2.2.1 j) = _; rw [← he k]; rfl)
  have hpstrict (h : r.1 < 1) (j : Fin n) : r.2.2.1 j ∈ Ioo 0 1 := by
    have hz : 1-r.1 ≠ 0 := sub_ne_zero.mpr h.ne'
    have hw : weight r.1 (r.2.2.1 j) ≠ 0 := hwlim h j ▸ (hweight_pos j).ne'
    refine ⟨(hprob j).1.lt_of_ne ?_,(hprob j).2.lt_of_ne ?_⟩
    · intro he
      apply hw
      simp [← he,weight,h,zero_rpow hz]
    · intro he
      apply hw
      simp [he,weight,h,zero_rpow hz]
  let μ := x i-r.2.1*Q r.1 (r.2.2.1 i)
  have hQ (j : Fin n) : Tendsto (fun k ↦ Q (u k).1 ((u k).2.2.1 j)) atTop
      (𝓝 (Q r.1 (r.2.2.1 j))) := by
    have h : ContinuousAt (fun z : ℝ × ℝ ↦ Q z.1 z.2) (r.1,r.2.2.1 j) := by
      by_cases h : 0 < r.1
      · exact q_joint_positive _ _ h
      · exact q_joint_interior _ _ (hpstrict (by linarith) j)
    exact h.tendsto.comp (hL.prodMk_nhds (hP j))
  have hμ : Tendsto m atTop (𝓝 μ) := by
    refine (tendsto_const_nhds.sub (hS.mul (hQ i))).congr fun k ↦ ?_
    rw [← he k]
    change x i-s k*Q (l k) (p k i)=m k
    linarith [(graph_fields (hp k) i).2]
  have hμM : μ ∈ M := hM.mem_of_tendsto hμ (.of_forall hmM)
  have heq (j : Fin n) : μ+r.2.1*Q r.1 (r.2.2.1 j)=x j := by
    apply tendsto_nhds_unique (f := fun k ↦ m k+(u k).2.1*Q (u k).1 ((u k).2.2.1 j)) (l := atTop)
    · exact hμ.add (hS.mul (hQ j))
    · exact tendsto_const_nhds.congr fun k ↦ by
        rw [← he k]
        exact (graph_fields (hp k) j).2.symm
  have hgraph : (μ,r.2.2.1) ∈ graph x r.1 r.2.1 := by
    rw [graph]
    split
    · rename_i h
      exact fun j ↦ ⟨hpstrict (by linarith) j,heq j⟩
    · rename_i h
      exact fun j ↦ ⟨hprob j,by simpa only [Q,if_neg (lt_of_not_ge h).ne'] using heq j⟩
  have hdom : liftedScore r ≤ graphLikelihood r.1 r.2.1 (μ,r.2.2.1) := by
    unfold liftedScore graphLikelihood
    apply Finset.prod_le_prod₀ (fun j _ ↦ div_nonneg (hweight j).1 hs.le)
    intro j _
    apply div_le_div_of_nonneg_right _ hs.le
    rcases hKr.1.2.eq_or_lt with h | h
    · simpa [h,weight] using (hweight j).2
    · exact (hwlim h j).le
  refine ⟨μ,hμM,r.1,hKr.1,r.2.1,hKr.2.1,r.2.2.1,hgraph,hcr.trans hdom,?_⟩
  intro u hu b hb t ht q hq
  by_cases hq' : c ≤ graphLikelihood b t (u,q)
  · exact (hm (subset_closure (show lift b t q ∈ T from ⟨u,hu,b,hb,t,ht,q,hq,hq',rfl⟩))).trans hdom
  · exact (le_of_not_ge hq').trans (hcr.trans hdom)

/-- With location held and shape fitted on the interval unbounded below,
a positive maximum exists exactly when every residual is nonzero.
This includes constant samples located away from the held value. -/
theorem held_mu_criterion {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hn : 0 < n) :
    (∃ l ≤ 1, ∃ s > 0, ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
      0 < graphLikelihood l s (m,p) ∧
      ∀ a ≤ 1, ∀ t > 0, ∀ q : Fin n → ℝ, (m,q) ∈ graph x a t →
        graphLikelihood a t (m,q) ≤ graphLikelihood l s (m,p)) ↔
    ∀ j, x j ≠ m := by
  constructor
  · rintro ⟨l,_,s,_,p,_,_,hmax⟩
    exact held_mu_criterion_necessary x m l s p hmax
  · intro hx
    obtain ⟨s₀,hs₀,p₀,hp₀,hc,_⟩ :=
      (TLHeldLocation.held_shape_location_criterion x m 0 hn).mpr (by
        simp only [lt_irrefl,if_false]; exact ⟨⟨0,hn⟩,hx _⟩)
    let c := graphLikelihood 0 s₀ (m,p₀)
    obtain ⟨A,hA⟩ := held_mu_negative_infinite_vanishes x m hn hx c hc
    let a := max 1 A
    obtain ⟨d,hd,hsmall⟩ := held_mu_bounded_shape_vanishes x m a hn hx c hc
    have hlarge {l s : ℝ} (hl : l ≤ 1) (hs : 0 < s) {p : Fin n → ℝ}
        (hp : (m,p) ∈ graph x l s) :
        graphLikelihood l s (m,p) ≤ (1/2*s⁻¹)^n := by
      unfold graphLikelihood
      rw [show (1/2*s⁻¹)^n = ∏ _ : Fin n, 1/2*s⁻¹ by simp]
      apply Finset.prod_le_prod₀
      · intro j _
        exact div_nonneg (fitted_weight_bounds hl (graph_fields hp j).1).1 hs.le
      · intro j _
        simpa [div_eq_mul_inv] using div_le_div_of_nonneg_right
          (fitted_weight_bounds hl (graph_fields hp j).1).2 hs.le
    have hlim : Tendsto (fun s : ℝ ↦ (1/2*s⁻¹)^n) atTop (𝓝 0) := by
      simpa only [mul_zero,zero_pow hn.ne'] using
        ((tendsto_inv_atTop_zero (𝕜 := ℝ)).const_mul (1/2)).pow n
    obtain ⟨S,hS⟩ := eventually_atTop.mp (hlim.eventually (Iio_mem_nhds hc))
    let D := min d s₀
    let U := max S s₀
    have hd' : 0 < D := lt_min hd hs₀
    have ha : -a ≤ 0 := by dsimp [a]; linarith [le_max_left (1 : ℝ) A]
    obtain ⟨μ,hμ,l,hl,s,hs,p,hp,hcp,hmax⟩ :=
      maximize_box x ⟨0,hn⟩ {m} isClosed_singleton (-a) D U c hd' hc
        ⟨m,mem_singleton _,0,⟨ha,zero_le_one⟩,s₀,⟨min_le_right _ _,le_max_right _ _⟩,p₀,hp₀,le_rfl⟩
    have hμ' : μ=m := mem_singleton_iff.mp hμ
    subst μ
    refine ⟨l,hl.2,s,hd'.trans_le hs.1,p,hp,hc.trans_le hcp,?_⟩
    intro b hb t ht q hq
    by_cases hba : -a ≤ b
    · by_cases hDt : D ≤ t
      · by_cases htU : t ≤ U
        · exact hmax m (mem_singleton _) b ⟨hba,hb⟩ t ⟨hDt,htU⟩ q hq
        · exact (hlarge hb ht hq).trans
            ((hS t ((le_max_left _ _).trans (le_of_not_ge htU))).le.trans hcp)
      · exact (hsmall b ⟨hba,hb⟩ t ⟨ht,
          (lt_of_not_ge hDt).trans_le (min_le_left _ _)⟩ q hq).le.trans hcp
    · have H : A < -b := by
        have ha := le_max_right (1 : ℝ) A
        change A ≤ a at ha
        linarith [lt_of_not_ge hba]
      have he := hA (-b) H t ht q (by simpa only [neg_neg] using hq)
      rw [neg_neg] at he
      exact he.le.trans hcp

private theorem tail_quantile_power {A l u : ℝ} (hA : 0 < A) (hl : -A ≤ l)
    (hl' : l ≤ 1) (hu : 0 < u) (hh : u ≤ 1/2) :
    |Q l u| ≤ (2/A)*u^(-A) := by
  let f (v : ℝ) := Q l v + (2/A)*v^(-A)
  have hi {v : ℝ} (hv : v ∈ Icc u (1/2)) : v ∈ Ioo (0 : ℝ) 1 :=
    ⟨hu.trans_le hv.1,hv.2.trans_lt (by norm_num)⟩
  have hf {v : ℝ} (hv : v ∈ Icc u (1/2)) :
      HasDerivAt f (v^(l-1)+(1-v)^(l-1)-2*v^(-A-1)) v := by
    have h := (quantile_deriv (l := l) (hi hv)).add
      ((hasDerivAt_rpow_const (x := v) (p := -A) (Or.inl (hi hv).1.ne')).const_mul (2/A))
    convert h using 1
    field_simp [hA.ne'] <;> ring
  have hm : AntitoneOn f (Icc u (1/2)) := by
    apply antitoneOn_of_deriv_nonpos (convex_Icc _ _)
      (fun v hv ↦ (hf hv).continuousAt.continuousWithinAt)
      (fun v hv ↦ (hf (interior_subset hv)).differentiableAt.differentiableWithinAt)
    intro v hv
    have hv' : v ∈ Icc u (1/2) := interior_subset hv
    rw [(hf hv').deriv]
    have h₁ : v^(l-1) ≤ v^(-A-1) :=
      rpow_le_rpow_of_exponent_ge (hi hv').1 (hi hv').2.le (by linarith)
    have h₂ : (1-v)^(l-1) ≤ v^(l-1) :=
      rpow_le_rpow_of_nonpos (hi hv').1 (by linarith [hv'.2]) (sub_nonpos.mpr hl')
    linarith
  have hinc : MonotoneOn (Q l) (Icc u (1/2)) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun v hv ↦ (quantile_deriv (l := l) (hi hv)).continuousAt.continuousWithinAt)
      (fun v hv ↦ (quantile_deriv (l := l) (hi (interior_subset hv))).differentiableAt.differentiableWithinAt)
    intro v hv
    have hv' := hi (interior_subset hv)
    rw [(quantile_deriv (l := l) hv').deriv]
    exact add_nonneg (rpow_nonneg hv'.1.le _) (rpow_nonneg (sub_nonneg.mpr hv'.2.le) _)
  have hv := hm (left_mem_Icc.mpr hh) (right_mem_Icc.mpr hh) hh
  have hq := hinc (left_mem_Icc.mpr hh) (right_mem_Icc.mpr hh) hh
  rw [q_center] at hq
  dsimp [f] at hv
  rw [q_center,zero_add] at hv
  rw [abs_of_nonpos hq]
  linarith [mul_nonneg (by positivity : 0 ≤ (2:ℝ)/A)
    (rpow_nonneg (by norm_num : (0:ℝ) ≤ 1/2) (-A))]

private theorem local_power_bound {A b l p : ℝ} (hA : 0 < A) (hb : 0 < b)
    (hlo : -A ≤ l) (hhi : l ≤ 1-b) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hq : Q l p ≠ 0) : weight l p ≤ ((2/A)/|Q l p|)^(b/A) := by
  have hl : l < 1 := by linarith
  suffices aux : ∀ u : ℝ, 0 < u → u ≤ 1/2 → Q l u ≠ 0 →
      weight l u ≤ ((2/A)/|Q l u|)^(b/A) by
    by_cases h : p ≤ 1/2
    · exact aux p hp.1 h hq
    · have H := aux (1-p) (sub_pos.mpr hp.2) (by linarith)
        (by rw [q_reflect]; exact neg_ne_zero.mpr hq)
      rwa [q_reflect,abs_neg,weight_reflect] at H
  intro u hu hh hq'
  have hqpos : 0 < |Q l u| := abs_pos.mpr hq'
  have hpow : u^A ≤ (2/A)/|Q l u| := by
    apply (le_div_iff₀ hqpos).mpr
    have H := mul_le_mul_of_nonneg_left (tail_quantile_power hA hlo hl.le hu hh)
      (rpow_nonneg hu.le A)
    rwa [← mul_assoc,mul_comm (u^A) (2/A),mul_assoc,← rpow_add hu,add_neg_cancel,
      rpow_zero,mul_one] at H
  have hu' : u ∈ Ioo 0 1 := ⟨hu,hh.trans_lt (by norm_num)⟩
  have hw := weight_tail_bound hl.le hu'
  have hwu : weight l u ≤ u^(1-l) := by
    have H := mul_le_mul_of_nonneg_left hw.2 (rpow_nonneg hu.le (1-l))
    rwa [← mul_assoc, ← rpow_add hu,show 1-l+(l-1)=0 by ring,rpow_zero,one_mul,mul_one] at H
  calc
    _ ≤ u^(1-l) := hwu
    _ ≤ u^b := rpow_le_rpow_of_exponent_ge hu hu'.2.le (by linarith)
    _ = (u^A)^(b/A) := by
      rw [← rpow_mul hu.le,show A*(b/A)=b by field_simp]
    _ ≤ _ := rpow_le_rpow (rpow_nonneg hu.le A) hpow (by positivity)

private theorem escape_uniform_power {n : ℕ} (x : Fin n → ℝ) (t A b : ℝ)
    (hA : 0 < A) (hb : 0 < b)
    (he : 0 < ((n : ℝ)-TLCollapse.multiplicity x t)*(b/A)-n) :
    ∀ c > 0, ∃ δ > 0, ∀ l ∈ Icc (-A) (1-b), ∀ s ∈ Ioo (0 : ℝ) δ,
      ∀ m, |m-t| < δ → ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c := by
  classical
  let T := Finset.univ.filter (fun j : Fin n ↦ x j ≠ t)
  let r := b/A
  let e := ((n : ℝ)-TLCollapse.multiplicity x t)*r-n
  obtain ⟨d,hd,hmin⟩ : ∃ d > (0 : ℝ), ∀ j ∈ T, d ≤ |x j-t|/2 := by
    by_cases h : T.Nonempty
    · obtain ⟨j,hj,hm⟩ := T.exists_min_image (fun j ↦ |x j-t|/2) h
      exact ⟨_,half_pos (abs_pos.mpr (sub_ne_zero.mpr (Finset.mem_filter.mp hj).2)),hm⟩
    · exact ⟨1,zero_lt_one,fun j hj ↦ (h ⟨j,hj⟩).elim⟩
  let C := ∏ _j ∈ T, ((2/A)/d)^r
  have he' : 0 < e := he
  have hlim : Tendsto (fun s : ℝ ↦ C*s^e) (𝓝[>] 0) (𝓝 0) := by
    simpa only [zero_rpow he'.ne',mul_zero] using
      (((continuous_rpow_const he'.le).continuousAt (x := (0:ℝ))).tendsto.mono_left
        nhdsWithin_le_nhds).const_mul C
  have hcount : (T.card : ℝ) = (n : ℝ)-TLCollapse.multiplicity x t := by
    have h := Finset.card_filter_add_card_filter_not (s := Finset.univ) (fun j : Fin n ↦ x j = t)
    have h' : TLCollapse.multiplicity x t + T.card = n := by simpa [T,TLCollapse.multiplicity] using h
    have H : (TLCollapse.multiplicity x t : ℝ) + T.card = n := by exact_mod_cast h'
    linarith
  intro c hc
  obtain ⟨δ,hδ,hc'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hlim (Iio_mem_nhds hc))
  refine ⟨min δ d,lt_min hδ hd,fun l hl s hs m hm p hp ↦ ?_⟩
  have hspos := hs.1
  have hl' : l < 1 := by linarith [hl.2]
  have hw (j : Fin n) := fitted_weight_bounds hl'.le (graph_fields hp j).1
  have htail (j : Fin n) (hj : x j ≠ t) :
      weight l (p j) ≤ ((2/A)/d)^r*s^r := by
    have htri : |x j-t| ≤ |x j-m|+|m-t| := by
      convert abs_add_le (x j-m) (m-t) using 2
      ring
    have hbig : d ≤ |x j-m| := by
      have hdist := hmin j (Finset.mem_filter.mpr ⟨Finset.mem_univ j,hj⟩)
      have h := hm.trans_le (min_le_right δ d)
      linarith
    have hj' : x j ≠ m := by
      intro h
      rw [h,sub_self,abs_zero] at hbig
      exact hd.not_ge hbig
    have hq : Q l (p j) = (x j-m)/s := (eq_div_iff hs.1.ne').mpr (by
      rw [mul_comm]; linarith [((graph_fields hp j).2)])
    obtain ⟨hp₁,hp₂⟩ := (graph_fields hp j).1
    by_cases hpi : p j ∈ Ioo 0 1
    · have h := local_power_bound hA hb hl.1 hl.2 hpi
        (by rw [hq]; exact div_ne_zero (sub_ne_zero.mpr hj') hs.1.ne')
      rw [hq,abs_div,abs_of_pos hs.1,show (2/A)/(|x j-m|/s) = ((2/A)/|x j-m|)*s by rw [div_div_eq_mul_div]; ring,
        mul_rpow (by positivity) hs.1.le] at h
      refine h.trans (mul_le_mul_of_nonneg_right ?_ (rpow_nonneg hs.1.le _))
      exact rpow_le_rpow (by positivity) (div_le_div_of_nonneg_left (by positivity) hd hbig)
        (by positivity)
    · have he : p j = 0 ∨ p j = 1 := by
        by_contra! hn
        exact hpi ⟨hp₁.lt_of_ne hn.1.symm,hp₂.lt_of_ne hn.2⟩
      have hz : weight l (p j) = 0 := by
        rcases he with h | h <;> simp [weight,hl',h,zero_rpow (sub_ne_zero.mpr hl'.ne')]
      rw [hz]
      positivity
  have hprod : (∏ j, weight l (p j)) ≤ C*(s^r)^T.card := by
    calc
      (∏ j, weight l (p j)) ≤ ∏ j, if x j ≠ t then ((2/A)/d)^r*s^r else 1 := by
        apply Finset.prod_le_prod₀ (fun j _ ↦ (hw j).1)
        intro j _
        split_ifs with h
        · exact htail j h
        · exact (hw j).2.trans (by norm_num)
      _ = C*(s^r)^T.card := by
        rw [← Finset.prod_filter,Finset.prod_mul_distrib]
        simp only [Finset.prod_const, C, T]
  calc
    graphLikelihood l s (m,p) = (∏ j, weight l (p j))/s^n := by
      simp [graphLikelihood,Finset.prod_div_distrib]
    _ ≤ (C*(s^r)^T.card)/s^n := div_le_div_of_nonneg_right hprod (by positivity)
    _ = C*s^e := by
      rw [mul_div_assoc,← rpow_mul_natCast hs.1.le,← rpow_natCast s n,
        ← rpow_sub hs.1,hcount]
      congr 2
      dsimp [e]
      ring
    _ < c := hc' ⟨hs.1,hs.2.trans_le (min_le_left _ _)⟩

private theorem count_partition {n : ℕ} (x : Fin n → ℝ) (m : ℝ) :
    TLCollapse.multiplicity x m + (Finset.univ.filter fun j ↦ x j ≠ m).card = n := by
  classical
  simpa [TLCollapse.multiplicity] using
    (Finset.card_filter_add_card_filter_not (s := Finset.univ) (fun j : Fin n ↦ x j = m))

private theorem finite_negative_power {n : ℕ} (x : Fin n → ℝ) (m a : ℝ) (hn : 0 < n)
    (ha : 0 < a) (he : 0 < ((n : ℝ)-TLCollapse.multiplicity x m)/a-TLCollapse.multiplicity x m) :
    ∃ A > 0, ∃ b > 0, a < A ∧ -a < 1-b ∧
      0 < ((n : ℝ)-TLCollapse.multiplicity x m)*(b/A)-n := by
  classical
  let N : ℝ := n
  let k : ℝ := TLCollapse.multiplicity x m
  have hN : 0 < N := by dsimp [N]; exact_mod_cast hn
  have hk : 0 ≤ k := by positivity
  have hkN : k ≤ N := by
    dsimp [k,N]
    have H : TLCollapse.multiplicity x m ≤ n := by
      unfold TLCollapse.multiplicity
      simpa only [Finset.card_univ,Fintype.card_fin] using
        Finset.card_le_card (Finset.filter_subset (fun j : Fin n ↦ x j = m) Finset.univ)
    exact_mod_cast H
  let M := (N-k)*(1+a)-N*a
  have hM : 0 < M := by
    have H := (lt_div_iff₀ ha).mp (sub_pos.mp he)
    change k*a < N-k at H
    dsimp [M]
    linarith
  let δ := min (a/2) (M/(4*N))
  have hδ : 0 < δ := lt_min (half_pos ha) (by positivity)
  have hδa : δ ≤ a/2 := min_le_left _ _
  have hδM : δ*(4*N) ≤ M :=
    (le_div_iff₀ (by positivity : 0 < 4*N)).mp (min_le_right _ _)
  have hA : 0 < a+δ := add_pos ha hδ
  have hb : 0 < 1+a-δ := by linarith
  refine ⟨a+δ,hA,1+a-δ,hb,by linarith,by linarith,?_⟩
  change 0 < (N-k)*((1+a-δ)/(a+δ))-N
  apply sub_pos.mpr
  rw [← mul_div_assoc]
  apply (lt_div_iff₀ hA).mpr
  dsimp [M] at hδM
  nlinarith [mul_nonneg hδ.le hk, mul_pos hδ hN]

private theorem uniform_positive_support {n : ℕ} {x : Fin n → ℝ} {m s l : ℝ}
    (hl : 0 < l) (hs : 0 < s) {p : Fin n → ℝ} (hp : (m,p) ∈ graph x l s)
    (i : Fin n) : l*|x i-m| ≤ s := by
  obtain ⟨hP,hq⟩ := graph_fields hp i
  have h₀ := rpow_le_one hP.1 hP.2 hl.le
  have h₁ := rpow_le_one (sub_nonneg.mpr hP.2) (by linarith [hP.1]) hl.le
  have h₂ : |p i ^ l-(1-p i)^l| ≤ 1 := abs_le.mpr ⟨by
    linarith [rpow_nonneg hP.1 l],by linarith [rpow_nonneg (sub_nonneg.mpr hP.2) l]⟩
  rw [Q,if_neg hl.ne',quantile] at hq
  have he : x i-m = (s/l)*(p i ^ l-(1-p i)^l) := by rw [← hq]; ring
  rw [he,abs_mul,abs_of_pos (div_pos hs hl),← mul_assoc,show l*(s/l)=s by field_simp]
  simpa using mul_le_mul_of_nonneg_left h₂ hs.le

/-- The complete joint zero-scale envelope at each finite fitted shape.
At a critical negative exponent, shape may approach from below, so the
joint envelope is infinite even though the slice has finite height. -/
private theorem held_mu_finite_collapse {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hn : 0 < n)
    (l₀ : ℝ) (hl₀ : l₀ ≤ 1) :
    let divergent := if l₀ < 0 then ((n : ℝ)-TLCollapse.multiplicity x m)/(-l₀)-TLCollapse.multiplicity x m ≤ 0
      else ∀ j, x j = m
    (divergent →
      ∀ B : ℝ, ∀ δ > 0, ∃ l ≤ 1, |l-l₀| < δ ∧ ∃ s ∈ Ioo (0 : ℝ) δ,
        ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧ B < graphLikelihood l s (m,p)) ∧
    (¬ divergent →
      ∀ c > 0, ∃ δ > 0, ∀ l ≤ 1, |l-l₀| < δ → ∀ s ∈ Ioo (0 : ℝ) δ,
        ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) := by
  classical
  by_cases hl : l₀ < 0
  · simp only [if_pos hl]
    let a := -l₀
    have ha : 0 < a := neg_pos.mpr hl
    have hra : -a = l₀ := neg_neg _
    constructor
    · intro he B δ hδ
      have hi : ∃ i, x i = m := by
        by_contra! hx
        have hk : TLCollapse.multiplicity x m = 0 := by simp [TLCollapse.multiplicity,hx]
        rw [hk,Nat.cast_zero,sub_zero,sub_zero] at he
        exact (div_pos (by exact_mod_cast hn) ha).not_ge he
      obtain ⟨i,hi⟩ := hi
      obtain ⟨b,hb,s,hs,p,hp,hB⟩ := (held_mu_divergent_faces x m i hi).1 a ha he B δ hδ
      refine ⟨-b,by linarith [hb.1],?_,s,hs,p,hp,hB⟩
      rw [← hra,show -b - -a = -(b-a) by ring,abs_neg,abs_of_pos (sub_pos.mpr hb.1)]
      linarith [hb.2]
    · intro he c hc
      obtain ⟨A,hA,b,hb,hlo,hhi,hpos⟩ := finite_negative_power x m a hn ha (lt_of_not_ge he)
      obtain ⟨δ,hδ,H⟩ := escape_uniform_power x m A b hA hb hpos c hc
      let d := min δ (min (A-a) ((1-b)-(-a)))
      have hd : 0 < d := lt_min hδ (lt_min (sub_pos.mpr hlo) (sub_pos.mpr hhi))
      refine ⟨d,hd,fun l _ hl s hs p hp ↦ ?_⟩
      obtain ⟨hleft,hright⟩ := abs_lt.mp hl
      have h₁ : d ≤ A-a := (min_le_right _ _).trans (min_le_left _ _)
      have h₂ : d ≤ (1-b)-(-a) := (min_le_right _ _).trans (min_le_right _ _)
      have h₃ : d ≤ δ := min_le_left _ _
      exact H l ⟨by linarith,by linarith⟩ s ⟨hs.1,hs.2.trans_le h₃⟩ m (by simpa using hδ) p hp
  · simp only [if_neg hl]
    constructor
    · intro hx B δ hδ
      have H := (TLHeldLocation.held_shape_location_failure x m l₀ hn).2
      rw [if_neg hl] at H
      obtain ⟨s,hs,p,hp,hB⟩ := H.2 hx B δ hδ
      exact ⟨l₀,hl₀,by simpa using hδ,s,hs,p,hp,hB⟩
    · intro hx c hc
      obtain ⟨i,hi⟩ := not_forall.mp hx
      by_cases hzero : l₀ = 0
      · subst l₀
        let N : ℝ := n
        let k : ℝ := TLCollapse.multiplicity x m
        have hN : 0 < N := by dsimp [N]; exact_mod_cast hn
        have hk : k < N := by
          have H := count_partition x m
          have hP : 0 < (Finset.univ.filter fun j ↦ x j ≠ m).card :=
            Finset.card_pos.mpr ⟨i,Finset.mem_filter.mpr ⟨Finset.mem_univ i,hi⟩⟩
          dsimp [k,N]
          exact_mod_cast (show TLCollapse.multiplicity x m < n by omega)
        let A := (N-k)/(4*N)
        have hA : 0 < A := div_pos (sub_pos.mpr hk) (by positivity)
        have he : 0 < (N-k)*((1/2)/A)-N := by
          apply sub_pos.mpr
          rw [← mul_div_assoc]
          apply (lt_div_iff₀ hA).mpr
          have H : N*A=(N-k)/4 := by dsimp [A]; field_simp
          rw [H]
          linarith
        obtain ⟨δ,hδ,H⟩ := escape_uniform_power x m A (1/2) hA (by norm_num) he c hc
        let d := min δ (min A (1/2))
        refine ⟨d,lt_min hδ (lt_min hA (by norm_num)),fun l _ hl s hs p hp ↦ ?_⟩
        rw [sub_zero] at hl
        obtain ⟨hleft,hright⟩ := abs_lt.mp hl
        have h₁ : d ≤ A := (min_le_right _ _).trans (min_le_left _ _)
        have h₂ : d ≤ 1/2 := (min_le_right _ _).trans (min_le_right _ _)
        have h₃ : d ≤ δ := min_le_left _ _
        exact H l ⟨by linarith,by linarith⟩ s ⟨hs.1,hs.2.trans_le h₃⟩ m (by simpa using hδ) p hp
      · have hpos : 0 < l₀ := lt_of_le_of_ne (le_of_not_gt hl) (Ne.symm hzero)
        have hdist : 0 < |x i-m| := abs_pos.mpr (sub_ne_zero.mpr hi)
        let d := min (l₀/2) (l₀/2*|x i-m|)
        refine ⟨d,lt_min (half_pos hpos) (mul_pos (half_pos hpos) hdist),
          fun l _ hl s hs p hp ↦ ?_⟩
        have hleft := (abs_lt.mp hl).1
        have h₁ : d ≤ l₀/2 := min_le_left _ _
        have h₂ : d ≤ l₀/2*|x i-m| := min_le_right _ _
        have hl' : l₀/2 < l := by linarith
        exact ((hs.2.trans_le h₂).not_ge ((mul_le_mul_of_nonneg_right hl'.le hdist.le).trans
          (uniform_positive_support ((half_pos hpos).trans hl') hs.1 hp i))).elim

private theorem far_negative_modal {a p : ℝ} (ha : 0 < a) (hp : p ∈ Ioo (0 : ℝ) 1) :
    weight (-a) p ≤ (1/2 : ℝ)^(1+a) := by
  have H {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) (h : p ≤ 1/2) :
      weight (-a) p ≤ (1/2 : ℝ)^(1+a) := by
    have hw := (weight_tail_bound (show -a ≤ 1 by linarith) hp).2
    have hh := mul_le_mul_of_nonneg_left hw (rpow_nonneg hp.1.le (1+a))
    rw [← mul_assoc,← rpow_add hp.1,show 1+a+(-a-1)=0 by ring,rpow_zero,one_mul,mul_one] at hh
    exact hh.trans (rpow_le_rpow hp.1.le h (by positivity))
  by_cases h : p ≤ 1/2
  · exact H hp h
  · simpa only [weight_reflect] using H ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩ (by linarith)

private theorem large_scale_envelope {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    ∀ c > 0, ∃ S > 0, ∀ s > S, ∀ l ≤ 1, ∀ m (p : Fin n → ℝ),
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c := by
  intro c hc
  have ht : Tendsto (fun s : ℝ ↦ (1/2*s⁻¹)^n) atTop (𝓝 0) := by
    simpa only [mul_zero,zero_pow hn.ne'] using
      ((tendsto_inv_atTop_zero (𝕜 := ℝ)).const_mul (1/2)).pow n
  obtain ⟨S,hS⟩ := eventually_atTop.mp (ht.eventually (Iio_mem_nhds hc))
  refine ⟨max S 1,lt_of_lt_of_le zero_lt_one (le_max_right _ _),fun s hs l hl m p hp ↦ ?_⟩
  have hs' : 0 < s := zero_lt_one.trans_le ((le_max_right S 1).trans hs.le)
  have H : graphLikelihood l s (m,p) ≤ (1/2*s⁻¹)^n := by
    unfold graphLikelihood
    rw [show (1/2*s⁻¹)^n = ∏ _ : Fin n, 1/2*s⁻¹ by simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin]]
    apply Finset.prod_le_prod₀
    · intro j _
      exact div_nonneg (fitted_weight_bounds hl (graph_fields hp j).1).1 hs'.le
    · intro j _
      simpa only [div_eq_mul_inv] using div_le_div_of_nonneg_right
        (fitted_weight_bounds hl (graph_fields hp j).1).2 hs'.le
  exact H.trans_lt (hS s ((le_max_left S 1).trans hs.le))

private theorem negative_infinite_away_from_zero {n : ℕ} (x : Fin n → ℝ) (m : ℝ)
    (hn : 0 < n) :
    ∀ d > 0, ∀ c > 0, ∃ A > 0, ∀ a > A, ∀ s ≥ d, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c := by
  intro d hd c hc
  have ht : Tendsto (fun a : ℝ ↦ (((1/2 : ℝ)^(1+a))/d)^n) atTop (𝓝 0) := by
    simpa only [zero_div,zero_pow hn.ne',Function.comp_apply,id_eq] using
      (((tendsto_rpow_atTop_of_base_lt_one (1/2 : ℝ) (by norm_num) (by norm_num)).comp
        (tendsto_atTop_add_const_left atTop (1 : ℝ) tendsto_id)).div_const d).pow n
  obtain ⟨A,hA⟩ := eventually_atTop.mp (ht.eventually (Iio_mem_nhds hc))
  refine ⟨max A 1,lt_of_lt_of_le zero_lt_one (le_max_right _ _),fun a ha s hs p hp ↦ ?_⟩
  have ha' := zero_lt_one.trans_le ((le_max_right A 1).trans ha.le)
  have hs' := hd.trans_le hs
  rw [graph,if_pos (neg_nonpos.mpr ha'.le)] at hp
  have H : graphLikelihood (-a) s (m,p) ≤ (((1/2 : ℝ)^(1+a))/d)^n := by
    unfold graphLikelihood
    rw [show (((1/2 : ℝ)^(1+a))/d)^n = ∏ _ : Fin n, ((1/2 : ℝ)^(1+a))/d by simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin]]
    apply Finset.prod_le_prod₀
    · intro j _
      exact div_nonneg (weight_tail_bound (by linarith) (hp j).1).1 hs'.le
    · intro j _
      exact (div_le_div_of_nonneg_right (far_negative_modal ha' (hp j).1) hs'.le).trans
        (div_le_div_of_nonneg_left (by positivity) hd hs)
  exact H.trans_lt (hA a ((le_max_left A 1).trans ha.le))

/-- The held-location escape classification. Large scale and unbounded
negative shape away from vanishing scale have zero envelope. At zero
scale every finite shape and the negative-infinite corner are classified. -/
theorem held_mu_failure {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hn : 0 < n) :
    (∀ c > 0, ∃ S > 0, ∀ s > S, ∀ l ≤ 1, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ d > 0, ∀ c > 0, ∃ A > 0, ∀ a > A, ∀ s ≥ d, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c) ∧
    (∀ l₀ ≤ 1,
      let divergent := if l₀ < 0 then ((n : ℝ)-TLCollapse.multiplicity x m)/(-l₀)-TLCollapse.multiplicity x m ≤ 0
        else ∀ j, x j = m
      (divergent →
        ∀ B : ℝ, ∀ δ > 0, ∃ l ≤ 1, |l-l₀| < δ ∧ ∃ s ∈ Ioo (0 : ℝ) δ,
          ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧ B < graphLikelihood l s (m,p)) ∧
      (¬ divergent →
        ∀ c > 0, ∃ δ > 0, ∀ l ≤ 1, |l-l₀| < δ → ∀ s ∈ Ioo (0 : ℝ) δ,
          ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c)) ∧
    (if ∃ i, x i = m then
      ∀ A B : ℝ, ∀ δ > 0, ∃ a > A, 0 < a ∧ ∃ s ∈ Ioo (0 : ℝ) δ,
        ∃ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s ∧ B < graphLikelihood (-a) s (m,p)
    else
      ∀ c > 0, ∃ A : ℝ, ∀ a > A, ∀ s > 0, ∀ p : Fin n → ℝ,
        (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c) := by
  classical
  refine ⟨?_,negative_infinite_away_from_zero x m hn,held_mu_finite_collapse x m hn,?_⟩
  · intro c hc
    obtain ⟨S,hS,H⟩ := large_scale_envelope x hn c hc
    exact ⟨S,hS,fun s hs l hl p hp ↦ H s hs l hl m p hp⟩
  · split
    · rename_i hx
      obtain ⟨i,hi⟩ := hx
      exact (held_mu_divergent_faces x m i hi).2
    · rename_i hx
      exact held_mu_negative_infinite_vanishes x m hn (fun i hi ↦ hx ⟨i,hi⟩)

private theorem fitted_radial_square {l p : ℝ} (hl : l ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) :
    |Q l p|^2 * weight l p ≤ 256 := by
  let z := |Q l p|
  have hz : 0 ≤ z := abs_nonneg _
  have hw := fitted_weight_bounds hl.2 hp
  by_cases hsmall : z ≤ 16
  · calc
      z^2*weight l p ≤ z^2*1 := mul_le_mul_of_nonneg_left
        (hw.2.trans (by norm_num)) (sq_nonneg _)
      _ ≤ 256 := by nlinarith [sq_le_sq₀ hz (by norm_num : (0:ℝ) ≤ 16) |>.mpr hsmall]
  · have hlarge : 16 < z := lt_of_not_ge hsmall
    have hz' : 0 < z := (by norm_num : (0:ℝ) < 16).trans hlarge
    have hge : l ≤ 1/2 := by
      by_contra! h
      have hpos : 0 < l := (by norm_num : (0:ℝ) < 1/2).trans h
      have h₁ := rpow_le_one hp.1 hp.2 hpos.le
      have h₂ := rpow_le_one (sub_nonneg.mpr hp.2) (by linarith [hp.1]) hpos.le
      have hN : |p^l-(1-p)^l| ≤ 1 := abs_le.mpr ⟨by
        linarith [rpow_nonneg hp.1 l],by linarith [rpow_nonneg (sub_nonneg.mpr hp.2) l]⟩
      have he : z ≤ 2 := by
        dsimp [z]
        rw [Q,if_neg hpos.ne',quantile,abs_div,abs_of_pos hpos]
        exact (div_le_iff₀ hpos).mpr (by linarith)
      linarith
    by_cases hpi : p ∈ Ioo 0 1
    · have hq : Q l p ≠ 0 := abs_pos.mp hz'
      have hratio : (16 : ℝ)/z ≤ 1 := (div_le_one hz').mpr hlarge.le
      have hpow : weight l p ≤ (16/z)^2 := by
        by_cases hb : -(1/8 : ℝ) ≤ l
        · have H := local_power_bound (A := 1/8) (b := 1/2) (by norm_num) (by norm_num)
            hb (by linarith) hpi hq
          have H' : weight l p ≤ (16/z)^4 := by
            norm_num [rpow_natCast] at H
            exact H
          exact H'.trans (pow_le_pow_of_le_one (by positivity) hratio (by norm_num))
        · let a := -l
          have ha : 0 < a := by dsimp [a]; linarith
          have HA : (1/8:ℝ) ≤ a := by dsimp [a]; linarith
          have H₁ : (2/a)/z ≤ 16/z := by
            apply div_le_div_of_nonneg_right _ hz
            exact (div_le_iff₀ ha).mpr (by linarith)
          have H₂ : (2 : ℝ) ≤ (1+a)/a := (le_div_iff₀ ha).mpr (by dsimp [a]; linarith [hl.1])
          have H := local_power_bound (A := a) (b := 1+a) ha (by positivity)
            (by dsimp [a]; linarith) (by dsimp [a]; linarith) hpi hq
          have H' := H.trans (rpow_le_rpow_of_exponent_ge
            (by positivity : 0 < (2/a)/z) (H₁.trans hratio) H₂)
          exact H'.trans (by rw [rpow_two]; exact pow_le_pow_left₀ (by positivity) H₁ _)
      calc
        z^2*weight l p ≤ z^2*(16/z)^2 := mul_le_mul_of_nonneg_left hpow (sq_nonneg _)
        _ = 256 := by field_simp [hz'.ne'] <;> ring
    · have hpe : p = 0 ∨ p = 1 := by
        by_contra! h
        exact hpi ⟨hp.1.lt_of_ne h.1.symm,hp.2.lt_of_ne h.2⟩
      have hlt : l < 1 := by linarith
      have hh : weight l p = 0 := by
        rcases hpe with h | h <;> simp [weight,h,hlt,zero_rpow (sub_ne_zero.mpr hlt.ne')]
      rw [hh,mul_zero]
      norm_num

private theorem fitted_density_at {n : ℕ} {x : Fin n → ℝ} {l m s : ℝ} {p : Fin n → ℝ}
    (hl : l ∈ Icc (-1 : ℝ) 1) (hs : 0 < s) (hp : (m,p) ∈ graph x l s) (j : Fin n) :
    0 ≤ weight l (p j)/s ∧ weight l (p j)/s ≤ 1/s ∧
      (x j ≠ m → weight l (p j)/s ≤ 256*s/|x j-m|^2) := by
  obtain ⟨hP,hQ⟩ := graph_fields hp j
  obtain ⟨hw,hM⟩ := fitted_weight_bounds hl.2 hP
  refine ⟨div_nonneg hw hs.le,div_le_div_of_nonneg_right (hM.trans (by norm_num)) hs.le,?_⟩
  intro hj
  have he : Q l (p j)=(x j-m)/s := (eq_div_iff hs.ne').mpr (by rw [mul_comm]; linarith)
  have h := fitted_radial_square hl hP
  rw [he,abs_div,abs_of_pos hs,div_pow] at h
  have hd := abs_pos.mpr (sub_ne_zero.mpr hj)
  apply (le_div_iff₀ (sq_pos_of_pos hd)).mpr
  have H := mul_le_mul_of_nonneg_right h hs.le
  convert H using 1 <;> field_simp [hs.ne'] <;> ring

/-- A strict sub-half atom has zero joint collapse envelope on the
fitted branch, even when location and shape vary together. An unobserved
location is allowed and has multiplicity zero. -/
theorem fitted_subhalf_collapse_zero {n : ℕ} (x : Fin n → ℝ) (t : ℝ)
    (he : 2*TLCollapse.multiplicity x t < n) :
    ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
      ∀ l ∈ Icc (-1 : ℝ) 1, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c := by
  classical
  let S := Finset.univ.filter (fun j : Fin n ↦ x j = t)
  let T := Finset.univ.filter (fun j : Fin n ↦ x j ≠ t)
  have hn : T.card > S.card := by
    have h := count_partition x t
    have hS : S.card = TLCollapse.multiplicity x t := rfl
    change TLCollapse.multiplicity x t+T.card=n at h
    omega
  have hT : T.Nonempty := Finset.card_pos.mp (by omega)
  obtain ⟨i,hi,hmin⟩ := T.exists_min_image (fun j ↦ |x j-t|/2) hT
  let d := |x i-t|/2
  have hd : 0 < d := half_pos (abs_pos.mpr (sub_ne_zero.mpr (Finset.mem_filter.mp hi).2))
  let C := 256/d^2
  let e := T.card - S.card
  have he' : e ≠ 0 := by dsimp [e]; omega
  have ht : Tendsto (fun s : ℝ ↦ C^T.card*s^e) (𝓝[>] 0) (𝓝 0) := by
    have H : Continuous (fun s : ℝ ↦ C^T.card*s^e) := by fun_prop
    simpa only [zero_pow he',mul_zero] using H.continuousAt (x := (0:ℝ)) |>.tendsto.mono_left
      (nhdsWithin_le_nhds : 𝓝[>] (0:ℝ) ≤ 𝓝 0)
  intro c hc
  obtain ⟨ε,hε,hε'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (ht (Iio_mem_nhds hc))
  refine ⟨min d ε,lt_min hd hε,fun s hs m hm l hl p hp ↦ ?_⟩
  have hspos := hs.1
  have hb (j : Fin n) := fitted_density_at hl hs.1 hp j
  have hr (j : Fin n) (hj : j ∈ T) : weight l (p j)/s ≤ C*s := by
    have htri : |x j-t| ≤ |x j-m|+|m-t| := by
      convert abs_add_le (x j-m) (m-t) using 2
      ring
    have hm' := hm.trans_le (min_le_left d ε)
    have hD : d ≤ |x j-m| := by
      have H : d ≤ |x j-t|/2 := hmin j hj
      linarith
    have hD' := hd.trans_le hD
    refine ((hb j).2.2 (by intro h; simp [h] at hD')).trans ?_
    calc
      _ ≤ (256*s)/d^2 := div_le_div_of_nonneg_left (by positivity)
        (sq_pos_of_pos hd) ((sq_le_sq₀ hd.le hD'.le).mpr hD)
      _ = _ := by dsimp [C]; ring
  have hc' : (∏ j ∈ S, weight l (p j)/s) ≤ (1/s)^S.card := by
    rw [← Finset.prod_const]
    exact Finset.prod_le_prod₀ (fun j _ ↦ (hb j).1) (fun j _ ↦ (hb j).2.1)
  have hrem : (∏ j ∈ T, weight l (p j)/s) ≤ (C*s)^T.card := by
    rw [← Finset.prod_const]
    exact Finset.prod_le_prod₀ (fun j _ ↦ (hb j).1) hr
  calc
    graphLikelihood l s (m,p) =
        (∏ j ∈ S, weight l (p j)/s)*(∏ j ∈ T, weight l (p j)/s) :=
      (Finset.prod_filter_mul_prod_filter_not _ _ _).symm
    _ ≤ (1/s)^S.card*(C*s)^T.card := mul_le_mul hc' hrem
      (Finset.prod_nonneg fun j _ ↦ (hb j).1) (by positivity)
    _ = C^T.card * s^e := by
      have hpow : s^T.card = s^e*s^S.card := by
        rw [show T.card=e+S.card by dsimp [e]; omega,pow_add]
      rw [mul_pow,div_pow,one_pow,hpow]
      field_simp [hs.1.ne']
      <;> ring
    _ < c := hε' ⟨hs.1,hs.2.trans_le (min_le_right d ε)⟩

/-- Infinite scale and infinite location have zero envelope uniformly
on the fitted shape interval, with the other nuisance coordinate free. -/
theorem fitted_outer_escape_zero {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (∀ c > 0, ∃ S > 0, ∀ s > S, ∀ l ∈ Icc (-1 : ℝ) 1, ∀ m (p : Fin n → ℝ),
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ c > 0, ∃ M > 0, ∀ m, M < |m| → ∀ s > 0, ∀ l ∈ Icc (-1 : ℝ) 1,
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) := by
  refine ⟨?_,?_⟩
  · intro c hc
    obtain ⟨S,hS,H⟩ := large_scale_envelope x hn c hc
    exact ⟨S,hS,fun s hs l hl m p hp ↦ H s hs l hl.2 m p hp⟩
  · intro c hc
    obtain ⟨S,hS,H⟩ := large_scale_envelope x hn c hc
    let b := min (1/2) (c/2)
    have hb : 0 < b := lt_min (by norm_num) (half_pos hc)
    have hbnd : b^n < c :=
      (pow_le_of_le_one hb.le ((min_le_left _ _).trans (by norm_num)) hn.ne').trans_lt
        ((min_le_right _ _).trans_lt (half_lt_self hc))
    let R := max 1 (256*S/b)
    have hR : 0 < R := zero_lt_one.trans_le (le_max_left _ _)
    refine ⟨(∑ j, |x j|)+R,by positivity,fun m hm s hs l hl p hp ↦ ?_⟩
    by_cases hs' : S < s
    · exact H s hs' l hl.2 m p hp
    · have hS' := le_of_not_gt hs'
      have hfac (j : Fin n) := fitted_density_at hl hs hp j
      suffices hF : ∀ j, weight l (p j)/s ≤ b by
        apply lt_of_le_of_lt _ hbnd
        unfold graphLikelihood
        rw [show b^n = ∏ _ : Fin n, b by simp]
        exact Finset.prod_le_prod₀ (fun j _ ↦ (hfac j).1) (fun j _ ↦ hF j)
      intro j
      have htri : |m| ≤ |x j|+|x j-m| := by
        rw [abs_sub_comm (x j) m]
        convert abs_add_le (x j) (m-x j) using 2
        ring
      have hsum := Finset.single_le_sum (f := fun k ↦ |x k|) (fun k _ ↦ abs_nonneg _) (Finset.mem_univ j)
      have hd : R < |x j-m| := by linarith
      have hd' := hR.trans hd
      have h₁ : 1 ≤ |x j-m| := (le_max_left _ _).trans hd.le
      have h₂ : 256*S/b ≤ |x j-m| := (le_max_right _ _).trans hd.le
      apply ((hfac j).2.2 (by intro h; simp [h] at hd')).trans
      apply (div_le_iff₀ (sq_pos_of_pos hd')).mpr
      have H := (div_le_iff₀ hb).mp h₂
      nlinarith [mul_le_mul_of_nonneg_left hS' (by norm_num : (0 : ℝ) ≤ 256),
        mul_nonneg hb.le (mul_nonneg hd'.le (sub_nonneg.mpr h₁))]

/-- At a half atom, a finite limiting shape strictly above minus one
has zero envelope under simultaneous location and scale drift. -/
theorem fitted_half_away_floor_zero {n : ℕ} (x : Fin n → ℝ) (t : ℝ) (hn : 0 < n)
    (hk : (n : ℝ) = 2*TLCollapse.multiplicity x t) (l₀ : ℝ) (hl₀ : l₀ ∈ Ioc (-1 : ℝ) 1) :
    ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
      ∀ l ≤ 1, |l-l₀| < δ → ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c := by
  classical
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  intro c hc
  rcases lt_trichotomy l₀ 0 with hneg | rfl | hpos
  · let a := -l₀
    have ha : 0 < a := neg_pos.mpr hneg
    have ha' : a < 1 := by dsimp [a]; linarith [hl₀.1]
    have hkr : (0 : ℝ) < TLCollapse.multiplicity x t := by linarith
    have he : 0 < ((n : ℝ)-TLCollapse.multiplicity x t)/a-TLCollapse.multiplicity x t := by
      apply sub_pos.mpr
      apply (lt_div_iff₀ ha).mpr
      nlinarith [mul_lt_mul_of_pos_left ha' hkr]
    obtain ⟨A,hA,b,hb,hlo,hhi,he'⟩ := finite_negative_power x t a hn ha he
    obtain ⟨d,hd,H⟩ := escape_uniform_power x t A b hA hb he' c hc
    let δ := min d (min (A-a) (1-b-l₀))
    have hhi' : l₀ < 1-b := by simpa only [a,neg_neg] using hhi
    refine ⟨δ,lt_min hd (lt_min (sub_pos.mpr hlo) (sub_pos.mpr hhi')),fun s hs m hm l _ hL p hp ↦ ?_⟩
    obtain ⟨hleft,hright⟩ := abs_lt.mp hL
    have hδd : δ ≤ d := min_le_left _ _
    have hδA : δ ≤ A-a := (min_le_right _ _).trans (min_le_left _ _)
    have hδb : δ ≤ 1-b-l₀ := (min_le_right _ _).trans (min_le_right _ _)
    have heq : -a = l₀ := neg_neg _
    exact H l ⟨by linarith,by linarith⟩ s ⟨hs.1,hs.2.trans_le hδd⟩ m (hm.trans_le hδd) p hp
  · have he : 0 < ((n : ℝ)-TLCollapse.multiplicity x t)*((1/2)/(1/8))-n := by
      norm_num
      linarith
    obtain ⟨d,hd,H⟩ := escape_uniform_power x t (1/8) (1/2) (by norm_num) (by norm_num) he c hc
    let δ := min d (1/8)
    refine ⟨δ,lt_min hd (by norm_num),fun s hs m hm l _ hl p hp ↦ ?_⟩
    rw [sub_zero] at hl
    obtain ⟨hleft,hright⟩ := abs_lt.mp hl
    have hδd : δ ≤ d := min_le_left _ _
    have hδA : δ ≤ 1/8 := min_le_right _ _
    exact H l ⟨by linarith,by linarith⟩ s ⟨hs.1,hs.2.trans_le hδd⟩ m (hm.trans_le hδd) p hp
  · obtain ⟨i,hi⟩ : ∃ i, x i ≠ t := by
      by_contra! h
      have he : TLCollapse.multiplicity x t = n := by simp [TLCollapse.multiplicity,h]
      rw [he] at hk
      linarith
    let d := |x i-t|/2
    have hd : 0 < d := half_pos (abs_pos.mpr (sub_ne_zero.mpr hi))
    let δ := min d (min (l₀/2) (l₀/2*d))
    refine ⟨δ,lt_min hd (lt_min (half_pos hpos) (mul_pos (half_pos hpos) hd)),
      fun s hs m hm l _ hl p hp ↦ ?_⟩
    have htri : |x i-t| ≤ |x i-m|+|m-t| := by
      convert abs_add_le (x i-m) (m-t) using 2
      ring
    have hd' : d ≤ |x i-m| := by
      have h := hm.trans_le (min_le_left d (min (l₀/2) (l₀/2*d)))
      dsimp [d] at *
      linarith
    have hl' : l₀/2 < l := by
      have h := (abs_lt.mp hl).1
      have H : δ ≤ l₀/2 := (min_le_right _ _).trans (min_le_left _ _)
      linarith
    have ht : s < l₀/2*d := hs.2.trans_le ((min_le_right _ _).trans (min_le_right _ _))
    have H := uniform_positive_support ((half_pos hpos).trans hl') hs.1 hp i
    have hmul := (mul_le_mul_of_nonneg_right hl'.le hd.le).trans
      (mul_le_mul_of_nonneg_left hd' ((half_pos hpos).trans hl').le)
    exact (ht.not_ge (hmul.trans H)).elim

/-- A feasible positive witness at shape zero and scale one. -/
theorem fitted_logistic_witness {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    ∃ p : Fin n → ℝ, (x i,p) ∈ graph x 0 1 ∧ 0 < graphLikelihood 0 1 (x i,p) := by
  choose p hp hq using fun j ↦ nonpositive_quantile_surjective (le_refl (0:ℝ)) (x j-x i)
  refine ⟨p,?_,?_⟩
  · rw [graph,ite_eq_left le_rfl]
    intro j
    refine ⟨hp j,?_⟩
    change x i+1*Q 0 (p j)=x j
    rw [one_mul,hq j]
    ring
  · apply Finset.prod_pos
    intro j _
    have h₁ := (hp j).1
    have h₂ := sub_pos.mpr (hp j).2
    rw [div_one,weight,ite_eq_left zero_lt_one,sub_zero,rpow_one,rpow_one]
    positivity

/-- Positive upper cutoffs at every collapse location yield a finite
rectangle containing every fit at or above the cutoff height. The rectangle
also contains the logistic witness and has an attained maximum. -/
theorem fitted_box_max_of_cutoffs {n : ℕ} (x : Fin n → ℝ) (i : Fin n)
    {c : ℝ} (hc : 0 < c) (p : Fin n → ℝ) (hp : (x i,p) ∈ graph x 0 1)
    (hpos : 0 < graphLikelihood 0 1 (x i,p))
    (hlocal : ∀ t, ∃ δ > 0, ∀ s ∈ Ioo (0:ℝ) δ, ∀ m, |m-t| < δ →
      ∀ l ∈ Icc (-1:ℝ) 1, ∀ q : Fin n → ℝ, (m,q) ∈ graph x l s →
        graphLikelihood l s (m,q) < c) :
    ∃ δ > 0, ∃ S M : ℝ, ∃ l ∈ Icc (-1:ℝ) 1, ∃ s ∈ Icc δ S, ∃ m ∈ Icc (-M) M,
      ∃ q : Fin n → ℝ, (m,q) ∈ graph x l s ∧
        graphLikelihood 0 1 (x i,p) ≤ graphLikelihood l s (m,q) ∧
        (∀ a ∈ Icc (-1:ℝ) 1, ∀ t ∈ Icc δ S, ∀ u ∈ Icc (-M) M,
          ∀ v : Fin n → ℝ, (u,v) ∈ graph x a t →
            graphLikelihood a t (u,v) ≤ graphLikelihood l s (m,q)) ∧
        (∀ a ∈ Icc (-1:ℝ) 1, ∀ t > 0, ∀ u (v : Fin n → ℝ),
          (u,v) ∈ graph x a t → (u ∉ Icc (-M) M ∨ t ∉ Icc δ S) →
            graphLikelihood a t (u,v) < c) := by
  classical
  have hn : 0 < n := (Nat.zero_le i.val |>.trans_lt i.isLt)
  obtain ⟨S₀,_,hS⟩ := (fitted_outer_escape_zero x hn).1 c hc
  obtain ⟨M₀,_,hM⟩ := (fitted_outer_escape_zero x hn).2 c hc
  let S := max S₀ 1
  let M := max M₀ |x i|
  have hMs : x i ∈ Icc (-M) M := abs_le.mp (le_max_right _ _)
  have hSs : 1 ≤ S := le_max_right _ _
  choose d hd hcut using hlocal
  let U (t : ℝ) := Metric.ball t (d t)
  have hcover : Icc (-M) M ⊆ ⋃ t, U t :=
    fun m _ ↦ mem_iUnion.mpr ⟨m,Metric.mem_ball_self (hd m)⟩
  obtain ⟨F,hF⟩ := isCompact_Icc.elim_finite_subcover U (fun _ ↦ Metric.isOpen_ball) hcover
  obtain ⟨d₀,hd₀,hd₀'⟩ : ∃ ε > (0 : ℝ), ∀ t ∈ F, ε ≤ d t := by
    by_cases hne : F.Nonempty
    · obtain ⟨t,_,h⟩ := F.exists_min_image d hne
      exact ⟨d t,hd t,h⟩
    · exact ⟨1,zero_lt_one,fun t ht ↦ (hne ⟨t,ht⟩).elim⟩
  let δ := min d₀ 1
  have hδ : 0 < δ := lt_min hd₀ zero_lt_one
  obtain ⟨m,hm,l,hl,s,hs,q,hq,hc',hmx⟩ :=
    maximize_box x i (Icc (-M) M) isClosed_Icc (-1) δ S _ hδ hpos
      ⟨x i,hMs,0,by norm_num,1,⟨min_le_right _ _,hSs⟩,p,hp,le_rfl⟩
  refine ⟨δ,hδ,S,M,l,hl,s,hs,m,hm,q,hq,hc',?_,?_⟩
  · intro a ha t ht u hu v hv
    exact hmx u hu a ha t ht v hv
  · intro a ha t ht u v hv hout
    by_cases hloc : u ∈ Icc (-M) M
    · have hts := hout.resolve_left (fun h ↦ h hloc)
      by_cases htop : t ≤ S
      · have hbot : t < δ := lt_of_not_ge (fun h ↦ hts ⟨h,htop⟩)
        obtain ⟨r,hr⟩ := mem_iUnion.mp (hF hloc)
        obtain ⟨hr',hu⟩ := mem_iUnion.mp hr
        have hr'' := (min_le_left d₀ 1).trans (hd₀' r hr')
        exact hcut r t ⟨ht,hbot.trans_le hr''⟩ u (by simpa [U,Real.dist_eq] using hu) a ha v hv
      · exact hS t ((le_max_left S₀ 1).trans_lt (lt_of_not_ge htop)) a ha u v hv
    · have H : M < |u| := lt_of_not_ge (fun h ↦ hloc (abs_le.mp h))
      exact hM u ((le_max_left M₀ _).trans_lt H) t ht a ha v hv

/-- Every sample whose multiplicities are strictly below half has a
positive joint maximum on the fitted shape interval. -/
theorem fitted_subhalf_attains {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (hk : ∀ t, 2*TLCollapse.multiplicity x t < n) :
    ∃ l ∈ Icc (-1 : ℝ) 1, ∃ s > 0, ∃ m, ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
      0 < graphLikelihood l s (m,p) ∧
      ∀ a ∈ Icc (-1 : ℝ) 1, ∀ t > 0, ∀ u (q : Fin n → ℝ),
        (u,q) ∈ graph x a t → graphLikelihood a t (u,q) ≤ graphLikelihood l s (m,p) := by
  classical
  let i : Fin n := ⟨0,hn⟩
  obtain ⟨p,hp,hpos⟩ := fitted_logistic_witness x i
  obtain ⟨δ,hδ,S,M,l,hl,s,hs,m,hm,q,hq,hc,hmx,hout⟩ :=
    fitted_box_max_of_cutoffs x i hpos p hp hpos
      (fun t ↦ fitted_subhalf_collapse_zero x t (hk t) _ hpos)
  refine ⟨l,hl,s,hδ.trans_le hs.1,m,q,hq,hpos.trans_le hc,?_⟩
  intro a ha t ht u v hv
  by_cases hu : u ∈ Icc (-M) M
  · by_cases hts : t ∈ Icc δ S
    · exact hmx a ha t hts u hu v hv
    · exact (hout a ha t ht u v hv (.inr hts)).le.trans hc
  · exact (hout a ha t ht u v hv (.inl hu)).le.trans hc

end UnivariateML.TL3HeldMu
end
