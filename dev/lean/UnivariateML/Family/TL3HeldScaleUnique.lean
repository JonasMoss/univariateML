module

public import UnivariateML.Family.AE10TukeyLambda
public import UnivariateML.Family.TLHeldLocation

import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniqueness of scale at held Tukey lambda location and shape

## Deviations

This uses decreasing physical density in scale at shapes at least one.
Below shape one it uses the strictly ordered log-scale score on the
positive graph, including the logistic seam.
-/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.TL3HeldScaleUnique

open LocScaleTukeyLambda TLHeldScale TLCollapse

private theorem uniform_graph {n : ℕ} (x : Fin n → ℝ) {l s m : ℝ}
    (hl : 0 < l) (hs : 0 < s) :
    (∃ p : Fin n → ℝ, (m,p) ∈ graph x l s) ↔ ∀ j, |x j-m| ≤ s/l := by
  rw [graph, ite_eq_right hl.not_ge]
  refine ⟨?_,fun h ↦ ?_⟩
  · rintro ⟨p,hp⟩ j
    have h := (hp j).1
    have h₁ := rpow_le_one h.1 h.2 hl.le
    have h₂ := rpow_le_one (sub_nonneg.mpr h.2) (by linarith [h.1]) hl.le
    have e := (hp j).2
    change m + s * ((p j ^ l - (1-p j)^l)/l) = x j at e
    have e' : x j - m = (s/l) * (p j ^ l - (1-p j)^l) := by rw [← e]; ring
    rw [e', abs_mul, abs_of_pos (div_pos hs hl)]
    have h₃ : |p j ^ l - (1-p j)^l| ≤ 1 := abs_le.mpr ⟨by
      linarith [rpow_nonneg h.1 l], by linarith [rpow_nonneg (sub_nonneg.mpr h.2) l]⟩
    simpa using mul_le_mul_of_nonneg_left h₃ (div_pos hs hl).le
  · obtain ⟨p,hp,_⟩ := (held_positive_shape_scale_location_graph x hl hs m).mpr h
    exact ⟨p,hp⟩

private theorem q_mono {l : ℝ} (hl : 0 < l) :
    StrictMonoOn (quantile l) (Icc 0 1) := by
  intro p hp q hq h
  unfold quantile
  apply (div_lt_div_iff_of_pos_right hl).mpr
  have h₁ := strictMonoOn_rpow_Ici_of_exponent_pos hl hp.1 hq.1 h
  have h₂ := strictMonoOn_rpow_Ici_of_exponent_pos hl
    (sub_nonneg.mpr hq.2) (sub_nonneg.mpr hp.2) (sub_lt_sub_left h 1)
  linarith

private theorem q_reflect (l p : ℝ) : quantile l (1-p) = -quantile l p := by
  unfold quantile
  rw [show (1 : ℝ)-(1-p)=p by ring]
  ring

private theorem q_center (l : ℝ) : quantile l (1/2) = 0 := by
  rw [quantile,show (1 : ℝ)-1/2=1/2 by norm_num,sub_self,zero_div]

private theorem w_reflect (l p : ℝ) : weight l (1-p) = weight l p := by
  unfold weight
  rw [show (1 : ℝ)-(1-p)=p by ring]
  split_ifs <;> ring

private theorem w_formula {l p : ℝ} (hl : 1 ≤ l) :
    weight l p = 1/(p^(l-1)+(1-p)^(l-1)) := by
  rcases hl.eq_or_lt with he | he
  · subst l
    norm_num [weight]
  · simp [weight,he.not_gt,he.ne']

private theorem w_pos {l p : ℝ} (hl : 1 ≤ l) (hp : p ∈ Icc 0 1) : 0 < weight l p := by
  rw [w_formula hl]
  rcases hp.2.eq_or_lt with he | he
  · have H : 0 < (1 : ℝ)+(0 : ℝ)^(l-1) :=
      add_pos_of_pos_of_nonneg zero_lt_one (rpow_nonneg (by norm_num) _)
    simpa only [he,one_rpow,sub_self] using one_div_pos.mpr H
  · have h := sub_pos.mpr he
    exact one_div_pos.mpr (add_pos_of_nonneg_of_pos (rpow_nonneg hp.1 _) (rpow_pos_of_pos h _))

private theorem radial_formula {l p : ℝ} (hl : 1 ≤ l) (hp : p ∈ Icc 0 (1/2)) :
    -quantile l p * weight l p =
      (1-p)*(1-(p/(1-p))^l)/(l*(1+(p/(1-p))^(l-1))) := by
  let v := 1-p
  let t := p/v
  have hv : 0 < v := by dsimp [v]; linarith [hp.2]
  have ht : 0 ≤ t := div_nonneg hp.1 hv.le
  have hl' : 0 < l := zero_lt_one.trans_le hl
  have he : p = v*t := by dsimp [t]; field_simp
  have hpow (b : ℝ) : p^b = v^b*t^b := by
    conv_lhs => rw [he]
    exact mul_rpow hv.le ht
  rw [w_formula hl,quantile]
  change -((p^l-v^l)/l) * (1/(p^(l-1)+v^(l-1))) =
    v*(1-t^l)/(l*(1+t^(l-1)))
  rw [hpow l,hpow (l-1)]
  have he' : v^l = v^(l-1)*v := by
    conv_lhs => rw [show l = (l-1)+1 by ring]
    rw [rpow_add hv,rpow_one]
  rw [he']
  have hv' := rpow_pos_of_pos hv (l-1)
  have ht' : 0 < 1+t^(l-1) := add_pos_of_pos_of_nonneg zero_lt_one (rpow_nonneg ht _)
  field_simp [hl'.ne',hv'.ne',ht'.ne']
  <;> ring

private theorem radial_anti {l : ℝ} (hl : 1 ≤ l) :
    StrictAntiOn (fun p ↦ -quantile l p*weight l p) (Icc 0 (1/2)) := by
  intro p hp q hq hpq
  change -quantile l q*weight l q < -quantile l p*weight l p
  rw [radial_formula hl hq,radial_formula hl hp]
  have hp' : 0 < 1-p := by linarith [hp.2]
  have hq' : 0 < 1-q := by linarith [hq.2]
  have ht : p/(1-p) < q/(1-q) := by
    apply (div_lt_div_iff₀ hp' hq').mpr
    nlinarith
  have hpt : 0 ≤ p/(1-p) := div_nonneg hp.1 hp'.le
  have hqt : 0 ≤ q/(1-q) := div_nonneg hq.1 hq'.le
  have hqt' : q/(1-q) ≤ 1 := (div_le_one hq').mpr (by linarith [hq.2])
  have hl' : 0 < l := zero_lt_one.trans_le hl
  have H := rpow_lt_rpow hpt ht hl'
  have hbase : 0 ≤ 1-(q/(1-q))^l := sub_nonneg.mpr (rpow_le_one hqt hqt' hl'.le)
  have hden : 0 < l*(1+(p/(1-p))^(l-1)) :=
    mul_pos hl' (add_pos_of_pos_of_nonneg zero_lt_one (rpow_nonneg hpt _))
  have hcomp : l*(1+(p/(1-p))^(l-1)) ≤ l*(1+(q/(1-q))^(l-1)) :=
    mul_le_mul_of_nonneg_left (add_le_add_right (rpow_le_rpow hpt ht.le (sub_nonneg.mpr hl)) _) hl'.le
  refine (div_le_div_of_nonneg_left (mul_nonneg hq'.le hbase) hden hcomp).trans_lt ?_
  apply (div_lt_div_iff_of_pos_right hden).mpr
  exact (mul_le_mul_of_nonneg_right (by linarith : 1-q ≤ 1-p) hbase).trans_lt
    (mul_lt_mul_of_pos_left (by linarith : 1-(q/(1-q))^l < 1-(p/(1-p))^l) hp')

private theorem radius_fold {l p : ℝ} (hl : 0 < l) (hp : p ∈ Icc 0 1) :
    let u := min p (1-p)
    u ∈ Icc 0 (1/2) ∧ quantile l u = -|quantile l p| ∧ weight l u = weight l p := by
  have hQ {a : ℝ} (h : a ∈ Icc 0 (1/2)) : quantile l a ≤ 0 := by
    rw [← q_center l]
    exact (q_mono hl).monotoneOn ⟨h.1,h.2.trans (by norm_num)⟩ (by norm_num) h.2
  rcases le_total p (1-p) with h | h
  · simp only [min_eq_left h]
    have hu : p ∈ Icc 0 (1/2) := ⟨hp.1,by linarith⟩
    exact ⟨hu,by rw [abs_of_nonpos (hQ hu),neg_neg],trivial⟩
  · simp only [min_eq_right h,q_reflect,w_reflect]
    have hu : 1-p ∈ Icc 0 (1/2) := ⟨sub_nonneg.mpr hp.2,by linarith⟩
    have hq := hQ hu
    rw [q_reflect] at hq
    exact ⟨hu,by rw [abs_of_nonneg (neg_nonpos.mp hq)],trivial⟩

private theorem factor_strict {l m y s t p q : ℝ} (hl : 1 ≤ l) (hs : 0 < s) (hst : s < t)
    (hp : p ∈ Icc 0 1) (hq : q ∈ Icc 0 1)
    (he : m+s*quantile l p=y) (he' : m+t*quantile l q=y) :
    weight l q/t < weight l p/s := by
  have ht := hs.trans hst
  have hl' := zero_lt_one.trans_le hl
  have abs_eq {v a : ℝ} (ha : 0 < a) (h : m+a*quantile l v=y) :
      |quantile l v| = |y-m|/a := by
    have hv : quantile l v=(y-m)/a := (eq_div_iff ha.ne').mpr (by rw [mul_comm]; linarith)
    rw [hv,abs_div,abs_of_pos ha]
  let u := min p (1-p)
  let v := min q (1-q)
  obtain ⟨hu,hup,hwu⟩ := radius_fold hl' hp
  obtain ⟨hv,hvq,hwv⟩ := radius_fold hl' hq
  change u ∈ Icc 0 (1/2) at hu
  change v ∈ Icc 0 (1/2) at hv
  change quantile l u = _ at hup
  change quantile l v = _ at hvq
  change weight l u = _ at hwu
  change weight l v = _ at hwv
  rw [abs_eq hs he] at hup
  rw [abs_eq ht he'] at hvq
  by_cases h : y = m
  · simp only [h,sub_self,abs_zero,zero_div,neg_zero] at hup hvq
    have huv : u=v := (q_mono hl').injOn
      ⟨hu.1,hu.2.trans (by norm_num)⟩ ⟨hv.1,hv.2.trans (by norm_num)⟩ (hup.trans hvq.symm)
    rw [← hwv,← hwu,huv]
    exact div_lt_div_of_pos_left (w_pos hl ⟨hv.1,hv.2.trans (by norm_num)⟩) hs hst
  · have hy : 0 < |y-m| := abs_pos.mpr (sub_ne_zero.mpr h)
    have hlt : quantile l u < quantile l v := by
      rw [hup,hvq]
      exact neg_lt_neg (div_lt_div_of_pos_left hy hs hst)
    have huv : u < v := by
      by_contra! h
      exact hlt.not_ge ((q_mono hl').monotoneOn
        ⟨hv.1,hv.2.trans (by norm_num)⟩ ⟨hu.1,hu.2.trans (by norm_num)⟩ h)
    have H := radial_anti hl hu hv huv
    change -quantile l v*weight l v < -quantile l u*weight l u at H
    rw [hvq,hup,neg_neg,neg_neg,hwv,hwu] at H
    apply (mul_lt_mul_iff_right₀ hy).mp
    calc
      |y-m| *(weight l q/t) = (|y-m|/t)*weight l q := by ring
      _ < (|y-m|/s)*weight l p := H
      _ = |y-m| *(weight l p/s) := by ring

/-- At every held shape at least one, the full maximizing scale set is
the tight closed-support scale if the radius is positive, and empty otherwise. -/
private theorem positive_contact_maximizing_scales {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (i : Fin n)
    (hi : ∀ j, |x j-m| ≤ |x i-m|) {l : ℝ} (hl : 1 ≤ l) (s : ℝ) :
    (0 < s ∧ ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧ 0 < graphLikelihood l s (m,p) ∧
      ∀ t > 0, ∀ q : Fin n → ℝ, (m,q) ∈ graph x l t →
        graphLikelihood l t (m,q) ≤ graphLikelihood l s (m,p)) ↔
    (0 < |x i-m| ∧ s = l*|x i-m|) := by
  have hl' : 0 < l := zero_lt_one.trans_le hl
  have hdec {s t : ℝ} (hs : 0 < s) (hst : s < t) {p q : Fin n → ℝ}
      (hp : (m,p) ∈ graph x l s) (hq : (m,q) ∈ graph x l t) :
      graphLikelihood l t (m,q) < graphLikelihood l s (m,p) := by
    rw [graph,if_neg hl'.not_ge] at hp hq
    unfold graphLikelihood
    apply Finset.prod_lt_prod_of_nonempty₀ _ _ (show (Finset.univ : Finset (Fin n)).Nonempty from
      ⟨i,Finset.mem_univ i⟩)
    · intro j _
      exact div_pos (w_pos hl (hq j).1) (hs.trans hst)
    · intro j _
      exact factor_strict hl hs hst (hp j).1 (hq j).1 (hp j).2 (hq j).2
  have hfeas {t : ℝ} (ht : 0 < t) :
      (∃ q : Fin n → ℝ, (m,q) ∈ graph x l t) ↔ l*|x i-m| ≤ t := by
    rw [uniform_graph x hl' ht]
    constructor
    · intro h
      simpa [mul_comm] using (le_div_iff₀ hl').mp (h i)
    · intro h j
      exact (hi j).trans ((le_div_iff₀ hl').mpr (by simpa [mul_comm] using h))
  constructor
  · rintro ⟨hs,p,hp,_,hm⟩
    have hb := (hfeas hs).mp ⟨p,hp⟩
    have he : s = l*|x i-m| := by
      by_contra h
      let t := (s+l*|x i-m|)/2
      have ht : 0 < t := by dsimp [t]; nlinarith [mul_nonneg hl'.le (abs_nonneg (x i-m))]
      have hts : t < s := by dsimp [t]; linarith [lt_of_le_of_ne hb (Ne.symm h)]
      obtain ⟨q,hq⟩ := (hfeas ht).mpr (by dsimp [t]; linarith)
      exact (hdec ht hts hq hp).not_ge (hm t ht q hq)
    exact ⟨(mul_pos_iff_of_pos_left hl').mp (he ▸ hs),he⟩
  · rintro ⟨hr,rfl⟩
    have hs := mul_pos hl' hr
    obtain ⟨p,hp⟩ := (hfeas hs).mpr le_rfl
    refine ⟨hs,p,hp,?_,?_⟩
    · have h := hp
      rw [graph,if_neg hl'.not_ge] at h
      exact Finset.prod_pos fun j _ ↦ div_pos (w_pos hl (h j).1) hs
    · intro t ht q hq
      rcases ((hfeas ht).mp ⟨q,hq⟩).eq_or_lt with he | he
      · subst t
        rw [graph,if_neg hl'.not_ge] at hp hq
        obtain ⟨v,_,hv⟩ := (held_positive_shape_scale_location_graph x hl' hs m).mpr
          (fun j ↦ (hi j).trans (le_of_eq (by field_simp)))
        rw [hv q hq,hv p hp]
      · exact (hdec hs he hp hq).le

private noncomputable def tailIntegral (l t : ℝ) : ℝ :=
  if l = 0 then -log t else (t^(-l)-1)/l

private theorem tailIntegral_anti (l : ℝ) :
    StrictAntiOn (tailIntegral l) (Ioc 0 1) := by
  intro u hu v hv h
  rcases lt_trichotomy l 0 with hl | rfl | hl
  · simp only [tailIntegral,ite_eq_right hl.ne]
    rw [← neg_div_neg_eq (v^(-l)-1) l,← neg_div_neg_eq (u^(-l)-1) l]
    exact (div_lt_div_iff_of_pos_right (neg_pos.mpr hl)).mpr
      (neg_lt_neg (sub_lt_sub_right (rpow_lt_rpow hu.1.le h (neg_pos.mpr hl)) 1))
  · simp only [tailIntegral,ite_eq_left (rfl : (0:ℝ)=0)]
    exact neg_lt_neg (log_lt_log hu.1 h)
  · simp only [tailIntegral,ite_eq_right hl.ne']
    exact (div_lt_div_iff_of_pos_right hl).mpr
      (sub_lt_sub_right (rpow_lt_rpow_of_neg hu.1 h (neg_neg_of_pos hl)) 1)

private theorem tailIntegral_one (l : ℝ) : tailIntegral l 1 = 0 := by
  unfold tailIntegral
  split <;> simp

private noncomputable def elasticity (l p : ℝ) : ℝ :=
  Q l p * ((l-1)*(p^(l-2)-(1-p)^(l-2))) / (p^(l-1)+(1-p)^(l-1))^2

private theorem elasticity_formula {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    let t := p/(1-p)
    elasticity l p = (1-l)*tailIntegral l t*(1-t^(2-l)) / (1+t^(1-l))^2 := by
  let v := 1-p
  let t := p/v
  have hv : 0 < v := sub_pos.mpr hp.2
  have ht : 0 < t := div_pos hp.1 hv
  have hfactor (b : ℝ) : v^b = p^b*t^(-b) := by
    rw [rpow_neg ht.le]
    dsimp [t]
    rw [div_rpow hp.1.le hv.le]
    field_simp [(rpow_pos_of_pos hp.1 b).ne',(rpow_pos_of_pos hv b).ne']
  have hQ : Q l p = -p^l*tailIntegral l t := by
    rcases eq_or_ne l 0 with rfl | hl
    · simp only [Q,ite_eq_left (rfl : (0:ℝ)=0),rpow_zero,tailIntegral,neg_mul,one_mul]
      rw [show t=p/(1-p) from rfl,log_div hp.1.ne' hv.ne']
      dsimp [v]
      ring
    · rw [Q,if_neg hl,tailIntegral,if_neg hl,quantile]
      change (p^l-v^l)/l = _
      rw [hfactor l]
      ring
  have hD : p^(l-1)+v^(l-1) = p^(l-1)*(1+t^(1-l)) := by
    rw [hfactor (l-1),show -(l-1)=1-l by ring]
    ring
  have hD' : p^(l-2)-v^(l-2) = p^(l-2)*(1-t^(2-l)) := by
    rw [hfactor (l-2),show -(l-2)=2-l by ring]
    ring
  have hprod : p^l*p^(l-2) = (p^(l-1))^2 := by
    rw [← rpow_add hp.1,sq,← rpow_add hp.1,show l+(l-2)=l-1+(l-1) by ring]
  unfold elasticity
  change Q l p*((l-1)*(p^(l-2)-v^(l-2)))/(p^(l-1)+v^(l-1))^2 = _
  rw [hQ,hD,hD',mul_pow,show
    (-p^l*tailIntegral l t)*((l-1)*(p^(l-2)*(1-t^(2-l)))) =
      (p^l*p^(l-2))*((1-l)*tailIntegral l t*(1-t^(2-l))) by ring,hprod]
  have H : (p^(l-1))^2 ≠ 0 := (pow_pos (rpow_pos_of_pos hp.1 _) _).ne'
  exact mul_div_mul_left _ _ H

private theorem elasticity_anti {l : ℝ} (hl : l < 1) :
    StrictAntiOn (elasticity l) (Ioc 0 (1/2)) := by
  intro p hp q hq hpq
  have hpv : 0 < 1-p := by linarith [hp.2]
  have hqv : 0 < 1-q := by linarith [hq.2]
  let u := p/(1-p)
  let v := q/(1-q)
  have hu : 0 < u := div_pos hp.1 hpv
  have hv : 0 < v := div_pos hq.1 hqv
  have huv : u < v := by
    apply (div_lt_div_iff₀ hpv hqv).mpr
    nlinarith
  have hv' : v ≤ 1 := (div_le_one hqv).mpr (by linarith [hq.2])
  have hu' := huv.trans_le hv'
  have hF := tailIntegral_anti l ⟨hu,hu'.le⟩ ⟨hv,hv'⟩ huv
  have hFv : 0 ≤ tailIntegral l v := by
    have H := (tailIntegral_anti l).antitoneOn ⟨hv,hv'⟩
      (by norm_num : (1 : ℝ) ∈ Ioc 0 1) hv'
    rwa [tailIntegral_one] at H
  have hNu : 0 < 1-u^(2-l) :=
    sub_pos.mpr (by simpa using rpow_lt_rpow hu.le hu' (show 0 < 2-l by linarith))
  have hNv : 0 ≤ 1-v^(2-l) := sub_nonneg.mpr (rpow_le_one hv.le hv' (by linarith))
  have hN : 1-v^(2-l) ≤ 1-u^(2-l) :=
    sub_le_sub_left (rpow_le_rpow hu.le huv.le (by linarith)) _
  have hD : (1+u^(1-l))^2 ≤ (1+v^(1-l))^2 := by
    apply pow_le_pow_left₀ (by positivity)
    exact add_le_add_right (rpow_le_rpow hu.le huv.le (sub_nonneg.mpr hl.le)) _
  have hd : 0 < (1+u^(1-l))^2 := by positivity
  rw [elasticity_formula ⟨hq.1,hq.2.trans_lt (by norm_num)⟩,
    elasticity_formula ⟨hp.1,hp.2.trans_lt (by norm_num)⟩]
  change (1-l)*tailIntegral l v*(1-v^(2-l))/(1+v^(1-l))^2 <
    (1-l)*tailIntegral l u*(1-u^(2-l))/(1+u^(1-l))^2
  refine (div_le_div_of_nonneg_left (by positivity) hd hD).trans_lt ?_
  apply (div_lt_div_iff_of_pos_right hd).mpr
  exact (mul_le_mul_of_nonneg_left hN (mul_nonneg (sub_pos.mpr hl).le hFv)).trans_lt
    (mul_lt_mul_of_pos_right (mul_lt_mul_of_pos_left hF (sub_pos.mpr hl)) hNu)

private theorem qext_reflect (l p : ℝ) : Q l (1-p) = -Q l p := by
  unfold Q
  rw [show (1 : ℝ)-(1-p)=p by ring]
  split
  · ring
  · exact q_reflect l p

private theorem qext_center (l : ℝ) : Q l (1/2) = 0 := by
  unfold Q
  split
  · rw [show (1 : ℝ)-1/2=1/2 by norm_num,sub_self]
  · exact q_center l

private theorem qext_mono (l : ℝ) : StrictMonoOn (Q l) (Ioo 0 1) := by
  rcases lt_trichotomy l 0 with hl | rfl | hl
  · intro u hu v hv huv
    simp only [Q,ite_eq_right hl.ne,quantile]
    rw [← neg_div_neg_eq (u^l-(1-u)^l) l,← neg_div_neg_eq (v^l-(1-v)^l) l]
    apply (div_lt_div_iff_of_pos_right (neg_pos.mpr hl)).mpr
    linarith [rpow_lt_rpow_of_neg hu.1 huv hl,
      rpow_lt_rpow_of_neg (sub_pos.mpr hv.2) (sub_lt_sub_left huv 1) hl]
  · intro u hu v hv huv
    simp only [Q,ite_true]
    linarith [log_lt_log hu.1 huv,log_lt_log (sub_pos.mpr hv.2) (sub_lt_sub_left huv 1)]
  · intro u hu v hv huv
    simp only [Q,ite_eq_right hl.ne']
    exact q_mono hl (Ioo_subset_Icc_self hu) (Ioo_subset_Icc_self hv) huv

private theorem elasticity_reflect (l p : ℝ) : elasticity l (1-p) = elasticity l p := by
  unfold elasticity
  rw [qext_reflect,show (1 : ℝ)-(1-p)=p by ring,add_comm ((1-p)^(l-1))]
  ring

private theorem qext_fold {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    let u := min p (1-p)
    u ∈ Ioc 0 (1/2) ∧ Q l u = -|Q l p| ∧ elasticity l u = elasticity l p := by
  have hQ {u : ℝ} (hu : u ∈ Ioc 0 (1/2)) : Q l u ≤ 0 := by
    rw [← qext_center l]
    exact (qext_mono l).monotoneOn ⟨hu.1,hu.2.trans_lt (by norm_num)⟩ (by norm_num) hu.2
  rcases le_total p (1-p) with h | h
  · simp only [min_eq_left h]
    have hu : p ∈ Ioc 0 (1/2) := ⟨hp.1,by linarith⟩
    exact ⟨hu,by rw [abs_of_nonpos (hQ hu),neg_neg],trivial⟩
  · simp only [min_eq_right h,qext_reflect,elasticity_reflect]
    have hu : 1-p ∈ Ioc 0 (1/2) := ⟨sub_pos.mpr hp.2,by linarith⟩
    have hh := hQ hu
    rw [qext_reflect] at hh
    exact ⟨hu,by rw [abs_of_nonneg (neg_nonpos.mp hh)],trivial⟩

private theorem subuniform_weight_pos {l p : ℝ} (hl : l < 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    0 < weight l p := by
  rw [weight,if_pos hl]
  have h₁ := hp.1
  have h₂ := sub_pos.mpr hp.2
  positivity

private theorem interior_of_positive {n : ℕ} {l s m : ℝ} {x : Fin n → ℝ}
    {p : Fin n → ℝ} (hl : l < 1) (hs : 0 < s)
    (hp : (m,p) ∈ graph x l s) (hpos : 0 < graphLikelihood l s (m,p)) (j : Fin n) :
    p j ∈ Ioo 0 1 ∧ Q l (p j) = (x j-m)/s := by
  rw [graph] at hp
  split at hp
  · refine ⟨(hp j).1,(eq_div_iff hs.ne').mpr ?_⟩
    have h := (hp j).2
    change m+s*Q l (p j)=x j at h
    rw [mul_comm]
    linarith
  · rename_i h
    have hl' : 0 < l := lt_of_not_ge h
    have hj := (hp j).1
    have he := (hp j).2
    change m+s*quantile l (p j)=x j at he
    refine ⟨⟨hj.1.lt_of_ne ?_,hj.2.lt_of_ne ?_⟩,(eq_div_iff hs.ne').mpr ?_⟩
    · intro h
      change 0 = p j at h
      have hz : graphLikelihood l s (m,p) = 0 := Finset.prod_eq_zero (Finset.mem_univ j)
        (by simp [← h,weight,hl,zero_rpow (sub_ne_zero.mpr hl.ne')])
      linarith
    · intro h
      change p j = 1 at h
      have hz : graphLikelihood l s (m,p) = 0 := Finset.prod_eq_zero (Finset.mem_univ j)
        (by simp [h,weight,hl,zero_rpow (sub_ne_zero.mpr hl.ne')])
      linarith
    · rw [Q,if_neg hl'.ne',mul_comm]
      linarith

private noncomputable def logScaleProfile {n : ℕ} (x : Fin n → ℝ) (m l z : ℝ) : ℝ :=
  ∑ j, (AE10TukeyLambda.interiorLogDensity l 0 1 ((x j-m)*exp (-z))-z)

private theorem physical_log_eq {n : ℕ} {x : Fin n → ℝ} {m l z : ℝ}
    {p : Fin n → ℝ} (hl : l < 1)
    (hp : ∀ j, p j ∈ Ioo 0 1 ∧ Q l (p j) = (x j-m)*exp (-z)) :
    logScaleProfile x m l z = log (graphLikelihood l (exp z) (m,p)) := by
  unfold logScaleProfile graphLikelihood
  rw [Real.log_prod (fun j _ ↦ (div_pos (subuniform_weight_pos hl (hp j).1) (exp_pos z)).ne')]
  apply Finset.sum_congr rfl
  intro j _
  have h := AE10TukeyLambda.interior_logDensity_eq (l := l) (m := 0) (s := 1)
    zero_lt_one (hp j).1 (by simpa only [Q,AE4TukeyLambda.quantileExtended,sub_zero,div_one] using (hp j).2)
  rw [h,div_one,log_div (subuniform_weight_pos hl (hp j).1).ne' (exp_pos z).ne',log_exp]

private theorem score_at_max {n : ℕ} {x : Fin n → ℝ} {m l s : ℝ} {p : Fin n → ℝ}
    (hl : l < 1) (hs : 0 < s) (hp : (m,p) ∈ graph x l s)
    (hpos : 0 < graphLikelihood l s (m,p))
    (hm : ∀ t > 0, ∀ q : Fin n → ℝ, (m,q) ∈ graph x l t →
      graphLikelihood l t (m,q) ≤ graphLikelihood l s (m,p)) :
    (∑ j, (elasticity l (p j)-1)) = 0 := by
  have hi (j : Fin n) := interior_of_positive hl hs hp hpos j
  let z := log s
  have hz : exp z = s := exp_log hs
  have hq (j : Fin n) : Q l (p j) = (x j-m)*exp (-z) := by
    rw [(hi j).2,exp_neg,hz,div_eq_mul_inv]
  have hterm (j : Fin n) : HasDerivAt
      (fun z ↦ AE10TukeyLambda.interiorLogDensity l 0 1 ((x j-m)*exp (-z))-z)
      (elasticity l (p j)-1) z := by
    have H := AE10TukeyLambda.interior_score (l := l) (m := 0) (s := 1)
      (x := (x j-m)*exp (-z)) zero_lt_one (hi j).1 (by simpa only [Q,AE4TukeyLambda.quantileExtended,sub_zero,div_one] using hq j)
    have hC := (((hasDerivAt_id z).neg.exp).const_mul (x j-m))
    convert (H.comp z hC).sub (hasDerivAt_id z) using 1
    · rfl
    · unfold elasticity
      rw [hq j]
      simp only [one_mul,id_eq,Pi.neg_apply]
      ring
  have hd : HasDerivAt (logScaleProfile x m l) (∑ j, (elasticity l (p j)-1)) z :=
    HasDerivAt.fun_sum (fun j _ ↦ hterm j)
  have he : ∀ᶠ t in 𝓝 z, ∀ j, ∃ q ∈ Ioo (0 : ℝ) 1, Q l q = (x j-m)*exp (-t) := by
    rw [eventually_all]
    intro j
    obtain ⟨G,_,_,hG⟩ := AE10TukeyLambda.exists_analytic_joint_inverse l (p j) (hi j).1
    have hpath : Continuous (fun t : ℝ ↦ (l,(x j-m)*exp (-t))) := by fun_prop
    have H : Tendsto (fun t : ℝ ↦ (l,(x j-m)*exp (-t))) (𝓝 z) (𝓝 (l,Q l (p j))) := by
      rw [hq j]
      exact hpath.continuousAt
    exact (H.eventually hG).mono fun t ht ↦ ⟨_,ht.1,ht.2⟩
  have hlocal : IsLocalMax (logScaleProfile x m l) z := by
    filter_upwards [he] with t ht
    choose q hqm hqe using ht
    have ht' := exp_pos t
    have hQT (j : Fin n) : m+exp t*Q l (q j) = x j := by
      rw [hqe j,exp_neg,show exp t*((x j-m)*(exp t)⁻¹)=(x j-m)*(exp t*(exp t)⁻¹) by ring,
        mul_inv_cancel₀ ht'.ne',mul_one]
      ring
    have hgraph : (m,q) ∈ graph x l (exp t) := by
      by_cases H : l ≤ 0
      · rw [graph,if_pos H]
        exact fun j ↦ ⟨hqm j,hQT j⟩
      · rw [graph,if_neg H]
        exact fun j ↦ ⟨Ioo_subset_Icc_self (hqm j),
          by simpa only [Q,if_neg (lt_of_not_ge H).ne'] using hQT j⟩
    have hqt : 0 < graphLikelihood l (exp t) (m,q) :=
      Finset.prod_pos fun j _ ↦ div_pos (subuniform_weight_pos hl (hqm j)) ht'
    change logScaleProfile x m l t ≤ logScaleProfile x m l z
    rw [physical_log_eq hl (fun j ↦ ⟨hqm j,hqe j⟩),
      physical_log_eq hl (fun j ↦ ⟨(hi j).1,hq j⟩),hz]
    exact log_le_log hqt (hm _ ht' q hgraph)
  exact hd.deriv.symm.trans hlocal.deriv_eq_zero

private theorem score_strict_at_nonzero {l s t p q y : ℝ} (hl : l < 1) (hs : 0 < s)
    (hst : s < t) (hp : p ∈ Ioo (0 : ℝ) 1) (hq : q ∈ Ioo (0 : ℝ) 1)
    (hqp : Q l p = y/s) (hqq : Q l q = y/t) :
    elasticity l q ≤ elasticity l p ∧ (y ≠ 0 → elasticity l q < elasticity l p) := by
  let u := min p (1-p)
  let v := min q (1-q)
  obtain ⟨hu,hpu,heu⟩ := qext_fold (l := l) hp
  obtain ⟨hv,hqv,hev⟩ := qext_fold (l := l) hq
  change u ∈ Ioc 0 (1/2) at hu
  change v ∈ Ioc 0 (1/2) at hv
  change Q l u = _ at hpu
  change Q l v = _ at hqv
  change elasticity l u = _ at heu
  change elasticity l v = _ at hev
  have ht := hs.trans hst
  rw [hqp,abs_div,abs_of_pos hs] at hpu
  rw [hqq,abs_div,abs_of_pos ht] at hqv
  have hu' : u ∈ Ioo (0 : ℝ) 1 := ⟨hu.1,hu.2.trans_lt (by norm_num)⟩
  have hv' : v ∈ Ioo (0 : ℝ) 1 := ⟨hv.1,hv.2.trans_lt (by norm_num)⟩
  by_cases hy : y = 0
  · simp only [hy,abs_zero,zero_div,neg_zero] at hpu hqv
    have h := (qext_mono l).injOn hu' hv' (hpu.trans hqv.symm)
    rw [← heu,← hev,h]
    simp [hy]
  · have hQ : Q l u < Q l v := by
      rw [hpu,hqv]
      exact neg_lt_neg (div_lt_div_of_pos_left (abs_pos.mpr hy) hs hst)
    have h : u < v := by
      by_contra! hh
      exact hQ.not_ge ((qext_mono l).monotoneOn hv' hu' hh)
    have H := elasticity_anti hl hu hv h
    change elasticity l v < elasticity l u at H
    rw [heu,hev] at H
    exact ⟨H.le,fun _ ↦ H⟩

private theorem subuniform_unique {n : ℕ} {x : Fin n → ℝ} {m l s t : ℝ}
    {p q : Fin n → ℝ} (hl : l < 1) (hs : 0 < s) (ht : 0 < t)
    (hp : (m,p) ∈ graph x l s) (hq : (m,q) ∈ graph x l t)
    (hpos : 0 < graphLikelihood l s (m,p)) (hpos' : 0 < graphLikelihood l t (m,q))
    (hm : ∀ t > 0, ∀ q : Fin n → ℝ, (m,q) ∈ graph x l t →
      graphLikelihood l t (m,q) ≤ graphLikelihood l s (m,p))
    (hm' : ∀ s > 0, ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s →
      graphLikelihood l s (m,p) ≤ graphLikelihood l t (m,q))
    (hi : ∃ j, x j ≠ m) : s = t := by
  have H {s t : ℝ} {p q : Fin n → ℝ} (hs : 0 < s) (hst : s < t)
      (hp : (m,p) ∈ graph x l s) (hq : (m,q) ∈ graph x l t)
      (hpos : 0 < graphLikelihood l s (m,p)) (hpos' : 0 < graphLikelihood l t (m,q))
      (hp0 : (∑ j, (elasticity l (p j)-1)) = 0)
      (hq0 : (∑ j, (elasticity l (q j)-1)) = 0) : False := by
    have hb (j : Fin n) := interior_of_positive hl hs hp hpos j
    have hc (j : Fin n) := interior_of_positive hl (hs.trans hst) hq hpos' j
    have h (j : Fin n) := score_strict_at_nonzero hl hs hst (hb j).1 (hc j).1 (hb j).2 (hc j).2
    obtain ⟨j,hj⟩ := hi
    have hsum : ∑ j, (elasticity l (q j)-1) < ∑ j, (elasticity l (p j)-1) :=
      Finset.sum_lt_sum (fun k _ ↦ sub_le_sub_right (h k).1 1)
        ⟨j,Finset.mem_univ j,sub_lt_sub_right ((h j).2 (sub_ne_zero.mpr hj)) 1⟩
    linarith
  have hp0 := score_at_max hl hs hp hpos hm
  have hq0 := score_at_max hl ht hq hpos' hm'
  rcases lt_trichotomy s t with h | h | h
  · exact (H hs h hp hq hpos hpos' hp0 hq0).elim
  · exact h
  · exact (H ht h hq hp hpos' hpos hq0 hp0).elim

/-- The whole maximizing scale set is a singleton whenever a positive
fit exists, at every held shape and location. This includes closed
contacts and the two uniform members. -/
theorem held_lambda_mu_unique {n : ℕ} (x : Fin n → ℝ) (m l : ℝ) (hn : 0 < n) :
    let M : Set ℝ := {s | 0 < s ∧ ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
      0 < graphLikelihood l s (m,p) ∧
      ∀ t > 0, ∀ q : Fin n → ℝ, (m,q) ∈ graph x l t →
        graphLikelihood l t (m,q) ≤ graphLikelihood l s (m,p)}
    M.Nonempty → ∃ s, M = {s} := by
  classical
  intro M hne
  obtain ⟨s,hs⟩ := hne
  have hs' := hs
  change 0 < s ∧ ∃ p : Fin n → ℝ, _ at hs'
  obtain ⟨hs₀,p,hp,hpos,hm⟩ := hs'
  refine ⟨s,?_⟩
  ext t
  constructor
  · intro ht
    change 0 < t ∧ ∃ q : Fin n → ℝ, _ at ht
    obtain ⟨ht₀,q,hq,hpos',hm'⟩ := ht
    apply mem_singleton_iff.mpr
    by_cases hl : l < 1
    · have hi : ∃ j, x j ≠ m := by
        by_contra! he
        have H := (TLHeldLocation.held_shape_location_criterion x m l hn).mp
          ⟨s,hs₀,p,hp,hpos,hm⟩
        by_cases hl' : l < 0
        · have hk : TLCollapse.multiplicity x m = n := by simp [TLCollapse.multiplicity,he]
          simp [hl',hk] at H
          exact (not_lt_of_ge (Nat.cast_nonneg n)) H
        · exact (by simpa only [if_neg hl'] using H : ∃ j, x j ≠ m).elim
            (fun j hj ↦ hj (he j))
      exact (subuniform_unique hl hs₀ ht₀ hp hq hpos hpos' hm hm' hi).symm
    · obtain ⟨i,_,hi⟩ := (Finset.univ : Finset (Fin n)).exists_max_image
        (fun j ↦ |x j-m|) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
      have H := positive_contact_maximizing_scales x m i (fun j ↦ hi j (Finset.mem_univ _))
        (le_of_not_gt hl)
      exact ((H t).mp ⟨ht₀,q,hq,hpos',hm'⟩).2.trans
        ((H s).mp ⟨hs₀,p,hp,hpos,hm⟩).2.symm
  · intro ht
    rwa [mem_singleton_iff.mp ht]

end UnivariateML.TL3HeldScaleUnique
end
