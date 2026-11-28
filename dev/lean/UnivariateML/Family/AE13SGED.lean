module

public import UnivariateML.Family.AE4SGED
public import UnivariateML.Family.SG4FreeWidth
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE7Envelope
public import UnivariateML.Generic.AE13Power

import Mathlib.Tactic.FunProp
import Mathlib.Tactic.ByContra
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false
set_option maxHeartbeats 1200000

@[expose] public section

open Set Filter MeasureTheory Real ContinuousLinearMap
open scoped Topology
open UnivariateML.AE4SGED (Parameter spatialScore logLik momentDomain)

namespace UnivariateML.AE13SGED

noncomputable section

private theorem max_rpow_deriv {p : ℝ} (hp : 1 < p) (x : ℝ) :
    HasDerivAt (fun t : ℝ ↦ (max t 0)^p) (p*(max x 0)^(p-1)) x := by
  have hz : (0 : ℝ)^(p-1) = 0 := zero_rpow (sub_ne_zero.mpr hp.ne')
  have hz' : (0 : ℝ)^p = 0 := zero_rpow (zero_lt_one.trans hp).ne'
  have h (t : ℝ) := hasDerivAt_rpow_const (x := t) (Or.inr hp.le)
  rcases lt_trichotomy x 0 with hx | rfl | hx
  · rw [max_eq_right hx.le, hz, mul_zero]
    apply (hasDerivAt_const x (0 : ℝ)).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hx] with t ht
    simp [max_eq_right ht.le,hz']
  · simp only [max_self, hz, mul_zero]
    have h₀ : HasDerivWithinAt (fun t : ℝ ↦ (max t 0)^p) 0 (Ici 0) 0 := by
      have h' : HasDerivAt (fun t : ℝ ↦ t^p) 0 0 := by simpa only [hz, mul_zero] using h 0
      apply h'.hasDerivWithinAt.congr_of_mem _ (by simp)
      intro t ht
      rw [max_eq_left ht]
    have h₁ : HasDerivWithinAt (fun t : ℝ ↦ (max t 0)^p) 0 (Iic 0) 0 := by
      apply (hasDerivAt_const 0 (0 : ℝ)).hasDerivWithinAt.congr_of_mem _ (by simp)
      intro t ht
      simp [max_eq_right ht,hz']
    exact (h₀.union h₁).hasDerivAt (by simp)
  · rw [max_eq_left hx.le]
    apply (h x).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hx] with t ht
    rw [max_eq_left ht.le]

private theorem term_deriv {p : Parameter}
    (hp : 1 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) (t : ℝ) :
    HasDerivAt (fun y ↦ -log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1)) -
      ((max (p.2.1-y) 0 / p.2.2.1) ^ p.1 + (max (y-p.2.1) 0 / p.2.2.2) ^ p.1))
      (spatialScore p t) t := by
  have hl := ((max_rpow_deriv hp.1 (p.2.1-t)).div_const (p.2.2.1 ^ p.1)).comp t
    ((hasDerivAt_id t).const_sub p.2.1)
  have hr := ((max_rpow_deriv hp.1 (t-p.2.1)).div_const (p.2.2.2 ^ p.1)).comp t
    ((hasDerivAt_id t).sub_const p.2.1)
  convert (hl.add hr).const_sub (-log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1))) using 1
  · ext y
    simp only [Function.comp_def, div_rpow (le_max_right _ _) hp.2.1.le,
      div_rpow (le_max_right _ _) hp.2.2.le]
    rfl
  · unfold spatialScore
    simp only [mul_neg, mul_one, neg_add_rev, neg_neg]
    ring


private def cell {n : ℕ} (j : Fin n) (left : Finset (Fin n)) : Set (Fin n → ℝ) :=
  ⋂ i : {i : Fin n // i ≠ j},
    if i.val ∈ left then {x | x i.val < x j} else {x | x j < x i.val}

private theorem cell_open {n : ℕ} (j : Fin n) (left : Finset (Fin n)) :
    IsOpen (cell j left) := by
  apply isOpen_iInter_of_finite
  intro i
  split
  · exact isOpen_lt (continuous_apply i.val) (continuous_apply j)
  · exact isOpen_lt (continuous_apply j) (continuous_apply i.val)

private def slope {n : ℕ} (left : Finset (Fin n)) (ab : ℝ × ℝ) (i : Fin n) : ℝ :=
  if i ∈ left then 1 / ab.1 else -(1 / ab.2)

/-- A superunit fit and a unit-shape fit with its join at a sample knot
cannot co-maximize on almost any fixed-count chart with four distinct levels.
Width restrictions on the unit chart may depend on the two widths. -/
theorem superunit_unit_knot_separation {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 4 ≤ n) (A : Set Parameter) (hA : IsLocallyClosed A)
    (hpar : ∀ p ∈ A, 1 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2)
    (B : Set (ℝ × ℝ)) (hB : IsLocallyClosed B)
    (hwidth : ∀ ab ∈ B, 0 < ab.1 ∧ 0 < ab.2) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ A, IsMaxOn (fun r ↦ logLik w r x) A p →
      ∀ (j : Fin n), ∀ ab ∈ B,
        IsMaxOn (fun uv : ℝ × ℝ ↦ logLik w (1, x j, uv.1, uv.2) x) B ab →
        logLik w p x ≠ logLik w (1, x j, ab.1, ab.2) x := by
  let _ : LocallyCompactSpace A := hA.locallyCompactSpace
  let L (p : A) := logLik w p.val
  let D (p : A) (x : Fin n → ℝ) : (Fin n → ℝ) →L[ℝ] ℝ :=
    ∑ i, ((w i : ℝ) * spatialScore p.val (x i)) • proj i
  let E := A × (Fin n → ℝ)
  let P (z : E) := z.1.val.1
  let a (z : E) := z.1.val.2.2.1
  let b (z : E) := z.1.val.2.2.2
  let U (i : Fin n) (z : E) := max (z.1.val.2.1-z.2 i) 0
  let V (i : Fin n) (z : E) := max (z.2 i-z.1.val.2.1) 0
  have hp (z : E) := (hpar _ z.1.property).1
  have ha (z : E) := (hpar _ z.1.property).2.1
  have hb (z : E) := (hpar _ z.1.property).2.2
  have hP : Continuous P := by unfold P E; fun_prop
  have hac : Continuous a := by unfold a E; fun_prop
  have hbc : Continuous b := by unfold b E; fun_prop
  have hU (i) : Continuous (U i) := by unfold U E; fun_prop
  have hV (i) : Continuous (V i) := by unfold V E; fun_prop
  have hL : Continuous (fun z : E ↦ L z.1 z.2) := by
    unfold L logLik
    apply continuous_finsetSum Finset.univ
    intro i _
    have hd := ((hac.add hbc).log (fun z ↦ (add_pos (ha z) (hb z)).ne')).neg
    let G (z : E) := 1+1/P z
    have hG : Continuous G := continuous_const.add (continuous_const.div hP
      (fun z ↦ (zero_lt_one.trans (hp z)).ne'))
    have hpos (z : E) : 0 < G z := by
      unfold G
      exact add_pos one_pos (one_div_pos.mpr (zero_lt_one.trans (hp z)))
    have hγ : Continuous (fun z ↦ Gamma (G z)) := by
      rw [continuous_iff_continuousAt]
      intro z
      exact (differentiableAt_Gamma (fun m ↦ by
        have hm : 0 ≤ (m : ℝ) := Nat.cast_nonneg m
        linarith [hpos z])).continuousAt.comp hG.continuousAt
    have hg := hγ.log (fun z ↦ (Gamma_pos_of_pos (hpos z)).ne')
    have hl := ((hU i).div hac (fun z ↦ (ha z).ne')).rpow hP
      (fun z ↦ Or.inr (zero_lt_one.trans (hp z)))
    have hr := ((hV i).div hbc (fun z ↦ (hb z).ne')).rpow hP
      (fun z ↦ Or.inr (zero_lt_one.trans (hp z)))
    exact ((hd.sub hg).sub (hl.add hr)).const_mul (w i : ℝ)
  have hD : Continuous (fun z : E ↦ D z.1 z.2) := by
    unfold D spatialScore
    apply continuous_finsetSum Finset.univ
    intro i _
    have hPL := hP.sub (continuous_const (y := (1 : ℝ)))
    have hl := (hP.mul ((hU i).rpow hPL (fun z ↦ Or.inr (sub_pos.mpr (hp z))))).div
      (hac.rpow hP (fun z ↦ Or.inl (ha z).ne')) (fun z ↦ (rpow_pos_of_pos (ha z) _).ne')
    have hr := (hP.mul ((hV i).rpow hPL (fun z ↦ Or.inr (sub_pos.mpr (hp z))))).div
      (hbc.rpow hP (fun z ↦ Or.inl (hb z).ne')) (fun z ↦ (rpow_pos_of_pos (hb z) _).ne')
    exact ((hl.sub hr).const_mul (w i : ℝ)).smul continuous_const
  have hd (p : A) (x : Fin n → ℝ) : HasFDerivAt (L p) (D p x) x := by
    unfold L D logLik
    apply HasFDerivAt.fun_sum
    intro i _
    let ev : (Fin n → ℝ) →L[ℝ] ℝ := proj i
    have h := ((term_deriv (hpar _ p.property) (x i)).const_mul (w i : ℝ)).comp_hasFDerivAt x
      (ev.hasFDerivAt (x := x))
    exact h

  let _ : LocallyCompactSpace B := hB.locallyCompactSpace
  have hj (j : Fin n) (left : Finset (Fin n)) :
      ∀ᵐ x : Fin n → ℝ ∂volume, x ∈ cell j left → Function.Injective x →
        ∀ p ∈ A, IsMaxOn (fun r ↦ logLik w r x) A p →
        ∀ ab ∈ B,
          IsMaxOn (fun uv : ℝ × ℝ ↦ logLik w (1, x j, uv.1, uv.2) x) B ab →
          logLik w p x ≠ logLik w (1, x j, ab.1, ab.2) x := by
    let T := (univ : Set B) ×ˢ cell j left
    let C (ab : B) := -log (ab.val.1+ab.val.2) - log (Gamma (1+1/(1:ℝ)))
    let ev (i : Fin n) : (Fin n → ℝ) →L[ℝ] ℝ := (proj i : (Fin n → ℝ) →L[ℝ] ℝ) - (proj j : (Fin n → ℝ) →L[ℝ] ℝ)
    let G (ab : B) (x : Fin n → ℝ) :=
      ∑ i, (w i : ℝ) * (C ab + slope left ab.val i * ev i x)
    let J (ab : B) (_ : Fin n → ℝ) : (Fin n → ℝ) →L[ℝ] ℝ :=
      ∑ i, ((w i : ℝ) * slope left ab.val i) • ev i
    have heval (x : Fin n → ℝ) (hx : x ∈ cell j left) (ab : B) :
        G ab x = logLik w (1,x j,ab.val.1,ab.val.2) x := by
      unfold G logLik
      simp only [rpow_one]
      apply Finset.sum_congr rfl
      intro i _
      by_cases h : i = j
      · subst i
        simp [ev,C]
      · have hi := mem_iInter.mp hx (⟨i,h⟩ : {i : Fin n // i ≠ j})
        by_cases his : i ∈ left
        · have ht : x i < x j := by simpa only [if_pos his, Set.mem_ofPred_eq] using hi
          simp only [ev,sub_apply,proj_apply,C,slope,if_pos his,
            max_eq_left (sub_nonneg.mpr ht.le), max_eq_right (sub_nonpos.mpr ht.le)]
          ring
        · have ht : x j < x i := by simpa only [if_neg his, Set.mem_ofPred_eq] using hi
          simp only [ev,sub_apply,proj_apply,C,slope,if_neg his,
            max_eq_left (sub_nonneg.mpr ht.le), max_eq_right (sub_nonpos.mpr ht.le)]
          ring
    have ha : Continuous (fun ab : B ↦ ab.val.1) := by fun_prop
    have hb : Continuous (fun ab : B ↦ ab.val.2) := by fun_prop
    have hC : Continuous C :=
      ((ha.add hb).log (fun ab ↦
        (add_pos (hwidth _ ab.property).1 (hwidth _ ab.property).2).ne')).neg.sub continuous_const
    have hSlope (i : Fin n) : Continuous (fun ab : B ↦ slope left ab.val i) := by
      unfold slope
      split
      · exact continuous_const.div ha (fun ab ↦ (hwidth _ ab.property).1.ne')
      · exact (continuous_const.div hb (fun ab ↦ (hwidth _ ab.property).2.ne')).neg
    have hG : Continuous (fun z : B × (Fin n → ℝ) ↦ G z.1 z.2) := by
      unfold G
      apply continuous_finsetSum
      intro i _
      exact ((hC.comp continuous_fst).add
        (((hSlope i).comp continuous_fst).mul ((ev i).continuous.comp continuous_snd))).const_mul _
    have hJ : Continuous (fun z : B × (Fin n → ℝ) ↦ J z.1 z.2) := by
      unfold J
      apply continuous_finsetSum
      intro i _
      exact (continuous_const.mul ((hSlope i).comp continuous_fst)).smul continuous_const
    have hGd (ab : B) (x : Fin n → ℝ) : HasFDerivAt (G ab) (J ab x) x := by
      unfold G J
      apply HasFDerivAt.fun_sum
      intro i _
      simpa only [smul_smul] using
        ((((ev i).hasFDerivAt.const_mul (slope left ab.val i)).const_add (C ab)).const_mul
          (w i : ℝ))
    filter_upwards [AE7Envelope.ae_cross_derivative (S := (univ : Set E))
      (T := T) isOpen_univ (isOpen_univ.prod (cell_open j left))
      hL.continuousOn hG.continuousOn hD.continuousOn hJ.continuousOn
      (fun p x _ ↦ hd p x) (fun ab x _ ↦ hGd ab x) volume]
      with x hx hcell hi p hp hm ab hab hbm hheight
    have hwB : UniqueAE.Winner T G x (⟨ab,hab⟩ : B) :=
      ⟨⟨mem_univ _,hcell⟩, fun r _ ↦ by
        rw [heval x hcell, heval x hcell]
        exact hbm r.property⟩
    have h := hx (⟨p,hp⟩ : A) (⟨ab,hab⟩ : B)
      ⟨mem_univ _, fun r _ ↦ hm r.property⟩ hwB
      (by rw [heval x hcell]; exact hheight)
    have heq (i : Fin n) (hi' : i ≠ j) : spatialScore p (x i) = slope left ab i := by
      have he := congrArg (fun d : (Fin n → ℝ) →L[ℝ] ℝ ↦ d (Pi.single i 1)) h
      simp only [D,J,sum_apply,smul_apply,proj_apply,smul_eq_mul,ev,sub_apply,
        Pi.single_eq_of_ne hi'.symm,sub_zero] at he
      rw [Finset.sum_eq_single i, Finset.sum_eq_single i] at he
      · simp only [Pi.single_eq_same, mul_one] at he
        exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') he
      · intro k _ hk
        simp [Pi.single_eq_of_ne hk]
      · simp
      · intro k _ hk
        simp [Pi.single_eq_of_ne hk]
      · simp
    have hstrict : StrictAnti (spatialScore p) := by
      have hp' := hpar p hp
      convert
        (AE13Power.strictAnti_joined_score (c := p.2.1) (p := p.1)
          (div_pos (zero_lt_one.trans hp'.1) (rpow_pos_of_pos hp'.2.1 p.1))
          (div_pos (zero_lt_one.trans hp'.1) (rpow_pos_of_pos hp'.2.2 p.1)) hp'.1) using 1
      ext t
      unfold spatialScore
      ring
    obtain ⟨i, hne, hdiff⟩ := AE13Power.differs_off_contact hn hi hstrict.injective
      (slope left ab) j (1/ab.1) (-(1/ab.2)) (fun i _ ↦ by unfold slope; split <;> simp)
    exact hdiff (heq i hne)
  have hcells := Filter.eventually_all.mpr (fun j ↦ Filter.eventually_all.mpr (hj j))
  filter_upwards [hcells] with x hx hi p hp hm j ab hab hb
  let left := Finset.univ.filter (fun i ↦ x i < x j)
  have hcell : x ∈ cell j left := by
    apply mem_iInter.mpr
    intro i
    have hne := fun h ↦ i.property (hi h)
    by_cases hlt : x i.val < x j
    · have hmem : i.val ∈ left := by simp [left,hlt]
      simp [if_pos hmem,hlt]
    · have hmem : i.val ∉ left := by simp [left,hlt]
      have hgt := lt_of_le_of_ne (le_of_not_gt hlt) (Ne.symm hne)
      simp [if_neg hmem,hgt]
  exact hx j left hcell hi p hp hm ab hab hb

private def widthParam (q : SG4Chart.Chart) : Parameter :=
  (1/q.2.2.1,q.1,q.2.1*((1-q.2.2.2)/2),q.2.1*((1+q.2.2.2)/2))

private def reciprocalParam (p : Parameter) : SG4Chart.Chart :=
  (p.2.1,p.2.2.1+p.2.2.2,1/p.1,(p.2.2.2-p.2.2.1)/(p.2.2.1+p.2.2.2))

private theorem reciprocal_left {q : SG4Chart.Chart} (hq : 0 < q.2.1) :
    reciprocalParam (widthParam q) = q := by
  obtain ⟨c,S,t,z⟩ := q
  have hS : 0 < S := hq
  have hsum : S*((1-z)/2)+S*((1+z)/2) = S := by ring
  unfold reciprocalParam widthParam
  simp only [one_div_one_div,hsum]
  refine Prod.ext rfl (Prod.ext rfl (Prod.ext rfl ?_))
  field_simp [hS.ne']
  ring

private theorem reciprocal_right {p : Parameter} (hp : 0 < p.2.2.1) (hq : 0 < p.2.2.2) :
    widthParam (reciprocalParam p) = p := by
  obtain ⟨t,c,a,b⟩ := p
  have hS : 0 < a+b := add_pos hp hq
  unfold reciprocalParam widthParam
  simp only [one_div_one_div]
  refine Prod.ext rfl (Prod.ext rfl (Prod.ext ?_ ?_)) <;> field_simp [hS.ne'] <;> ring

private theorem reciprocal_height {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    {q : SG4Chart.Chart} (hq : q ∈ SG4Chart.finite) :
    SG4Chart.value (AE5Lomax.expanded w x) q = exp (logLik w (widthParam q) x) := by
  obtain ⟨c,S,t,z⟩ := q
  have hS : 0 < S := hq.2.1
  have ht : 0 < t := hq.2.2.1.1
  have hz : z ∈ Ioo (-1 : ℝ) 1 := hq.2.2.2
  let a := S*((1-z)/2)
  let b := S*((1+z)/2)
  have ha : 0 < a := mul_pos hS (half_pos (sub_pos.mpr hz.2))
  have hb : 0 < b := mul_pos hS (half_pos (by linarith [hz.1]))
  have hΓ : 0 < Gamma (1+t) := Gamma_pos_of_pos (by positivity)
  let Y := AE5Lomax.expanded w x
  let N := Fintype.card (Σ i, Fin (w i))
  have hsum : a+b = S := by unfold a b; ring
  have hrat (y : ℝ) :
      (max (c-y) 0 / a)^(1/t) + (max (y-c) 0 / b)^(1/t) =
        (SG4Chart.ratio y c S z)^(1/t) := by
    change _ = (max ((c-y)/a) ((y-c)/b))^(1/t)
    rcases le_or_gt y c with hy | hy
    · have he : (y-c)/b ≤ (c-y)/a :=
        (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hy) hb.le).trans (by positivity)
      rw [max_eq_left (sub_nonneg.mpr hy),max_eq_right (sub_nonpos.mpr hy),max_eq_left he,
        zero_div,zero_rpow (one_div_pos.mpr ht).ne',add_zero]
    · have he : (c-y)/a ≤ (y-c)/b :=
        (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hy.le) ha.le).trans (by positivity)
      rw [max_eq_right (sub_nonpos.mpr hy.le),max_eq_left (sub_nonneg.mpr hy.le),max_eq_right he,
        zero_div,zero_rpow (one_div_pos.mpr ht).ne',zero_add]
  have hL : logLik w (widthParam (c,S,t,z)) x =
      -(N : ℝ)*log (S*Gamma (1+t)) - ∑ i, (SG4Chart.ratio (Y i) c S z)^(1/t) := by
    unfold logLik widthParam
    change (∑ i, (w i : ℝ) * (-log (a+b) - log (Gamma (1+1/(1/t))) -
      ((max (c-x i) 0 / a)^(1/t)+(max (x i-c) 0 / b)^(1/t)))) = _
    rw [← AE6Counts.sum_expanded w x (fun y ↦ -log (a+b) - log (Gamma (1+1/(1/t))) -
      ((max (c-y) 0 / a)^(1/t)+(max (y-c) 0 / b)^(1/t)))]
    simp only [one_div_one_div,hsum,hrat,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,log_mul hS.ne' hΓ.ne']
    ring
  rw [hL, exp_sub]
  change (S*Gamma (1+t))⁻¹ ^ N * exp (-(∑ i, (SG4Chart.ratio (Y i) c S z)^(1/t))) = _
  simp only [neg_mul, exp_neg, exp_nat_mul, exp_log (mul_pos hS hΓ), inv_pow, div_eq_mul_inv]

private theorem width_domain {q : SG4Chart.Chart} (hq : q ∈ SG4Chart.finite)
    (ht : q.2.2.1 < 1) : widthParam q ∈ momentDomain univ univ univ univ := by
  have ht' : 0 < q.2.2.1 := hq.2.2.1.1
  have hz := hq.2.2.2
  exact ⟨(lt_div_iff₀ ht').mpr (by simpa using ht),
    mul_pos hq.2.1 (half_pos (sub_pos.mpr hz.2)),
    mul_pos hq.2.1 (half_pos (by linarith [hz.1])),
    mem_univ _,mem_univ _,mem_univ _,mem_univ _⟩

private theorem reciprocal_domain {p : Parameter} (hshape : 1 ≤ p.1)
    (ha : 0 < p.2.2.1) (hb : 0 < p.2.2.2) :
    reciprocalParam p ∈ SG4Chart.finite := by
  have hs := add_pos ha hb
  have hp := zero_lt_one.trans_le hshape
  refine ⟨mem_univ _,hs,⟨one_div_pos.mpr hp,
    (div_le_iff₀ hp).mpr (by simpa using hshape)⟩,?_⟩
  exact ⟨(lt_div_iff₀ hs).mpr (by linarith), (div_lt_iff₀ hs).mpr (by linarith)⟩

private theorem unit_knot {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (x : Fin n → ℝ) {c a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hmax : ∀ u a' b' : ℝ, 0 < a' → 0 < b' →
      logLik w (1,u,a',b') x ≤ logLik w (1,c,a,b) x) :
    ∃ i, c = x i := by
  by_contra! h
  let ell (u : ℝ) := logLik w (1,u,a,b) x
  let k (i : Fin n) : ℝ := if x i < c then -1/a else 1/b
  let d := ∑ i, (w i : ℝ)*k i
  have hsign : ∀ᶠ u in 𝓝 c, ∀ i, (x i < u ↔ x i < c) ∧ (u < x i ↔ c < x i) := by
    rw [Filter.eventually_all]
    intro i
    rcases lt_or_gt_of_ne (h i).symm with hs | hs
    · filter_upwards [Ioi_mem_nhds hs] with u hu
      exact ⟨iff_of_true hu hs,iff_of_false hu.not_gt hs.not_gt⟩
    · filter_upwards [Iio_mem_nhds hs] with u hu
      exact ⟨iff_of_false hu.not_gt hs.not_gt,iff_of_true hu hs⟩
  have hevent : ell =ᶠ[𝓝 c] (fun u ↦ ell c+(u-c)*d) := by
    filter_upwards [hsign] with u hu
    have he (i : Fin n) :
        ((max (c-x i) 0 / a) + (max (x i-c) 0 / b)) -
        ((max (u-x i) 0 / a) + (max (x i-u) 0 / b)) = (u-c)*k i := by
      by_cases hs : x i < c
      · have ht := (hu i).1.mpr hs
        simp only [k,ite_eq_left hs,max_eq_left (sub_nonneg.mpr hs.le),
          max_eq_right (sub_nonpos.mpr hs.le),max_eq_left (sub_nonneg.mpr ht.le),
          max_eq_right (sub_nonpos.mpr ht.le),zero_div,add_zero]
        ring
      · have hc : c < x i := lt_of_le_of_ne (le_of_not_gt hs) (h i)
        have ht := (hu i).2.mpr hc
        simp only [k,ite_eq_right hs,max_eq_left (sub_nonneg.mpr hc.le),
          max_eq_right (sub_nonpos.mpr hc.le),max_eq_left (sub_nonneg.mpr ht.le),
          max_eq_right (sub_nonpos.mpr ht.le),zero_div,zero_add]
        ring
    have hh (i : Fin n) := congrArg (fun q : ℝ ↦ (w i : ℝ)*q) (he i)
    unfold ell logLik d
    simp only [rpow_one,Finset.mul_sum]
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    nlinarith only [hh i]
  have hd : HasDerivAt ell d c := by
    have hh := (((hasDerivAt_id c).sub_const c).mul_const d).const_add (ell c)
    have hd' : HasDerivAt (fun u ↦ ell c+(u-c)*d) d c := by
      simpa only [Function.comp_def,id_eq,one_mul] using hh
    exact hd'.congr_of_eventuallyEq hevent
  have hlocal : IsLocalMax ell c := Filter.Eventually.of_forall (fun u ↦ hmax u a b ha hb)
  have hzero := hlocal.hasDerivAt_eq_zero hd
  have hleft : ∃ i, x i < c := by
    by_contra! hn'
    have hk (i : Fin n) : k i = 1/b := ite_eq_right (not_lt_of_ge (hn' i))
    have hpos : 0 < d := by
      let _ : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
      unfold d
      apply Finset.sum_pos _ Finset.univ_nonempty
      intro i _
      rw [hk]
      exact mul_pos (by exact_mod_cast hw i) (one_div_pos.mpr hb)
    exact hpos.ne' hzero
  have hr : ∀ᶠ u in 𝓝[>] c, c < u := self_mem_nhdsWithin
  have hnear := hevent.filter_mono (nhdsWithin_le_nhds (s := Ioi c))
  obtain ⟨t, ht, heq⟩ := (hr.and hnear).exists
  simp only [hzero,mul_zero,add_zero] at heq
  let Q (u : ℝ) := ∑ i, (w i : ℝ) * max (u-x i) 0
  let R (u : ℝ) := ∑ i, (w i : ℝ) * max (x i-u) 0
  let W := ∑ i, (w i : ℝ)
  have hwidth (u : ℝ) (hu : ell u = ell c) : -W/(a+b) + Q u/a^2 = 0 := by
    have hform (s : ℝ) : logLik w (1,u,s,b) x =
        -W*log (s+b) - W*log (Gamma (1+1/(1:ℝ))) - (Q u/s + R u/b) := by
      unfold logLik Q R W
      simp only [rpow_one, ← Finset.sum_neg_distrib, Finset.sum_mul, Finset.sum_div]
      rw [← Finset.sum_add_distrib, ← Finset.sum_sub_distrib, ← Finset.sum_sub_distrib]
      apply Finset.sum_congr rfl
      intro i _
      ring
    have hn := (((hasDerivAt_id a).add_const b).log (add_pos ha hb).ne').const_mul (-W)
    have h1 := hn.sub_const (W*log (Gamma (1+1/(1:ℝ))))
    have h2 := ((hasDerivAt_const a (Q u)).div (hasDerivAt_id a) ha.ne').add_const (R u/b)
    have hd : HasDerivAt (fun s ↦ logLik w (1,u,s,b) x) (-W/(a+b)+Q u/a^2) a := by
      simp_rw [hform]
      convert h1.sub h2 using 1
      · rfl
      · simp only [id_eq,one_mul,zero_mul,zero_sub,mul_one]; ring
    have hm : IsMaxOn (fun s ↦ logLik w (1,u,s,b) x) (Ioi 0) a := by
      intro s hs
      change logLik w (1,u,s,b) x ≤ ell u
      exact (hmax u s b hs hb).trans hu.ge
    exact (hm.isLocalMax (Ioi_mem_nhds ha)).hasDerivAt_eq_zero hd
  have he : Q t = Q c := by
    have h₁ := hwidth t heq
    have h₂ := hwidth c rfl
    exact (div_left_inj₀ (pow_ne_zero _ ha.ne')).mp (add_left_cancel (h₁.trans h₂.symm))
  have ht' : c < t := ht
  have hlt : Q c < Q t := by
    unfold Q
    apply Finset.sum_lt_sum
    · exact fun i _ ↦ mul_le_mul_of_nonneg_left (max_le_max (sub_le_sub_right ht'.le _) le_rfl)
        (Nat.cast_nonneg (w i))
    · obtain ⟨i,hi⟩ := hleft
      refine ⟨i,Finset.mem_univ _,?_⟩
      rw [max_eq_left (sub_nonneg.mpr hi.le),max_eq_left (sub_nonneg.mpr (hi.trans ht').le)]
      exact mul_lt_mul_of_pos_left (sub_lt_sub_right ht' _) (by exact_mod_cast hw i)
  exact hlt.ne he.symm

/-- The exact all-free SGED attainment decision in reciprocal coordinates,
with almost-everywhere exclusion of every finite co-winner of a
superunit winner. -/
theorem all_free_superunit {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let X := AE5Lomax.expanded w
    let D := SG4FreeWidth.domain none
    let C := SG4FreeWidth.limitDomain none
    let L := fun x ↦ SG4Chart.value (X x)
    let B := fun x ↦ sSup (SG4Envelope.faceHeights D C (SG4FreeWidth.face (X x)))
    (∀ x, ((∃ c, (∀ i, X x i = c) ∧ Tendsto (fun u : ℝ ↦ L x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn (L x) D p) ∨
      ((∃ i j, x i ≠ x j) ∧ IsLUB (SG4Envelope.faceHeights D C (SG4FreeWidth.face (X x))) (B x) ∧
        ((∃ p ∈ D, IsMaxOn (L x) D p) ↔ ∃ p ∈ D, B x ≤ L x p) ∧
        ((¬ ∃ p ∈ D, IsMaxOn (L x) D p) → IsLUB (L x '' D) (B x) ∧
          ∀ (p : ℕ → SG4Chart.Chart) b, Tendsto p atTop (𝓝 b) →
            (∀ j, p j ∈ D) → Tendsto (L x ∘ p) atTop (𝓝 (B x)) →
              b ∈ C \ D ∧ SG4FreeWidth.face (X x) b = B x)))) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ D, ∀ q ∈ D, IsMaxOn (L x) D p → IsMaxOn (L x) D q →
        p.2.2.1 < 1 → p = q) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x
    have h := SG4FreeWidth.allFree_criterion_failure hN (AE5Lomax.expanded w x)
    dsimp only at h
    rwa [AE6Counts.nonconstant_expanded_iff hw x] at h
  · intro h4
    let A := momentDomain univ univ univ univ
    let B := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    have hA : IsLocallyClosed A := by
      have he : A = Ioi 1 ×ˢ ((univ : Set ℝ) ×ˢ Ioi 0 ×ˢ Ioi 0) := by
        ext r
        simp [A,momentDomain]
      rw [he]
      exact (isOpen_Ioi.prod (isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioi))).isLocallyClosed
    have hA' (p : Parameter) (hp : p ∈ A) : 1 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 :=
      ⟨hp.1,hp.2.1,hp.2.2.1⟩
    have hB : IsLocallyClosed B := (isOpen_Ioi.prod isOpen_Ioi).isLocallyClosed
    filter_upwards [AE4SGED.superunit_ae_unique_with_holds w hw h4 univ univ univ
      isClosed_univ isClosed_univ isClosed_univ,
      superunit_unit_knot_separation w hw h4 A hA hA' B hB (fun _ h ↦ h)]
      with x hx hmix hi p hp q hq hmp hmq hpt
    let D := SG4FreeWidth.domain none
    let Y := AE5Lomax.expanded w x
    have compare (r : SG4Chart.Chart) (hr : r ∈ D)
        (hm : IsMaxOn (SG4Chart.value Y) D r)
        (v : Parameter) (hv : 1 ≤ v.1) (ha : 0 < v.2.2.1) (hb : 0 < v.2.2.2) :
        logLik w v x ≤ logLik w (widthParam r) x := by
      have ht := reciprocal_domain hv ha hb
      have ht' : reciprocalParam v ∈ D := ⟨ht, fun m (h : (none : Option ℝ) = some m) ↦ by cases h⟩
      have hj := (isMaxOn_iff.mp hm) (reciprocalParam v) ht'
      rw [reciprocal_height w x ht, reciprocal_height w x hr.1, reciprocal_right ha hb] at hj
      exact exp_le_exp.mp hj
    have maxA (r : SG4Chart.Chart) (hr : r ∈ D)
        (hm : IsMaxOn (SG4Chart.value Y) D r) : IsMaxOn (fun u ↦ logLik w u x) A (widthParam r) := by
      intro v hv
      exact compare r hr hm v hv.1.le hv.2.1 hv.2.2.1
    rcases hq.1.2.2.1.2.lt_or_eq with hqt | hqt
    · have he := hx hi (widthParam p) (width_domain hp.1 hpt)
        (widthParam q) (width_domain hq.1 hqt) (maxA p hp hmp) (maxA q hq hmq)
      simpa only [reciprocal_left hp.1.2.1, reciprocal_left hq.1.2.1] using
        congrArg reciprocalParam he
    · let a := (widthParam q).2.2.1
      let b := (widthParam q).2.2.2
      let c := q.1
      have ha : 0 < a := mul_pos hq.1.2.1 (half_pos (sub_pos.mpr hq.1.2.2.2.2))
      have hb : 0 < b := mul_pos hq.1.2.1 (half_pos (by linarith [hq.1.2.2.2.1]))
      have hshape : widthParam q = (1,c,a,b) := by
        refine Prod.ext ?_ rfl
        change 1/q.2.2.1 = 1
        rw [hqt,div_one]
      have hunit (u a' b' : ℝ) (ha' : 0 < a') (hb' : 0 < b') :
          logLik w (1,u,a',b') x ≤ logLik w (1,c,a,b) x := by
        rw [← hshape]
        exact compare q hq hmq (1,u,a',b') le_rfl ha' hb'
      obtain ⟨j,hj⟩ := unit_knot w hw hn x ha hb hunit
      have hmax : IsMaxOn (fun uv : ℝ × ℝ ↦ logLik w (1, x j, uv.1, uv.2) x) B (a,b) := by
        intro uv huv
        exact hj ▸ hunit c uv.1 uv.2 huv.1 huv.2
      have he : SG4Chart.value Y p = SG4Chart.value Y q :=
        le_antisymm ((isMaxOn_iff.mp hmq) p hp) ((isMaxOn_iff.mp hmp) q hq)
      rw [reciprocal_height w x hp.1,reciprocal_height w x hq.1,hshape,hj] at he
      exact False.elim ((hmix hi (widthParam p) (width_domain hp.1 hpt) (maxA p hp hmp)
        j (a,b) ⟨ha,hb⟩ hmax) (exp_injective he))

end

end UnivariateML.AE13SGED

end
