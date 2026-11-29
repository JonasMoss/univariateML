module

public import UnivariateML.Family.BW1HeldCells
public import UnivariateML.Family.BW1HeldEndpoints
public import UnivariateML.Family.BW1HeldCover
public import UnivariateML.Family.BW1HeldCurvature
public import UnivariateML.Family.AE9Burr

import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.whitespace false
set_option linter.style.longLine false

@[expose] public section

open Real Set Filter MeasureTheory
open UnivariateML.BW1HeldPower

namespace UnivariateML.BW1HeldExact

noncomputable section

private theorem fit_mem {c : ℝ} (_hc : 0 < c) (r t : ℝ) :
    fit c r t ∈ Lomax.domain :=
  ⟨(Lomax.shape_profile (by decide) (fun i ↦ exp_pos (logData r i)) (exp_pos t)).1,
    exp_pos _⟩

private theorem fit_gap {c : ℝ} (hc : 0 < c) (r t : ℝ) :
    let x := sample c r
    let p := fit c r t
    Transfer.Burr.logLik x c p.1 p.2 - Transfer.Burr.bestWeibull x c = 4*profile r t := by
  intro x p
  have hx (i : Fin 4) : 0 < x i := exp_pos _
  have hrate : Transfer.Burr.rate c (fit c r t).2 = exp t := fit_rate hc t
  rw [Transfer.Burr.logLik_transfer hx c p.1 (fit_mem hc r t).2,
    Transfer.Burr.bestWeibull, powered_sample hc r, hrate]
  have H := lomax_gap r t
  change Lomax.logLik (poweredData r) (Lomax.shape (poweredData r) (exp t)) (exp t) + _ -
    (Lomax.bestExp (poweredData r) + _) = _
  linarith only [H]

private theorem project_winner {c r : ℝ} (hc : 0 < c) {p : ℝ × ℝ}
    (hp : p ∈ Lomax.domain)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ Transfer.Burr.logLik (sample c r) c q.1 q.2) Lomax.domain p) :
    ∃ t : ℝ, p = fit c r t ∧ IsMaxOn (profile r) univ t := by
  let x := sample c r
  let y := poweredData r
  let t := log (Transfer.Burr.rate c p.2)
  have hx (i : Fin 4) : 0 < x i := exp_pos _
  have hy (i : Fin 4) : 0 < y i := exp_pos _
  have ht : exp t = Transfer.Burr.rate c p.2 :=
    exp_log (inv_pos.mpr (rpow_pos_of_pos hp.2 c))
  have hps : (fit c r t).2 = p.2 := by
    change exp (-log ((p.2^c)⁻¹)/c) = p.2
    rw [log_inv, log_rpow hp.2, neg_neg, mul_div_cancel_left₀ _ hc.ne', exp_log hp.2]
  have hf := Lomax.shape_profile (by decide) hy (exp_pos t)
  have hK : p.1 = Lomax.shape y (exp t) := by
    by_contra hne
    have hv := hf.2 p.1 hp.1 hne
    have H := hm (fit_mem hc r t)
    change Transfer.Burr.logLik x c (fit c r t).1 (fit c r t).2 ≤
      Transfer.Burr.logLik x c p.1 p.2 at H
    rw [hps, Transfer.Burr.logLik_transfer hx c _ hp.2,
      Transfer.Burr.logLik_transfer hx c _ hp.2, powered_sample hc r, ← ht] at H
    exact hv.not_ge (le_of_add_le_add_right H)
  have he : p = fit c r t := Prod.ext hK hps.symm
  refine ⟨t,he,?_⟩
  intro v _
  have H := hm (fit_mem hc r v)
  change Transfer.Burr.logLik x c (fit c r v).1 (fit c r v).2 ≤
    Transfer.Burr.logLik x c p.1 p.2 at H
  rw [he] at H
  change profile r v ≤ profile r t
  linarith only [H,fit_gap hc r v,fit_gap hc r t]

private theorem global_in_bands {r t : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100))
    (hm : IsMaxOn (profile r) univ t) : t ∈ leftBand ∪ rightBand := by
  have h := (BW1HeldCells.uniform_witness r hr).trans_le
    (hm (show (-453/100 : ℝ) ∈ univ from mem_univ _))
  have ht : t ∈ Icc (-16 : ℝ) 16 := by
    constructor
    · by_contra! hL
      linarith only [h,left_tail (hr.2.trans (by norm_num)) hL.le]
    · by_contra! hR
      linarith only [h,right_tail hr hR.le]
  by_contra hn
  obtain ⟨v,_,hv⟩ := BW1HeldCover.compact_loses hr ht hn
  exact hv.not_ge (hm (mem_univ v))

private theorem max_score_zero {r t : ℝ} (h : IsMaxOn (profile r) univ t) :
    score r t = 0 := by
  have H := (h.isLocalMax (by simp)).deriv_eq_zero
  rw [(profile_score r t).deriv] at H
  exact (div_eq_zero_iff.mp H).resolve_right (G_pos r t).ne'

/-- The exact powered four-level sample at the unique crossing has
precisely two physical Burr maximizers and exceeds its Weibull face. -/
theorem four_level_exact {c : ℝ} (hc : 0 < c) :
    ∃! r : ℝ, r ∈ Ioo (599/100 : ℝ) (602/100) ∧
      bandHeight leftBand r = bandHeight rightBand r ∧
      ∃ t ∈ leftBand, ∃ v ∈ rightBand,
        let x := sample c r
        let p := fit c r t
        let q := fit c r v
        let L := fun z : ℝ × ℝ ↦ Transfer.Burr.logLik x c z.1 z.2
        p ≠ q ∧ {z ∈ Lomax.domain | IsMaxOn L Lomax.domain z} = {p,q} ∧
        Transfer.Burr.bestWeibull x c < L p := by
  have hrOrder : bandHeight leftBand (602/100) < bandHeight rightBand (602/100) := by
    rw [show (602/100 : ℝ) = 301/50 by norm_num]
    exact BW1HeldEndpoints.right_order
  obtain ⟨r,⟨hr,he,t,ht,v,hv,hmt,hmv,hgap⟩,_⟩ :=
    profile_crossing_of_comparisons BW1HeldEndpoints.left_order hrOrder
      BW1HeldCells.height_difference_strict BW1HeldCells.uniform_witness
      (fun _ hr _ ht h ↦ Or.inr (by
        obtain ⟨w,_,hw⟩ := BW1HeldCover.compact_loses hr ht h
        exact ⟨w,hw⟩))
  have hr' := Ioo_subset_Icc_self hr
  have hne : fit c r t ≠ fit c r v := by
    intro H
    have H' := exp_injective (congrArg Prod.snd H)
    change -t/c = -v/c at H'
    have ht' : t ≤ -450/100 := ht.2
    have hv' : -139/100 ≤ v := hv.1
    field_simp [hc.ne'] at H'
    linarith
  obtain ⟨hp,hpmax,hpgap⟩ := lift_profile hc hmt
  obtain ⟨hq,hqmax,_⟩ := lift_profile hc hmv
  refine ⟨r,⟨hr,he,t,ht,v,hv,hne,?_,?_⟩,?_⟩
  · ext p
    simp only [mem_ofPred_eq,mem_insert_iff,mem_singleton_iff]
    constructor
    · rintro ⟨hp',hm⟩
      obtain ⟨w,hw,hglobal⟩ := project_winner hc hp' hm
      rcases global_in_bands hr' hglobal with hL | hR
      · exact Or.inl (hw.trans (congrArg (fit c r)
          (BW1HeldCurvature.left_root_unique hr' w hL t ht
            (max_score_zero hglobal) (max_score_zero hmt))))
      · exact Or.inr (hw.trans (congrArg (fit c r)
          (BW1HeldCurvature.right_root_unique hr' w hR v hv
            (max_score_zero hglobal) (max_score_zero hmv))))
    · rintro (rfl | rfl)
      · exact ⟨hp,hpmax⟩
      · exact ⟨hq,hqmax⟩
  · linarith only [hpgap,hgap]
  · intro r' hr''
    apply BW1HeldCells.height_difference_strict.injOn (Ioo_subset_Icc_self hr''.1) hr'
    change bandHeight rightBand r' - bandHeight leftBand r' =
      bandHeight rightBand r - bandHeight leftBand r
    rw [hr''.2.1,he,sub_self,sub_self]

/-- On each fixed-count stratum, use precisely the observed coordinates.
The pointwise conclusion applies to two distinct observed levels. -/
def HeldPowerUniqueness (c : ℝ) : Prop :=
  ∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
    let S := Lomax.domain
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ) ↦
      Transfer.Burr.logLik (AE5Lomax.expanded w x) c p.1 p.2
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      (∃ p ∈ S, IsMaxOn (L x) S p) → ∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ∧
    (∀ x, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      (∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
      (∃ p ∈ S, IsMaxOn (L x) S p) → ∃! p, p ∈ S ∧ IsMaxOn (L x) S p)

/-- Held-power Burr is unique almost everywhere on its nonconstant
count strata and everywhere on attained two-level samples. The 21-point
unit-power and the four-level exact samples both have precisely two winners. -/
theorem burr_held_shape2 {c : ℝ} (hc : 0 < c) :
    HeldPowerUniqueness c ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹,
      let x : Fin 21 → ℝ := fun i ↦ if i.val = 0 then a else if i.val ≤ 10 then 1 else 100
      let L := fun p : ℝ × ℝ ↦ Transfer.Burr.logLik x 1 p.1 p.2
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ Lomax.domain | IsMaxOn L Lomax.domain v} = {p,q}) ∧
    (∃! r : ℝ, r ∈ Ioo (599/100 : ℝ) (602/100) ∧
      bandHeight leftBand r = bandHeight rightBand r ∧
      ∃ t ∈ leftBand, ∃ v ∈ rightBand,
        let x := sample c r
        let p := fit c r t
        let q := fit c r v
        let L := fun z : ℝ × ℝ ↦ Transfer.Burr.logLik x c z.1 z.2
        p ≠ q ∧ {z ∈ Lomax.domain | IsMaxOn L Lomax.domain z} = {p,q} ∧
        Transfer.Burr.bestWeibull x c < L p) := by
  refine ⟨?_,(AE9Burr.burr_held_power (fun _ : Fin 1 ↦ 1) (fun _ ↦ by decide)
    (by decide) hc).2.2,four_level_exact hc⟩
  intro n w hw S L
  by_cases hn : 0 < n
  · have H := AE9Burr.burr_held_power w hw hn hc
    refine ⟨?_,fun x hx _ ↦ (H.1 x hx).2⟩
    filter_upwards [H.2.1] with x Hx hx hne hm
    exact (Hx hx hne).1.mpr hm
  · obtain rfl : n = 0 := Nat.eq_zero_of_not_pos hn
    constructor
    · filter_upwards with x hx hne
      obtain ⟨i,_,_⟩ := hne
      exact i.elim0
    · rintro x hx ⟨i,_,_⟩
      exact i.elim0

end

end UnivariateML.BW1HeldExact

end
