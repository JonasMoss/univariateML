module

public import UnivariateML.Family.AE1GED
public import UnivariateML.Family.AE4GED
public import UnivariateML.Family.AE13SGED
public import UnivariateML.Family.TwoPiece2GED
public import UnivariateML.Family.TP3GEDSd
public import UnivariateML.Generic.AE6Counts

import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Tactic.Ring

set_option linter.style.header false
set_option maxHeartbeats 900000

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology

namespace UnivariateML.AE13GED

open TwoPieceGED

noncomputable section

private theorem expanded_kernel {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (m : ℝ) (p : ℝ × ℝ) :
    kernelLogLik p.1 (AE5Lomax.expanded w x) m p.2 = AE1GED.logLik w m p x := by
  let N := Fintype.card (Σ i, Fin (w i))
  let c := log (2*p.2*Gamma (1+1/p.1))
  have hN : (∑ _ : Fin N, -c) = -(N : ℝ)*c := by
    simp [nsmul_eq_mul,neg_mul]
  rw [kernelLogLik]
  change -(N : ℝ)*c - (∑ j : Fin N, (|AE5Lomax.expanded w x j-m|/p.2)^p.1) = _
  rw [← hN, ← Finset.sum_sub_distrib,
    AE6Counts.sum_expanded w x (fun y ↦ -c-(|y-m|/p.2)^p.1), AE1GED.logLik]

/-- The centered uniform comparison and finite attainment agree with the
weighted finite uniqueness statement on the very same expanded sample. -/
theorem held_mean {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) (m : ℝ) :
    let X := AE5Lomax.expanded w
    let N := Fintype.card (Σ i, Fin (w i))
    let D := Ici (1 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ kernelLogLik p.1 (X x) m p.2
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let F := fun x p ↦ freeSdProfile (X x) (p,m)
    let C := fun x ↦ {p ∈ Icc 1 (uniformCutoff N) |
      p = 1 ∨ p = uniformCutoff N ∨ deriv (F x) p = 0}
    (∀ x, ((∀ i, x i = m) → ¬ BddAbove (L x '' D) ∧ ¬ ∃ p, M x p) ∧
      ((∃ i, x i ≠ m) → BddAbove (L x '' D) ∧
        ∃ i : Fin N, (∀ j, |X x j-m| ≤ |X x i-m|) ∧
          let H := -(N : ℝ)*log (2*|X x i-m|)
          DifferentiableOn ℝ (F x) (Ioi 0) ∧
          ((∃ p, M x p) ↔ ∃ p ∈ C x, H ≤ F x p) ∧
          ((∀ p ∈ C x, F x p < H) → IsLUB (L x '' D) H))) ∧
    (2 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, M x p → M x q → p = q) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x
    let Y := AE5Lomax.expanded w x
    let D := Ici (1 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L (p : ℝ × ℝ) := kernelLogLik p.1 Y m p.2
    have hV : freeSdValues Y ({m} : Set ℝ) = L '' D := by
      ext z
      constructor
      · rintro ⟨p,u,b,hp,hu,hb,rfl⟩
        have he : u = m := hu
        subst u
        exact ⟨(p,b),⟨hp,hb⟩,rfl⟩
      · rintro ⟨p,hp,rfl⟩
        exact ⟨p.1,m,p.2,hp.1,rfl,hp.2,rfl⟩
    have hmax : (∃ z, IsGreatest (L '' D) z) ↔ ∃ p ∈ D, IsMaxOn L D p := by
      constructor
      · rintro ⟨_,⟨p,hp,rfl⟩,hm⟩
        exact ⟨p,hp,fun q hq ↦ hm ⟨q,hq,rfl⟩⟩
      · rintro ⟨p,hp,hm⟩
        refine ⟨L p,⟨p,hp,rfl⟩,?_⟩
        rintro z ⟨q,hq,he⟩
        rw [← he]
        exact (isMaxOn_iff.mp hm) q hq
    have h := TwoPiece2GED.heldMean_criterion_failure hN Y m
    rw [hV] at h
    refine ⟨?_, ?_⟩
    · intro hx
      have hu := h.1 (fun i ↦ hx _)
      exact ⟨hu, fun ⟨_,hp,hm⟩ ↦ hu ⟨_, (hm.isLUB hp).1⟩⟩
    · intro hx
      obtain ⟨hb,i,hi,hd,hc,hf⟩ := h.2 ((AE6Counts.exists_expanded_iff hw x (· ≠ m)).mpr hx)
      exact ⟨hb,i,hi,hd,hmax.symm.trans hc,hf⟩
  · intro h2
    filter_upwards [AE1GED.held_mean_ae_unique w hw m h2] with x hx p q hp hq
    exact hx p q hp.1 hq.1
      (fun r hr ↦ by simpa only [expanded_kernel] using hp.2 hr)
      (fun r hr ↦ by simpa only [expanded_kernel] using hq.2 hr)

private theorem factor_pos {p : ℝ} (hp : 0 < p) : 0 < Ged.sdFactor p := by
  unfold Ged.sdFactor
  exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (div_pos (by norm_num) hp))
    (Gamma_pos_of_pos (one_div_pos.mpr hp)))

private theorem expanded_sd {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) (m : ℝ)
    {s p : ℝ} (hs : 0 < s) (hp : 0 < p) :
    Ged.logLik p (AE5Lomax.expanded w x) (m,s) = AE1GED.heldSdLogLik w m s p x := by
  have hb := div_pos hs (factor_pos hp)
  have h := kernelLogLik_eq hp hb (AE5Lomax.expanded w x) m
  rw [div_mul_cancel₀ s (factor_pos hp).ne'] at h
  rw [← h]
  exact expanded_kernel w x m (p,s/Ged.sdFactor p)

private def reflected {n : ℕ} (x : Fin n → ℝ) (m : ℝ) : Fin (n+n) → ℝ :=
  Fin.addCases x (fun i ↦ 2*m-x i)

private theorem midpoint_abs_power {p a b : ℝ} (hp : 1 ≤ p) :
    2 * |(a+b)/2| ^ p ≤ |a|^p + |b|^p := by
  have hx : |(a+b)/2| ≤ (|a|+|b|)/2 := by
    rw [abs_div, abs_of_pos (by norm_num : (0 : ℝ) < 2)]
    exact div_le_div_of_nonneg_right (abs_add_le _ _) (by norm_num)
  have h := (convexOn_rpow hp).2 (abs_nonneg a) (abs_nonneg b)
    (show (0 : ℝ) ≤ 1/2 by norm_num) (show (0 : ℝ) ≤ 1/2 by norm_num)
    (show (1 : ℝ)/2+1/2=1 by norm_num)
  simp only [smul_eq_mul] at h
  rw [show 1/2*|a|+1/2*|b| = (|a|+|b|)/2 by ring] at h
  linarith [le_trans (rpow_le_rpow (abs_nonneg _) hx (zero_le_one.trans hp)) h]

private theorem reflected_kernel {n : ℕ} (x : Fin n → ℝ) (m u : ℝ)
    {p b : ℝ} (hp : 1 ≤ p) (hb : 0 < b) :
    kernelLogLik p (reflected x m) u b ≤ 2 * kernelLogLik p x m b ∧
    kernelLogLik p (reflected x m) m b = 2 * kernelLogLik p x m b := by
  have hh (i : Fin n) :
      2*(|x i-m|/b)^p ≤ (|x i-u|/b)^p + (|2*m-x i-u|/b)^p := by
    have h := midpoint_abs_power (a := (x i-u)/b) (b := (x i+u-2*m)/b) hp
    rw [show ((x i-u)/b+(x i+u-2*m)/b)/2 = (x i-m)/b by ring,
      abs_div, abs_div, abs_div, abs_of_pos hb,
      show x i+u-2*m = -(2*m-x i-u) by ring, abs_neg] at h
    exact h
  have hsum := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hh i)
  simp only [Finset.sum_add_distrib, ← Finset.mul_sum] at hsum
  constructor
  · unfold kernelLogLik reflected
    rw [Fin.sum_univ_add]
    simp only [Fin.addCases_left, Fin.addCases_right, Nat.cast_add]
    linarith
  · unfold kernelLogLik reflected
    rw [Fin.sum_univ_add]
    simp only [Fin.addCases_left, Fin.addCases_right, Nat.cast_add,
      show ∀ z : ℝ, 2*m-z-m = -(z-m) by intro z; ring, abs_neg]
    ring

/-- Reflection transfers the exact held-sd uniform-contact decision to
held mean and sd, while the original counts retain their own level measure. -/
theorem held_mean_sd {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let X := AE5Lomax.expanded w
    let L := fun x p ↦ Ged.logLik p (X x) (m,s)
    let M := fun x p ↦ p ∈ Ici (1 : ℝ) ∧ IsMaxOn (L x) (Ici 1) p
    (∀ x, ∃ r : ℝ, (∀ i, |X x i-m| ≤ r) ∧ (∃ i, |X x i-m| = r) ∧
      ((∃ p, M x p) ↔ r ≠ sqrt 3*s ∨
        (r = sqrt 3*s ∧ ∃ p ∈ Ici (1 : ℝ),
          TP3GEDSd.contactHeight (Fin.addCases (X x) (fun i ↦ 2*m-X x i))
            s (m-r) (m+r) ≤ exp (2 * L x p)))) ∧
    (2 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, M x p → M x q → p = q) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x
    let Y := AE5Lomax.expanded w x
    let Z := reflected Y m
    have hNZ : 0 < Fintype.card (Σ i, Fin (w i)) + Fintype.card (Σ i, Fin (w i)) := by omega
    let F := TP3GEDSd.height Z s
    let D := Ioc (0 : ℝ) 1 ×ˢ (univ : Set ℝ)
    let L (p : ℝ) := Ged.logLik p Y (m,s)
    have hcomparison {t u : ℝ} (ht : t ∈ Ioc (0 : ℝ) 1) :
        F (t,u) ≤ exp (2 * L (1/t)) ∧ F (t,m) = exp (2 * L (1/t)) := by
      have hp : 1 ≤ 1/t := (le_div_iff₀ ht.1).mpr (by simpa using ht.2)
      let p := 1/t
      let b := s / Ged.sdFactor p
      have hp' : 0 < p := zero_lt_one.trans_le hp
      have hb : 0 < b := div_pos hs (factor_pos hp')
      have hscale : b * Ged.sdFactor p = s := div_mul_cancel₀ _ (factor_pos hp').ne'
      have hY := kernelLogLik_eq hp' hb Y m
      have hZ := kernelLogLik_eq hp' hb Z u
      have hM := kernelLogLik_eq hp' hb Z m
      rw [hscale] at hY hZ hM
      obtain ⟨h₁,h₂⟩ := reflected_kernel Y m u hp hb
      rw [hY,hZ] at h₁
      rw [hY,hM] at h₂
      dsimp only [F]
      rw [TP3GEDSd.height_eq_exp_logLik Z u hs ht.1,
        TP3GEDSd.height_eq_exp_logLik Z m hs ht.1]
      exact ⟨exp_le_exp.mpr h₁, congrArg exp h₂⟩
    have hrep {p : ℝ} (hp : p ∈ Ici (1 : ℝ)) : 1/p ∈ Ioc (0 : ℝ) 1 := by
      have hpos := zero_lt_one.trans_le hp
      exact ⟨one_div_pos.mpr hpos, (div_le_iff₀ hpos).mpr (by simpa using hp)⟩
    have hdec {t : ℝ} (ht : t ∈ Ioc (0 : ℝ) 1) : 1/t ∈ Ici (1 : ℝ) :=
      (le_div_iff₀ ht.1).mpr (by simpa using ht.2)
    have hAtt : (∃ v ∈ D, IsMaxOn F D v) ↔ ∃ p ∈ Ici (1 : ℝ), IsMaxOn L (Ici 1) p := by
      constructor
      · rintro ⟨⟨t,u⟩,hv,hm⟩
        refine ⟨1/t,hdec hv.1,fun p hp ↦ ?_⟩
        have he := (hcomparison (u := m) (hrep hp)).2
        rw [one_div_one_div] at he
        have hle := (hm (show (1/p,m) ∈ D from ⟨hrep hp,mem_univ _⟩)).trans
          (hcomparison hv.1).1
        rw [he] at hle
        exact (mul_le_mul_iff_right₀ (by norm_num : (0 : ℝ) < 2)).mp (exp_le_exp.mp hle)
      · rintro ⟨p,hp,hm⟩
        refine ⟨(1/p,m),⟨hrep hp,mem_univ _⟩,fun q hq ↦ ?_⟩
        have he := (hcomparison (u := m) (hrep hp)).2
        rw [one_div_one_div] at he
        change F q ≤ F (1/p,m)
        rw [he]
        exact ((hcomparison hq.1).1).trans
          (exp_le_exp.mpr (mul_le_mul_of_nonneg_left (hm (hdec hq.1)) (by norm_num)))
    let j : Fin (Fintype.card (Σ i, Fin (w i))) := ⟨0,hN⟩
    obtain ⟨k,_,hk⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |Y i-m|)
      ⟨j,Finset.mem_univ j⟩
    let r := |Y k-m|
    have hr (i : Fin (Fintype.card (Σ i, Fin (w i)))) : |Y i-m| ≤ r :=
      hk i (Finset.mem_univ i)
    have hrange (i : Fin _) : Z i ∈ Icc (m-r) (m+r) := by
      induction i using Fin.addCases with
      | left i =>
        have hh := abs_le.mp (hr i)
        simp only [Z, reflected, Fin.addCases_left]
        exact ⟨by linarith [hh.1], by linarith [hh.2]⟩
      | right i =>
        have hh := abs_le.mp (hr i)
        simp only [Z, reflected, Fin.addCases_right]
        exact ⟨by linarith [hh.2], by linarith [hh.1]⟩
    have hends : (∃ i, Z i = m-r) ∧ ∃ i, Z i = m+r := by
      rcases le_or_gt m (Y k) with hk' | hk'
      · have h := abs_of_nonneg (sub_nonneg.mpr hk')
        refine ⟨⟨Fin.natAdd _ k,?_⟩,⟨Fin.castAdd _ k,?_⟩⟩ <;>
          simp only [Z,reflected,Fin.addCases_left,Fin.addCases_right,r,h] <;> ring
      · have h := abs_of_neg (sub_neg.mpr hk')
        refine ⟨⟨Fin.castAdd _ k,?_⟩,⟨Fin.natAdd _ k,?_⟩⟩ <;>
          simp only [Z,reflected,Fin.addCases_left,Fin.addCases_right,r,h] <;> ring
    obtain ⟨a,b,hab,⟨ia,hia⟩,⟨ib,hib⟩,hc⟩ := TP3GEDSd.criterion hNZ Z hs
    have ha : a = m-r := by
      obtain ⟨i,hi⟩ := hends.1
      exact le_antisymm (hi ▸ (hab i).1) (hia ▸ (hrange ia).1)
    have hb : b = m+r := by
      obtain ⟨i,hi⟩ := hends.2
      exact le_antisymm (hib ▸ (hrange ib).2) (hi ▸ (hab i).2)
    dsimp only at hc
    rw [ha,hb,show (m+r-(m-r))/2 = r by ring] at hc
    refine ⟨r,hr,⟨k,rfl⟩,hAtt.symm.trans (hc.trans ?_)⟩
    apply or_congr_right
    apply and_congr_right
    intro _
    constructor
    · rintro ⟨q,hq,hv⟩
      exact ⟨1/q.1,hdec hq.1,hv.trans (hcomparison hq.1).1⟩
    · rintro ⟨p,hp,hv⟩
      refine ⟨(1/p,m),⟨hrep hp,mem_univ _⟩,?_⟩
      have he := (hcomparison (u := m) (hrep hp)).2
      change TP3GEDSd.contactHeight Z s (m-r) (m+r) ≤ F (1/p,m)
      rw [he,one_div_one_div]
      exact hv
  · intro h2
    filter_upwards [AE1GED.held_mean_sd_ae_unique w hw m s hs h2] with x hx p q hp hq
    have pull (p : ℝ) (hp : 1 ≤ p)
        (hm : IsMaxOn (fun r ↦ Ged.logLik r (AE5Lomax.expanded w x) (m,s)) (Ici 1) p) :
        IsMaxOn (fun a ↦ AE1GED.heldSdLogLik w m s a x) (Ici 1) p := by
      rw [isMaxOn_iff]
      intro r hr
      rw [← expanded_sd w x m hs (zero_lt_one.trans_le hr),
        ← expanded_sd w x m hs (zero_lt_one.trans_le hp)]
      exact (isMaxOn_iff.mp hm) r hr
    exact hx p q hp.1 hq.1 (pull p hp.1 hp.2) (pull q hq.1 hq.2)

private theorem superunit_domain_locallyClosed (V : Set ℝ) (hV : IsClosed V) :
    IsLocallyClosed (AE4GED.domain V) := by
  let O : Set AE4SGED.Parameter := Ioi 1 ×ˢ (univ ×ˢ Ioi 0 ×ˢ univ)
  have hO : IsOpen O := isOpen_Ioi.prod (isOpen_univ.prod (isOpen_Ioi.prod isOpen_univ))
  have hp (p : O) : 0 < p.val.1 := zero_lt_one.trans p.property.1
  have hpc : Continuous (fun p : O ↦ p.val.1) := by fun_prop
  have hl : Continuous (fun p : O ↦ p.val.2.2.1) := by fun_prop
  have hr : Continuous (fun p : O ↦ p.val.2.2.2) := by fun_prop
  have hγ (c : ℝ) (hc : 0 < c) : Continuous (fun p : O ↦ Gamma (c/p.val.1)) := by
    have hh := (continuous_const (y := c)).div hpc (fun p ↦ (hp p).ne')
    rw [continuous_iff_continuousAt]
    intro p
    exact (differentiableAt_Gamma (fun m ↦ by
      have hm : 0 ≤ (m : ℝ) := Nat.cast_nonneg m
      have hpos := div_pos hc (hp p)
      linarith)).continuousAt.comp hh.continuousAt
  let v (p : O) := (p.val.2.2.1)^2 * (Gamma (3/p.val.1)/Gamma (1/p.val.1))
  have hv : Continuous v := (hl.pow 2).mul ((hγ 3 (by norm_num)).div (hγ 1 one_pos)
    (fun p ↦ (Gamma_pos_of_pos (one_div_pos.mpr (hp p))).ne'))
  let C : Set O := {p | p.val.2.2.1 = p.val.2.2.2 ∧ v p ∈ V}
  have hC : IsClosed C := (isClosed_eq hl hr).inter (hV.preimage hv)
  obtain ⟨F,hF,hEq⟩ := isClosed_induced_iff.mp hC
  have he : AE4GED.domain V = O ∩ F := by
    ext p
    constructor
    · intro h
      have ho : p ∈ O := ⟨h.1,mem_univ _,h.2.1,mem_univ _⟩
      have hc : (⟨p,ho⟩ : O) ∈ C := h.2.2
      rw [← hEq] at hc
      exact ⟨ho,hc⟩
    · rintro ⟨ho,hf⟩
      have hc : (⟨p,ho⟩ : O) ∈ Subtype.val ⁻¹' F := hf
      rw [hEq] at hc
      exact ⟨ho.1,ho.2.2.1,hc⟩
  exact he ▸ hO.isLocallyClosed.inter hF.isLocallyClosed

private def kernelParam (p : ℝ × ℝ × ℝ) : AE4SGED.Parameter :=
  (p.1, p.2.1, p.2.2/Ged.sdFactor p.1, p.2.2/Ged.sdFactor p.1)

private theorem kernelParam_inj {p q : ℝ × ℝ × ℝ} (hp : 0 < p.1)
    (h : kernelParam p = kernelParam q) : p = q := by
  have h₁ := congrArg Prod.fst h
  have h₂ := congrArg (fun r : AE4SGED.Parameter ↦ r.2.1) h
  have h₃ := congrArg (fun r : AE4SGED.Parameter ↦ r.2.2.1) h
  change p.1 = q.1 at h₁
  change p.2.2/Ged.sdFactor p.1 = q.2.2/Ged.sdFactor q.1 at h₃
  rw [← h₁] at h₃
  exact Prod.ext h₁ (Prod.ext h₂ ((div_left_inj₀ (factor_pos hp).ne').mp h₃))

private theorem kernel_variance {p s : ℝ} (hp : 0 < p) :
    (s/Ged.sdFactor p)^2 * (Gamma (3/p)/Gamma (1/p)) = s^2 := by
  have h := sq_sqrt (show 0 ≤ Gamma (3/p)/Gamma (1/p) from
    (div_pos (Gamma_pos_of_pos (div_pos (by norm_num) hp))
      (Gamma_pos_of_pos (one_div_pos.mpr hp))).le)
  change (Ged.sdFactor p)^2 = _ at h
  rw [← h, div_pow, div_mul_cancel₀ _ (pow_ne_zero _ (factor_pos hp).ne')]

private theorem symmetric_logLik {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    {p m b : ℝ} (hp : 0 < p) (hb : 0 < b) :
    AE4SGED.logLik w (p,m,b,b) x = kernelLogLik p (AE5Lomax.expanded w x) m b := by
  rw [expanded_kernel w x m (p,b), AE4SGED.logLik, AE1GED.logLik]
  apply Finset.sum_congr rfl
  intro i _
  have hΓ : 0 < Gamma (1+1/p) := Gamma_pos_of_pos (by positivity)
  rw [log_mul (mul_pos (by norm_num) hb).ne' hΓ.ne', show 2 * b = b + b by ring]
  rcases le_or_gt m (x i) with hi | hi
  · simp [max_eq_right (sub_nonpos.mpr hi), max_eq_left (sub_nonneg.mpr hi),
      abs_of_nonneg (sub_nonneg.mpr hi), zero_rpow hp.ne'] <;> (left; ring)
  · simp [max_eq_left (sub_nonneg.mpr hi.le), max_eq_right (sub_nonpos.mpr hi.le),
      abs_of_neg (sub_neg.mpr hi), neg_sub, zero_rpow hp.ne'] <;> (left; ring)

private theorem kernelParam_likelihood {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    {p : ℝ × ℝ × ℝ} (hp : 0 < p.1) (hs : 0 < p.2.2) :
    AE4SGED.logLik w (kernelParam p) x =
      Ged.logLik p.1 (AE5Lomax.expanded w x) (p.2.1,p.2.2) := by
  have hb := div_pos hs (factor_pos hp)
  unfold kernelParam
  rw [symmetric_logLik w x hp hb, kernelLogLik_eq hp hb,
    div_mul_cancel₀ _ (factor_pos hp).ne']

private def physicalDomain (V : Set ℝ) : Set (ℝ × ℝ × ℝ) :=
  {p | 1 ≤ p.1 ∧ 0 < p.2.2 ∧ p.2.2^2 ∈ V}

private theorem ae_classes {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n)
    (V : Set ℝ) (hV : IsClosed V) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let Y := AE5Lomax.expanded w x
      let D := physicalDomain V
      let L := fun p : ℝ × ℝ × ℝ ↦ Ged.logLik p.1 Y (p.2.1,p.2.2)
      ∀ p ∈ D, ∀ q ∈ D, IsMaxOn L D p → IsMaxOn L D q →
        1 < p.1 → p = q := by
  let A := AE4GED.domain V
  let u := Gamma (3/(1:ℝ))/Gamma (1/(1:ℝ))
  let B : Set (ℝ × ℝ) := {ab | 0 < ab.1 ∧ ab.1 = ab.2 ∧ ab.1^2*u ∈ V}
  have hB : IsLocallyClosed B := by
    have hO : IsOpen (Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)) := isOpen_Ioi.prod isOpen_univ
    have he : B = (Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)) ∩
        ({ab : ℝ × ℝ | ab.1 = ab.2} ∩ (fun ab : ℝ × ℝ ↦ ab.1^2*u) ⁻¹' V) := by
      ext ab
      simp [B]
    rw [he]
    exact hO.isLocallyClosed.inter ((isClosed_eq continuous_fst continuous_snd).inter
      (hV.preimage (by fun_prop))).isLocallyClosed
  have hpar : ∀ p ∈ A, 1 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 :=
    fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1 ▸ hp.2.1⟩
  have hwB : ∀ ab ∈ B, 0 < ab.1 ∧ 0 < ab.2 :=
    fun _ hab ↦ ⟨hab.1,hab.2.1 ▸ hab.1⟩
  filter_upwards [AE4GED.superunit_ae_unique w hw hn V hV,
    AE13SGED.superunit_unit_knot_separation w hw hn A
      (superunit_domain_locallyClosed V hV) hpar B hB hwB] with x he hx hi
  dsimp only
  intro p hp q hq hmp hmq hps
  let Y := AE5Lomax.expanded w x
  let D := physicalDomain V
  let L (p : ℝ × ℝ × ℝ) := Ged.logLik p.1 Y (p.2.1,p.2.2)
  have toA (r : ℝ × ℝ × ℝ) (hr : r ∈ D) (hr' : 1 < r.1) :
      kernelParam r ∈ A := by
    refine ⟨hr',div_pos hr.2.1 (factor_pos (zero_lt_one.trans hr')),rfl,?_⟩
    simpa only [kernelParam,kernel_variance (zero_lt_one.trans hr')] using hr.2.2
  have ofA (r : AE4SGED.Parameter) (hr : r ∈ A) :
      ∃ v ∈ D, kernelParam v = r := by
    have h := hpar r hr
    let v := (r.1,r.2.1,r.2.2.1*Ged.sdFactor r.1)
    have hp' := zero_lt_one.trans h.1
    have hf := factor_pos hp'
    refine ⟨v,⟨h.1.le,mul_pos h.2.1 hf,?_⟩,?_⟩
    · have hv := hr.2.2.2
      change (r.2.2.1 * Ged.sdFactor r.1)^2 ∈ V
      rw [mul_pow, show (Ged.sdFactor r.1)^2 = Gamma (3/r.1)/Gamma (1/r.1) from
        sq_sqrt (by positivity [Gamma_pos_of_pos (div_pos (by norm_num : (0:ℝ)<3) hp'),
          Gamma_pos_of_pos (one_div_pos.mpr hp')])]
      exact hv
    · have e : v.2.2/Ged.sdFactor v.1 = r.2.2.1 :=
        mul_div_cancel_right₀ _ hf.ne'
      exact Prod.ext rfl (Prod.ext rfl (Prod.ext e (e.trans hr.2.2.1)))
  have maxA (r : ℝ × ℝ × ℝ) (hr : r ∈ D) (hm : IsMaxOn L D r) :
      IsMaxOn (fun v ↦ AE4SGED.logLik w v x) A (kernelParam r) := by
    intro v hv
    obtain ⟨t,ht,rfl⟩ := ofA v hv
    change AE4SGED.logLik w (kernelParam t) x ≤ AE4SGED.logLik w (kernelParam r) x
    rw [kernelParam_likelihood w x (zero_lt_one.trans_le ht.1) ht.2.1,
      kernelParam_likelihood w x (zero_lt_one.trans_le hr.1) hr.2.1]
    exact hm ht
  have hmA := maxA p hp hmp
  rcases hq.1.eq_or_lt with hq1 | hqs
  · have hq1 := hq1.symm
    let N := Fintype.card (Σ i, Fin (w i))
    have hN := AE6Counts.expanded_card_pos hw (by omega : 0 < n)
    let j := Tuple.sort Y (⟨(N-1)/2,by omega⟩ : Fin N)
    let i := ((Fintype.equivFin (Σ k, Fin (w k))).symm j).1
    have hm : x i = Laplace.lowerMedian Y hN := rfl
    have hmed : x i ∈ Laplace.medianSet Y hN := by
      rw [hm]
      exact ⟨le_rfl, Tuple.monotone_sort Y (show (N-1)/2 ≤ N/2 by omega)⟩
    have hloc : IsMaxOn (fun m ↦ Ged.logLik 1 Y (m,q.2.2)) univ (x i) := by
      have h := (TwoPiece2GED.heldSd_maximizers (show (0 : ℝ) < 1 from one_pos) hq.2.1 hN Y).2.1 rfl
      exact (show x i ∈ {m | IsMaxOn (fun m ↦ Ged.logLik 1 Y (m,q.2.2)) univ m} from h ▸ hmed)
    let b := q.2.2/Ged.sdFactor 1
    let ab : ℝ × ℝ := (b,b)
    have hab : ab ∈ B := by
      refine ⟨div_pos hq.2.1 (factor_pos one_pos),rfl,?_⟩
      change (q.2.2/Ged.sdFactor 1)^2 * (Gamma (3/1)/Gamma (1/1)) ∈ V
      rw [kernel_variance one_pos]
      exact hq.2.2
    let q' : ℝ × ℝ × ℝ := (1,x i,q.2.2)
    have hq' : q' ∈ D := ⟨le_rfl,hq.2.1,hq.2.2⟩
    have hun : L p = L q' := by
      refine le_antisymm ?_ (hmp hq')
      have h₁ : L p ≤ L q := (isMaxOn_iff.mp hmq) p hp
      have h₂ := (isMaxOn_iff.mp hloc) q.2.1 (mem_univ q.2.1)
      have he : L q ≤ L q' := by simpa only [L,hq1] using h₂
      exact h₁.trans he
    have hunit : IsMaxOn (fun uv : ℝ × ℝ ↦ AE4SGED.logLik w (1,x i,uv.1,uv.2) x) B ab := by
      intro uv huv
      have hv := hwB uv huv
      let r : ℝ × ℝ × ℝ := (1,x i,uv.1*Ged.sdFactor 1)
      have hD : r ∈ D := by
        refine ⟨le_rfl,mul_pos hv.1 (factor_pos one_pos),?_⟩
        change (uv.1*Ged.sdFactor 1)^2 ∈ V
        have hf : Ged.sdFactor 1 ^ 2 = u := sq_sqrt (by
          exact (div_pos (Gamma_pos_of_pos (by norm_num)) (Gamma_pos_of_pos (by norm_num))).le)
        rw [mul_pow,hf]
        exact huv.2.2
      have hE : kernelParam r = (1,x i,uv.1,uv.2) := by
        have h := mul_div_cancel_right₀ uv.1 (factor_pos one_pos).ne'
        exact Prod.ext rfl (Prod.ext rfl (Prod.ext h (h.trans huv.2.1)))
      change AE4SGED.logLik w (1,x i,uv.1,uv.2) x ≤ AE4SGED.logLik w (kernelParam q') x
      rw [← hE, kernelParam_likelihood w x one_pos hD.2.1,
        kernelParam_likelihood w x one_pos hq'.2.1]
      exact ((isMaxOn_iff.mp hmp) r hD).trans hun.le
    exact False.elim (hx hi (kernelParam p) (toA p hp hps) hmA i ab hab hunit (by
      change AE4SGED.logLik w (kernelParam p) x = AE4SGED.logLik w (kernelParam q') x
      rw [kernelParam_likelihood w x (zero_lt_one.trans hps) hp.2.1,
        kernelParam_likelihood w x one_pos hq'.2.1]
      exact hun))
  · exact kernelParam_inj (zero_lt_one.trans hps)
      (he hi (kernelParam p) (toA p hp hps) (kernelParam q) (toA q hq hqs) hmA (maxA q hq hmq))

/-- For fitted GED, nonconstant samples are compared to the range uniform.
At four occupied levels a superunit winner is generically the sole winner;
a winning unit shape gives the entire median class. -/
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let X := AE5Lomax.expanded w
    let N := Fintype.card (Σ i, Fin (w i))
    let hN := AE6Counts.expanded_card_pos hw hn
    let D : Set (ℝ × ℝ × ℝ) := {p | 1 ≤ p.1 ∧ 0 < p.2.2}
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ Ged.logLik p.1 (X x) (p.2.1,p.2.2)
    let M := fun x ↦ {p ∈ D | IsMaxOn (L x) D p}
    (∀ x, (¬ LocationScale.Nonconstant (X x) → ¬ BddAbove (L x '' D) ∧ M x = ∅) ∧
      (LocationScale.Nonconstant (X x) →
        ∃ l r : Fin N, (∀ i, X x l ≤ X x i ∧ X x i ≤ X x r) ∧
          let K := Icc 1 (uniformCutoff N) ×ˢ Icc (X x l) (X x r)
          let F := -(N : ℝ) * log (X x r - X x l)
          ∃ y ∈ K, IsMaxOn (freeSdProfile (X x)) K y ∧
            ((M x).Nonempty ↔ F ≤ freeSdProfile (X x) y) ∧
            (freeSdProfile (X x) y < F → IsLUB (L x '' D) F)) ∧
      (∀ p ∈ M x, p.1 = 1 →
        {q | (1,q) ∈ M x} = Laplace.medianSet (X x) hN ×ˢ
          {sqrt 2 * Laplace.meanAbsDev (X x) (Laplace.lowerMedian (X x) hN)})) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ M x, (1 < p.1 → M x = {p}) ∧ (p.1 = 1 → ∀ q ∈ M x, q.1 = 1)) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x
    let Y := AE5Lomax.expanded w x
    let D : Set (ℝ × ℝ × ℝ) := {p | 1 ≤ p.1 ∧ 0 < p.2.2}
    let L (p : ℝ × ℝ × ℝ) := Ged.logLik p.1 Y (p.2.1,p.2.2)
    let M := {p ∈ D | IsMaxOn L D p}
    have hV : freeSdValues Y (univ : Set ℝ) = L '' D := by
      ext z
      constructor
      · rintro ⟨p,m,b,hp,_,hb,rfl⟩
        have h := zero_lt_one.trans_le hp
        exact ⟨(p,m,b*Ged.sdFactor p),⟨hp,mul_pos hb (factor_pos h)⟩,
          (kernelLogLik_eq h hb Y m).symm⟩
      · rintro ⟨⟨p,m,s⟩,hp,rfl⟩
        have h := zero_lt_one.trans_le hp.1
        have hb := div_pos hp.2 (factor_pos h)
        have he := kernelLogLik_eq h hb Y m
        rw [div_mul_cancel₀ _ (factor_pos h).ne'] at he
        exact ⟨p,m,s/Ged.sdFactor p,hp.1,mem_univ _,hb,he.symm⟩
    have hmax : (∃ z, IsGreatest (L '' D) z) ↔ M.Nonempty := by
      constructor
      · rintro ⟨_,⟨p,hp,rfl⟩,hm⟩
        exact ⟨p,hp,fun q hq ↦ hm ⟨q,hq,rfl⟩⟩
      · rintro ⟨p,hp,hm⟩
        refine ⟨L p,⟨p,hp,rfl⟩,?_⟩
        rintro z ⟨q,hq,he⟩
        rw [← he]
        exact (isMaxOn_iff.mp hm) q hq
    have hc := (TwoPiece2GED.allFree_criterion_failure hN Y).2
    rw [hV] at hc
    refine ⟨?_,?_,?_⟩
    · intro h
      have hu := hc.1 h
      exact ⟨hu, not_nonempty_iff_eq_empty.mp
        (fun ⟨p,hp,hm⟩ ↦ hu ⟨L p,(hm.isLUB hp).1⟩)⟩
    · intro h
      obtain ⟨l,r,hr,y,hy,hm,hc',hf⟩ := hc.2 h
      exact ⟨l,r,hr,y,hy,hm,hmax.symm.trans hc',hf⟩
    · intro p hp hshape
      have hsub : p.2 ∈ Ged.jointMaximizers 1 Y := by
        refine ⟨⟨mem_univ _,hp.1.2⟩,?_⟩
        rw [isMaxOn_iff]
        intro r hr
        have h := (isMaxOn_iff.mp hp.2) (1,r) (show (1,r) ∈ D from ⟨le_rfl,hr.2⟩)
        simpa only [hshape] using h
      have hnc : LocationScale.Nonconstant Y := by
        by_contra hn'
        have h := (TwoPiece2GED.heldShape_maximizers (ν := 1) one_pos hN Y).1 hn'
        simpa only [h,Set.notMem_empty] using hsub
      have hEq := (TwoPiece2GED.heldShape_maximizers (ν := 1) one_pos hN Y).2 hnc |>.2.1 rfl
      rw [← hEq]
      ext q
      constructor
      · intro hq
        exact ⟨⟨mem_univ _,hq.1.2⟩,fun r hr ↦
          hq.2 (show (1,r) ∈ D from ⟨le_rfl,hr.2⟩)⟩
      · intro hq
        refine ⟨⟨le_rfl,hq.1.2⟩,fun r hr ↦ (hp.2 hr).trans ?_⟩
        simpa only [L,hshape] using (isMaxOn_iff.mp hq.2) p.2 hsub.1
  · intro h4
    filter_upwards [ae_classes w hw h4 univ isClosed_univ] with x hx hi p hp
    have h := hx hi
    have eq {r t : ℝ × ℝ × ℝ} (hr : r.1 ≥ 1 ∧ 0 < r.2.2)
        (ht : t.1 ≥ 1 ∧ 0 < t.2.2)
        (hmr : IsMaxOn (fun z : ℝ × ℝ × ℝ ↦ Ged.logLik z.1
          (AE5Lomax.expanded w x) (z.2.1,z.2.2)) {z | 1 ≤ z.1 ∧ 0 < z.2.2} r)
        (hmt : IsMaxOn (fun z : ℝ × ℝ × ℝ ↦ Ged.logLik z.1
          (AE5Lomax.expanded w x) (z.2.1,z.2.2)) {z | 1 ≤ z.1 ∧ 0 < z.2.2} t)
        (hgt : 1 < r.1) : r = t :=
      h r ⟨hr.1,hr.2,mem_univ _⟩ t ⟨ht.1,ht.2,mem_univ _⟩
        (fun _ hu ↦ hmr ⟨hu.1,hu.2.1⟩) (fun _ hu ↦ hmt ⟨hu.1,hu.2.1⟩) hgt
    refine ⟨fun hgt ↦ Set.ext fun q ↦ ⟨fun hq ↦ eq hp.1 hq.1 hp.2 hq.2 hgt |>.symm,
      fun he ↦ (mem_singleton_iff.mp he).symm ▸ hp⟩, ?_⟩
    intro he q hq
    rcases hq.1.1.eq_or_lt with hq' | hq'
    · exact hq'.symm
    · exact (congrArg Prod.fst (eq hq.1 hp.1 hq.2 hp.2 hq')).trans he

/-- At held standard deviation, exact range contact controls the uniform
comparison. At shape one the full location set is the ordinary median set. -/
theorem held_sd {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {s : ℝ} (hs : 0 < s) :
    let X := AE5Lomax.expanded w
    let hN := AE6Counts.expanded_card_pos hw hn
    let E := Ioc (0 : ℝ) 1 ×ˢ (univ : Set ℝ)
    let F := fun x ↦ TP3GEDSd.height (X x) s
    let D := Ici (1 : ℝ) ×ˢ (univ : Set ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ Ged.logLik p.1 (X x) (p.2,s)
    let M := fun x ↦ {p ∈ D | IsMaxOn (L x) D p}
    (∀ x, (∃ a b, (∀ i, X x i ∈ Icc a b) ∧ (∃ i, X x i = a) ∧ (∃ i, X x i = b) ∧
        ((M x).Nonempty ↔ (b-a)/2 ≠ sqrt 3*s ∨
          ((b-a)/2 = sqrt 3*s ∧ ∃ y ∈ E, TP3GEDSd.contactHeight (X x) s a b ≤ F x y))) ∧
      (∀ p ∈ M x, p.1 = 1 → {m | (1,m) ∈ M x} = Laplace.medianSet (X x) hN)) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ M x, (1 < p.1 → M x = {p}) ∧ (p.1 = 1 → ∀ q ∈ M x, q.1 = 1)) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x
    let Y := AE5Lomax.expanded w x
    let E := Ioc (0 : ℝ) 1 ×ˢ (univ : Set ℝ)
    let F := TP3GEDSd.height Y s
    let D := Ici (1 : ℝ) ×ˢ (univ : Set ℝ)
    let L (p : ℝ × ℝ) := Ged.logLik p.1 Y (p.2,s)
    let M := {p ∈ D | IsMaxOn L D p}
    have hforward (p : ℝ × ℝ) (hp : p ∈ D) : (1/p.1,p.2) ∈ E := by
      have hp' := zero_lt_one.trans_le hp.1
      exact ⟨⟨one_div_pos.mpr hp', (div_le_iff₀ hp').mpr (by simpa using hp.1)⟩, mem_univ _⟩
    have hback (q : ℝ × ℝ) (hq : q ∈ E) : (1/q.1,q.2) ∈ D :=
      ⟨(le_div_iff₀ hq.1.1).mpr (by simpa using hq.1.2),mem_univ _⟩
    have hheight (q : ℝ × ℝ) (hq : q ∈ E) : F q = exp (L (1/q.1,q.2)) := by
      obtain ⟨t,c⟩ := q
      exact TP3GEDSd.height_eq_exp_logLik Y c hs hq.1.1
    have hAtt : (∃ q ∈ E, IsMaxOn F E q) ↔ M.Nonempty := by
      constructor
      · rintro ⟨q,hq,hm⟩
        refine ⟨(1/q.1,q.2),hback q hq,?_⟩
        intro p hp
        have h := (isMaxOn_iff.mp hm) _ (hforward p hp)
        rw [hheight _ (hforward p hp), hheight _ hq] at h
        change L p ≤ L (1/q.1,q.2)
        simpa only [one_div_one_div,exp_le_exp] using h
      · rintro ⟨p,hp,hm⟩
        refine ⟨(1/p.1,p.2),hforward p hp,?_⟩
        intro q hq
        change F q ≤ F (1/p.1,p.2)
        rw [hheight _ hq, hheight _ (hforward p hp)]
        simpa only [one_div_one_div,exp_le_exp] using (isMaxOn_iff.mp hm) _ (hback q hq)
    refine ⟨?_,?_⟩
    · obtain ⟨a,b,hr,ha,hb,hc⟩ := TP3GEDSd.criterion hN Y hs
      exact ⟨a,b,hr,ha,hb,hAtt.symm.trans hc⟩
    · intro p hp hshape
      have hpc : p ∈ M := hp
      rw [← (TwoPiece2GED.heldSd_maximizers (ν := 1) one_pos hs hN Y).2.1 rfl]
      apply Set.ext
      intro m
      change (1,m) ∈ M ↔ IsMaxOn (fun m ↦ Ged.logLik 1 Y (m,s)) univ m
      constructor
      · intro hm
        rw [isMaxOn_iff]
        intro r _
        exact (isMaxOn_iff.mp hm.2) (1,r) (show (1,r) ∈ D from ⟨le_rfl,mem_univ _⟩)
      · intro hm
        refine ⟨⟨le_rfl,mem_univ _⟩,?_⟩
        rw [isMaxOn_iff]
        intro r hr
        have h := (isMaxOn_iff.mp hm) p.2 (mem_univ _)
        have he : L p ≤ L (1,m) := by simpa only [L,hshape] using h
        exact ((isMaxOn_iff.mp hpc.2) r hr).trans he
  · intro h4
    filter_upwards [ae_classes w hw h4 ({s^2} : Set ℝ) isClosed_singleton] with x hx hi p hp
    have h := hx hi
    let D := Ici (1 : ℝ) ×ˢ (univ : Set ℝ)
    let L (r : ℝ × ℝ) := Ged.logLik r.1 (AE5Lomax.expanded w x) (r.2,s)
    have eq {r t : ℝ × ℝ} (hr : r ∈ D) (ht : t ∈ D) (hmr : IsMaxOn L D r)
        (hmt : IsMaxOn L D t) (hgt : 1 < r.1) : r = t := by
      let V := physicalDomain ({s^2} : Set ℝ)
      let e (u : ℝ × ℝ) : ℝ × ℝ × ℝ := (u.1,u.2,s)
      have hmem (u : ℝ × ℝ) (hu : u ∈ D) : e u ∈ V := ⟨hu.1,hs,rfl⟩
      have hmax (u : ℝ × ℝ) (hu : IsMaxOn L D u) :
          IsMaxOn (fun v : ℝ × ℝ × ℝ ↦ Ged.logLik v.1 (AE5Lomax.expanded w x)
            (v.2.1,v.2.2)) V (e u) := by
        intro ⟨a,b,c⟩ hv
        have hsq : c^2 = s^2 := hv.2.2
        have hc : c = s := by
          have hpos : 0 < c := hv.2.1
          nlinarith
        change Ged.logLik a (AE5Lomax.expanded w x) (b,c) ≤ L u
        rw [hc]
        exact (isMaxOn_iff.mp hu) (a,b) ⟨hv.1,mem_univ _⟩
      exact congrArg (fun u : ℝ × ℝ × ℝ ↦ (u.1,u.2.1))
        (h (e r) (hmem r hr) (e t) (hmem t ht) (hmax r hmr) (hmax t hmt) hgt)
    refine ⟨fun hgt ↦ Set.ext fun q ↦ ⟨fun hq ↦ eq hp.1 hq.1 hp.2 hq.2 hgt |>.symm,
      fun he ↦ (mem_singleton_iff.mp he).symm ▸ hp⟩,?_⟩
    intro he q hq
    rcases hq.1.1.eq_or_lt with hq' | hq'
    · exact hq'.symm
    · exact (congrArg Prod.fst (eq hq.1 hp.1 hq.2 hp.2 hq')).trans he

end

end UnivariateML.AE13GED

end
