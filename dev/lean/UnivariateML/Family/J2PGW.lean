module

public import UnivariateML.Family.AE6PGW

import Mathlib.Tactic

@[expose] public section

open Real Set Filter Topology MeasureTheory

namespace UnivariateML.J2PGW

open PGWEnvelope PGWHeldShape
open AE5Lomax (expanded)

variable {n : ℕ}

private theorem physical_chart {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {b h : ℝ} (hb : 0 < b) (hh : 0 < h) (v : ℝ) :
    chartObjective (fun i ↦ log (x i)) b (h, v) =
      ShapeFacesPGW.logLik x b (exp (-(log h + v) / b)) h⁻¹ + ∑ i, log (x i) := by
  unfold chartObjective
  rw [chart_surjective _ hb (exp_pos _) hh,
    ← physical_eq hx hb (inv_pos.mpr hh) (exp_pos (-(log h + v) / b)),
    log_exp, log_mul hh.ne' (exp_pos _).ne', log_exp]

private theorem face_chart {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {b : ℝ} (hb : 0 < b) (v : ℝ) :
    chartObjective (fun i ↦ log (x i)) b (0, v) =
      AllFreePGW.gompertzLogLik x b (exp v) + ∑ i, log (x i) := by
  unfold chartObjective chart AllFreePGW.gompertzLogLik
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have he : (x i) ^ b = exp (b * log (x i)) := by
    rw [rpow_def_of_pos (hx i), mul_comm]
  rw [he]
  simp only [zero_mul, add_zero, div_one, logSlope, ite_true,
    mul_one, loss, log_mul hb.ne' (mul_pos (exp_pos _) (exp_pos _)).ne']
  ring

private theorem nuisance_max (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {b h : ℝ} (hb : 0 < b) (hh : 0 ≤ h) :
    IsMaxOn (fun v ↦ chartObjective (fun i ↦ log (x i)) b (h, v)) univ
      (nuisance hn hx hb h) := by
  rw [nuisance, dite_eq_left hh]
  exact (section_has_max hn hx hb hh).choose_spec
private theorem face_value (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {b : ℝ} (hb : 0 < b) :
    let r := exp (nuisance hn hx hb 0)
    r ∈ Ioi 0 ∧ IsMaxOn (AllFreePGW.gompertzLogLik x b) (Ioi 0) r ∧
      profile hn hx hb 0 = AllFreePGW.gompertzLogLik x b r + ∑ i, log (x i) := by
  intro r
  refine ⟨exp_pos _, ?_, face_chart hx hb _⟩
  intro t ht
  have h := isMaxOn_iff.mp (nuisance_max hn hx hb (h := 0) le_rfl) (log t) (mem_univ _)
  rw [face_chart hx hb, face_chart hx hb, exp_log (show 0 < t from ht)] at h
  exact (add_le_add_iff_right _).mp h

/-- Atlas: pgw, shape held, uniqueness. Every physical finite co-winner
is represented by one retained inverse-exponent root, with finite equality
to Gompertz allowed. The weighted almost-everywhere comparison is joined. -/
theorem held_shape_joined (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {b : ℝ} (hb : 0 < b) :
    (∀ x : Fin n → ℝ, ∀ hx : ∀ i, 0 < x i,
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let hN := AE6Counts.expanded_card_pos hw hn
      let hy : ∀ i, 0 < y i := fun _i ↦ hx _
      let fit := fun h ↦ (exp (-(log h + nuisance hN hy hb h) / b), h⁻¹)
      ∃ (F : ℝ → ℝ) (ε H : ℝ) (R : Set ℝ) (r : ℝ),
        AnalyticOnNhd ℝ F (Ici 0) ∧ EqOn F (profile hN hy hb) (Ici 0) ∧
        0 < ε ∧ ε ≤ H ∧ R = Icc ε H ∩ {h | deriv F h = 0} ∧ R.Finite ∧
        r ∈ Ioi 0 ∧ IsMaxOn (AllFreePGW.gompertzLogLik y b) (Ioi 0) r ∧
        F 0 = AllFreePGW.gompertzLogLik y b r + ∑ i, log (y i) ∧
        ((∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ↔
          (∃ i j, x i ≠ x j) ∧ ∃ h ∈ R, F 0 ≤ F h) ∧
        BijOn fit {h ∈ R | F 0 ≤ F h ∧ IsMaxOn F R h}
          {p ∈ Weibull.domain | IsMaxOn ell Weibull.domain p}) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let G := AllFreePGW.gompertzLogLik y b
      ((∃! p, p ∈ Weibull.domain ∧ IsMaxOn ell Weibull.domain p) ↔
        ∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ∧
      (∀ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p →
        ∀ r ∈ Ioi 0, IsMaxOn G (Ioi 0) r → G r < ell p)) := by
  refine ⟨?_, (AE6PGW.held_shape w hw hn hb).2⟩
  intro x hx y ell hN hy fit
  obtain ⟨F, ε, H, R, hF, hEq, hε, hH, hcollar, _, htail, hR, hfin, hc⟩ :=
    PGWHeldShape.held_shape_criterion hN hy hb
  rw [AE6Counts.nonconstant_expanded_iff hw] at hc
  obtain ⟨hr, hG, heG⟩ := face_value hN hy hb
  have hbase := (hEq (show 0 ≤ (0 : ℝ) from le_rfl)).trans heG
  refine ⟨F,ε,H,R,_,hF,hEq,hε,hH,hR,hfin,hr,hG,hbase,hc,?_⟩
  let C := ∑ i, log (y i)
  let W := {h ∈ R | F 0 ≤ F h ∧ IsMaxOn F R h}
  let P := {p ∈ Weibull.domain | IsMaxOn ell Weibull.domain p}
  have hpos (t : ℝ) (ht : t ∈ R) : 0 < t := by
    rw [hR] at ht
    exact hε.trans_le ht.1.1
  have hfit {t : ℝ} (ht : 0 < t) : fit t ∈ Weibull.domain := ⟨exp_pos _, inv_pos.mpr ht⟩
  have hval {t : ℝ} (ht : 0 < t) : F t = ell (fit t) + C :=
    (hEq ht.le).trans (physical_chart hy hb ht _)
  have hslice (a c : ℝ) (ha : 0 < a) (hc : 0 < c) : ell (a,c) + C ≤ F c⁻¹ := by
    let h := c⁻¹
    let v := -b * log a - log h
    have he : -(log h + v) / b = log a := by dsimp [v]; field_simp; ring
    have hm := isMaxOn_iff.mp (nuisance_max hN hy hb (inv_pos.mpr hc).le) v (mem_univ _)
    rw [physical_chart hy hb (inv_pos.mpr hc) v, he, exp_log ha, inv_inv] at hm
    exact hm.trans_eq (hEq (inv_pos.mpr hc).le).symm
  have hclass (p : ℝ × ℝ) (hp : p ∈ P) :
      p.2⁻¹ ∈ W ∧ fit p.2⁻¹ = p := by
    have ht : 0 < p.2⁻¹ := inv_pos.mpr hp.1.2
    have hM : IsMaxOn F (Ioi 0) p.2⁻¹ := by
      intro t ht'
      change F t ≤ F p.2⁻¹
      rw [hval ht']
      exact (add_le_add_left (hp.2 (hfit ht')) C).trans (hslice p.1 p.2 hp.1.1 hp.1.2)
    have hS : deriv F p.2⁻¹ = 0 := (hM.isLocalMax (Ioi_mem_nhds ht)).deriv_eq_zero
    have hlim : F 0 ≤ F p.2⁻¹ := by
      have htend : Tendsto F (𝓝[>] 0) (𝓝 (F 0)) :=
        (hF 0 le_rfl).continuousAt.continuousWithinAt
      apply le_of_tendsto htend
      filter_upwards [self_mem_nhdsWithin] with u (hu : 0 < u)
      exact hM hu
    have hmem : p.2⁻¹ ∈ R := by
      rw [hR]
      exact ⟨⟨le_of_not_gt (fun h ↦ (hcollar _ ⟨ht,h⟩) hS),
        le_of_not_gt (fun h ↦ (htail _ h).not_ge hlim)⟩, hS⟩
    refine ⟨⟨hmem,hlim,fun t htR ↦ hM (hpos t htR)⟩, ?_⟩
    have hpScale : IsMaxOn (fun a ↦ ell (a,p.2)) (Ioi 0) p.1 :=
      fun a ha ↦ hp.2 (show (a,p.2) ∈ Weibull.domain from ⟨ha,hp.1.2⟩)
    have hfScale : IsMaxOn (fun a ↦ ell (a,p.2)) (Ioi 0) (fit p.2⁻¹).1 := by
      intro a ha
      have hh := hslice a p.2 ha hp.1.2
      rw [hval ht] at hh
      exact (add_le_add_iff_right C).mp (show ell (a,p.2) + C ≤
        ell ((fit p.2⁻¹).1,p.2) + C by simpa only [fit, inv_inv] using hh)
    exact Prod.ext ((ShapeFacesPGW.held_exponent_shape_unique hN hy hb
      (show 0 < p.2 from hp.1.2)).unique ⟨exp_pos _,hfScale⟩ ⟨hp.1.1,hpScale⟩) (inv_inv _)
  refine ⟨?_, ?_, fun p hp ↦ ⟨p.2⁻¹, hclass p hp⟩⟩
  · intro t ht
    have hnt : ∃ i j, x i ≠ x j := by
      by_contra hnot
      push Not at hnot
      have hall : ∀ i, y i = x ⟨0,hn⟩ := fun _ ↦ hnot _ _
      have hX : 0 < x ⟨0,hn⟩ := hx _
      have hno := AllFreePGW.held_shape_narrow_no_max hN hb hy
        (fun i ↦ (hall i).le) (fun i ↦ by rw [hall i, div_self hX.ne', one_rpow]; norm_num)
      have hv := ht.2.1
      rw [hbase, hval (hpos t ht.1), add_le_add_iff_right] at hv
      have hp := hfit (hpos t ht.1)
      exact hno ((AllFreePGW.held_shape_attains_iff_face hN hy hb).mpr
        ⟨_,hp.1,_,hp.2,fun q hq ↦ (hG hq).trans hv⟩)
    obtain ⟨p,hp⟩ := hc.mpr ⟨hnt,t,ht.1,ht.2.1⟩
    obtain ⟨hpW, hmap⟩ := hclass p hp
    have hle : ell p ≤ ell (fit t) := by
      have hh := isMaxOn_iff.mp ht.2.2 p.2⁻¹ hpW.1
      rw [hval (inv_pos.mpr hp.1.2), hval (hpos t ht.1), hmap] at hh
      exact (add_le_add_iff_right C).mp hh
    exact ⟨hfit (hpos t ht.1), fun q hq ↦ (hp.2 hq).trans hle⟩
  · intro s hs t ht he
    exact inv_injective (congrArg Prod.snd he)

end UnivariateML.J2PGW

end
