module

public import UnivariateML.Family.AE2Lomax
public import UnivariateML.Family.Shape3Burr
public import UnivariateML.Family.Shape2Burr
public import UnivariateML.Family.Shape2InvBurr
public import UnivariateML.Family.Endpoint3LomaxTransfer
public import UnivariateML.Family.Endpoint2ParetoIV
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE6Compete

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-!
# Fixed-power Burr, inverse Burr and Pareto IV

## Deviations

The joined results give the exact attainment criterion, the off-null strict face comparison,
and the pointwise two-level branch. The additional powered four-level
Burr crossing is open here.
-/

@[expose] public section

namespace UnivariateML.AE9Burr

open Set MeasureTheory Real UnivariateML.Transfer

noncomputable section

variable {n : ℕ}

private theorem chart_height (w : Fin n → ℕ) (x : Fin n → ℝ)
    {c m : ℝ} (hx : ∀ i, m < x i) (v : ℝ × ℝ) :
    AE2Lomax.likelihood c m w v x =
      Lomax.logLik (fun j ↦ (AE5Lomax.expanded w x j - m) ^ c) v.1 v.2 := by
  unfold Lomax.logLik
  rw [AE6Counts.sum_expanded w x (fun t ↦ Lomax.logDensity v.1 v.2 ((t - m) ^ c))]
  unfold AE2Lomax.likelihood
  apply Finset.sum_congr rfl
  intro i _
  rw [rpow_def_of_pos (sub_pos.mpr (hx i)), mul_comm (log (x i - m)) c]
  rfl

private theorem rate_left {c s : ℝ} (hc : 0 < c) (hs : 0 < s) :
    ((Burr.rate c s)⁻¹) ^ c⁻¹ = s := by
  rw [Burr.rate, inv_inv, ← rpow_mul hs.le, mul_inv_cancel₀ hc.ne', rpow_one]

private theorem rate_right {c r : ℝ} (hc : 0 < c) (hr : 0 < r) :
    Burr.rate c (r⁻¹ ^ c⁻¹) = r := by
  rw [Burr.rate, ← rpow_mul (inv_pos.mpr hr).le, inv_mul_cancel₀ hc.ne', rpow_one, inv_inv]

private def powered (c m t : ℝ) := exp (c * log (t - m))

private def interiorKernel (c m : ℝ) (z : (ℝ × ℝ) × ℝ) : ℝ :=
  Lomax.logDensity z.1.1 z.1.2 (powered c m z.2)

private def expKernel (c m : ℝ) (z : ℝ × ℝ) : ℝ :=
  Lomax.expLogDensity z.1 (powered c m z.2)

private theorem powered_analytic {P : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    (c m : ℝ) (z : P × ℝ) (hz : m < z.2) :
    AnalyticAt ℝ (fun q : P × ℝ ↦ powered c m q.2) z := by
  unfold powered
  have ht : AnalyticAt ℝ (fun q : P × ℝ ↦ q.2 - m) z :=
    analyticAt_snd.sub analyticAt_const
  have hlog : AnalyticAt ℝ (fun q : P × ℝ ↦ log (q.2 - m)) z :=
    (analyticAt_log (sub_pos.mpr hz)).comp (f := fun q : P × ℝ ↦ q.2 - m) (x := z) ht
  exact (analyticAt_const.mul hlog).rexp'

private theorem interior_analytic (c m : ℝ) :
    AnalyticOnNhd ℝ (interiorKernel c m) ((Lomax.domain : Set (ℝ × ℝ)) ×ˢ Ioi m) := by
  intro z hz
  have hκ : AnalyticAt ℝ (fun z : (ℝ × ℝ) × ℝ ↦ z.1.1) z := analyticAt_fst.comp analyticAt_fst
  have hr : AnalyticAt ℝ (fun z : (ℝ × ℝ) × ℝ ↦ z.1.2) z := analyticAt_snd.comp analyticAt_fst
  have hx := powered_analytic c m z hz.2
  have hp : 0 < z.1.2 := hz.1.2
  have hpw : 0 < powered c m z.2 := exp_pos _
  have hκlog : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ log y.1.1) z :=
    (analyticAt_log (show 0 < z.1.1 from hz.1.1)).comp
      (f := fun q : (ℝ × ℝ) × ℝ ↦ q.1.1) (x := z) hκ
  have hrlog : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ log y.1.2) z :=
    (analyticAt_log hp).comp (f := fun q : (ℝ × ℝ) × ℝ ↦ q.1.2) (x := z) hr
  have hsum : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ 1 + y.1.2 * powered c m y.2) z :=
    analyticAt_const.add (hr.mul hx)
  have hlog : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ log (1 + y.1.2 * powered c m y.2)) z :=
    (analyticAt_log (show 0 < 1 + z.1.2 * powered c m z.2 by positivity)).comp
      (f := fun q : (ℝ × ℝ) × ℝ ↦ 1 + q.1.2 * powered c m q.2) (x := z) hsum
  have hu : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ y.1.1 + 1) z := hκ.add analyticAt_const
  exact (hκlog.add hrlog).sub (hu.mul hlog)

private theorem exp_analytic (c m : ℝ) :
    AnalyticOnNhd ℝ (expKernel c m) (Ioi 0 ×ˢ Ioi m) := by
  intro z hz
  have hr : AnalyticAt ℝ (fun q : ℝ × ℝ ↦ log q.1) z :=
    (analyticAt_log (show 0 < z.1 from hz.1)).comp analyticAt_fst
  exact hr.sub (analyticAt_fst.mul (powered_analytic c m z hz.2))

private theorem powered_derivative {c m t : ℝ} (ht : m < t) :
    HasDerivAt (powered c m) (c * (t - m)⁻¹ * powered c m t) t := by
  unfold powered
  have h : HasDerivAt (fun z ↦ z - m) 1 t := (hasDerivAt_id t).sub_const m
  convert ((h.log (sub_pos.mpr ht).ne').const_mul c).exp using 1
  ring

private theorem scalar_score {P : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    {f : P × ℝ → ℝ} {p : P} {t d : ℝ}
    (ha : AnalyticAt ℝ f (p,t)) (hd : HasDerivAt (fun x ↦ f (p,x)) d t) :
    AE5Weighted.score f p t = d := by
  have hh : HasDerivAt (fun s ↦ f (p,s)) (AE5Weighted.score f p t) t :=
    ha.differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
  exact hh.unique hd

private theorem interior_score (c m : ℝ) {p : ℝ × ℝ} (hp : p ∈ Lomax.domain)
    {t : ℝ} (ht : m < t) :
    AE5Weighted.score (interiorKernel c m) p t =
      -((p.1 + 1) * p.2 / (1 + p.2 * powered c m t)) *
        (c * (t - m)⁻¹ * powered c m t) := by
  apply scalar_score (interior_analytic c m _ ⟨hp, ht⟩)
  have hf := ((powered_derivative (c := c) ht).const_mul p.2).const_add 1
  have hp' : 0 < p.2 := hp.2
  have hden : 1 + p.2 * powered c m t ≠ 0 := by unfold powered; positivity
  convert ((hf.log hden).const_mul (p.1+1)).const_sub (log p.1 + log p.2) using 1
  · rfl
  · ring

private theorem exp_score (c m : ℝ) {r : ℝ} (hr : 0 < r) {t : ℝ} (ht : m < t) :
    AE5Weighted.score (expKernel c m) r t = -r * (c * (t - m)⁻¹ * powered c m t) := by
  apply scalar_score (exp_analytic c m _ ⟨hr, ht⟩)
  convert ((powered_derivative (c := c) ht).const_mul r).const_sub (log r) using 1
  · rfl
  · ring

private theorem ae_face_ne (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {c m : ℝ} (hc : c ≠ 0) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      ∀ p, UniqueAE.Winner (AE2Lomax.domain m) (AE2Lomax.likelihood c m w) x p →
        Lomax.bestExp (fun j ↦ (AE5Lomax.expanded w x j - m) ^ c) ≠
          AE2Lomax.likelihood c m w p x := by
  have hU : IsOpen (Lomax.domain ×ˢ Ioi m) := (isOpen_Ioi.prod isOpen_Ioi).prod isOpen_Ioi
  have hV : IsOpen (Ioi (0 : ℝ) ×ˢ Ioi m) := isOpen_Ioi.prod isOpen_Ioi
  filter_upwards [AE6Compete.ae_weighted_cross_scores hU (interior_analytic c m)
    hV (exp_analytic c m) w hw] with x H hx hne p hp he
  let y := fun j ↦ (AE5Lomax.expanded w x j - m) ^ c
  let r := (Lomax.avg y)⁻¹
  have hN := AE6Counts.expanded_card_pos hw hn
  have hy (j) : 0 < y j := rpow_pos_of_pos (sub_pos.mpr (hx _)) _
  have hr : 0 < r := by
    unfold r Lomax.avg
    apply inv_pos.mpr
    exact div_pos (Finset.sum_pos (fun j _ ↦ hy j) ⟨⟨0,hN⟩, Finset.mem_univ _⟩)
      (by exact_mod_cast hN)
  have F (v : ℝ × ℝ) :
      AE3WeightedChart.likelihood (interiorKernel c m) (fun _ ↦ 0) w v x =
        AE2Lomax.likelihood c m w v x := by
    simp only [AE3WeightedChart.likelihood, zero_add, interiorKernel, Lomax.logDensity,
      powered, AE2Lomax.likelihood]
  have G (q : ℝ) :
      AE3WeightedChart.likelihood (expKernel c m) (fun _ ↦ 0) w q x =
        Lomax.expLogLik y q := by
    unfold Lomax.expLogLik
    change _ = ∑ j, Lomax.expLogDensity q
      ((AE5Lomax.expanded w x j - m) ^ c)
    rw [AE6Counts.sum_expanded w x (fun t ↦ Lomax.expLogDensity q ((t - m) ^ c))]
    unfold AE3WeightedChart.likelihood
    apply Finset.sum_congr rfl
    intro i _
    rw [zero_add, rpow_def_of_pos (sub_pos.mpr (hx i)), mul_comm (log (x i - m)) c]
    rfl
  let i₀ : Fin n := ⟨0, hn⟩
  have fp : UniqueAE.Winner (AE3WeightedChart.domain (Lomax.domain ×ˢ Ioi m))
      (AE3WeightedChart.likelihood (interiorKernel c m) (fun _ ↦ 0) w) x p := by
    refine ⟨fun i ↦ ⟨⟨hp.1.1, hp.1.2.1⟩, hx i⟩, fun q hq ↦ ?_⟩
    rw [F,F]
    exact hp.2 q ⟨(hq i₀).1.1, (hq i₀).1.2, hx⟩
  have fr : UniqueAE.Winner (AE3WeightedChart.domain (Ioi 0 ×ˢ Ioi m))
      (AE3WeightedChart.likelihood (expKernel c m) (fun _ ↦ 0) w) x r := by
    refine ⟨fun i ↦ ⟨hr, hx i⟩, fun q hq ↦ ?_⟩
    rw [G,G]
    exact Lomax.bestExp_isMaxOn hN hy (hq i₀).1
  have ht := H p r fp fr (by rw [F,G]; exact he.symm)
  have hκ : 0 < p.1 := hp.1.1
  have hβ : 0 < p.2 := hp.1.2.1
  have eq (i : Fin n) : (p.1 + 1) * p.2 / (1 + p.2 * powered c m (x i)) = r := by
    have h := ht i
    rw [interior_score c m ⟨hκ,hβ⟩ (hx i), exp_score c m hr (hx i)] at h
    have hz : c * (x i - m)⁻¹ * powered c m (x i) ≠ 0 :=
      mul_ne_zero (mul_ne_zero hc (inv_ne_zero (sub_pos.mpr (hx i)).ne')) (exp_pos _).ne'
    exact neg_injective (mul_right_cancel₀ hz h)
  obtain ⟨i,j,hij⟩ := hne
  have E (i : Fin n) : (p.1 + 1) * p.2 = r * (1 + p.2 * powered c m (x i)) :=
    (div_eq_iff (by unfold powered; positivity)).mp (eq i)
  have hpw : powered c m (x i) = powered c m (x j) := by
    have zz : r * p.2 * (powered c m (x i) - powered c m (x j)) = 0 := by
      linear_combination E j - E i
    exact sub_eq_zero.mp ((mul_eq_zero.mp zz).resolve_left (mul_pos hr hβ).ne')
  unfold powered at hpw
  have hl := mul_left_cancel₀ hc (exp_injective hpw)
  exact hij (sub_left_injective ((log_injOn_pos (sub_pos.mpr (hx i))
    (sub_pos.mpr (hx j))) hl))

private theorem transfer (w : Fin n → ℕ) (x : Fin n → ℝ) {m c : ℝ}
    (hx : ∀ i, m < x i) {K : (ℝ × ℝ) → ℝ} {J : ℝ}
    (T : (ℝ × ℝ) → ℝ × ℝ) (hT : BijOn T Lomax.domain Lomax.domain)
    (E : ∀ v ∈ Lomax.domain, K v = AE2Lomax.likelihood c m w (T v) x + J)
    {y : Fin (Fintype.card (Σ i, Fin (w i))) → ℝ}
    (hy : ∀ j, 0 < y j)
    (Y : ∀ v, AE2Lomax.likelihood c m w v x = Lomax.logLik y v.1 v.2)
    (hn : 0 < Fintype.card (Σ i, Fin (w i)))
    (HN : ∀ p, UniqueAE.Winner (AE2Lomax.domain m) (AE2Lomax.likelihood c m w) x p →
      Lomax.bestExp y ≠ AE2Lomax.likelihood c m w p x)
    (H : ∀ p q, UniqueAE.Winner (AE2Lomax.domain m) (AE2Lomax.likelihood c m w) x p →
      UniqueAE.Winner (AE2Lomax.domain m) (AE2Lomax.likelihood c m w) x q → p = q) :
    ((∃! v, v ∈ Lomax.domain ∧ IsMaxOn K Lomax.domain v) ↔
      ∃ v ∈ Lomax.domain, IsMaxOn K Lomax.domain v) ∧
    ∀ v ∈ Lomax.domain, IsMaxOn K Lomax.domain v → Lomax.bestExp y + J < K v := by
  have W (v : ℝ × ℝ) (hv : v ∈ Lomax.domain) (hm : IsMaxOn K Lomax.domain v) :
      UniqueAE.Winner (AE2Lomax.domain m) (AE2Lomax.likelihood c m w) x (T v) := by
    have hTv := hT.mapsTo hv
    refine ⟨⟨hTv.1, hTv.2, hx⟩, fun q hq ↦ ?_⟩
    obtain ⟨u, hu, rfl⟩ := hT.surjOn (show q ∈ Lomax.domain from ⟨hq.1, hq.2.1⟩)
    have h : K u ≤ K v := hm hu
    rw [E u hu, E v hv] at h
    exact le_of_add_le_add_right h
  refine ⟨AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦
    hT.injOn hp.1 hq.1 (H _ _ (W p hp.1 hp.2) (W q hq.1 hq.2))), ?_⟩
  intro v hv hm
  have hw := W v hv hm
  have le : Lomax.bestExp y ≤ AE2Lomax.likelihood c m w (T v) x := by
    rw [Y (T v)]
    refine (Lomax.bestExp_le_sup hn hy).trans ?_
    apply csSup_le (show ((fun p : ℝ × ℝ ↦ Lomax.logLik y p.1 p.2) '' Lomax.domain).Nonempty from
      ⟨_, ⟨(1, 1), ⟨zero_lt_one, zero_lt_one⟩, rfl⟩⟩)
    rintro _ ⟨q,hq,rfl⟩
    simpa only [← Y q, ← Y (T v)] using hw.2 q ⟨hq.1,hq.2,hx⟩
  rw [E v hv]
  exact add_lt_add_left (lt_of_le_of_ne le (HN _ hw)) _

private theorem rate_bij {c : ℝ} (hc : 0 < c) :
    BijOn (fun v : ℝ × ℝ ↦ (v.1, Burr.rate c v.2)) Lomax.domain Lomax.domain := by
  refine ⟨fun v hv ↦ ⟨hv.1, inv_pos.mpr (rpow_pos_of_pos hv.2 _)⟩, ?_, ?_⟩
  · intro v hv q hq h
    refine Prod.ext ?_ (by
      have e : ((Burr.rate c v.2)⁻¹) ^ c⁻¹ = ((Burr.rate c q.2)⁻¹) ^ c⁻¹ :=
        congrArg (fun p : ℝ × ℝ ↦ p.2⁻¹ ^ c⁻¹) h
      simpa only [rate_left hc hv.2, rate_left hc hq.2] using e)
    have e := congrArg (fun p : ℝ × ℝ ↦ p.1) h
    exact e
  · intro q hq
    exact ⟨(q.1, q.2⁻¹ ^ c⁻¹), ⟨hq.1, rpow_pos_of_pos (inv_pos.mpr hq.2) _⟩,
      Prod.ext rfl (rate_right hc hq.2)⟩

private theorem inv_bij :
    BijOn (fun v : ℝ × ℝ ↦ (v.1, v.2⁻¹)) Lomax.domain Lomax.domain := by
  refine ⟨fun v hv ↦ ⟨hv.1, inv_pos.mpr hv.2⟩, ?_, ?_⟩
  · intro v hv q hq h
    refine Prod.ext ?_ ?_
    · have e := congrArg (fun p : ℝ × ℝ ↦ p.1) h
      exact e
    · have e : (v.2⁻¹)⁻¹ = (q.2⁻¹)⁻¹ := congrArg (fun p : ℝ × ℝ ↦ p.2⁻¹) h
      simpa only [inv_inv] using e
  · intro q hq
    exact ⟨(q.1, q.2⁻¹), ⟨hq.1, inv_pos.mpr hq.2⟩, Prod.ext rfl (inv_inv _)⟩

/-- The fixed-power physical likelihood has an exact sign test for
attainment, a.e. uniqueness, and pointwise uniqueness on attained two-level data. -/
theorem burr_held_power (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {c : ℝ} (hc : 0 < c) :
    let z := AE5Lomax.expanded w
    let S := Lomax.domain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      let z := z x
      Burr.logLik z c v.1 v.2
    (∀ x, (∀ i, 0 < x i) →
      let z := z x
      let y := Burr.powered (z) c
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔ ∃ u ∈ Ioo 0 (Lomax.uBar y), Lomax.psi y u ≤ 0) ∧
      ((∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
        (∃ v ∈ S, IsMaxOn (L x) S v) → ∃! v, v ∈ S ∧ IsMaxOn (L x) S v)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      (((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v) ∧
       ∀ v ∈ S, IsMaxOn (L x) S v → Burr.bestWeibull (z x) c < L x v)) ∧
    (∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let y : Fin 21 → ℝ := fun i ↦ if i.val = 0 then a else if i.val ≤ 10 then (1 : ℝ) else 100
      let K := fun v : ℝ × ℝ ↦ Burr.logLik y 1 v.1 v.2
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ S | IsMaxOn K S v} = {p, q})) := by
  intro z S L
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x hx
    have hz (j) : 0 < z x j := hx _
    refine ⟨Burr.exists_max_iff hN hz hc, ?_⟩
    rintro ⟨a, b, hab⟩
    exact Shape3Burr.held_power_two_level_unique hN hz hc ⟨a, b, fun _ ↦ hab _⟩
  · constructor
    · filter_upwards [AE2Lomax.burr_held_shape2_ae_unique hc w hw,
        ae_face_ne w hw hn (m := 0) hc.ne'] with x H HN hx hlevels
      let T := fun v : ℝ × ℝ ↦ (v.1, Burr.rate c v.2)
      have hz (j) : 0 < z x j :=
        hx _
      have Y : Burr.powered (z x) c = fun j ↦ (z x j - 0) ^ c := by
        funext j
        simp [Burr.powered]
      unfold Burr.bestWeibull
      rw [Y]
      apply transfer w x hx T (rate_bij hc) (J := Burr.powerJac (z x) c)
        _ (fun j ↦ rpow_pos_of_pos (sub_pos.mpr (hz j)) _) (chart_height w x hx)
        hN (HN hx hlevels) (H hlevels)
      intro v hv
      change Burr.logLik (z x) c v.1 v.2 = _
      rw [Burr.logLik_transfer hz c v.1 hv.2, chart_height w x hx]
      rw [Y]
    · obtain ⟨a, ha, p, q, hpq, ht⟩ := Endpoint2ParetoIV.held_power_one_three_level_tie
      refine ⟨a, ha, p, q, hpq, ?_⟩
      have E : ShapeFacesParetoIV.excess
          (fun i : Fin 21 ↦ if i.val = 0 then a else if i.val ≤ 10 then 1 else 100) 0 =
          (fun i ↦ if i.val = 0 then a else if i.val ≤ 10 then 1 else 100) :=
        funext fun _ ↦ sub_zero _
      simpa only [ShapeFacesParetoIV.logLik_excess, E] using ht

/-- The fixed-power physical likelihood has an exact sign test for
attainment, a.e. uniqueness, and pointwise uniqueness on attained two-level data. -/
theorem invburr_held_power (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {c : ℝ} (hc : 0 < c) :
    let z := AE5Lomax.expanded w
    let S := Lomax.domain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      let z := z x
      ShapeFacesInverseBurr.logLik z v.1 c v.2
    (∀ x, (∀ i, 0 < x i) →
      let z := z x
      let y := Burr.powered (reciprocal z) c
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔ ∃ u ∈ Ioo 0 (Lomax.uBar y), Lomax.psi y u ≤ 0) ∧
      ((∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
        (∃ v ∈ S, IsMaxOn (L x) S v) → ∃! v, v ∈ S ∧ IsMaxOn (L x) S v)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      (((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v) ∧
       ∀ v ∈ S, IsMaxOn (L x) S v → Burr.bestWeibull (reciprocal (z x)) c + reciprocalJac (z x) < L x v)) ∧
    (∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let y : Fin 21 → ℝ := fun i ↦ (if i.val = 0 then a else if i.val ≤ 10 then (1 : ℝ) else 100)⁻¹
      let K := fun v : ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik y v.1 1 v.2
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ S | IsMaxOn K S v} = {p, q})) := by
  intro z S L
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x hx
    have hz (j) : 0 < z x j := hx _
    refine ⟨ShapeFacesInverseBurr.held_power_iff hN hz hc, ?_⟩
    rintro ⟨a, b, hab⟩
    exact Shape3Burr.inverse_held_power_two_level_unique hN hz hc ⟨a, b, fun _ ↦ hab _⟩
  · constructor
    · filter_upwards [AE2Lomax.invburr_held_shape2_ae_unique hc w hw,
        ae_face_ne w hw hn (m := 0) (neg_ne_zero.mpr hc.ne')] with x H HN hx hlevels
      let T := fun v : ℝ × ℝ ↦ (v.1, Burr.rate c v.2⁻¹)
      have hz (j) : 0 < z x j :=
        hx _
      have hy (j) : 0 < reciprocal (z x) j := inv_pos.mpr (hz j)
      have Y : Burr.powered (reciprocal (z x)) c = fun j ↦ (z x j - 0) ^ (-c) := by
        funext j
        simp [Burr.powered, reciprocal, inv_rpow (hz j).le, rpow_neg (hz j).le]
      unfold Burr.bestWeibull
      rw [Y, add_assoc]
      apply transfer w x hx T ((rate_bij hc).comp inv_bij) (J :=
        Burr.powerJac (reciprocal (z x)) c + reciprocalJac (z x)) _
        (fun j ↦ rpow_pos_of_pos (sub_pos.mpr (hz j)) _) (chart_height w x hx)
        hN (HN hx hlevels) (H hlevels)
      intro v hv
      change ShapeFacesInverseBurr.logLik (z x) v.1 c v.2 = _
      rw [ShapeFacesInverseBurr.logLik_reciprocal hz v.1 c hv.2,
        Burr.logLik_transfer hy c v.1 (inv_pos.mpr hv.2), chart_height w x hx]
      rw [Y]
      ring
    · obtain ⟨a, ha, _, p, q, hpq, ht, _⟩ := Shape2InvBurr.held_power_exact_tie
      exact ⟨a, ha, p, q, fun hp ↦ hpq.ne (congrArg Prod.snd hp), ht⟩

/-- The fixed-power physical likelihood has an exact sign test for
attainment, a.e. uniqueness, and pointwise uniqueness on attained two-level data. -/
theorem pareto4_held_power (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (m : ℝ) {c : ℝ} (hc : 0 < c) :
    let z := AE5Lomax.expanded w
    let S := Lomax.domain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      let z := z x
      ShapeFacesParetoIV.logLik z m v.1 c v.2
    (∀ x, (∀ i, m < x i) →
      let z := z x
      let y := Burr.powered (ShapeFacesParetoIV.excess z m) c
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔ ∃ u ∈ Ioo 0 (Lomax.uBar y), Lomax.psi y u ≤ 0) ∧
      ((∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
        (∃ v ∈ S, IsMaxOn (L x) S v) → ∃! v, v ∈ S ∧ IsMaxOn (L x) S v)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
      (((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v) ∧
       ∀ v ∈ S, IsMaxOn (L x) S v → Burr.bestWeibull (ShapeFacesParetoIV.excess (z x) m) c < L x v)) ∧
    (∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let y : Fin 21 → ℝ := fun i ↦ if i.val = 0 then a else if i.val ≤ 10 then (1 : ℝ) else 100
      let K := fun v : ℝ × ℝ ↦ ShapeFacesParetoIV.logLik y 0 v.1 1 v.2
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ S | IsMaxOn K S v} = {p, q})) := by
  intro z S L
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x hx
    have hz (j) : m < z x j := hx _
    refine ⟨ShapeFacesParetoIV.held_power_iff hN hz hc, ?_⟩
    rintro ⟨a, b, hab⟩
    exact Endpoint3LomaxTransfer.paretoIV_two_level_unique hN hz hc ⟨a, b, fun _ ↦ hab _⟩
  · constructor
    · filter_upwards [AE2Lomax.pareto4_held_min_shape2_ae_unique m hc w hw,
        ae_face_ne w hw hn (m := m) hc.ne'] with x H HN hx hlevels
      let T := fun v : ℝ × ℝ ↦ (v.1, Burr.rate c v.2)
      have hz (j) : 0 < ShapeFacesParetoIV.excess (z x) m j :=
        sub_pos.mpr (hx _)
      unfold Burr.bestWeibull
      apply transfer w x hx T (rate_bij hc)
        (J := Burr.powerJac (ShapeFacesParetoIV.excess (z x) m) c)
        _ (fun j ↦ rpow_pos_of_pos (hz j) _) (chart_height w x hx)
        hN (HN hx hlevels) (H hlevels)
      intro v hv
      change ShapeFacesParetoIV.logLik (z x) m v.1 c v.2 = _
      rw [ShapeFacesParetoIV.logLik_excess]
      rw [Burr.logLik_transfer hz c v.1 hv.2, chart_height w x hx]
      rfl
    · exact Endpoint2ParetoIV.held_power_one_three_level_tie

end

end UnivariateML.AE9Burr

end
