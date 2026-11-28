module

public import UnivariateML.Family.AE2Lomax
public import UnivariateML.Family.ShapeFacesParetoIV
public import UnivariateML.Family.AE3LomaxTies
public import UnivariateML.Family.Shape3Burr

import Mathlib.Tactic

@[expose] public section

open Set MeasureTheory Real

namespace UnivariateML.J2ParetoIV

private noncomputable def rate (c : ℝ) (p : ℝ × ℝ) : ℝ × ℝ := (p.1, p.2 ^ c)

private theorem rate_bij {c : ℝ} (hc : c ≠ 0) :
    BijOn (rate c) Lomax.domain Lomax.domain := by
  refine ⟨fun p hp ↦ ⟨hp.1,rpow_pos_of_pos hp.2 _⟩, ?_, ?_⟩
  · intro p hp q hq he
    have hfirst : (rate c p).1 = (rate c q).1 := congrArg Prod.fst he
    exact Prod.ext hfirst ((rpow_left_injOn hc) (le_of_lt hp.2) (le_of_lt hq.2)
      (congrArg Prod.snd he))
  · intro p hp
    refine ⟨(p.1,p.2 ^ c⁻¹), ⟨hp.1,rpow_pos_of_pos hp.2 _⟩, Prod.ext rfl ?_⟩
    change (p.2 ^ c⁻¹) ^ c = p.2
    rw [← rpow_mul hp.2.le, inv_mul_cancel₀ hc, rpow_one]

private noncomputable def logDensity (m k c s x : ℝ) : ℝ :=
  log k + log c - log (x - m) - c * log (s / (x - m)) -
    (k + 1) * log (1 + ((x - m) / s) ^ c)

private theorem likelihood_eq {n : ℕ} {x : Fin n → ℝ} {m : ℝ} (hx : ∀ i, m < x i)
    (w : Fin n → ℕ) {c : ℝ} (p : ℝ × ℝ) (hp : p ∈ Lomax.domain) :
    (∑ i, (w i : ℝ) * logDensity m p.1 c p.2 (x i)) =
      AE2Lomax.likelihood c m w (rate (-c) p) x +
        ∑ i, (w i : ℝ) * (log c + (c-1) * log (x i - m)) := by
  unfold AE2Lomax.likelihood
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have hx' := sub_pos.mpr (hx i)
  have hps : 0 < p.2 := hp.2
  have he : ((x i - m) / p.2) ^ c = p.2 ^ (-c) * exp (c * log (x i - m)) := by
    rw [rpow_def_of_pos (div_pos hx' hps), rpow_def_of_pos hps, ← exp_add,
      log_div hx'.ne' hps.ne']
    congr 1
    ring
  simp only [logDensity, rate, he, log_rpow hps, log_div hps.ne' hx'.ne']
  ring

/-- Atlas: pareto4, min+shape2 held, uniqueness. Weighted uniqueness
in physical scale, the pointwise two-level branch, and the exact unit-power
crossing, on strictly positive excesses. -/
theorem held_min_power_joined :
    (∀ {n : ℕ} (m : ℝ) {c : ℝ}, 0 < c → ∀ w : Fin n → ℕ, (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
        let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) * (
          log p.1 + log c - log (x i - m) - c * log (p.2 / (x i - m)) -
          (p.1 + 1) * log (1 + ((x i - m) / p.2) ^ c))
        Set.Subsingleton {p ∈ Lomax.domain | IsMaxOn L Lomax.domain p}) ∧
    (∀ {n : ℕ}, 0 < n → ∀ {m : ℝ} {x : Fin n → ℝ}, (∀ i, m < x i) → ∀ {c : ℝ}, 0 < c →
      (∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
      let L := fun p : ℝ × ℝ ↦ ShapeFacesParetoIV.logLik x m p.1 c p.2
      (∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) →
        ∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ∧
    (∀ m : ℝ, ∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let x := fun i ↦ AE3LomaxTies.crossingSample a i + m
      ∃ p q : ℝ × ℝ, p.2 < q.2 ∧
        {v ∈ Lomax.domain | IsMaxOn (fun r : ℝ × ℝ ↦
          ShapeFacesParetoIV.logLik x m r.1 1 r.2) Lomax.domain v} = {p,q}) := by
  refine ⟨?_, ?_, ?_⟩
  · intro n m c hc w hw
    filter_upwards [AE2Lomax.pareto4_held_min_shape2_ae_unique m hc w hw] with x hae hx hne
    intro L p hp q hq
    let G := fun v ↦ AE2Lomax.likelihood c m w v x
    have hr := rate_bij (neg_ne_zero.mpr hc.ne')
    have htrans := Transfer.bijOn_maximizers (f := L) (g := G) hr (likelihood_eq hx w)
    have hwinner (r : ℝ × ℝ) (hr : r ∈ {v ∈ Lomax.domain | IsMaxOn L Lomax.domain v}) :
        UniqueAE.Winner (AE2Lomax.domain m) (AE2Lomax.likelihood c m w) x (rate (-c) r) := by
      obtain ⟨hrf, hrm⟩ := htrans.mapsTo hr
      exact ⟨⟨hrf.1,hrf.2,hx⟩, fun s hs ↦ hrm (show s ∈ Lomax.domain from ⟨hs.1,hs.2.1⟩)⟩
    exact hr.injOn hp.1 hq.1 (hae hne _ _ (hwinner p hp) (hwinner q hq))
  · intro n hn m x hx c hc h2 L he
    have h2' : ∃ a b : ℝ, ∀ i, ShapeFacesParetoIV.excess x m i = a ∨
        ShapeFacesParetoIV.excess x m i = b := by
      obtain ⟨a,b,hab⟩ := h2
      exact ⟨a-m,b-m, fun i ↦ (hab i).imp (congrArg (· - m)) (congrArg (· - m))⟩
    exact Shape3Burr.held_power_two_level_unique hn (fun i ↦ sub_pos.mpr (hx i)) hc h2' he
  · intro m
    obtain ⟨a,ha,p,q,hpq,H⟩ := AE3LomaxTies.pareto4_held_min_unit_power_tie m
    let x := fun i ↦ AE3LomaxTies.crossingSample a i + m
    have hx (i : Fin 21) : m < x i := by
      have ha' := (show (0 : ℝ) < ((2 : ℝ)^512)⁻¹ by positivity).trans ha.1
      apply lt_add_of_pos_left
      unfold AE3LomaxTies.crossingSample
      split <;> first | exact ha' | (split <;> norm_num)
    let L (p : ℝ × ℝ) := ShapeFacesParetoIV.logLik x m p.1 1 p.2
    let G (p : ℝ × ℝ) := AE2Lomax.likelihood 1 m (fun _ ↦ 1) p x
    let W := {p ∈ Lomax.domain | IsMaxOn L Lomax.domain p}
    let W' := {p ∈ Lomax.domain | IsMaxOn G Lomax.domain p}
    have htrans : BijOn (rate (-1)) W W' := by
      refine Transfer.bijOn_maximizers (c := ∑ i, (1 : ℝ) * (log 1 + (1-1) * log (x i - m))) (rate_bij (by norm_num)) ?_
      intro p hp
      simpa only [L, G, ShapeFacesParetoIV.logLik, logDensity, Nat.cast_one, one_mul] using
        (likelihood_eq hx (fun _ ↦ 1) (c := 1) p hp)
    change W' = {p,q} at H
    have hp : p ∈ W' := H.symm ▸ (by simp : p ∈ ({p,q} : Set (ℝ × ℝ)))
    have hq : q ∈ W' := H.symm ▸ (by simp : q ∈ ({p,q} : Set (ℝ × ℝ)))
    obtain ⟨p',hp',he⟩ := htrans.surjOn hp
    obtain ⟨q',hq',he'⟩ := htrans.surjOn hq
    have hlt : q'.2 < p'.2 := by
      have he₀ : p'.2⁻¹ = p.2 := by simpa only [rate,rpow_neg_one] using congrArg Prod.snd he
      have he₁ : q'.2⁻¹ = q.2 := by simpa only [rate,rpow_neg_one] using congrArg Prod.snd he'
      apply (inv_lt_inv₀ (show 0 < p'.2 from hp'.1.2) hq'.1.2).mp
      rwa [he₀,he₁]
    refine ⟨a,ha,q',p',hlt,?_⟩
    change W = {q',p'}
    ext r
    constructor
    · intro hr
      have hs := htrans.mapsTo hr
      rw [H, mem_insert_iff, mem_singleton_iff] at hs
      rcases hs with hh | hh
      · exact mem_insert_of_mem _ (mem_singleton_iff.mpr (htrans.injOn hr hp' (hh.trans he.symm)))
      · exact mem_insert_iff.mpr (Or.inl (htrans.injOn hr hq' (hh.trans he'.symm)))
    · intro hr
      rw [mem_insert_iff, mem_singleton_iff] at hr
      exact hr.elim (· ▸ hq') (· ▸ hp')

end UnivariateML.J2ParetoIV

end
