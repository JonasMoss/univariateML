module

public import UnivariateML.Family.AE2Lomax
public import UnivariateML.Family.Shape2InvBurr
public import UnivariateML.Family.Shape3Burr

import Mathlib.Tactic

@[expose] public section

open Set MeasureTheory Real

namespace UnivariateML.J2InverseBurr

private noncomputable def rate (c : ℝ) (p : ℝ × ℝ) : ℝ × ℝ := (p.1, p.2 ^ c)

private theorem rate_bij {c : ℝ} (hc : 0 < c) :
    BijOn (rate c) Lomax.domain Lomax.domain := by
  refine ⟨fun p hp ↦ ⟨hp.1,rpow_pos_of_pos hp.2 _⟩, ?_, ?_⟩
  · intro p hp q hq he
    have hfirst : (rate c p).1 = (rate c q).1 := congrArg Prod.fst he
    exact Prod.ext hfirst ((rpow_left_injOn hc.ne') (le_of_lt hp.2) (le_of_lt hq.2)
      (congrArg Prod.snd he))
  · intro p hp
    refine ⟨(p.1,p.2 ^ c⁻¹), ⟨hp.1,rpow_pos_of_pos hp.2 _⟩, Prod.ext rfl ?_⟩
    change (p.2 ^ c⁻¹) ^ c = p.2
    rw [← rpow_mul hp.2.le, inv_mul_cancel₀ hc.ne', rpow_one]

private theorem likelihood_eq {n : ℕ} {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (w : Fin n → ℕ) {c : ℝ} (p : ℝ × ℝ) (hp : p ∈ Lomax.domain) :
    (∑ i, (w i : ℝ) * ShapeFacesInverseBurr.logDensity p.1 c p.2 (x i)) =
      AE2Lomax.likelihood (-c) 0 w (rate c p) x +
        ∑ i, (w i : ℝ) * (log c - (1+c) * log (x i)) := by
  unfold AE2Lomax.likelihood
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have hx' := hx i
  have hps : 0 < p.2 := hp.2
  have he : (p.2 / x i) ^ c = p.2 ^ c * exp (-c * log (x i)) := by
    rw [rpow_def_of_pos (div_pos hps hx'), rpow_def_of_pos hps, ← exp_add,
      log_div hps.ne' hx'.ne']
    congr 1
    ring
  simp only [ShapeFacesInverseBurr.logDensity, rate, sub_zero, he, log_rpow hps,
    log_div hps.ne' hx'.ne']
  ring

/-- Atlas: invburr, shape2 held, uniqueness. Weighted generic uniqueness
in physical scale, pointwise two-level uniqueness, and the exact reciprocal
unit-power crossing with two finite winners. -/
theorem held_power_joined :
    (∀ {n : ℕ} {c : ℝ}, 0 < c → ∀ w : Fin n → ℕ, (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
        let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) *
          ShapeFacesInverseBurr.logDensity p.1 c p.2 (x i)
        Set.Subsingleton {p ∈ Lomax.domain | IsMaxOn L Lomax.domain p}) ∧
    (∀ {n : ℕ}, 0 < n → ∀ {x : Fin n → ℝ}, (∀ i, 0 < x i) → ∀ {c : ℝ}, 0 < c →
      (∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
      let L := fun p : ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik x p.1 c p.2
      (∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) →
        ∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ∧
    (∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let x : Fin 21 → ℝ :=
        fun i ↦ (if i.val = 0 then a else if i.val ≤ 10 then (1 : ℝ) else 100)⁻¹
      (∀ i, 0 < x i) ∧ ∃ p q : ℝ × ℝ, p.2 < q.2 ∧
        {v ∈ Lomax.domain | IsMaxOn (fun r : ℝ × ℝ ↦
          ShapeFacesInverseBurr.logLik x r.1 1 r.2) Lomax.domain v} = {p,q} ∧
        Transfer.InvPareto.bestInvExp x < ShapeFacesInverseBurr.logLik x p.1 1 p.2) := by
  refine ⟨?_, fun {n} hn {x} hx {c} hc h2 he ↦
    Shape3Burr.inverse_held_power_two_level_unique hn hx hc h2 he, Shape2InvBurr.held_power_exact_tie⟩
  intro n c hc w hw
  filter_upwards [AE2Lomax.invburr_held_shape2_ae_unique hc w hw] with x hae hx hne
  intro L p hp q hq
  let G := fun v ↦ AE2Lomax.likelihood (-c) 0 w v x
  have htrans := Transfer.bijOn_maximizers (f := L) (g := G) (rate_bij hc)
    (likelihood_eq hx w)
  have hwinner (r : ℝ × ℝ) (hr : r ∈ {v ∈ Lomax.domain | IsMaxOn L Lomax.domain v}) :
      UniqueAE.Winner (AE2Lomax.domain 0) (AE2Lomax.likelihood (-c) 0 w) x (rate c r) := by
    obtain ⟨hrf, hrm⟩ := htrans.mapsTo hr
    refine ⟨⟨hrf.1,hrf.2,hx⟩, fun s hs ↦ ?_⟩
    exact hrm (show s ∈ Lomax.domain from ⟨hs.1,hs.2.1⟩)
  exact (rate_bij hc).injOn hp.1 hq.1 (hae hne _ _ (hwinner p hp) (hwinner q hq))

end UnivariateML.J2InverseBurr

end
