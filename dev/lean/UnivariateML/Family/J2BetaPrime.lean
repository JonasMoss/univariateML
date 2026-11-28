module

public import UnivariateML.Family.AE3LomaxTies

@[expose] public section

open Set MeasureTheory
open UnivariateML.AE3LomaxTies (crossingSample)

namespace UnivariateML.J2BetaPrime

private noncomputable def scaleInv (p : ℝ × ℝ) : ℝ × ℝ := (p.1, p.2⁻¹)

private theorem scaleInv_involutive : Function.Involutive scaleInv := by
  rintro ⟨a,b⟩
  simp [scaleInv]

private theorem scaleInv_mem (p : ℝ × ℝ) : scaleInv p ∈ Lomax.domain ↔ p ∈ Lomax.domain := by
  change (0 < p.1 ∧ 0 < p.2⁻¹) ↔ (0 < p.1 ∧ 0 < p.2)
  rw [inv_pos]

private theorem scaleInv_max (L : ℝ × ℝ → ℝ) (p : ℝ × ℝ) :
    IsMaxOn (L ∘ scaleInv) Lomax.domain (scaleInv p) ↔ IsMaxOn L Lomax.domain p := by
  rw [isMaxOn_iff, isMaxOn_iff]
  constructor
  · intro h q hq
    simpa only [Function.comp_apply, scaleInv_involutive q, scaleInv_involutive p] using
      h (scaleInv q) ((scaleInv_mem q).mpr hq)
  · intro h q hq
    simpa only [Function.comp_apply, scaleInv_involutive q, scaleInv_involutive p] using
      h (scaleInv q) ((scaleInv_mem q).mpr hq)

/-- Atlas: betapr, shape1 held, uniqueness. The weighted almost-everywhere
result and the two exact unit-shape winners, expressed in positive scale. -/
theorem held_shape1_joined :
    (∀ {n : ℕ} (a : ℝ) (w : Fin n → ℕ), (∀ i, 0 < w i) →
      let param : ℝ × ℝ → AE2BetaPrime.Parameters := fun z ↦ (a,z.1,z.2)
      ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
        ∀ p q, UniqueAE.Winner (AE2BetaPrime.domain param)
          (AE2BetaPrime.likelihood param w) x p →
          UniqueAE.Winner (AE2BetaPrime.domain param)
            (AE2BetaPrime.likelihood param w) x q → p = q) ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹, ∃ p q : ℝ × ℝ, q.2 < p.2 ∧
      {v ∈ Lomax.domain | IsMaxOn (fun v ↦ AE2BetaPrime.likelihood
        (fun z : ℝ × ℝ ↦ (1,z.1,z.2)) (fun _ ↦ 1) v (crossingSample a))
        Lomax.domain v} = {p,q}) := by
  refine ⟨fun a w hw ↦ AE2BetaPrime.held_shape1_ae_unique a w hw, ?_⟩
  obtain ⟨a, ha, p, q, hpq, hwins⟩ := AE3LomaxTies.betapr_held_shape1_unit_tie
  have hp : p ∈ Lomax.domain := by
    have h : p ∈ ({p,q} : Set (ℝ × ℝ)) := by simp
    rw [← hwins] at h
    exact h.1
  let L (v : ℝ × ℝ) := AE2BetaPrime.likelihood (fun z : ℝ × ℝ ↦ (1,z.1,z.2))
    (fun _ ↦ 1) v (crossingSample a)
  refine ⟨a, ha, scaleInv p, scaleInv q, (inv_lt_inv₀ (hp.2.trans hpq) hp.2).mpr hpq, ?_⟩
  ext v
  change (v ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain v) ↔ v ∈ ({scaleInv p, scaleInv q} : Set _)
  rw [← scaleInv_mem v, ← scaleInv_max L v]
  change scaleInv v ∈ {v ∈ Lomax.domain | IsMaxOn (L ∘ scaleInv) Lomax.domain v} ↔ _
  change {v ∈ Lomax.domain | IsMaxOn (L ∘ scaleInv) Lomax.domain v} = {p,q} at hwins
  rw [hwins]
  simp only [mem_insert_iff, mem_singleton_iff]
  constructor
  · intro h
    exact h.imp (fun h ↦ (scaleInv_involutive v).symm.trans (congrArg scaleInv h))
      (fun h ↦ (scaleInv_involutive v).symm.trans (congrArg scaleInv h))
  · intro h
    exact h.imp (fun h ↦ (congrArg scaleInv h).trans (scaleInv_involutive p))
      (fun h ↦ (congrArg scaleInv h).trans (scaleInv_involutive q))

/-- Atlas: betapr, shape2 held, uniqueness. The weighted almost-everywhere
result and the two exact unit-shape winners on the reciprocal sample. -/
theorem held_shape2_joined :
    (∀ {n : ℕ} (b : ℝ) (w : Fin n → ℕ), (∀ i, 0 < w i) →
      let param : ℝ × ℝ → AE2BetaPrime.Parameters := fun z ↦ (z.1,b,z.2)
      ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
        ∀ p q, UniqueAE.Winner (AE2BetaPrime.domain param)
          (AE2BetaPrime.likelihood param w) x p →
          UniqueAE.Winner (AE2BetaPrime.domain param)
            (AE2BetaPrime.likelihood param w) x q → p = q) ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹, ∃ p q : ℝ × ℝ, p.2 < q.2 ∧
      {v ∈ Lomax.domain | IsMaxOn (fun v ↦ AE2BetaPrime.likelihood
        (fun z : ℝ × ℝ ↦ (z.1,1,z.2)) (fun _ ↦ 1) v (fun i ↦ (crossingSample a i)⁻¹))
        Lomax.domain v} = {p,q}) :=
  ⟨fun b w hw ↦ AE2BetaPrime.held_shape2_ae_unique b w hw,
    AE3LomaxTies.betapr_held_shape2_unit_tie⟩

end UnivariateML.J2BetaPrime

end
