module

public import UnivariateML.Family.AE3GenBeta
public import UnivariateML.Family.GBEndpointTrace

import Mathlib.Tactic

@[expose] public section

open Set Real MeasureTheory
open UnivariateML.AE3GenBeta (support kernel normalizer Parameters)
open UnivariateML.AE3WeightedChart (domain likelihood)

namespace UnivariateML.J2GenBeta

private theorem unit_eq {n : ℕ} {x : Fin n → ℝ} {s : ℝ}
    (hs : 0 < s) (hx : ∀ i, 0 < x i) (p : ℝ × ℝ) :
    let param : ℝ × ℝ → Parameters := fun q ↦ (q.1,1,q.2)
    likelihood (kernel s param) (normalizer s param) (fun _ ↦ 1) p x =
      GBEndpointTrace.endpointObjective (fun i ↦ log (s / x i)) p.1 1 p.2 0 -
        ∑ i, log (x i) := by
  intro param
  unfold likelihood GBEndpointTrace.endpointObjective
  rw [← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  simp only [normalizer, kernel, ExpSumSeparation.genbetaKernel, param,
    Nat.cast_one, one_mul, sub_self, zero_mul, add_zero,
    log_div hs.ne' (hx i).ne', log_div (hx i).ne' hs.ne']
  ring

private theorem unit_ridge {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {s : ℝ}
    (hx : ∀ i, x i ∈ Ioo 0 s) :
    let param : ℝ × ℝ → Parameters := fun q ↦ (q.1,1,q.2)
    let L := fun p ↦ likelihood (kernel s param) (normalizer s param) (fun _ ↦ 1) p x
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    ∀ p ∈ D, IsMaxOn L D p ↔ p.1 * p.2 = (n : ℝ) / ∑ i, log (s / x i) := by
  intro param L D
  let i₀ : Fin n := ⟨0,hn⟩
  have hs : 0 < s := (hx i₀).1.trans (hx i₀).2
  let d := fun i ↦ log (s / x i)
  have hd (i : Fin n) : 0 < d i := log_pos ((one_lt_div (hx i).1).mpr (hx i).2)
  let r := (n : ℝ) / ∑ i, d i
  have hr : 0 < r := div_pos (Nat.cast_pos.mpr hn)
    (Finset.sum_pos' (fun i _ ↦ (hd i).le) ⟨i₀,Finset.mem_univ _,hd i₀⟩)
  let W := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ))
  let G := fun p : ℝ × ℝ × ℝ ↦ GBEndpointTrace.endpointObjective d p.1 1 p.2.1 p.2.2
  have hclass := GBEndpointTrace.unit_endpoint_ridge hn (fun i ↦ (hd i).le) ⟨i₀,hd i₀⟩
  have hw : IsMaxOn G W (r,1,0) :=
    (hclass (r,1,0) ⟨hr,one_pos,le_rfl⟩).mpr ⟨rfl,mul_one _⟩
  have he (p : ℝ × ℝ) : L p = G (p.1,p.2,0) - ∑ i, log (x i) :=
    unit_eq hs (fun i ↦ (hx i).1) p
  intro p hp
  constructor
  · intro hm
    have hle := isMaxOn_iff.mp hm (r,1) (show (r,1) ∈ D from ⟨hr,one_pos⟩)
    rw [he,he,sub_le_sub_iff_right] at hle
    have hmax : IsMaxOn G W (p.1,p.2,0) :=
      fun q hq ↦ (hw hq).trans hle
    exact ((hclass _ ⟨hp.1,hp.2,le_rfl⟩).mp hmax).2
  · intro hp'
    have hmax : IsMaxOn G W (p.1,p.2,0) :=
      (hclass _ ⟨hp.1,hp.2,le_rfl⟩).mpr ⟨rfl,hp'⟩
    rw [isMaxOn_iff]
    intro q hq
    rw [he,he,sub_le_sub_iff_right]
    exact hmax (show (q.1,q.2,0) ∈ W from ⟨hq.1,hq.2,le_rfl⟩)

private noncomputable def ridgeSample : Fin 2 → ℝ := ![1/2,1/4]

/-- Atlas: genbeta, scale+shape2 held, uniqueness. Generic nonunit
uniqueness is joined to the full unit-shape ridge at the physical endpoint
and the exact rate for the two-observation example. -/
theorem held_scale_shape2_joined :
    (∀ {n : ℕ} (s u : ℝ), u ≠ 1 → ∀ w : Fin n → ℕ, (∀ i, 0 < w i) →
      let param : ℝ × ℝ → Parameters := fun z ↦ (z.1,u,z.2)
      ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
        ∀ p q, UniqueAE.Winner (domain (support s param))
          (likelihood (kernel s param) (normalizer s param) w) x p →
          UniqueAE.Winner (domain (support s param))
            (likelihood (kernel s param) (normalizer s param) w) x q → p = q) ∧
    (∀ {n : ℕ}, 0 < n → ∀ (x : Fin n → ℝ) (s : ℝ), (∀ i, x i ∈ Ioo 0 s) →
      let param : ℝ × ℝ → Parameters := fun q ↦ (q.1,1,q.2)
      let L := fun p ↦ likelihood (kernel s param) (normalizer s param) (fun _ ↦ 1) p x
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      ∀ p ∈ D, IsMaxOn L D p ↔ p.1 * p.2 = (n : ℝ) / ∑ i, log (s / x i)) ∧
    (let param : ℝ × ℝ → Parameters := fun q ↦ (q.1,1,q.2)
     let x : Fin 2 → ℝ := ![1/2,1/4]
     let L := fun p ↦ likelihood (kernel 1 param) (normalizer 1 param) (fun _ ↦ 1) p x
     let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
     ∀ p ∈ D, IsMaxOn L D p ↔ p.1 * p.2 = 2 / (3 * log 2)) := by
  refine ⟨fun s u hu w hw ↦ AE3GenBeta.held_scale_shape2_ae_unique s u hu w hw,
    fun hn x s hx ↦ unit_ridge hn (x := x) (s := s) hx, ?_⟩
  have hx (i : Fin 2) : ridgeSample i ∈ Ioo (0 : ℝ) 1 := by
    fin_cases i <;> norm_num [ridgeSample]
  have he : (∑ i, log (1 / ridgeSample i)) = 3 * log 2 := by
    rw [Fin.sum_univ_two]
    norm_num [ridgeSample]
    rw [show (4 : ℝ) = 2 * 2 by norm_num, log_mul (by norm_num) (by norm_num)]
    ring
  intro param x L D p hp
  have hu := unit_ridge (by decide : 0 < 2) hx p hp
  rw [he] at hu
  exact hu

end UnivariateML.J2GenBeta

end
