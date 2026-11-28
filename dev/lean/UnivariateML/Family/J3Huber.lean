module

public import UnivariateML.Family.Huber

import Mathlib.Tactic.Linarith

set_option linter.style.header false

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.J3Huber

open Huber

variable {n : ℕ}

/-- Atlas huber, epsilon, criterion: positive tuning admits a joint MLE exactly for nonconstant data. -/
theorem joint_criterion (hn : 0 < n) {ε : ℝ} (hε : 0 < ε) (x : Fin n → ℝ) :
    (jointMaximizers ε x).Nonempty ↔ LocationScale.Nonconstant x := by
  refine ⟨?_, joint_exists hε⟩
  rintro ⟨p, hp⟩
  by_contra hc
  let i : Fin n := ⟨0, hn⟩
  have hx : x = fun _ ↦ x i := funext fun j ↦
    not_ne_iff.mp fun hj ↦ hc ⟨j, i, hj⟩
  have hb : BddAbove (logLik ε x '' LocationScale.domain) := by
    refine ⟨logLik ε x p, ?_⟩
    rintro _ ⟨q, hq, rfl⟩
    exact hp.2 hq
  rw [hx] at hb
  exact joint_constant_unbounded hn (x i) hb

/-- Atlas huber, epsilon+mu, criterion, failure and uniqueness: the scale winner is
unique for a nonzero residual and the objective is unbounded for all-zero residuals. -/
theorem held_location (hn : 0 < n) {ε : ℝ} (hε : 0 < ε)
    (x : Fin n → ℝ) (μ : ℝ) :
    ((∃ σ, 0 < σ ∧ IsMaxOn (fun s ↦ logLik ε x (μ, s)) (Ioi 0) σ) ↔
      ∃ i, x i ≠ μ) ∧
    ((∃ i, x i ≠ μ) → ∃! σ, 0 < σ ∧
      IsMaxOn (fun s ↦ logLik ε x (μ, s)) (Ioi 0) σ) ∧
    ((∀ i, x i = μ) → (∀ M : ℝ, ∃ σ > 0, M < logLik ε x (μ, σ)) ∧
      Tendsto (fun σ ↦ logLik ε x (μ, σ)) (𝓝[>] 0) atTop) := by
  refine ⟨⟨?_, fun hx ↦ (heldLocation_existsUnique hε hx).exists⟩,
    heldLocation_existsUnique hε, ?_⟩
  · rintro ⟨σ, _, hs⟩
    by_contra hc
    obtain ⟨s, hpos, hgt⟩ := heldLocation_unbounded hn
      (fun i ↦ not_ne_iff.mp (fun hi ↦ hc ⟨i, hi⟩)) (logLik ε x (μ, σ))
    exact hgt.not_ge (hs hpos)
  · intro hx
    refine ⟨heldLocation_unbounded hn hx, ?_⟩
    have hN : (0 : ℝ) < n := by exact_mod_cast hn
    have hc : clip ε 0 = 0 := by rw [clip, min_eq_right hε.le, max_eq_right (neg_nonpos.mpr hε.le)]
    have hL (σ : ℝ) : logLik ε x (μ, σ) = -(n : ℝ) * log σ := by
      simp [logLik, LocationScale.logLik, hx, rho, hc, nsmul_eq_mul, neg_mul]
    simpa only [hL] using
      tendsto_log_nhdsGT_zero.const_mul_atBot_of_neg (neg_neg_of_pos hN)

private theorem location_interval (hn : 0 < n) {ε σ : ℝ}
    (hε : 0 < ε) (hσ : 0 < σ) (x : Fin n → ℝ) :
    ∃ a b, a ≤ b ∧ locationMaximizers ε x σ = Icc a b ∧
      (a = b ↔ Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * σ)) := by
  by_cases h : Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * σ)
  · obtain ⟨m, _, hm⟩ := (heldScale_unique_iff hn hε hσ x).mpr h
    refine ⟨m, m, le_rfl, ?_, by simp [h]⟩
    ext t
    constructor
    · intro ht
      exact ⟨(hm t ht).symm.le, (hm t ht).le⟩
    · intro ht
      have he : t = m := le_antisymm ht.2 ht.1
      subst t
      assumption
  · let a := Laplace.lowerMedian x hn + ε * σ
    let b := Laplace.upperMedian x hn - ε * σ
    have hab : a < b := by dsimp [a, b]; linarith [lt_of_not_ge h]
    exact ⟨a, b, hab.le, heldScale_interval hn hε hσ ⟨a, le_rfl, hab.le⟩,
      by simp [hab.ne, h]⟩

/-- Atlas huber, epsilon+sigma, uniqueness: the maximizing locations are
the clipped-score roots, with the eroded interval and the singleton test. -/
theorem held_scale (hn : 0 < n) {ε σ : ℝ} (hε : 0 < ε) (hσ : 0 < σ)
    (x : Fin n → ℝ) :
    locationMaximizers ε x σ = {μ | locationScore ε x σ μ = 0} ∧
    ((erodedMedian ε x hn σ).Nonempty →
      locationMaximizers ε x σ = erodedMedian ε x hn σ) ∧
    ((∃! μ, μ ∈ locationMaximizers ε x σ) ↔
      Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * σ)) ∧
    (∃ a b, a ≤ b ∧ locationMaximizers ε x σ = Icc a b ∧
      (a = b ↔ Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * σ))) :=
  ⟨Set.ext (mem_locationMaximizers_iff hε hσ x), heldScale_interval hn hε hσ,
    heldScale_unique_iff hn hε hσ x, location_interval hn hε hσ x⟩

/-- Atlas huber, epsilon, uniqueness: all winners share a scale, with locations
in the eroded median interval when nonempty and a singleton for a narrow gap. -/
theorem joint_geometry (hn : 0 < n) {ε : ℝ} (hε : 0 < ε) (x : Fin n → ℝ) :
    ((¬ LocationScale.Nonconstant x) → jointMaximizers ε x = ∅) ∧
    (∀ p ∈ jointMaximizers ε x,
      jointMaximizers ε x = locationMaximizers ε x p.2 ×ˢ {p.2} ∧
      ((erodedMedian ε x hn p.2).Nonempty →
        jointMaximizers ε x = erodedMedian ε x hn p.2 ×ˢ {p.2}) ∧
      ((∃! q, q ∈ jointMaximizers ε x) ↔
        Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * p.2)) ∧
      (∃ a b, a ≤ b ∧ jointMaximizers ε x = Icc a b ×ˢ {p.2} ∧
        (a = b ↔ Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * p.2)))) := by
  refine ⟨fun h ↦ not_nonempty_iff_eq_empty.mp (fun hw ↦ h ((joint_criterion hn hε x).mp hw)), ?_⟩
  intro p hp
  refine ⟨joint_eq_product hn hε hp, joint_interval hn hε hp, joint_unique_iff hn hε hp, ?_⟩
  obtain ⟨a, b, hab, he, hu⟩ := location_interval hn hε hp.1.2 x
  exact ⟨a, b, hab, (joint_eq_product hn hε hp).trans (congrArg (· ×ˢ {p.2}) he), hu⟩

end UnivariateML.J3Huber

end
