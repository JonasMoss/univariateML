module

public import Asymptotics.Families.GEVFitAttainment
public import UnivariateML.Family.GEV
import all Asymptotics.Families.GEVHeldShapeOracle
import all UnivariateML.Family.GEV

set_option linter.style.header false

/-!
# Global GEV products with a fixed negative shape

The finite log likelihood uses the physical observation x, while the
product model takes its negative. At shape −1 the boundary factor is
positive. All other violations of support make the entire product zero.

## Deviations

The shape is held in [−1,0). The sample must be nonconstant.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Real

namespace Asymptotics.Endpoint.GEV

variable {n : ℕ} {α : ℝ}

private theorem negative_value (x : Fin n → ℝ) {ξ : ℝ} (hξ : ξ < 0)
    {p : ℝ × ℝ} (hp : p ∈ UnivariateML.GEV.domain x ξ) :
    fitLikelihood (fun i ↦ -x i) (p.1, p.2, ξ) =
      exp (UnivariateML.GEV.logLik x ξ p) := by
  rw [fitLikelihood, UnivariateML.GEV.logLik, exp_sum]
  apply Finset.prod_congr rfl
  intro i _
  let b := UnivariateML.GEV.supportArg ξ (x i) p
  have hi : if ξ = -1 then 0 ≤ b else 0 < b := hp.2 i
  simp only [density, neg_neg, ite_eq_right hξ.ne]
  change (if 0 < b then b ^ (-1 - 1 / ξ) * exp (-b ^ (-1 / ξ)) / p.2
    else if ξ = -1 ∧ b = 0 then p.2⁻¹ else 0) =
    exp (-log p.2 + (-1 / ξ - 1) * log b - b ^ (-1 / ξ))
  by_cases hb : 0 < b
  · rw [ite_eq_left hb, exp_sub, exp_add, exp_neg (log p.2), exp_log hp.1,
      show -1 / ξ - 1 = -1 - 1 / ξ by ring, mul_comm _ (log b),
      ← Real.rpow_def_of_pos hb, exp_neg]
    ring
  · have he : ξ = -1 ∧ b = 0 := by
      split at hi
      · exact ⟨by assumption, le_antisymm (not_lt.mp hb) hi⟩
      · contradiction
    rw [ite_eq_right hb, ite_eq_left he, he.2, he.1]
    simp [exp_neg, exp_log hp.1]

private theorem outside (x : Fin n → ℝ) {ξ : ℝ} (hξ : ξ < 0)
    {p : ℝ × ℝ} (hs : 0 < p.2) (hp : p ∉ UnivariateML.GEV.domain x ξ) :
    fitLikelihood (fun i ↦ -x i) (p.1, p.2, ξ) = 0 := by
  obtain ⟨i, hi⟩ := not_forall.mp (fun h ↦ hp ⟨hs, h⟩)
  apply Finset.prod_eq_zero (Finset.mem_univ i)
  simp only [UnivariateML.GEV.supportArg] at hi
  simp only [density, neg_neg, ite_eq_right hξ.ne]
  split_ifs <;> split_ifs at hi <;> grind

/-- Product maximizers coincide with the physical location-scale MLE.
In particular a violating trial cannot tie a supported optimum. -/
theorem held_product_iff (hα : 1 ≤ α) (x : Fin n → ℝ)
    (hx : UnivariateML.LocationScale.Nonconstant x) (p : Param) :
    (p ∈ heldShapeDomain α ∧ IsMaxOn (fitLikelihood (fun i ↦ -x i))
      (heldShapeDomain α) p) ↔
    p.2.2 = -1 / α ∧ UnivariateML.GEV.IsMLE x (-1 / α) (p.1, p.2.1) := by
  have ha : 0 < α := zero_lt_one.trans_le hα
  have hξ : -1 / α < 0 := div_neg_of_neg_of_pos (by norm_num) ha
  have hlo : -1 ≤ -1 / α := (le_div_iff₀ ha).mpr (by linarith)
  have mem (q : ℝ × ℝ) (hs : 0 < q.2) : (q.1, q.2, -1 / α) ∈ heldShapeDomain α :=
    ⟨⟨hs, hlo, hξ.le.trans zero_le_one⟩, rfl⟩
  rcases p with ⟨m, σ, ξ⟩
  constructor
  · rintro ⟨⟨⟨hs, _⟩, rfl⟩, hm⟩
    have hd : (m, σ) ∈ UnivariateML.GEV.domain x (-1 / α) := by
      obtain ⟨i, _, _⟩ := hx
      obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ x ⟨i, Finset.mem_univ _⟩
      have hq : (x j, (1 : ℝ)) ∈ UnivariateML.GEV.domain x (-1 / α) := by
        refine ⟨one_pos, fun k ↦ ?_⟩
        have ht := mul_nonneg_of_nonpos_of_nonpos hξ.le (sub_nonpos.mpr (hj k (Finset.mem_univ _)))
        simp only [UnivariateML.GEV.supportArg, div_one]
        split <;> linarith
      by_contra h
      have hh := hm (mem _ hq.1)
      simp only [Set.mem_ofPred_eq] at hh
      rw [negative_value x hξ hq, outside x hξ (p := (m, σ)) hs h] at hh
      exact (exp_pos _).not_ge hh
    refine ⟨rfl, hd, ?_⟩
    intro q hq
    have hh := hm (mem q hq.1)
    simp only [Set.mem_ofPred_eq] at hh
    rw [negative_value x hξ hq, negative_value x hξ hd] at hh
    exact exp_le_exp.mp hh
  · rintro ⟨rfl, hd, hm⟩
    refine ⟨mem _ hd.1, ?_⟩
    rintro ⟨u, t, η⟩ ⟨⟨ht, _⟩, rfl⟩
    simp only [Set.mem_ofPred_eq]
    rw [negative_value x hξ hd]
    by_cases h : (u, t) ∈ UnivariateML.GEV.domain x (-1 / α)
    · rw [negative_value x hξ h]
      exact exp_le_exp.mpr (hm h)
    · rw [outside x hξ (p := (u, t)) ht h]
      exact (exp_pos _).le

theorem negative_unique (hα : 1 ≤ α) (x : Fin n → ℝ)
    (hx : UnivariateML.LocationScale.Nonconstant x) :
    ∃! p, p ∈ heldShapeDomain α ∧ IsMaxOn (fitLikelihood (fun i ↦ -x i))
      (heldShapeDomain α) p := by
  have ha : 0 < α := zero_lt_one.trans_le hα
  obtain ⟨i, _, _⟩ := id hx
  obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ x ⟨i, Finset.mem_univ _⟩
  obtain ⟨q, hq⟩ := (UnivariateML.GEV.fixed_shape_exists_iff (xi := -1 / α) hx
    (fun k ↦ hj k (Finset.mem_univ _)) ⟨j, rfl⟩).mpr
    ⟨(le_div_iff₀ ha).mpr (by linarith),
      fun h ↦ ((div_neg_of_neg_of_pos (by norm_num : (-1 : ℝ) < 0) ha).not_gt h).elim⟩
  refine ⟨(q.1, q.2, -1 / α), (held_product_iff hα x hx _).mpr ⟨rfl, hq⟩, ?_⟩
  rintro ⟨m, t, ξ⟩ hp
  obtain ⟨rfl, h⟩ := (held_product_iff hα x hx _).mp hp
  obtain rfl : (m, t) = q := UnivariateML.GEV.fixed_shape_unique hx h hq
  rfl

end Asymptotics.Endpoint.GEV

end
