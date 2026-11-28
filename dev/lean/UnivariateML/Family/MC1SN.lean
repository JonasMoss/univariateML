module

public import UnivariateML.Family.LocScaleSN

import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section

open Set Filter Real UnivariateML.SkewLSSN UnivariateML.SkewLSGaussian
open scoped Topology

namespace UnivariateML.MC1SN

private theorem right_limit {n : ℕ} (x : Fin n → ℝ) {ξ ω : ℝ}
    (hω : 0 < ω) (hx : ∀ j, ξ ≤ x j) :
    Tendsto (fun α : ℝ ↦ ∏ j, density α ξ ω (x j)) atTop
      (𝓝 (LocScaleSN.oneSidedEnvelope x ξ ω)) := by
  have h := half_normal_path x ξ hω
  have he : (∏ j, (2 * φ ((x j - ξ)/ω) / ω) *
      (if ξ < x j then 1 else if x j < ξ then 0 else 1/2)) =
      LocScaleSN.oneSidedEnvelope x ξ ω := by
    unfold LocScaleSN.oneSidedEnvelope
    apply Finset.prod_congr rfl
    intro j _
    rcases (hx j).eq_or_lt with he | he
    · simp [he]
    · simp [he, he.ne']
  simpa only [he] using h

private theorem reflect_density (α ξ ω x : ℝ) :
    density (-α) (-ξ) ω (-x) = density α ξ ω x := by
  have he : (-x - -ξ)/ω = -((x-ξ)/ω) := by ring
  unfold density
  rw [he, neg_mul_neg]
  congr 2
  simp [phi_formula]

private theorem left_limit {n : ℕ} (x : Fin n → ℝ) {ξ ω : ℝ}
    (hω : 0 < ω) (hx : ∀ j, x j ≤ ξ) :
    Tendsto (fun α : ℝ ↦ ∏ j, density α ξ ω (x j)) atBot
      (𝓝 (LocScaleSN.oneSidedEnvelope x ξ ω)) := by
  let y (j : Fin n) := -x j
  have he : LocScaleSN.oneSidedEnvelope y (-ξ) ω = LocScaleSN.oneSidedEnvelope x ξ ω := by
    unfold LocScaleSN.oneSidedEnvelope
    apply Finset.prod_congr rfl
    intro i _
    have hz : (y i - -ξ)/ω = -((x i-ξ)/ω) := by dsimp [y]; ring
    rw [hz]
    simp [phi_formula, y]
  have h := (right_limit y hω (fun j ↦ neg_le_neg (hx j))).comp
    tendsto_neg_atBot_atTop
  rw [he] at h
  change Tendsto (fun α : ℝ ↦ ∏ j, density (-α) (-ξ) ω (-x j)) atBot
    (𝓝 (LocScaleSN.oneSidedEnvelope x ξ ω)) at h
  simpa only [reflect_density] using h

private theorem collapse_path {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (ξ α : ℝ)
    (hx : ∀ j, x j = ξ) :
    Tendsto (fun s ↦ logLik α x (ξ,s)) (𝓝[>] 0) atTop := by
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  let C := 2 * φ 0 * Φ 0
  have hC : 0 < C := mul_pos (mul_pos (by norm_num) (phi_pos _)) (cdf_pos _)
  have h : Tendsto (fun s : ℝ ↦ -(n : ℝ) * log s + n * log C) (𝓝[>] 0) atTop :=
    tendsto_atTop_add_const_right _ _
      (tendsto_log_nhdsGT_zero.const_mul_atBot_of_neg (neg_neg_of_pos hN))
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with s hs
  have hs' : 0 < s := hs
  have hd (j : Fin n) : density α ξ s (x j) = C/s := by
    rw [hx, density, sub_self, zero_div, mul_zero]
    dsimp [C]
    ring
  unfold logLik
  simp only [hd, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    log_div hC.ne' hs'.ne']
  ring

/-- A single strict residual sign selects the corresponding infinite-slant
path with half density at each tie. All-zero residuals give collapse. -/
theorem held_location_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (ξ : ℝ) :
    let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 ξ p.2 (x j)
    let ω := Normal.sd x ξ
    let B := LocScaleSN.oneSidedEnvelope x ξ ω
    let M := fun p : ℝ × ℝ ↦ logLik p.1 x (ξ,p.2)
    let Right := (∀ j, ξ ≤ x j) ∧ ∃ j, ξ < x j
    let Left := (∀ j, x j ≤ ξ) ∧ ∃ j, x j < ξ
    ((¬ ∃ p ∈ D, IsMaxOn M D p) ↔ Right ∨ Left ∨ ∀ j, x j = ξ) ∧
    ((Right ∨ Left) → IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
    (Right → Tendsto (fun α : ℝ ↦ L (α,ω)) atTop (𝓝 B)) ∧
    (Left → Tendsto (fun α : ℝ ↦ L (α,ω)) atBot (𝓝 B)) ∧
    ((∀ j, x j = ξ) → (¬ BddAbove (M '' D)) ∧
      ∀ α, Tendsto (fun s ↦ M (α,s)) (𝓝[>] 0) atTop) := by
  intro D L ω B M Right Left
  have hω (h : ∃ j, x j ≠ ξ) : 0 < ω := ((Normal.heldMean hn h ω).mpr rfl).1
  refine ⟨?_, LocScaleSN.held_location_one_sign_failure hn x ξ, ?_, ?_,
    fun hz ↦ ⟨LocScaleSN.held_location_zero_residual_failure hn x ξ hz,
      fun α ↦ collapse_path hn x ξ α hz⟩⟩
  · have hcrit := (LocScaleSN.held_location_criterion_unique hn x ξ).1
    change (∃ p ∈ D, IsMaxOn M D p) ↔ _ at hcrit
    rw [hcrit]
    constructor
    · intro h
      by_cases hr : ∃ j, ξ < x j
      · exact Or.inl ⟨fun j ↦ le_of_not_gt (fun hj ↦ h ⟨hr, j, hj⟩),hr⟩
      · by_cases hl : ∃ j, x j < ξ
        · exact Or.inr (Or.inl ⟨fun j ↦ le_of_not_gt (fun hj ↦ hr ⟨j,hj⟩),hl⟩)
        · exact Or.inr (Or.inr fun j ↦
            (le_of_not_gt (fun hj ↦ hr ⟨j,hj⟩)).antisymm
              (le_of_not_gt (fun hj ↦ hl ⟨j,hj⟩)))
    · rintro (⟨hr,_⟩ | ⟨hl,_⟩ | hz) ⟨⟨i,hi⟩,⟨j,hj⟩⟩
      · exact hj.not_ge (hr j)
      · exact hi.not_ge (hl i)
      · exact hi.ne' (hz i)
  · rintro ⟨h,i,hi⟩
    exact right_limit x (hω ⟨i,hi.ne'⟩) h
  · rintro ⟨h,i,hi⟩
    exact left_limit x (hω ⟨i,hi.ne⟩) h

end UnivariateML.MC1SN

end
