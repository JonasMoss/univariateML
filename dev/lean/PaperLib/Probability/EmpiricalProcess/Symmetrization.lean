module

public import PaperLib.Probability.EmpiricalProcess.Basic

import Mathlib.Analysis.SpecialFunctions.Trigonometric.Series

/-!
# Rademacher Complexity, Contraction Principles, and Empirical Symmetrization

Sign-cube, empirical, and population Rademacher complexities, calculus and convex-hull invariance,
Massart's finite-class lemma, Ledoux–Talagrand Lipschitz contraction, Gini–Vapnik–Chervonenkis
symmetrization, and `[Nontrivial]` separation witnesses on `Fin 2 → ℝ`.

## Main declarations
- `ProbabilityTheory.rademacherComplexity`, `ProbabilityTheory.absRademacherComplexity`,
  `ProbabilityTheory.empiricalRademacherComplexity`,
  `ProbabilityTheory.absEmpiricalRademacherComplexity`,
  `ProbabilityTheory.populationRademacherComplexity`,
  `ProbabilityTheory.absPopulationRademacherComplexity`.
- `ProbabilityTheory.empiricalRademacherComplexity_convexHull`,
  `ProbabilityTheory.expect_sup'_sum_rademacher_le`,
  `ProbabilityTheory.absEmpiricalRademacherComplexity_le_of_eval_finset`,
  `ProbabilityTheory.empiricalRademacherComplexity_comp_lipschitz_le`,
  `ProbabilityTheory.integral_empiricalSupDiscrepancy_le_two_mul_of_bdd`,
  `ProbabilityTheory.exists_strict_lipschitz_contraction`.
-/

@[expose] public section
noncomputable section

open Filter MeasureTheory Real Set
open scoped BigOperators Pointwise ProbabilityTheory Topology

namespace ProbabilityTheory
/-! ### Empirical, Coordinate-Free, and Population Rademacher Complexities -/
local notation "cDec" => Classical.decEq
local notation "cProp" => Classical.propDecidable
local notation "exp_le" => Finset.expect_le_expect
local notation "exp_congr" => Finset.expect_congr
local notation "exp_div_card" => Fintype.expect_eq_sum_div_card
local notation "sup'_csSup" => Finset.sup'_eq_csSup_image
local notation "mul_le_left" => mul_le_mul_of_nonneg_left
local notation "z[" u "]" => ((u : ℤ) : ℝ)
section RademacherDefinitions
private lemma sSup_zero_img {ι : Type*} (s : Set ι) : sSup ((fun _ : ι ↦ (0 : ℝ)) '' s) = 0 := by
  rcases s.eq_empty_or_nonempty with rfl | hs <;> simp [*]
variable {α κ κ' : Type*} [Fintype κ] [Fintype κ']
private lemma univ_pi_units_congr (d₁ d₂ : DecidableEq κ) :
    @Finset.univ (κ → ℤˣ) (@Pi.instFintype κ (fun _ ↦ ℤˣ) d₁ _ _) =
      @Finset.univ (κ → ℤˣ) (@Pi.instFintype κ (fun _ ↦ ℤˣ) d₂ _ _) := by ext; simp
/-- One-sided sign-cube Rademacher complexity of $T \subseteq \mathbb{R}^\kappa$. -/
def rademacherComplexity (T : Set (κ → ℝ)) : ℝ := let _ := Classical.decEq κ;
  𝔼 ε : κ → ℤˣ, sSup ((fun v : κ → ℝ ↦ (Fintype.card κ : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * v i) '' T)
/-- Definitional expansion of `rademacherComplexity`. -/
lemma rademacherComplexity_def (T : Set (κ → ℝ)) :
    let _ := Classical.decEq κ; rademacherComplexity T = 𝔼 ε : κ → ℤˣ,
      sSup ((fun v : κ → ℝ ↦ (Fintype.card κ : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * v i) '' T) := rfl
/-- Absolute sign-cube Rademacher complexity of $T \subseteq \mathbb{R}^\kappa$. -/
def absRademacherComplexity (T : Set (κ → ℝ)) : ℝ := let _ := Classical.decEq κ;
  𝔼 ε : κ → ℤˣ, sSup ((fun v : κ → ℝ ↦ |(Fintype.card κ : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * v i|) '' T)
/-- Definitional expansion of `absRademacherComplexity`. -/
lemma absRademacherComplexity_def (T : Set (κ → ℝ)) :
    let _ := Classical.decEq κ; absRademacherComplexity T = 𝔼 ε : κ → ℤˣ,
      sSup ((fun v : κ → ℝ ↦ |(Fintype.card κ : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * v i|) '' T) := rfl
/-- One-sided empirical Rademacher complexity $\widehat{\mathfrak{R}}_x(\mathcal{F})$. -/
def empiricalRademacherComplexity (ℱ : Set (α → ℝ)) (x : κ → α) : ℝ := let _ := Classical.decEq κ;
  𝔼 ε : κ → ℤˣ, sSup ((fun f : α → ℝ ↦ (Fintype.card κ : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * f (x i)) ''
      ℱ)
/-- Definitional expansion of `empiricalRademacherComplexity`. -/
lemma empiricalRademacherComplexity_def (ℱ : Set (α → ℝ)) (x : κ → α) :
    let _ := Classical.decEq κ; empiricalRademacherComplexity ℱ x = 𝔼 ε : κ → ℤˣ,
      sSup ((fun f : α → ℝ ↦ (Fintype.card κ : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * f (x i)) '' ℱ) := rfl
/-- Absolute empirical Rademacher complexity of $\mathcal{F}$ on $x : \kappa \to \alpha$. -/
def absEmpiricalRademacherComplexity (ℱ : Set (α → ℝ)) (x : κ → α) : ℝ := let _ := cDec κ;
  𝔼 ε : κ → ℤˣ, sSup ((fun f : α → ℝ ↦ |(Fintype.card κ : ℝ)⁻¹ * ∑ i, z[ε i] * f (x i)|) '' ℱ)
/-- Definitional expansion of `absEmpiricalRademacherComplexity`. -/
lemma absEmpiricalRademacherComplexity_def (ℱ : Set (α → ℝ)) (x : κ → α) :
    let _ := Classical.decEq κ; absEmpiricalRademacherComplexity ℱ x = 𝔼 ε : κ → ℤˣ,
      sSup ((fun f : α → ℝ ↦ |(Fintype.card κ : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * f (x i)|) '' ℱ) := rfl
/-- `empiricalRademacherComplexity` equals `rademacherComplexity` of the sample evaluation image. -/
theorem empiricalRademacherComplexity_eq_rademacherComplexity (ℱ : Set (α → ℝ)) (x : κ → α) :
    empiricalRademacherComplexity ℱ x = rademacherComplexity ((fun f i ↦ f (x i)) '' ℱ) := by
  simp only [empiricalRademacherComplexity_def, rademacherComplexity_def, Set.image_image]
/-- `absEmpiricalRademacherComplexity` equals `absRademacherComplexity` of the evaluation image. -/
theorem absEmpiricalRademacherComplexity_eq_absRademacherComplexity (ℱ : Set (α → ℝ)) (x : κ → α) :
    absEmpiricalRademacherComplexity ℱ x = absRademacherComplexity ((fun f i ↦ f (x i)) '' ℱ) := by
  simp only [absEmpiricalRademacherComplexity_def, absRademacherComplexity_def, Set.image_image]
local notation "eRad_rad" => empiricalRademacherComplexity_eq_rademacherComplexity
local notation "aeRad_rad" => absEmpiricalRademacherComplexity_eq_absRademacherComplexity
private lemma expect_sign_zero [DecidableEq κ] (v₀ : κ → ℝ) :
    (𝔼 ε : κ → ℤˣ, ∑ i, z[ε i] * v₀ i) = 0 := by
  have h : (𝔼 ε : κ → ℤˣ, ∑ i, z[ε i] * v₀ i) = -𝔼 ε : κ → ℤˣ, ∑ i, z[ε i] * v₀ i := by
    rw [← Finset.expect_neg_distrib]; exact Fintype.expect_equiv (Equiv.neg (κ → ℤˣ)) _ _ fun _ ↦
      by simp [Finset.sum_neg_distrib]
  linarith
/-- The one-sided Rademacher complexity of the empty set is `0`. -/
@[simp] theorem rademacherComplexity_empty : rademacherComplexity (∅ : Set (κ → ℝ)) = 0 := by
  simp [rademacherComplexity_def]
/-- The absolute Rademacher complexity of the empty set is `0`. -/
@[simp] theorem absRademacherComplexity_empty : absRademacherComplexity (∅ : Set (κ → ℝ)) = 0 := by
  simp [absRademacherComplexity_def]
/-- The one-sided empirical Rademacher complexity of the empty class is `0`. -/
@[simp] theorem empiricalRademacherComplexity_empty (x : κ → α) :
    empiricalRademacherComplexity (∅ : Set (α → ℝ)) x = 0 := by simp [eRad_rad]
/-- The absolute empirical Rademacher complexity of the empty class is `0`. -/
@[simp] theorem absEmpiricalRademacherComplexity_empty (x : κ → α) :
    absEmpiricalRademacherComplexity (∅ : Set (α → ℝ)) x = 0 := by simp [aeRad_rad]
/-- On an empty index type, `rademacherComplexity` equals `0`. -/
@[simp] theorem rademacherComplexity_of_isEmpty [IsEmpty κ] (T : Set (κ → ℝ)) : rademacherComplexity
    T = 0 := by simp [rademacherComplexity_def, Fintype.card_eq_zero, sSup_zero_img]
/-- On an empty index type, `absRademacherComplexity` equals `0`. -/
@[simp] theorem absRademacherComplexity_of_isEmpty [IsEmpty κ] (T : Set (κ → ℝ)) :
    absRademacherComplexity T = 0 := by
  simp [absRademacherComplexity_def, Fintype.card_eq_zero, sSup_zero_img]
/-- On an empty index type, `empiricalRademacherComplexity` equals `0`. -/
@[simp] theorem empiricalRademacherComplexity_of_isEmpty [IsEmpty κ] (ℱ : Set (α → ℝ)) (x : κ → α) :
    empiricalRademacherComplexity ℱ x = 0 := by simp [eRad_rad]
/-- On an empty index type, `absEmpiricalRademacherComplexity` equals `0`. -/
@[simp] theorem absEmpiricalRademacherComplexity_of_isEmpty [IsEmpty κ] (ℱ : Set (α → ℝ)) (x : κ →
    α) : absEmpiricalRademacherComplexity ℱ x = 0 := by simp [aeRad_rad]
/-- The one-sided Rademacher complexity of a singleton `{v₀}` vanishes. -/
@[simp] theorem rademacherComplexity_singleton (v₀ : κ → ℝ) : rademacherComplexity ({v₀} : Set (κ →
    ℝ)) = 0 := by
  let _ := cDec κ; simp only [rademacherComplexity_def, image_singleton,
    csSup_singleton, ← Finset.mul_expect, expect_sign_zero, mul_zero]
/-- The one-sided empirical Rademacher complexity of a singleton class `{f₀}` vanishes. -/
@[simp] theorem empiricalRademacherComplexity_singleton (f₀ : α → ℝ) (x : κ → α) :
    empiricalRademacherComplexity ({f₀} : Set (α → ℝ)) x = 0 := by simp [eRad_rad]
private lemma expect_sSup_comp_equiv (e : κ' ≃ κ) (T : Set (κ → ℝ)) (g : ℝ → ℝ) :
    (let _ := cDec κ'; 𝔼 δ : κ' → ℤˣ, sSup ((fun v ↦ g ((Fintype.card κ' : ℝ)⁻¹ * ∑ j, z[δ j] * v
      j)) '' ((· ∘ e) '' T))) = (let _ := cDec κ; 𝔼 ε : κ → ℤˣ, sSup ((fun v ↦ g ((Fintype.card κ :
      ℝ)⁻¹ * ∑ i, z[ε i] * v i)) '' T)) := by
  let _ := cDec κ; let _ := cDec κ'; dsimp only; rw [Fintype.card_congr e]; refine
    Fintype.expect_equiv (e.arrowCongr (Equiv.refl ℤˣ)) _ _ fun δ ↦ ?_; rw [← image_comp]; congr 1
  ext; exact exists_congr fun v ↦ and_congr_right fun _ ↦ by dsimp only; rw [← e.sum_comp]; simp
/-- Reindexing coordinates along an equivalence `e : κ' ≃ κ` preserves `rademacherComplexity`. -/
@[simp] theorem rademacherComplexity_comp_equiv (e : κ' ≃ κ) (T : Set (κ → ℝ)) :
    rademacherComplexity ((fun v : κ → ℝ ↦ v ∘ e) '' T) = rademacherComplexity T :=
    expect_sSup_comp_equiv e T id
/-- Reindexing coordinates along an equivalence `e : κ' ≃ κ` preserves
`absRademacherComplexity`. -/
@[simp] theorem absRademacherComplexity_comp_equiv (e : κ' ≃ κ) (T : Set (κ → ℝ)) :
    absRademacherComplexity ((fun v : κ → ℝ ↦ v ∘ e) '' T) = absRademacherComplexity T :=
    expect_sSup_comp_equiv e T abs
/-- Reindexing a sample along an equivalence `e : κ' ≃ κ` preserves
`empiricalRademacherComplexity`. -/
@[simp] theorem empiricalRademacherComplexity_comp_equiv (e : κ' ≃ κ) (ℱ : Set (α → ℝ)) (x : κ → α)
    : empiricalRademacherComplexity ℱ (x ∘ e) = empiricalRademacherComplexity ℱ x := by
  simp_rw [eRad_rad, ← rademacherComplexity_comp_equiv e, ← image_comp]; rfl
/-- Reindexing a sample along an equivalence `e : κ' ≃ κ` preserves
`absEmpiricalRademacherComplexity`. -/
@[simp] theorem absEmpiricalRademacherComplexity_comp_equiv (e : κ' ≃ κ) (ℱ : Set (α → ℝ)) (x : κ →
    α) : absEmpiricalRademacherComplexity ℱ (x ∘ e) = absEmpiricalRademacherComplexity ℱ x := by
  simp_rw [aeRad_rad, ← absRademacherComplexity_comp_equiv e, ← image_comp]; rfl
/-- Finite-set `Finset.sup'` form of `rademacherComplexity`. -/
theorem rademacherComplexity_coe_finset (S : Finset (κ → ℝ)) (hS : S.Nonempty) : let _ := cDec κ;
    rademacherComplexity (S : Set (κ → ℝ)) = 𝔼 ε : κ → ℤˣ, S.sup' hS fun v ↦
      (Fintype.card κ : ℝ)⁻¹ * ∑ i, z[ε i] * v i := exp_congr rfl fun _ _ ↦ (sup'_csSup _ _ _).symm
/-- Finite-set `Finset.sup'` form of `absRademacherComplexity`. -/
theorem absRademacherComplexity_coe_finset (S : Finset (κ → ℝ)) (hS : S.Nonempty) : let _ := cDec κ;
    absRademacherComplexity (S : Set (κ → ℝ)) = 𝔼 ε : κ → ℤˣ, S.sup' hS fun v ↦
      |(Fintype.card κ : ℝ)⁻¹ * ∑ i, z[ε i] * v i| :=
  exp_congr rfl fun _ _ ↦ (sup'_csSup _ _ _).symm
end RademacherDefinitions
section PopulationRademacherDefinitions
variable {α : Type*} [MeasurableSpace α] (κ : Type*) [Fintype κ] (P : Measure α)
/-- One-sided population Rademacher complexity $\mathfrak{R}_{\kappa, P}(\mathcal{F})$. -/
def populationRademacherComplexity (ℱ : Set (α → ℝ)) : ℝ :=
  ∫ x : κ → α, empiricalRademacherComplexity ℱ x ∂Measure.pi (fun _ : κ ↦ P)
/-- Definitional expansion of `populationRademacherComplexity`. -/
lemma populationRademacherComplexity_def (ℱ : Set (α → ℝ)) : populationRademacherComplexity κ P ℱ =
    ∫ x : κ → α, empiricalRademacherComplexity ℱ x ∂Measure.pi (fun _ : κ ↦ P) := rfl
/-- Absolute population Rademacher complexity over $(\kappa, P)$. -/
def absPopulationRademacherComplexity (ℱ : Set (α → ℝ)) : ℝ :=
  ∫ x : κ → α, absEmpiricalRademacherComplexity ℱ x ∂Measure.pi (fun _ : κ ↦ P)
/-- Definitional expansion of `absPopulationRademacherComplexity`. -/
lemma absPopulationRademacherComplexity_def (ℱ : Set (α → ℝ)) : absPopulationRademacherComplexity κ
    P ℱ = ∫ x : κ → α, absEmpiricalRademacherComplexity ℱ x ∂Measure.pi (fun _ : κ ↦ P) := rfl
/-- The one-sided population Rademacher complexity of the empty class is `0`. -/
@[simp] theorem populationRademacherComplexity_empty : populationRademacherComplexity κ P (∅ : Set
    (α → ℝ)) = 0 := by simp [populationRademacherComplexity_def]
/-- The absolute population Rademacher complexity of the empty class is `0`. -/
@[simp] theorem absPopulationRademacherComplexity_empty : absPopulationRademacherComplexity κ P (∅ :
    Set (α → ℝ)) = 0 := by simp [absPopulationRademacherComplexity_def]
/-- On an empty index type, `populationRademacherComplexity` equals `0`. -/
@[simp] theorem populationRademacherComplexity_of_isEmpty [IsEmpty κ] (ℱ : Set (α → ℝ)) :
    populationRademacherComplexity κ P ℱ = 0 := by simp [populationRademacherComplexity_def]
/-- On an empty index type, `absPopulationRademacherComplexity` equals `0`. -/
@[simp] theorem absPopulationRademacherComplexity_of_isEmpty [IsEmpty κ] (ℱ : Set (α → ℝ)) :
    absPopulationRademacherComplexity κ P ℱ = 0 := by simp [absPopulationRademacherComplexity_def]
/-- The one-sided population Rademacher complexity of a singleton class `{f₀}` vanishes. -/
@[simp] theorem populationRademacherComplexity_singleton (f₀ : α → ℝ) :
    populationRademacherComplexity κ P ({f₀} : Set (α → ℝ)) = 0 := by
  simp [populationRademacherComplexity_def]
end PopulationRademacherDefinitions
section PopulationReindex
variable {α κ κ' : Type*} [MeasurableSpace α] [Fintype κ] [Fintype κ']
private lemma integral_pi_comp_equiv (e : κ' ≃ κ) (P : Measure α) [SigmaFinite P] (g : (κ' → α) → ℝ)
    : ∫ y, g y ∂Measure.pi (fun _ : κ' ↦ P) = ∫ x, g (x ∘ e) ∂Measure.pi (fun _ : κ ↦ P) := by
  have mp := (measurePreserving_piCongrLeft (fun _ : κ ↦ P) e).symm; rw [← mp.integral_comp
    (MeasurableEquiv.measurableEmbedding _)]; rfl
/-- Reindexing invariance of `populationRademacherComplexity` along `e : κ' ≃ κ`. -/
theorem populationRademacherComplexity_comp_equiv (e : κ' ≃ κ) (P : Measure α) [SigmaFinite P] (ℱ :
    Set (α → ℝ)) : populationRademacherComplexity κ' P ℱ = populationRademacherComplexity κ P ℱ :=
  by simp_rw [populationRademacherComplexity_def, integral_pi_comp_equiv e P,
    empiricalRademacherComplexity_comp_equiv]
/-- Reindexing invariance of `absPopulationRademacherComplexity` along `e : κ' ≃ κ`. -/
theorem absPopulationRademacherComplexity_comp_equiv (e : κ' ≃ κ) (P : Measure α) [SigmaFinite P] (ℱ
    : Set (α → ℝ)) : absPopulationRademacherComplexity κ' P ℱ = absPopulationRademacherComplexity κ
    P ℱ := by simp_rw [absPopulationRademacherComplexity_def, integral_pi_comp_equiv e P,
      absEmpiricalRademacherComplexity_comp_equiv]
end PopulationReindex
/-! ### Algebraic Calculus and Convex-Hull Invariance -/
local notation "radC" => rademacherComplexity
local notation "aradC" => absRademacherComplexity
local notation "eRad" => empiricalRademacherComplexity
local notation "aeRad" => absEmpiricalRademacherComplexity
local notation "pRad" => populationRademacherComplexity
local notation "eExp" => empiricalExpectation
local notation "eSup" => empiricalSupExcess
local notation "eDisc" => empiricalSupDiscrepancy
local notation "eRad_rad" => empiricalRademacherComplexity_eq_rademacherComplexity
local notation "aeRad_rad" => absEmpiricalRademacherComplexity_eq_absRademacherComplexity
section RademacherCalculus
private lemma abs_unit_mul (u : ℤˣ) (r : ℝ) : |z[u] * r| = |r| := by
  rcases Int.units_eq_one_or u with rfl | rfl <;> simp
private lemma sSup_abs_image (A : Set ℝ) : sSup (abs '' A) = sSup (A ∪ (-·) '' A) := by
  rcases A.eq_empty_or_nonempty with rfl | hA; · simp
  have hiff (C : ℝ) : C ∈ upperBounds (abs '' A) ↔ C ∈ upperBounds (A ∪ (-·) '' A) :=
    ⟨by rintro hC x (h | ⟨u, h, rfl⟩); exacts [(le_abs_self x).trans (hC ⟨x, h, rfl⟩),
      (neg_le_abs u).trans (hC ⟨u, h, rfl⟩)],
     by rintro hC _ ⟨u, hu, rfl⟩; exact abs_le.mpr ⟨neg_le.mp (hC (Or.inr ⟨u, hu, rfl⟩)),
       hC (Or.inl hu)⟩⟩
  by_cases hb : BddAbove (abs '' A)
  · obtain ⟨C, hC⟩ := hb; have hbu : BddAbove (A ∪ (-·) '' A) := ⟨C, (hiff C).mp hC⟩
    exact le_antisymm (csSup_le (hA.image _) ((hiff _).mpr fun _ hx ↦ le_csSup hbu hx))
      (csSup_le (hA.mono subset_union_left) ((hiff _).mp fun _ hx ↦ le_csSup ⟨C, hC⟩ hx))
  · exact (Real.sSup_of_not_bddAbove hb).trans
      (Real.sSup_of_not_bddAbove fun ⟨C, hC⟩ ↦ hb ⟨C, (hiff C).mpr hC⟩).symm
private lemma bdd_union_neg {α κ : Type*} {ℱ : Set (α → ℝ)} {x : κ → α}
    (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ C) :
    ∃ C, ∀ h ∈ ℱ ∪ (-·) '' ℱ, ∀ i : κ, |h (x i)| ≤ C := by
  obtain ⟨C, hC⟩ := hbdd; refine ⟨C, ?_⟩
  rintro h (hf | ⟨f, hf, rfl⟩) i; exacts [hC h hf i, (abs_neg _).trans_le (hC f hf i)]
private lemma bdd_cvx {α κ : Type*} {ℱ : Set (α → ℝ)} {x : κ → α} (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f
    (x i)| ≤ C) : ∃ C, ∀ g ∈ convexHull ℝ ℱ, ∀ i : κ, |g (x i)| ≤ C := by
  obtain ⟨C, hC⟩ := hbdd; refine ⟨max C 0, fun g hg i ↦ ?_⟩; refine mem_convexHull_iff.mp hg {h : α
    → ℝ | |h (x i)| ≤ max C 0} (fun f hf ↦ (hC f hf i).trans (le_max_left C 0)) fun u hu v hv a b ha
    hb hab ↦ ?_
  simp only [mem_ofPred_eq, Pi.add_apply, Pi.smul_apply, smul_eq_mul] at hu hv ⊢
  exact (abs_add_le _ _).trans ((by simp [abs_mul, abs_of_nonneg ha, abs_of_nonneg hb] :
    |a * u (x i)| + |b * v (x i)| = a * |u (x i)| + b * |v (x i)|).trans_le ((add_le_add
      (mul_le_left hu ha) (mul_le_left hv hb)).trans_eq
        (by rw [← add_mul, hab, one_mul])))
private lemma sSup_smul_eq {α : Type*} {c s : ℝ} (hc : 0 ≤ c) (ℱ : Set (α → ℝ)) (q : (α → ℝ) → ℝ)
    (hsq : ∀ f, q (s • f) = c * q f) : sSup (q '' ((s • ·) '' ℱ)) = c * sSup (q '' ℱ) := by
  rw [show q '' ((s • ·) '' ℱ) = c • (q '' ℱ) by
    rw [← image_smul, ← image_comp, ← image_comp]; ext y; simp only [mem_image, Function.comp_apply,
      smul_eq_mul]; exact exists_congr fun f ↦ and_congr_right fun _ ↦ by rw [hsq f],
    Real.sSup_smul_of_nonneg hc, smul_eq_mul]
variable {α κ : Type*} [Fintype κ]
private abbrev radPair (ε : κ → ℤˣ) (v : κ → ℝ) : ℝ := (Fintype.card κ : ℝ)⁻¹ * ∑ i, z[ε i] * v i
private lemma empRad_eq [DecidableEq κ] (ℱ : Set (α → ℝ)) (x : κ → α) : eRad ℱ x = 𝔼 ε : κ → ℤˣ,
    sSup ((fun f ↦ radPair ε (f ∘ x)) '' ℱ) := by
  rw [empiricalRademacherComplexity_def, univ_pi_units_congr (cDec κ) ‹DecidableEq κ›]; rfl
private lemma absEmpRad_eq [DecidableEq κ] (ℱ : Set (α → ℝ)) (x : κ → α) : aeRad ℱ x = 𝔼 ε : κ → ℤˣ,
    sSup ((fun f ↦ |radPair ε (f ∘ x)|) '' ℱ) := by
  rw [absEmpiricalRademacherComplexity_def, univ_pi_units_congr (cDec κ) ‹DecidableEq κ›]; rfl
private lemma radPair_add (ε : κ → ℤˣ) (u v : κ → ℝ) : radPair ε (u + v) = radPair ε u + radPair ε v
    := by simp only [radPair, Pi.add_apply, mul_add, Finset.sum_add_distrib]
private lemma radPair_neg (ε : κ → ℤˣ) (v : κ → ℝ) : radPair ε (-v) = -radPair ε v := by
  simp [radPair, Finset.sum_neg_distrib, mul_neg]
private lemma radPair_smul (ε : κ → ℤˣ) (c : ℝ) (v : κ → ℝ) : radPair ε (c • v) = c * radPair ε v :=
    by simp only [radPair, Pi.smul_apply, smul_eq_mul, mul_left_comm _ c, ← Finset.mul_sum]
private lemma abs_radPair_le_of_bdd (ε : κ → ℤˣ) {v : κ → ℝ} {C : ℝ} (hC : 0 ≤ C)
    (hv : ∀ i, |v i| ≤ C) : |radPair ε v| ≤ C := by
  rcases isEmpty_or_nonempty κ with hκ | hκ; · simpa [radPair, Fintype.card_eq_zero] using hC
  have hp : (0 : ℝ) < Fintype.card κ := Nat.cast_pos.mpr Fintype.card_pos
  rw [radPair, abs_mul, abs_of_pos (inv_pos.mpr hp)]; exact (mul_le_left
    ((Finset.abs_sum_le_sum_abs _ _).trans ((Finset.sum_congr rfl fun i _ ↦ abs_unit_mul (ε i)
      (v i)).trans_le (Finset.sum_le_sum fun i _ ↦ hv i))) (inv_nonneg.mpr hp.le)).trans_eq
        (by simp [hp.ne'])
private lemma bdd_radPair {ℱ : Set (α → ℝ)} {x : κ → α} (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤
    C) (ε : κ → ℤˣ) : BddAbove ((fun f ↦ radPair ε (f ∘ x)) '' ℱ) ∧
      BddAbove ((fun f ↦ |radPair ε (f ∘ x)|) '' ℱ) := by
  obtain ⟨C, hC⟩ := hbdd; have hle (f) (hf : f ∈ ℱ) : |radPair ε (f ∘ x)| ≤ max C 0 :=
    abs_radPair_le_of_bdd ε (le_max_right C 0) fun i ↦ (hC f hf i).trans (le_max_left C 0)
  exact ⟨⟨max C 0, fun _ ⟨f, hf, h⟩ ↦ h ▸ (le_abs_self _).trans (hle f hf)⟩,
    ⟨max C 0, fun _ ⟨f, hf, h⟩ ↦ h ▸ hle f hf⟩⟩
/-- `absEmpiricalRademacherComplexity ℱ x` is unconditionally nonnegative. -/
theorem absEmpiricalRademacherComplexity_nonneg (ℱ : Set (α → ℝ)) (x : κ → α) :
    0 ≤ absEmpiricalRademacherComplexity ℱ x := let _ := cDec κ; (absEmpRad_eq ℱ x).symm ▸
  Finset.expect_nonneg fun _ _ ↦ Real.sSup_nonneg fun _ ⟨_, _, h⟩ ↦ h ▸ abs_nonneg _
/-- `absRademacherComplexity T` is unconditionally nonnegative. -/
theorem absRademacherComplexity_nonneg (T : Set (κ → ℝ)) : 0 ≤ absRademacherComplexity T :=
  absEmpiricalRademacherComplexity_nonneg T id
/-- Unconditional nonnegative scalar homogeneity of `empiricalRademacherComplexity`. -/
theorem empiricalRademacherComplexity_smul_of_nonneg {c : ℝ} (hc : 0 ≤ c) (ℱ : Set (α → ℝ)) (x : κ →
    α) : empiricalRademacherComplexity ((c • ·) '' ℱ) x = c * empiricalRademacherComplexity ℱ x :=
  let _ := cDec κ; (empRad_eq _ x).trans (((exp_congr rfl fun ε _ ↦
    sSup_smul_eq hc ℱ _ fun f ↦ radPair_smul ε c (f ∘ x)).trans (Finset.mul_expect _ _
      _).symm).trans (congrArg (c * ·) (empRad_eq ℱ x).symm))
/-- Unconditional negation symmetry of `empiricalRademacherComplexity`. -/
theorem empiricalRademacherComplexity_neg (ℱ : Set (α → ℝ)) (x : κ → α) :
    empiricalRademacherComplexity ((-·) '' ℱ) x = empiricalRademacherComplexity ℱ x := by
  let _ := cDec κ; rw [empRad_eq, empRad_eq]; refine Fintype.expect_equiv (Equiv.neg (κ → ℤˣ)) _ _
    fun ε ↦ ?_; rw [← image_comp]; congr 1; ext y
  exact exists_congr fun f ↦ and_congr_right fun _ ↦ by
    simp only [Function.comp_apply, Equiv.neg_apply]; simp [radPair, Finset.sum_neg_distrib,
      mul_neg]
/-- Unconditional scalar homogeneity of `absEmpiricalRademacherComplexity`. -/
theorem absEmpiricalRademacherComplexity_smul (s : ℝ) (ℱ : Set (α → ℝ)) (x : κ → α) :
    absEmpiricalRademacherComplexity ((s • ·) '' ℱ) x =
      |s| * absEmpiricalRademacherComplexity ℱ x := by
  let _ := cDec κ; rw [absEmpRad_eq, absEmpRad_eq, Finset.mul_expect]
  exact exp_congr rfl fun ε _ ↦ sSup_smul_eq (abs_nonneg s) ℱ (fun f ↦ |radPair ε (f ∘ x)|) fun f ↦
    by rw [show (s • f) ∘ x = s • (f ∘ x) from rfl, radPair_smul, abs_mul]
/-- Unconditional symmetrized union identity for `absEmpiricalRademacherComplexity`. -/
theorem absEmpiricalRademacherComplexity_eq_union_neg (ℱ : Set (α → ℝ)) (x : κ → α) :
    absEmpiricalRademacherComplexity ℱ x = empiricalRademacherComplexity (ℱ ∪ (-·) '' ℱ) x := by
  let _ := cDec κ; rw [absEmpRad_eq, empRad_eq]; refine exp_congr rfl fun ε _ ↦ ?_
  rw [show (fun f : α → ℝ ↦ |radPair ε (f ∘ x)|) '' ℱ =
    abs '' ((fun f : α → ℝ ↦ radPair ε (f ∘ x)) '' ℱ) by rw [← image_comp]; rfl,
    sSup_abs_image, image_union]
  congr 2; rw [← image_comp, ← image_comp]; ext y; simp only [mem_image, Function.comp_apply]
  exact exists_congr fun f ↦ and_congr_right fun _ ↦ by
    rw [show (-f) ∘ x = -(f ∘ x) from rfl, radPair_neg]
/-- Symmetric-class equality of absolute and one-sided empirical Rademacher complexities. -/
theorem absEmpiricalRademacherComplexity_eq_of_neg_eq {ℱ : Set (α → ℝ)} (hsym : (-·) '' ℱ = ℱ) (x :
    κ → α) : absEmpiricalRademacherComplexity ℱ x = empiricalRademacherComplexity ℱ x :=
  (absEmpiricalRademacherComplexity_eq_union_neg ℱ x).trans (by rw [hsym, union_self])
variable {ℱ 𝒢 : Set (α → ℝ)} {x : κ → α}
/-- Nonnegativity of `empiricalRademacherComplexity ℱ x` for pointwise bounded $\mathcal{F}$. -/
theorem empiricalRademacherComplexity_nonneg (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ C) :
    0 ≤ empiricalRademacherComplexity ℱ x := by
  rcases ℱ.eq_empty_or_nonempty with rfl | ⟨f₀, hf₀⟩; · simp
  let _ := cDec κ; rw [empRad_eq]; have hz : (𝔼 ε : κ → ℤˣ, radPair ε (f₀ ∘ x)) = 0 := by
    dsimp only [radPair]; rw [← Finset.mul_expect, expect_sign_zero, mul_zero]
  exact hz ▸ exp_le fun ε _ ↦ le_csSup (bdd_radPair hbdd ε).1 (mem_image_of_mem _ hf₀)
/-- Monotonicity of `empiricalRademacherComplexity` under $\mathcal{F} \subseteq \mathcal{G}$. -/
theorem empiricalRademacherComplexity_mono (hsub : ℱ ⊆ 𝒢) (hbdd : ∃ C, ∀ g ∈ 𝒢, ∀ i : κ, |g (x i)| ≤
    C) : empiricalRademacherComplexity ℱ x ≤ empiricalRademacherComplexity 𝒢 x := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ
  · simpa using empiricalRademacherComplexity_nonneg hbdd
  let _ := cDec κ; rw [empRad_eq, empRad_eq]; exact exp_le fun ε _ ↦ csSup_le_csSup (bdd_radPair
    hbdd ε).1 (hℱ.image _) (image_mono hsub)
/-- Monotonicity of `absEmpiricalRademacherComplexity` under $\mathcal{F} \subseteq \mathcal{G}$. -/
theorem absEmpiricalRademacherComplexity_mono (hsub : ℱ ⊆ 𝒢) (hbdd : ∃ C, ∀ g ∈ 𝒢, ∀ i : κ, |g (x
    i)| ≤ C) : absEmpiricalRademacherComplexity ℱ x ≤ absEmpiricalRademacherComplexity 𝒢 x := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ
  · simpa using absEmpiricalRademacherComplexity_nonneg 𝒢 x
  let _ := cDec κ; rw [absEmpRad_eq, absEmpRad_eq]; exact exp_le fun ε _ ↦ csSup_le_csSup
    (bdd_radPair hbdd ε).2 (hℱ.image _) (image_mono hsub)
/-- Translation invariance of `empiricalRademacherComplexity` for bounded $\mathcal{F}$ on $x$. -/
theorem empiricalRademacherComplexity_translate (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ C)
    (g₀ : α → ℝ) :
    empiricalRademacherComplexity ((· + g₀) '' ℱ) x = empiricalRademacherComplexity ℱ x := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ; · simp
  let _ := cDec κ; rw [empRad_eq, empRad_eq]; have h (ε : κ → ℤˣ) : sSup ((fun f : α → ℝ ↦ radPair ε
      (f ∘ x)) '' ((· + g₀) '' ℱ)) = sSup ((fun f : α → ℝ ↦ radPair ε (f ∘ x)) '' ℱ) + radPair ε
      (g₀ ∘ x) := by
    rw [← OrderIso.addRight_apply, (OrderIso.addRight _).map_csSup' (hℱ.image _)
      (bdd_radPair hbdd ε).1, ← image_comp, ← image_comp]; congr 2; ext f; exact radPair_add _ _ _
  simp_rw [h, Finset.expect_add_distrib, radPair, ← Finset.mul_expect, expect_sign_zero, mul_zero,
    add_zero]
/-- One-sided empirical Rademacher complexity is at most absolute for bounded $\mathcal{F}$. -/
theorem empiricalRademacherComplexity_le_absEmpiricalRademacherComplexity
    (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ C) :
    empiricalRademacherComplexity ℱ x ≤ absEmpiricalRademacherComplexity ℱ x :=
  (empiricalRademacherComplexity_mono subset_union_left (bdd_union_neg hbdd)).trans_eq
    (absEmpiricalRademacherComplexity_eq_union_neg ℱ x).symm
/-- Convex-hull invariance of `empiricalRademacherComplexity` for bounded $\mathcal{F}$ on $x$. -/
theorem empiricalRademacherComplexity_convexHull (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ C) :
    empiricalRademacherComplexity (convexHull ℝ ℱ) x = empiricalRademacherComplexity ℱ x := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ; · simp
  let _ := cDec κ; refine le_antisymm ?_ (empiricalRademacherComplexity_mono (subset_convexHull ℝ ℱ)
    (bdd_cvx hbdd)); rw [empRad_eq, empRad_eq]; refine exp_le fun ε _ ↦ csSup_le
    (hℱ.convexHull.image _) fun _ ⟨g, hg, hEq⟩ ↦ hEq ▸ mem_convexHull_iff.mp hg {f : α → ℝ | radPair
    ε (f ∘ x) ≤ _} (fun _ hf ↦ le_csSup (bdd_radPair hbdd ε).1 (mem_image_of_mem _ hf)) fun u hu v
    hv a b ha hb hab ↦ ?_
  simp only [mem_ofPred_eq] at hu hv ⊢; rw [show (a • u + b • v) ∘ x = a • (u ∘ x) + b • (v ∘ x)
    from rfl, radPair_add, radPair_smul, radPair_smul]
  exact (add_le_add (mul_le_left hu ha) (mul_le_left hv hb)).trans_eq (by rw [← add_mul, hab]; simp)
/-- Convex-hull invariance of `absEmpiricalRademacherComplexity` for bounded $\mathcal{F}$. -/
theorem absEmpiricalRademacherComplexity_convexHull (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ C) :
    absEmpiricalRademacherComplexity (convexHull ℝ ℱ) x = absEmpiricalRademacherComplexity ℱ x := by
  refine le_antisymm ?_
    (absEmpiricalRademacherComplexity_mono (subset_convexHull ℝ ℱ) (bdd_cvx hbdd))
  rw [absEmpiricalRademacherComplexity_eq_union_neg, absEmpiricalRademacherComplexity_eq_union_neg,
    ← empiricalRademacherComplexity_convexHull (bdd_union_neg hbdd)]
  exact empiricalRademacherComplexity_mono (union_subset (convexHull_mono subset_union_left)
    (((-LinearMap.id : (α → ℝ) →ₗ[ℝ] (α → ℝ)).image_convexHull ℱ) ▸
      convexHull_mono subset_union_right)) (bdd_cvx (bdd_union_neg hbdd))
/-- Uniform envelope bound `absEmpiricalRademacherComplexity ℱ x ≤ M` for $|f(x_i)| \le M$. -/
theorem absEmpiricalRademacherComplexity_le_of_bdd {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ i : κ, |f
    (x i)| ≤ M) : absEmpiricalRademacherComplexity ℱ x ≤ M := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ; · simpa using hM
  let _ := cDec κ; rw [absEmpRad_eq]; exact Finset.expect_le Finset.univ_nonempty fun ε _ ↦ csSup_le
    (hℱ.image _) fun _ ⟨f, hf, h⟩ ↦ h ▸ abs_radPair_le_of_bdd ε hM (hbdd f hf)
end RademacherCalculus
local notation "eRad_mono" => empiricalRademacherComplexity_mono
local notation "aeRad_un" => absEmpiricalRademacherComplexity_eq_union_neg
/-! ### Massart's Finite-Class Lemma -/
section MassartFiniteLemma
private lemma exp_expect_le {ι : Type*} [Fintype ι] [Nonempty ι] (g : ι → ℝ) :
    exp (𝔼 j : ι, g j) ≤ 𝔼 j : ι, exp (g j) := by
  rw [exp_div_card, exp_div_card]; have hp : (0 : ℝ) < Fintype.card ι :=
    Nat.cast_pos.mpr Fintype.card_pos
  simpa [div_eq_inv_mul, Finset.mul_sum, smul_eq_mul] using convexOn_exp.map_sum_le
    (fun (_ : ι) _ ↦ inv_nonneg.mpr hp.le)
    (by simp [hp.ne'] : ∑ _j : ι, (Fintype.card ι : ℝ)⁻¹ = 1) fun j _ ↦ Set.mem_univ (g j)
variable {κ : Type*} [Fintype κ]
section DecidableMassart
variable [DecidableEq κ]
private lemma expect_exp_le (v : κ → ℝ) (t : ℝ) : (𝔼 ε : κ → ℤˣ, exp (t * ∑ i, z[ε i] * v i)) ≤ exp
    (t ^ 2 * (∑ i, (v i) ^ 2) / 2) := by
  have hcosh : (𝔼 ε : κ → ℤˣ, exp (t * ∑ i, z[ε i] * v i)) = ∏ i : κ, cosh (t * v i) := by
    simp_rw [Finset.mul_sum, Real.exp_sum, exp_div_card]
    rw [show (∑ ε : κ → ℤˣ, ∏ i, exp (t * (z[ε i] * v i))) = ∏ i, ∑ u : ℤˣ, exp (t * (z[u] * v i))
        by simpa only [Fintype.piFinset_univ] using (Finset.prod_univ_sum (t := fun _ : κ ↦
          Finset.univ) (f := fun i (u : ℤˣ) ↦ exp (t * (z[u] * v i)))).symm,
      show (Fintype.card (κ → ℤˣ) : ℝ) = ∏ _i : κ, (2 : ℝ) by simp [Fintype.card_units_int],
      ← Finset.prod_div_distrib]
    refine Finset.prod_congr rfl fun i _ ↦ ?_
    rw [show (Finset.univ : Finset ℤˣ) = {1, -1} from rfl, Finset.sum_pair (by decide),
      Real.cosh_eq]; simp [neg_mul, mul_neg]
  rw [hcosh]
  calc ∏ i : κ, cosh (t * v i) ≤ ∏ i : κ, exp ((t * v i) ^ 2 / 2) := by
        gcongr with i; exact cosh_le_exp_half_sq (t * v i)
    _ = exp (t ^ 2 * (∑ i, (v i) ^ 2) / 2) := by
        rw [← Real.exp_sum]; congr 1
        simp_rw [mul_pow, div_eq_mul_inv, ← Finset.sum_mul, ← Finset.mul_sum]
/-- **Massart's Euclidean-radius Rademacher maximal inequality** (one-sided unnormalized form). -/
theorem expect_sup'_sum_rademacher_le {A : Finset (κ → ℝ)} (hA : A.Nonempty) {R : ℝ} (hR : 0 ≤ R)
    (ha : ∀ a ∈ A, √(∑ i, (a i) ^ 2) ≤ R) : (𝔼 ε : κ → ℤˣ, A.sup' hA fun a ↦ ∑ i, ((ε i : ℤ) : ℝ) *
    a i) ≤ R * √(2 * log A.card) := by
  set S := 𝔼 ε : κ → ℤˣ, A.sup' hA fun a ↦ ∑ i, z[ε i] * a i; have hcard_pos : (0 : ℝ) < A.card :=
    Nat.cast_pos.mpr hA.card_pos
  have hbound : ∀ {t : ℝ}, 0 < t → S ≤ log A.card / t + t * R ^ 2 / 2 := fun {t} ht ↦ by
    have h1 : exp (t * S) ≤ 𝔼 ε : κ → ℤˣ, ∑ a ∈ A, exp (t * ∑ i, z[ε i] * a i) := by
      rw [Finset.mul_expect]; refine (exp_expect_le _).trans (exp_le fun ε _ ↦ ?_)
      obtain ⟨a₀, ha₀, heq⟩ := A.exists_mem_eq_sup' hA fun a ↦ ∑ i, z[ε i] * a i; rw [heq]; exact
        Finset.single_le_sum (f := fun a ↦ exp (t * ∑ i, z[ε i] * a i)) (fun _ _ ↦ (exp_pos _).le)
        ha₀
    have hexp : exp (t * S) ≤ A.card * exp (t ^ 2 * R ^ 2 / 2) := by
      refine h1.trans ?_; rw [Finset.expect_sum_comm]
      refine (Finset.sum_le_sum fun a has ↦ (expect_exp_le a t).trans ?_).trans_eq
        (by simp : ∑ _a ∈ A, exp (t ^ 2 * R ^ 2 / 2) = A.card * exp (t ^ 2 * R ^ 2 / 2))
      gcongr; rw [← sq_sqrt (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _)]; exact pow_le_pow_left₀
        (sqrt_nonneg _) (ha a has) 2
    have hlog := log_le_log (exp_pos _) hexp; rw [log_exp, log_mul hcard_pos.ne' (exp_pos _).ne',
      log_exp] at hlog
    exact ((le_div_iff₀' ht).mpr hlog).trans_eq (by field_simp)
  rcases eq_or_lt_of_le (Finset.one_le_card.mpr hA) with hc1 | hc_gt
  · obtain ⟨a₀, rfl⟩ := Finset.card_eq_one.mp hc1.symm; simpa [S] using (expect_sign_zero a₀).le
  have hlog_pos : 0 < log A.card := log_pos (by exact_mod_cast hc_gt)
  rcases eq_or_lt_of_le hR with rfl | hR_pos
  · rw [zero_mul]; exact le_of_forall_pos_le_add fun η hη ↦
      (hbound (div_pos hlog_pos hη)).trans_eq (by simp [div_div_cancel₀ hlog_pos.ne'])
  · have hs_pos : 0 < √(2 * log A.card) := sqrt_pos.mpr (mul_pos zero_lt_two hlog_pos); refine
      (hbound (t := √(2 * log A.card) / R) (div_pos hs_pos hR_pos)).trans_eq ?_
    have := hR_pos.ne'; have := hs_pos.ne'; field_simp; rw [sq_sqrt (by positivity)]; ring
/-- **Massart's Euclidean-radius Rademacher maximal inequality** (two-sided unnormalized form). -/
theorem expect_sup'_abs_sum_rademacher_le {A : Finset (κ → ℝ)} (hA : A.Nonempty) {R : ℝ} (hR : 0 ≤
    R) (ha : ∀ a ∈ A, √(∑ i, (a i) ^ 2) ≤ R) : (𝔼 ε : κ → ℤˣ, A.sup' hA fun a ↦ |∑ i, ((ε i : ℤ) :
    ℝ) * a i|) ≤ R * √(2 * log (2 * A.card)) := by
  let _ := cDec (κ → ℝ); let Apm : Finset (κ → ℝ) := A ∪ A.image (-·)
  have hApm : Apm.Nonempty := hA.mono Finset.subset_union_left
  have hle : (𝔼 ε : κ → ℤˣ, A.sup' hA fun a ↦ |∑ i, z[ε i] * a i|) ≤
      𝔼 ε : κ → ℤˣ, Apm.sup' hApm fun b ↦ ∑ i, z[ε i] * b i :=
    exp_le fun ε _ ↦ (Finset.sup'_le_iff hA _).mpr fun a has ↦ abs_le'.mpr
      ⟨Finset.le_sup' (fun b : κ → ℝ ↦ ∑ i, z[ε i] * b i) (Finset.mem_union_left _ has),
       (show -(∑ i, z[ε i] * a i) = ∑ i, z[ε i] * (-a) i by simp [Finset.sum_neg_distrib]).trans_le
         (Finset.le_sup' (fun b : κ → ℝ ↦ ∑ i, z[ε i] * b i)
           (Finset.mem_union_right _ (Finset.mem_image_of_mem _ has)))⟩
  have hc : Apm.card ≤ 2 * A.card := (Finset.card_union_le _ _).trans
    ((Nat.add_le_add_left Finset.card_image_le _).trans_eq (two_mul A.card).symm)
  have hlog : log Apm.card ≤ log (2 * A.card) :=
    log_le_log (Nat.cast_pos.mpr hApm.card_pos) (by exact_mod_cast hc)
  refine hle.trans ((expect_sup'_sum_rademacher_le hApm hR fun b hb ↦ ?_).trans (by gcongr))
  rcases Finset.mem_union.mp hb with h | h; · exact ha b h
  obtain ⟨a, haa, rfl⟩ := Finset.mem_image.mp h; simpa using ha a haa
end DecidableMassart
/-- **Massart's finite-class lemma** (one-sided normalized form). -/
theorem rademacherComplexity_finset_le (A : Finset (κ → ℝ)) (hA : A.Nonempty) {R : ℝ} (hR : 0 ≤ R)
    (ha : ∀ a ∈ A, √(∑ i, (a i) ^ 2) ≤ R) :
    rademacherComplexity (A : Set (κ → ℝ)) ≤ R * √(2 * log A.card) / Fintype.card κ := by
  let _ := cDec κ; have hnn : 0 ≤ (Fintype.card κ : ℝ)⁻¹ := by positivity
  rw [rademacherComplexity_coe_finset A hA, div_eq_inv_mul]
  simp_rw [← Finset.mul₀_sup' hnn _ A hA, ← Finset.mul_expect]
  exact mul_le_left (expect_sup'_sum_rademacher_le hA hR ha) hnn
/-- **Massart's finite-class lemma** (two-sided normalized form). -/
theorem absRademacherComplexity_finset_le (A : Finset (κ → ℝ)) (hA : A.Nonempty) {R : ℝ}
    (hR : 0 ≤ R) (ha : ∀ a ∈ A, √(∑ i, (a i) ^ 2) ≤ R) :
    absRademacherComplexity (A : Set (κ → ℝ)) ≤ R * √(2 * log (2 * A.card)) / Fintype.card κ := by
  let _ := cDec κ; have hnn : 0 ≤ (Fintype.card κ : ℝ)⁻¹ := by positivity
  rw [absRademacherComplexity_coe_finset A hA, div_eq_inv_mul]
  simp_rw [abs_mul, abs_of_nonneg hnn, ← Finset.mul₀_sup' hnn _ A hA, ← Finset.mul_expect]
  exact mul_le_left (expect_sup'_abs_sum_rademacher_le hA hR ha) hnn
private lemma eucl_le_of_bdd {v : κ → ℝ} {M : ℝ} (hM : 0 ≤ M) (hv : ∀ i : κ, |v i| ≤ M) : √(∑ i, (v
    i) ^ 2) ≤ M * √(Fintype.card κ : ℝ) :=
  (sqrt_le_sqrt ((Finset.sum_le_sum fun i _ ↦ (sq_abs (v i)).symm.trans_le
    (pow_le_pow_left₀ (abs_nonneg _) (hv i) 2)).trans_eq (by simp : ∑ _i : κ,
      M ^ 2 = (Fintype.card κ : ℝ) * M ^ 2))).trans_eq
      (by rw [sqrt_mul (Nat.cast_nonneg _), sqrt_sq hM, mul_comm])
variable {α : Type*} [Nonempty κ]
private lemma rad_sup_norm {M A : ℝ} (hA : 0 ≤ A) : (M * √(Fintype.card κ : ℝ)) * √A / (Fintype.card
    κ : ℝ) = M * √(A / Fintype.card κ) := by
  have hpos : (0 : ℝ) < Fintype.card κ := Nat.cast_pos.mpr Fintype.card_pos
  rw [mul_assoc, mul_div_assoc]; congr 1; refine (sq_eq_sq₀ (by positivity) (by positivity)).mp ?_
  rw [div_pow, mul_pow, sq_sqrt hpos.le, sq_sqrt hA, sq_sqrt (div_nonneg hA hpos.le)]; have :=
    hpos.ne'; field_simp
/-- Evaluation-`Finset` Massart bound (two-sided) on $S \subseteq [-M, M]^\kappa$. -/
theorem absEmpiricalRademacherComplexity_le_of_eval_finset {ℱ : Set (α → ℝ)} {x : κ → α} {S : Finset
    (κ → ℝ)} (hS : S.Nonempty) (hsub : (fun f : α → ℝ ↦ fun i : κ ↦ f (x i)) '' ℱ ⊆ (S : Set (κ →
    ℝ))) {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ v ∈ S, ∀ i : κ, |v i| ≤ M) :
    absEmpiricalRademacherComplexity ℱ x ≤ M * √(2 * log (2 * S.card) / Fintype.card κ) := by
  rw [aeRad_rad]
  have hlog_nn : 0 ≤ 2 * log (2 * S.card) := mul_nonneg zero_le_two
    (log_nonneg (by exact_mod_cast (by linarith [Finset.one_le_card.mpr hS] : 1 ≤ 2 * S.card)))
  exact (absEmpiricalRademacherComplexity_mono (x := id) hsub ⟨M, hbdd⟩).trans
    ((absRademacherComplexity_finset_le S hS (by positivity)
      fun v hv ↦ eucl_le_of_bdd hM (hbdd v hv)).trans_eq (rad_sup_norm (κ := κ) hlog_nn))
/-- **Massart's finite-class bound** (one-sided) for nonempty finite bounded $\mathcal{F}$. -/
theorem empiricalRademacherComplexity_finset_le (ℱ : Finset (α → ℝ)) (hℱ : ℱ.Nonempty) (x : κ → α)
    {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ M) : empiricalRademacherComplexity (ℱ
    : Set (α → ℝ)) x ≤ M * √(2 * log ℱ.card / Fintype.card κ) := by
  let _ := cProp; let S : Finset (κ → ℝ) := ℱ.image fun f i ↦ f (x i); have hS : S.Nonempty :=
    hℱ.image _; rw [eRad_rad, ← Finset.coe_image]
  have hlog_nn : 0 ≤ 2 * log S.card :=
    mul_nonneg zero_le_two (log_nonneg (by exact_mod_cast Finset.one_le_card.mpr hS))
  refine (rademacherComplexity_finset_le S hS (by positivity) fun v hv ↦ ?_).trans
    ((rad_sup_norm (κ := κ) hlog_nn).trans_le ?_)
  · obtain ⟨f, hf, rfl⟩ := Finset.mem_image.mp hv; exact eucl_le_of_bdd hM (hbdd f hf)
  · have hlog : log S.card ≤ log ℱ.card :=
      log_le_log (Nat.cast_pos.mpr hS.card_pos) (by exact_mod_cast Finset.card_image_le); gcongr
/-- **Massart's finite-class bound** (two-sided) for nonempty finite bounded $\mathcal{F}$. -/
theorem absEmpiricalRademacherComplexity_finset_le (ℱ : Finset (α → ℝ)) (hℱ : ℱ.Nonempty)
    (x : κ → α) {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ M) :
    absEmpiricalRademacherComplexity (ℱ : Set (α → ℝ)) x ≤
      M * √(2 * log (2 * ℱ.card) / Fintype.card κ) := by
  let _ := cProp; let S : Finset (κ → ℝ) := ℱ.image fun f i ↦ f (x i); have hp := (hℱ.image
    fun f i ↦ f (x i)).card_pos
  have h1 := absEmpiricalRademacherComplexity_le_of_eval_finset (S := S) (hℱ.image _)
    (by rw [Finset.coe_image]) hM fun _ hv i ↦
      let ⟨f, hf, h⟩ := Finset.mem_image.mp hv; h ▸ hbdd f hf i
  have hlog : log (2 * S.card) ≤ log (2 * ℱ.card) :=
    log_le_log (by positivity) (by exact_mod_cast Nat.mul_le_mul_left 2 Finset.card_image_le)
  exact h1.trans (by gcongr)
end MassartFiniteLemma
/-! ### Ledoux–Talagrand Coordinatewise Lipschitz Contraction Inequality -/
section LedouxTalagrandContraction
private lemma coord_sup' {ι : Type*} {S : Finset ι} (hS : S.Nonempty) (a c d : ι → ℝ) (ψ : ℝ → ℝ)
    (hψ : ∀ x y : ℝ, |ψ x - ψ y| ≤ |x - y|) : S.sup' hS (fun u ↦ (c u + ψ (a u)) + d u) + S.sup' hS
    (fun v ↦ (c v - ψ (a v)) + d v) ≤ S.sup' hS (fun u ↦ (c u + a u) + d u) + S.sup' hS (fun v ↦ (c
    v - a v) + d v) := by
  obtain ⟨u, hu, h1⟩ := S.exists_mem_eq_sup' hS fun u ↦ (c u + ψ (a u)) + d u; obtain ⟨v, hv, h2⟩ :=
    S.exists_mem_eq_sup' hS fun v ↦ (c v - ψ (a v)) + d v; rw [h1, h2]; have hlip := hψ (a u) (a v);
    rcases le_total (a v) (a u) with huv | huv
  · have hd := (le_abs_self _).trans (hlip.trans_eq (abs_of_nonneg (sub_nonneg.mpr huv))); linarith
      [Finset.le_sup' (fun w ↦ (c w + a w) + d w) hu, Finset.le_sup' (fun w ↦ (c w - a w) + d w) hv]
  · have hd : ψ (a u) - ψ (a v) ≤ a v - a u :=
      (le_abs_self _).trans (hlip.trans_eq (by rw [abs_of_nonpos (sub_nonpos.mpr huv), neg_sub]))
    linarith [Finset.le_sup' (fun w ↦ (c w + a w) + d w) hv, Finset.le_sup' (fun w ↦ (c w - a w) + d
      w) hu]
private lemma fin_offset_sup' (n : ℕ) {ι : Type*} {S : Finset ι} (hS : S.Nonempty) (v : ι → Fin n →
    ℝ) (c : ι → ℝ) (φ : Fin n → ℝ → ℝ) (hφ : ∀ i x y, |φ i x - φ i y| ≤ |x - y|) : (𝔼 ε : Fin n →
    ℤˣ, S.sup' hS fun u ↦ c u + ∑ i, z[ε i] * φ i (v u i)) ≤ 𝔼 ε : Fin n → ℤˣ, S.sup' hS fun u ↦ c u
    + ∑ i, z[ε i] * v u i := by
  induction n generalizing c with | zero => simp | succ n ih =>
    let cs (s : ℤˣ) (δ : Fin n → ℤˣ) : Fin (n + 1) → ℤˣ := Fin.cons (α := fun _ ↦ ℤˣ) s δ; have
        split_exp : ∀ F : (Fin (n + 1) → ℤˣ) → ℝ, (𝔼 ε, F ε) = (2 : ℝ)⁻¹ * ((𝔼 δ, F (cs 1 δ)) + 𝔼 δ,
        F (cs (-1) δ)) := fun F ↦ by
      let e : ℤˣ × (Fin n → ℤˣ) ≃ (Fin (n + 1) → ℤˣ) := Fin.consEquiv (fun _ ↦ ℤˣ)
      rw [← Fintype.expect_equiv e (fun p ↦ F (e p)) F (fun _ ↦ rfl), ← Finset.univ_product_univ,
        Finset.expect_product, Finset.expect_eq_sum_div_card (s := (Finset.univ : Finset ℤˣ)),
        show (Finset.univ : Finset ℤˣ) = {1, -1} from rfl, Finset.sum_pair (by decide),
        show ({1, -1} : Finset ℤˣ).card = 2 by decide]
      push_cast; simp only [e, Fin.consEquiv_apply, cs]; ring
    have sum_cs : ∀ (g : ι → Fin (n + 1) → ℝ) s δ u, c u + ∑ i, z[cs s δ i] * g u i =
        (c u + z[s] * g u 0) + ∑ j, z[δ j] * g u j.succ :=
      fun g s δ u ↦ by rw [Fin.sum_univ_succ]; simp [cs]; ring
    rw [split_exp, split_exp]; simp_rw [sum_cs (fun u i ↦ φ i (v u i)), sum_cs v, Units.val_neg,
      Units.val_one, Int.cast_neg, Int.cast_one, neg_mul, one_mul, ← sub_eq_add_neg]; have hstep :=
      Finset.expect_le_expect (s := (Finset.univ : Finset (Fin n → ℤˣ))) fun δ _ ↦ coord_sup' hS
      (fun u ↦ v u 0) c (fun u ↦ ∑ j : Fin n, z[δ j] * φ j.succ (v u j.succ)) (φ 0) (hφ 0); rw
      [Finset.expect_add_distrib, Finset.expect_add_distrib] at hstep; linarith [ih (fun u j ↦ v u
      j.succ) (fun u ↦ c u + v u 0) (fun j ↦ φ j.succ) fun j ↦ hφ j.succ, ih (fun u j ↦ v u j.succ)
      (fun u ↦ c u - v u 0) (fun j ↦ φ j.succ) fun j ↦ hφ j.succ]
variable {κ : Type*} [Fintype κ]
section DecidableContraction
variable [DecidableEq κ]
/-- **Ledoux–Talagrand Lipschitz contraction** (one-sided finite-set form). -/
theorem expect_sup'_sum_rademacher_lipschitz_le {T : Finset (κ → ℝ)} (hT : T.Nonempty) {L : ℝ}
    (hL : 0 ≤ L) (φ : κ → ℝ → ℝ) (hφ : ∀ i a b, |φ i a - φ i b| ≤ L * |a - b|) :
    (𝔼 ε : κ → ℤˣ, T.sup' hT fun t ↦ ∑ i, ((ε i : ℤ) : ℝ) * φ i (t i)) ≤
      L * 𝔼 ε : κ → ℤˣ, T.sup' hT fun t ↦ ∑ i, ((ε i : ℤ) : ℝ) * t i := by
  rcases eq_or_lt_of_le hL with rfl | hL_pos
  · obtain ⟨t₀, _⟩ := id hT; have hconst (ε : κ → ℤˣ) :
        (T.sup' hT fun t ↦ ∑ i, z[ε i] * φ i (t i)) = ∑ i, z[ε i] * φ i (t₀ i) :=
      Finset.sup'_eq_of_forall hT _ fun t _ ↦ Finset.sum_congr rfl fun i _ ↦ by
        rw [sub_eq_zero.mp (abs_nonpos_iff.mp ((hφ i (t i) (t₀ i)).trans_eq (zero_mul _)))]
    simp_rw [hconst, zero_mul, expect_sign_zero, le_rfl]
  · let ψ (i : κ) (x : ℝ) : ℝ := L⁻¹ * φ i x
    have hψ (i x y) : |ψ i x - ψ i y| ≤ |x - y| := by
      dsimp only [ψ]; rw [← mul_sub, abs_mul, abs_of_pos (inv_pos.mpr hL_pos)]
      exact (inv_mul_le_iff₀ hL_pos).mpr (hφ i x y)
    let e : Fin (Fintype.card κ) ≃ κ := (Fintype.equivFin κ).symm
    have hscale : (𝔼 ε : κ → ℤˣ, T.sup' hT fun t ↦ ∑ i, z[ε i] * φ i (t i)) =
        L * 𝔼 ε : κ → ℤˣ, T.sup' hT fun t ↦ ∑ i, z[ε i] * ψ i (t i) := by
      rw [Finset.mul_expect]; refine exp_congr rfl fun ε _ ↦ ?_
      rw [Finset.mul₀_sup' hL_pos.le _ T hT]; refine Finset.sup'_congr hT rfl fun t _ ↦ ?_
      rw [Finset.mul_sum]; refine Finset.sum_congr rfl fun i _ ↦ ?_
      have := hL_pos.ne'; dsimp only [ψ]; field_simp
    rw [hscale]; refine mul_le_left ?_ hL_pos.le; have hreindex : ∀ g : (κ → ℝ) → κ → ℝ, (𝔼 ε : κ →
        ℤˣ, T.sup' hT fun t ↦ ∑ i, z[ε i] * g t i) = 𝔼 δ : Fin (Fintype.card κ) → ℤˣ, T.sup' hT fun
        t ↦ 0 + ∑ j, z[δ j] * g t (e j) := fun g ↦ Fintype.expect_equiv (e.symm.arrowCongr
        (Equiv.refl ℤˣ)) _ _ fun ε ↦ Finset.sup'_congr hT rfl fun t _ ↦ by
          rw [zero_add, ← e.sum_comp]; refine Finset.sum_congr rfl fun j _ ↦ ?_; simp
    rw [hreindex (fun t i ↦ ψ i (t i)), hreindex (fun t ↦ t)]; exact fin_offset_sup' (Fintype.card
      κ) hT (fun t j ↦ t (e j)) (fun _ ↦ 0) (fun j ↦ ψ (e j)) (fun j ↦ hψ (e j))
/-- **Ledoux–Talagrand Lipschitz contraction** (two-sided centered finite-set form). -/
theorem expect_sup'_abs_sum_rademacher_lipschitz_le {T : Finset (κ → ℝ)} (hT : T.Nonempty) {L : ℝ}
    (hL : 0 ≤ L) (φ : κ → ℝ → ℝ) (hφ : ∀ i a b, |φ i a - φ i b| ≤ L * |a - b|) (hφ0 : ∀ i, φ i 0 =
    0) : (𝔼 ε : κ → ℤˣ, T.sup' hT fun t ↦ |∑ i, ((ε i : ℤ) : ℝ) * φ i (t i)|) ≤ 2 * L * 𝔼 ε : κ →
    ℤˣ, T.sup' hT fun t ↦ |∑ i, ((ε i : ℤ) : ℝ) * t i| := by
  let _ := cDec (κ → ℝ); let T₀ : Finset (κ → ℝ) := insert 0 T
  have hT₀ : T₀.Nonempty := Finset.insert_nonempty 0 T
  let U (ε : κ → ℤˣ) : ℝ := T₀.sup' hT₀ fun t ↦ ∑ i, z[ε i] * φ i (t i)
  have hU_nn : ∀ ε : κ → ℤˣ, 0 ≤ U ε := fun ε ↦
    (show ∑ i, z[ε i] * φ i ((0 : κ → ℝ) i) = 0 by simp [hφ0]).symm.trans_le
      (Finset.le_sup' (fun t ↦ ∑ i, z[ε i] * φ i (t i)) (Finset.mem_insert_self 0 T))
  have hlhs : (𝔼 ε : κ → ℤˣ, T.sup' hT fun t ↦ |∑ i, z[ε i] * φ i (t i)|) ≤ 2 * 𝔼 ε, U ε := by
    have hpt (ε : κ → ℤˣ) : (T.sup' hT fun t ↦ |∑ i, z[ε i] * φ i (t i)|) ≤ U ε + U (-ε) :=
      (Finset.sup'_le_iff hT _).mpr fun t ht ↦ abs_le'.mpr
        ⟨le_add_of_le_of_nonneg (Finset.le_sup' (fun w ↦ ∑ i, z[ε i] * φ i (w i))
          (Finset.mem_insert_of_mem ht)) (hU_nn (-ε)),
         (show -(∑ i, z[ε i] * φ i (t i)) = ∑ i, z[(-ε) i] * φ i (t i) by
           simp [Finset.sum_neg_distrib]).trans_le (le_add_of_nonneg_of_le (hU_nn ε)
             (Finset.le_sup' (fun w ↦ ∑ i, z[(-ε) i] * φ i (w i)) (Finset.mem_insert_of_mem ht)))⟩
    have hneg : (𝔼 ε : κ → ℤˣ, U (-ε)) = 𝔼 ε, U ε :=
      Fintype.expect_equiv (Equiv.neg (κ → ℤˣ)) _ _ fun _ ↦ rfl
    linarith [exp_le fun ε (_ : ε ∈ Finset.univ) ↦ hpt ε,
      Finset.univ.expect_add_distrib U (fun ε ↦ U (-ε))]
  have hrhs : (𝔼 ε : κ → ℤˣ, T₀.sup' hT₀ fun t ↦ ∑ i, z[ε i] * t i) ≤
      𝔼 ε : κ → ℤˣ, T.sup' hT fun t ↦ |∑ i, z[ε i] * t i| :=
    exp_le fun ε _ ↦ (Finset.sup'_le_iff hT₀ _).mpr fun t ht ↦ by
      rcases Finset.mem_insert.mp ht with rfl | htT
      · obtain ⟨t₁, ht₁⟩ := id hT; rw [show (∑ i : κ, z[ε i] * (0 : κ → ℝ) i) = 0 by simp]
        exact (abs_nonneg (∑ i, z[ε i] * t₁ i)).trans
          (Finset.le_sup' (fun w ↦ |∑ i, z[ε i] * w i|) ht₁)
      · exact (le_abs_self _).trans (Finset.le_sup' (fun w ↦ |∑ i, z[ε i] * w i|) htT)
  exact hlhs.trans ((mul_assoc 2 L _ ▸ mul_le_left
    (expect_sup'_sum_rademacher_lipschitz_le hT₀ hL φ hφ) zero_le_two).trans
      (mul_le_left hrhs (by positivity)))
end DecidableContraction
variable {α : Type*} {ℱ : Set (α → ℝ)} {x : κ → α}
private lemma emp_contr_aux [DecidableEq κ] (hℱ : ℱ.Nonempty) (g : ℝ → ℝ) (hg : ∀ {c : ℝ}, 0 ≤ c → ∀
    r, g (c * r) = c * g r) (hb : ∀ ε : κ → ℤˣ, BddAbove ((fun f ↦ g (radPair ε (f ∘ x))) '' ℱ)) {K
    : ℝ} (hK : 0 ≤ K) (φ : ℝ → ℝ) (hT : ∀ (T₀ : Finset (κ → ℝ)) (hT₀ : T₀.Nonempty), (𝔼 ε : κ → ℤˣ,
    T₀.sup' hT₀ fun t ↦ g (∑ i, z[ε i] * φ (t i))) ≤ K * 𝔼 ε : κ → ℤˣ, T₀.sup' hT₀ fun t ↦ g (∑ i,
    z[ε i] * t i)) : (𝔼 ε : κ → ℤˣ, sSup ((fun h ↦ g (radPair ε (h ∘ x))) '' ((fun f a ↦ φ (f a)) ''
    ℱ))) ≤ K * 𝔼 ε : κ → ℤˣ, sSup ((fun f ↦ g (radPair ε (f ∘ x))) '' ℱ) := by
  let _ := cDec (κ → ℝ); let Φ (f : α → ℝ) (a : α) : ℝ := φ (f a)
  have hnn : 0 ≤ (Fintype.card κ : ℝ)⁻¹ := by positivity
  refine le_of_forall_pos_le_add fun η hη ↦ ?_; have hex : ∀ ε, ∃ f ∈ ℱ, sSup ((fun h ↦ g (radPair ε
      (h ∘ x))) '' (Φ '' ℱ)) - η < g (radPair ε (Φ f ∘ x)) := fun ε ↦ by
    obtain ⟨_, ⟨_, ⟨f, hf, rfl⟩, rfl⟩, hlt⟩ := exists_lt_of_lt_csSup ((hℱ.image Φ).image _)
      (sub_lt_self _ hη); exact ⟨f, hf, hlt⟩
  choose f hf_mem hf_lt using hex; let T₀ : Finset (κ → ℝ) := Finset.univ.image fun δ ↦ f δ ∘ x
  have hT₀ : T₀.Nonempty := Finset.univ_nonempty.image _; have hlhs : (𝔼 ε, sSup ((fun h ↦ g
      (radPair ε (h ∘ x))) '' (Φ '' ℱ))) - η ≤ (Fintype.card κ : ℝ)⁻¹ * 𝔼 ε : κ → ℤˣ, T₀.sup' hT₀
      fun t ↦ g (∑ i, z[ε i] * φ (t i)) := by
    rw [← Finset.expect_const (s := (Finset.univ : Finset (κ → ℤˣ))) Finset.univ_nonempty η, ←
      Finset.expect_sub_distrib, Finset.mul_expect]; exact exp_le fun ε _ ↦ (hf_lt ε).le.trans ((hg
      hnn _).trans_le (mul_le_left (Finset.le_sup' (fun t : κ → ℝ ↦ g (∑ i, z[ε i] * φ (t i)))
      (Finset.mem_image_of_mem (fun δ ↦ f δ ∘ x) (Finset.mem_univ ε))) hnn))
  have hrhs : (Fintype.card κ : ℝ)⁻¹ * (𝔼 ε : κ → ℤˣ, T₀.sup' hT₀ fun t ↦ g (∑ i, z[ε i] * t i)) ≤
      𝔼 ε, sSup ((fun u ↦ g (radPair ε (u ∘ x))) '' ℱ) := by
    rw [Finset.mul_expect]; refine exp_le fun ε _ ↦ ?_; rw [Finset.mul₀_sup' hnn _ T₀ hT₀]; refine
      (Finset.sup'_le_iff hT₀ _).mpr fun t ht ↦ ?_
    obtain ⟨δ, _, rfl⟩ := Finset.mem_image.mp ht; exact (hg hnn _).symm.trans_le (le_csSup (hb ε)
      (mem_image_of_mem _ (hf_mem δ)))
  have hmid := (mul_le_left (hT T₀ hT₀) hnn).trans_eq (mul_left_comm _ K _); linarith [hlhs.trans
    (hmid.trans (mul_le_left hrhs hK))]
/-- **Ledoux–Talagrand contraction** (one-sided) for `empiricalRademacherComplexity`. -/
theorem empiricalRademacherComplexity_comp_lipschitz_le (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤
    C) {L : ℝ} (hL : 0 ≤ L) (φ : ℝ → ℝ) (hφ : ∀ a b, |φ a - φ b| ≤ L * |a - b|) :
    empiricalRademacherComplexity ((fun f a ↦ φ (f a)) '' ℱ) x ≤
      L * empiricalRademacherComplexity ℱ x := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ; · simp
  let _ := cDec κ; rw [empRad_eq, empRad_eq]; exact emp_contr_aux hℱ id (fun _ _ ↦ rfl)
    (fun ε ↦ (bdd_radPair hbdd ε).1) hL φ fun T₀ hT₀ ↦
      expect_sup'_sum_rademacher_lipschitz_le hT₀ hL (fun _ ↦ φ) fun _ ↦ hφ
/-- **Ledoux–Talagrand contraction** (two-sided) for `absEmpiricalRademacherComplexity`. -/
theorem absEmpiricalRademacherComplexity_comp_lipschitz_le (hbdd : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)|
    ≤ C) {L : ℝ} (hL : 0 ≤ L) (φ : ℝ → ℝ) (hφ : ∀ a b, |φ a - φ b| ≤ L * |a - b|) (hφ0 : φ 0 = 0) :
    absEmpiricalRademacherComplexity ((fun f a ↦ φ (f a)) '' ℱ) x ≤ 2 * L *
    absEmpiricalRademacherComplexity ℱ x := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ; · simp
  let _ := cDec κ; rw [absEmpRad_eq, absEmpRad_eq]
  exact emp_contr_aux hℱ abs (fun hc r ↦ by rw [abs_mul, abs_of_nonneg hc])
    (fun ε ↦ (bdd_radPair hbdd ε).2) (by positivity) φ fun T₀ hT₀ ↦
      expect_sup'_abs_sum_rademacher_lipschitz_le hT₀ hL (fun _ ↦ φ) (fun _ ↦ hφ) (fun _ ↦ hφ0)
end LedouxTalagrandContraction
/-! ### Gini–Vapnik–Chervonenkis Symmetrization Inequality -/
section Symmetrization
private def coordSwap {α κ : Type*} (ε : κ → ℤˣ) (p : (κ → α) × (κ → α)) : (κ → α) × (κ → α) := (fun
    i ↦ if ε i = 1 then p.1 i else p.2 i, fun i ↦ if ε i = 1 then p.2 i else p.1 i)
private lemma mp_coordSwap {α κ : Type*} [MeasurableSpace α] [Fintype κ] (P : Measure α)
    [IsProbabilityMeasure P] (ε : κ → ℤˣ) : MeasurePreserving (coordSwap (α := α) ε)
      ((Measure.pi fun _ : κ ↦ P).prod (Measure.pi fun _ : κ ↦ P))
      ((Measure.pi fun _ : κ ↦ P).prod (Measure.pi fun _ : κ ↦ P)) := by
  let e1 := MeasurableEquiv.arrowProdEquivProdArrow α α κ
  let f (i : κ) : α × α → α × α := if ε i = 1 then id else Prod.swap
  have mp_f : ∀ i : κ, MeasurePreserving (f i) (P.prod P) (P.prod P) := fun i ↦ by
    by_cases h : ε i = 1 <;> simp [f, h, MeasurePreserving.id, Measure.measurePreserving_swap]
  have mp2 := measurePreserving_arrowProdEquivProdArrow α α κ (fun _ ↦ P) (fun _ ↦ P)
  rw [← show (e1 ∘ (fun (z : κ → α × α) i ↦ f i (z i)) ∘ e1.symm) = coordSwap ε by
    ext p i <;> by_cases h : ε i = 1 <;> simp [e1, f, coordSwap, h,
      MeasurableEquiv.arrowProdEquivProdArrow, Equiv.arrowProdEquivProdArrow]]
  exact mp2.comp ((measurePreserving_pi _ _ mp_f).comp mp2.symm)
private lemma meas_sup' {β ι : Type*} [MeasurableSpace β] (S : Finset ι) (hS : S.Nonempty)
    (g : ι → β → ℝ) (hg : ∀ j ∈ S, Measurable (g j)) :
    Measurable (fun x ↦ S.sup' hS fun j ↦ g j x) := by
  induction hS using Finset.Nonempty.cons_induction with
  | singleton a => simpa using hg a (Finset.mem_singleton_self a)
  | cons a s _ hs ih =>
    simp_rw [Finset.sup'_cons hs]
    exact (hg a (Finset.mem_cons_self a s)).max (ih fun j hj ↦ hg j (Finset.mem_cons_of_mem hj))
private lemma int_sup' {β ι : Type*} [MeasurableSpace β] {ν : Measure β} (S : Finset ι) (hS :
    S.Nonempty) (g : ι → β → ℝ) (hg_meas : ∀ j ∈ S, Measurable (g j)) (hg_int : ∀ j ∈ S, Integrable
    (g j) ν) : Integrable (fun x ↦ S.sup' hS fun j ↦ g j x) ν := by
  refine Integrable.mono' (integrable_finsetSum S fun j hj ↦ (hg_int j hj).norm) (meas_sup' S hS g
    hg_meas).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_); obtain ⟨j₀, hj₀, hsup⟩ :=
    S.exists_mem_eq_sup' hS fun j ↦ g j x; rw [hsup]; exact Finset.single_le_sum (fun j _ ↦
    norm_nonneg (g j x)) hj₀
private lemma forall_pm {α : Type*} {ℱ : Finset (α → ℝ)} [DecidableEq (α → ℝ)]
    {Q : (α → ℝ) → Prop} (hQ : ∀ f ∈ ℱ, Q f) (hneg : ∀ {f}, Q f → Q (-f)) :
    ∀ h ∈ ℱ ∪ ℱ.image (-·), Q h := fun h hh ↦ by
  rcases Finset.mem_union.mp hh with hf | hn; · exact hQ h hf
  obtain ⟨f, hf, rfl⟩ := Finset.mem_image.mp hn; exact hneg (hQ f hf)
private lemma tendsto_sup'_range {ι : Type*} (u : ℕ → ι) (φ : ι → ℝ) (hbdd : BddAbove (range fun k ↦
    φ (u k))) : Tendsto (fun n : ℕ ↦ (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one fun k
    ↦ φ (u k)) atTop (𝓝 (sSup (range fun k ↦ φ (u k)))) :=
  tendsto_atTop_isLUB (fun _ _ hmn ↦ Finset.sup'_mono (fun k ↦ φ (u k))
    (Finset.range_mono (Nat.add_le_add_right hmn 1)) Finset.nonempty_range_add_one)
    ⟨by rintro _ ⟨n, rfl⟩; exact (Finset.sup'_le_iff _ _).mpr fun k _ ↦ le_csSup hbdd ⟨k, rfl⟩,
     fun _ hb ↦ csSup_le (range_nonempty _) fun _ ⟨k, h⟩ ↦ h ▸ (Finset.le_sup' (fun m ↦ φ (u m))
       (Finset.mem_range.mpr (Nat.lt_succ_self k))).trans (hb ⟨k, rfl⟩)⟩
variable {α κ : Type*} [MeasurableSpace α] [Fintype κ]
private lemma meas_radPair (ε : κ → ℤˣ) {f : α → ℝ} (hf : Measurable f) : Measurable (fun x : κ → α
    ↦ radPair ε fun i ↦ f (x i)) := measurable_const.mul (Finset.measurable_sum _ fun i _ ↦
    measurable_const.mul (hf.comp (measurable_pi_apply i)))
/-- Product Borel measurability of `empiricalRademacherComplexity ℱ` for countable classes. -/
theorem measurable_empiricalRademacherComplexity {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hm : ∀ f
    ∈ ℱ, Measurable f) : Measurable (empiricalRademacherComplexity ℱ : (κ → α) → ℝ) := by
  let _ := cDec κ; rw [show (eRad ℱ : (κ → α) → ℝ) = fun x ↦ 𝔼 ε : κ → ℤˣ, sSup ((fun f : α → ℝ ↦
    radPair ε (f ∘ x)) '' ℱ) from funext (empRad_eq ℱ)]; simp_rw [exp_div_card]; exact
    (Finset.measurable_sum _ fun ε _ ↦ Measurable.sSup hcount fun f hf ↦ meas_radPair ε (hm f
    hf)).div_const _
/-- Product Borel measurability of `absEmpiricalRademacherComplexity ℱ` for countable classes. -/
theorem measurable_absEmpiricalRademacherComplexity {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hm : ∀
    f ∈ ℱ, Measurable f) : Measurable (absEmpiricalRademacherComplexity ℱ : (κ → α) → ℝ) := by
  rw [show (aeRad ℱ : (κ → α) → ℝ) = eRad (ℱ ∪ (-·) '' ℱ) from funext (aeRad_un ℱ)]
  exact measurable_empiricalRademacherComplexity (hcount.union (hcount.image _))
    (by rintro h (hf | ⟨f, hf, rfl⟩); exacts [hm h hf, (hm f hf).neg])
private lemma empSupDisc_eq_pm (P : Measure α) (ℱ : Set (α → ℝ)) (x : κ → α) :
    eDisc P ℱ x = eSup P (ℱ ∪ (-·) '' ℱ) x := by
  let dev (f : α → ℝ) : ℝ := eExp x f - ∫ a, f a ∂P
  have hneg (f : α → ℝ) : dev (-f) = -dev f := by
    dsimp only [dev]; rw [Pi.neg_def, empiricalExpectation_neg, integral_neg]; ring
  rw [empiricalSupDiscrepancy_def, empiricalSupExcess_def, show (fun f ↦ |eExp x f - ∫ a, f a ∂P|)
    '' ℱ = abs '' (dev '' ℱ) by rw [← image_comp]; rfl, sSup_abs_image, image_union,
    show (-·) '' (dev '' ℱ) = dev '' ((-·) '' ℱ) by rw [← image_comp, ← image_comp]; ext; simp
        [hneg]]
section ProbSymmetrization
variable (P : Measure α) [IsProbabilityMeasure P]
local notation "πP" => Measure.pi (fun _ : κ ↦ P)
private lemma int_radPair (ε : κ → ℤˣ) {f : α → ℝ} (hf : Integrable f P) : Integrable (fun x : κ → α
    ↦ radPair ε fun i ↦ f (x i)) (πP) := (integrable_finsetSum _ fun _ _ ↦ (integrable_comp_eval (μ
    := fun _ : κ ↦ P) hf).const_mul _).const_mul _
private lemma int_empExp_pi {f : α → ℝ} (hf : Integrable f P) : Integrable (fun x : κ → α ↦ eExp x
    f) (πP) := integrable_empiricalExpectation (fun i ↦ measurable_pi_apply i) (fun i ↦
    (measurePreserving_eval (fun _ : κ ↦ P) i).map_eq) hf
section
variable {ℱ : Finset (α → ℝ)}
/-- Product integrability of `empiricalSupExcess` for finite measurable $P$-integrable classes. -/
theorem integrable_empiricalSupExcess_finset (hm : ∀ f ∈ ℱ, Measurable f) (hi : ∀ f ∈ ℱ,
    Integrable f P) : Integrable (empiricalSupExcess P ↑ℱ) (Measure.pi fun _ : κ ↦ P) := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ
  · simp [show (eSup P ∅ : (κ → α) → ℝ) = 0 from funext (empiricalSupExcess_empty P)]
  exact (int_sup' ℱ hℱ (fun f x ↦ eExp x f - ∫ a, f a ∂P) (fun f hf ↦
    (measurable_empiricalExpectation (hm f hf)).sub measurable_const) (fun f hf ↦ (int_empExp_pi P
    (hi f hf)).sub (integrable_const _))).congr (ae_of_all _ fun x ↦
    (empiricalSupExcess_coe_finset_eq_sup' P hℱ x).symm)
/-- Product integrability of `empiricalSupDiscrepancy` for finite $P$-integrable classes. -/
theorem integrable_empiricalSupDiscrepancy_finset (hm : ∀ f ∈ ℱ, Measurable f) (hi : ∀ f ∈ ℱ,
    Integrable f P) : Integrable (empiricalSupDiscrepancy P ↑ℱ) (Measure.pi fun _ : κ ↦ P) :=
  let _ := cDec (α → ℝ); (integrable_empiricalSupExcess_finset P (forall_pm hm Measurable.neg)
    (forall_pm hi Integrable.neg)).congr (ae_of_all _ fun x ↦ by
      rw [empSupDisc_eq_pm, Finset.coe_union, Finset.coe_image])
/-- Product integrability of `empiricalRademacherComplexity` for finite $P$-integrable classes. -/
theorem integrable_empiricalRademacherComplexity_finset (hm : ∀ f ∈ ℱ, Measurable f) (hi : ∀ f ∈ ℱ,
    Integrable f P) : Integrable (empiricalRademacherComplexity ↑ℱ) (Measure.pi fun _ : κ ↦ P) := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ
  · simp [show (eRad ∅ : (κ → α) → ℝ) = 0 from funext empiricalRademacherComplexity_empty]
  let _ := cDec κ; refine ((integrable_finsetSum Finset.univ fun ε _ ↦ int_sup' ℱ hℱ (fun f x ↦
    radPair ε (f ∘ x)) (fun f hf ↦ meas_radPair ε (hm f hf)) (fun f hf ↦ int_radPair P ε (hi f
    hf))).div_const (Fintype.card (κ → ℤˣ) : ℝ)).congr (ae_of_all _ fun x ↦ ?_); rw [empRad_eq,
    exp_div_card]; exact congrArg (· / _) (Finset.sum_congr rfl fun _ _ ↦ sup'_csSup _ _ _)
/-- Product integrability of `absEmpiricalRademacherComplexity` for finite $P$-integrable sets. -/
theorem integrable_absEmpiricalRademacherComplexity_finset (hm : ∀ f ∈ ℱ, Measurable f)
    (hi : ∀ f ∈ ℱ, Integrable f P) :
    Integrable (absEmpiricalRademacherComplexity ↑ℱ) (Measure.pi fun _ : κ ↦ P) :=
  let _ := cDec (α → ℝ); (integrable_empiricalRademacherComplexity_finset P
    (forall_pm hm Measurable.neg) (forall_pm hi Integrable.neg)).congr (ae_of_all _ fun x ↦ by
      rw [aeRad_un, Finset.coe_union, Finset.coe_image])
end
section
variable {ℱ : Set (α → ℝ)}
/-- Product integrability of `absEmpiricalRademacherComplexity` for countable bounded classes. -/
theorem integrable_absEmpiricalRademacherComplexity_of_bdd (hcount : ℱ.Countable) (hm : ∀ f ∈ ℱ,
    Measurable f) {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M) : Integrable
    (absEmpiricalRademacherComplexity ℱ) (Measure.pi fun _ : κ ↦ P) := (integrable_const M).mono'
    (measurable_absEmpiricalRademacherComplexity hcount hm).aestronglyMeasurable (ae_of_all _ fun x
    ↦ (Real.norm_of_nonneg (absEmpiricalRademacherComplexity_nonneg ℱ x)).trans_le
    (absEmpiricalRademacherComplexity_le_of_bdd hM fun f hf i ↦ hbdd f hf (x i)))
/-- Product integrability of `empiricalRademacherComplexity` for countable bounded classes. -/
theorem integrable_empiricalRademacherComplexity_of_bdd (hcount : ℱ.Countable) (hm : ∀ f ∈ ℱ,
    Measurable f) {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M) : Integrable
    (empiricalRademacherComplexity ℱ) (Measure.pi fun _ : κ ↦ P) :=
  (integrable_absEmpiricalRademacherComplexity_of_bdd P hcount hm hM hbdd).mono'
    (measurable_empiricalRademacherComplexity hcount hm).aestronglyMeasurable (ae_of_all _ fun x ↦
      have hb_x : ∃ C, ∀ f ∈ ℱ, ∀ i : κ, |f (x i)| ≤ C := ⟨M, fun f hf i ↦ hbdd f hf (x i)⟩
      (Real.norm_of_nonneg (empiricalRademacherComplexity_nonneg hb_x)).trans_le
        (empiricalRademacherComplexity_le_absEmpiricalRademacherComplexity hb_x))
end
variable [Nonempty κ] {ℱ : Set (α → ℝ)}
/-- Product integrability of `empiricalSupExcess` for countable uniformly bounded classes. -/
theorem integrable_empiricalSupExcess_of_bdd (hcount : ℱ.Countable) (hm : ∀ f ∈ ℱ,
    Measurable f) {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M) : Integrable
    (empiricalSupExcess P ℱ) (Measure.pi fun _ : κ ↦ P) :=
  integrable_empiricalSupExcess_of_osc P hcount hm
    (fun f hf ↦ Integrable.of_bound (hm f hf).aestronglyMeasurable M
      (ae_of_all P fun a ↦ (Real.norm_eq_abs _).trans_le (hbdd f hf a)))
    (mul_nonneg zero_le_two hM)
    (fun f hf a b ↦ by linarith [abs_sub (f a) (f b), hbdd f hf a, hbdd f hf b])
/-- Product integrability of `empiricalSupDiscrepancy` for countable uniformly bounded classes. -/
theorem integrable_empiricalSupDiscrepancy_of_bdd (hcount : ℱ.Countable) (hm : ∀ f ∈ ℱ,
    Measurable f) {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M) : Integrable
    (empiricalSupDiscrepancy P ℱ) (Measure.pi fun _ : κ ↦ P) :=
  integrable_empiricalSupDiscrepancy_of_osc P hcount hm
    (fun f hf ↦ Integrable.of_bound (hm f hf).aestronglyMeasurable M
      (ae_of_all P fun a ↦ (Real.norm_eq_abs _).trans_le (hbdd f hf a)))
    (mul_nonneg zero_le_two hM)
    (fun f hf a b ↦ by linarith [abs_sub (f a) (f b), hbdd f hf a, hbdd f hf b])
/-- **Gini–Vapnik–Chervonenkis one-sided symmetrization** for nonempty finite classes. -/
theorem integral_empiricalSupExcess_finset_le {ℱ : Finset (α → ℝ)} (hℱ : ℱ.Nonempty)
    (hm : ∀ f ∈ ℱ, Measurable f) (hi : ∀ f ∈ ℱ, Integrable f P) :
    ∫ x : κ → α, empiricalSupExcess P (ℱ : Set (α → ℝ)) x ∂Measure.pi (fun _ : κ ↦ P) ≤
      2 * populationRademacherComplexity κ P (ℱ : Set (α → ℝ)) := by
  let _ := cDec κ; let μ : Measure (κ → α) := πP; let diffSup (p : (κ → α) × (κ → α)) : ℝ := ℱ.sup'
    hℱ fun f ↦ eExp p.1 f - eExp p.2 f; have hm_d : ∀ f ∈ ℱ, Measurable fun p : (κ → α) × (κ → α) ↦
    eExp p.1 f - eExp p.2 f := fun f hf ↦ ((measurable_empiricalExpectation (hm f hf)).comp
    measurable_fst).sub ((measurable_empiricalExpectation (hm f hf)).comp measurable_snd); have
    hdiff_meas : Measurable diffSup := meas_sup' ℱ hℱ _ hm_d; have hdiff_int : Integrable diffSup
    (μ.prod μ) := int_sup' ℱ hℱ _ hm_d fun f hf ↦ ((int_empExp_pi P (hi f hf)).comp_fst _).sub
    ((int_empExp_pi P (hi f hf)).comp_snd _)
  have hdesym : ∫ x, eSup P ↑ℱ x ∂μ ≤ ∫ p, diffSup p ∂(μ.prod μ) := by
    refine (integral_mono_ae (integrable_empiricalSupExcess_finset P hm hi)
      hdiff_int.integral_prod_left ?_).trans_eq (integral_prod diffSup hdiff_int).symm
    filter_upwards [hdiff_int.prod_right_ae] with x hx_int
    rw [empiricalSupExcess_coe_finset_eq_sup' P hℱ]; refine (Finset.sup'_le_iff hℱ _).mpr fun f
      hf ↦ ?_; have hemp_f := int_empExp_pi (κ := κ) P (hi f hf); rw [←
      integral_empiricalExpectation_pi (κ := κ) (hi f hf), ← one_smul ℝ (eExp x f), ← probReal_univ
      (μ := μ), ← integral_const, ← integral_sub (integrable_const _) hemp_f]; exact integral_mono
      ((integrable_const _).sub hemp_f) hx_int fun x' ↦ Finset.le_sup' (fun g ↦ eExp x g -
      eExp x' g) hf
  let radTerm (ε : κ → ℤˣ) (x : κ → α) : ℝ := ℱ.sup' hℱ fun f ↦ radPair ε (f ∘ x); have hrad_int : ∀
      ε, Integrable (radTerm ε) μ := fun ε ↦ int_sup' ℱ hℱ _ (fun f hf ↦ meas_radPair ε (hm f hf))
      (fun f hf ↦ int_radPair P ε (hi f hf)); have hswap_le : ∀ ε, ∫ p, diffSup p ∂(μ.prod μ) ≤ ∫ x,
      radTerm ε x ∂μ + ∫ x', radTerm (-ε) x' ∂μ := fun ε ↦ by
    have hmp := mp_coordSwap P ε; have hi1 := (hrad_int ε).comp_fst μ
    have hi2 := (hrad_int (-ε)).comp_snd μ
    rw [show ∫ p, diffSup p ∂(μ.prod μ) = ∫ p, diffSup (coordSwap ε p) ∂(μ.prod μ) by
      conv_lhs => rw [← hmp.map_eq]
      exact integral_map hmp.measurable.aemeasurable hdiff_meas.aestronglyMeasurable]
    refine (integral_mono ((integrable_map_measure hdiff_meas.aestronglyMeasurable
      hmp.measurable.aemeasurable).mp (by rwa [hmp.map_eq])) (hi1.add hi2) fun p ↦
        (Finset.sup'_le_iff hℱ _).mpr fun f hf ↦ ?_).trans_eq
          (by rw [integral_add' hi1 hi2, integral_prod _ hi1, integral_prod_symm _ hi2]; simp)
    rw [show eExp (coordSwap ε p).1 f - eExp (coordSwap ε p).2 f =
        radPair ε (f ∘ p.1) + radPair (-ε) (f ∘ p.2) by
      rw [empiricalExpectation_def, empiricalExpectation_def]; simp only [radPair,
        Function.comp_apply, Pi.neg_apply, Units.val_neg, Int.cast_neg, ← mul_sub, ← mul_add, ←
        Finset.sum_sub_distrib, ← Finset.sum_add_distrib]; congr 1; refine Finset.sum_congr rfl
        fun i _ ↦ ?_; rcases Int.units_eq_one_or (ε i) with h | h <;> simp [coordSwap, h] <;> ring]
    exact add_le_add (Finset.le_sup' (fun g ↦ radPair ε (g ∘ p.1)) hf)
      (Finset.le_sup' (fun g ↦ radPair (-ε) (g ∘ p.2)) hf)
  have havg := Finset.le_expect Finset.univ_nonempty fun ε (_ : ε ∈ Finset.univ) ↦ hswap_le ε
  have hneg : (𝔼 ε : κ → ℤˣ, ∫ x', radTerm (-ε) x' ∂μ) = 𝔼 ε : κ → ℤˣ, ∫ x, radTerm ε x ∂μ :=
    Fintype.expect_equiv (Equiv.neg (κ → ℤˣ)) _ _ fun _ ↦ rfl
  have hexp_int : (𝔼 ε, ∫ x, radTerm ε x ∂μ) = pRad κ P ↑ℱ := by
    rw [populationRademacherComplexity_def, exp_div_card, ← integral_finsetSum _ fun ε _ ↦ hrad_int
      ε, ← integral_div]; refine integral_congr_ae (ae_of_all _ fun x ↦ ?_); rw [empRad_eq,
      exp_div_card]; exact congrArg (· / _) (Finset.sum_congr rfl fun _ _ ↦ sup'_csSup _ _ _)
  rw [Finset.expect_add_distrib, hneg, hexp_int] at havg; linarith
/-- **Gini–Vapnik–Chervonenkis two-sided symmetrization** for nonempty finite classes. -/
theorem integral_empiricalSupDiscrepancy_finset_le {ℱ : Finset (α → ℝ)} (hℱ : ℱ.Nonempty) (hm : ∀ f
    ∈ ℱ, Measurable f) (hi : ∀ f ∈ ℱ, Integrable f P) : ∫ x : κ → α, empiricalSupDiscrepancy P (ℱ :
    Set (α → ℝ)) x ∂Measure.pi (fun _ : κ ↦ P) ≤ 2 * absPopulationRademacherComplexity κ P (ℱ : Set
    (α → ℝ)) := by
  let _ := cProp; let ℱpm : Finset (α → ℝ) := ℱ ∪ ℱ.image (-·)
  have hcoe : (ℱpm : Set (α → ℝ)) = (ℱ : Set (α → ℝ)) ∪ (-·) '' (ℱ : Set (α → ℝ)) := by
    simp [ℱpm, Finset.coe_union, Finset.coe_image]
  simp_rw [empSupDisc_eq_pm, absPopulationRademacherComplexity_def, aeRad_un, ←
    populationRademacherComplexity_def, ← hcoe]; exact integral_empiricalSupExcess_finset_le P
    (hℱ.mono Finset.subset_union_left) (forall_pm hm Measurable.neg) (forall_pm hi Integrable.neg)
/-- **Gini–Vapnik–Chervonenkis one-sided symmetrization** for countable bounded classes. -/
theorem integral_empiricalSupExcess_le_two_mul_of_bdd (hcount : ℱ.Countable)
    (hm : ∀ f ∈ ℱ, Measurable f) {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M) :
    ∫ x : κ → α, empiricalSupExcess P ℱ x ∂Measure.pi (fun _ : κ ↦ P) ≤
      2 * populationRademacherComplexity κ P ℱ := by
  have hint_rad := integrable_empiricalRademacherComplexity_of_bdd (κ := κ) P hcount hm hM hbdd
  rcases ℱ.eq_empty_or_nonempty with rfl | hne; · simp
  let _ := cProp; obtain ⟨g, rfl⟩ := hcount.exists_eq_range hne
  have hint_f : ∀ f ∈ range g, Integrable f P := fun f hf ↦
    Integrable.of_bound (hm f hf).aestronglyMeasurable M
      (ae_of_all P fun a ↦ (Real.norm_eq_abs _).trans_le (hbdd f hf a))
  have hosc : ∀ f ∈ range g, ∀ a b : α, |f a - f b| ≤ 2 * M :=
    (fun f hf a b ↦ by linarith [abs_sub (f a) (f b), hbdd f hf a, hbdd f hf b])
  let S (n : ℕ) : Finset (α → ℝ) := (Finset.range (n + 1)).image g
  have hS_ne : ∀ n, (S n).Nonempty := fun _ ↦ Finset.Nonempty.image Finset.nonempty_range_add_one g
  have hS_sub : ∀ n, (S n : Set (α → ℝ)) ⊆ range g := fun _ _ hf ↦
    let ⟨k, _, hk⟩ := Finset.mem_image.mp hf; hk ▸ mem_range_self k
  have hmS (n) : ∀ f ∈ S n, Measurable f := fun f hf ↦ hm f (hS_sub n hf)
  have hiS (n) : ∀ f ∈ S n, Integrable f P := fun f hf ↦ hint_f f (hS_sub n hf)
  have hstep : ∀ n : ℕ, ∫ x : κ → α, eSup P ↑(S n) x ∂πP ≤ 2 * pRad κ P (range g) := fun n ↦ by
    have h2 : pRad κ P ↑(S n) ≤ pRad κ P (range g) := integral_mono
      (integrable_empiricalRademacherComplexity_finset P (hmS n) (hiS n)) hint_rad fun x ↦ eRad_mono
      (hS_sub n) ⟨M, fun f hf i ↦ hbdd f hf (x i)⟩; linarith [integral_empiricalSupExcess_finset_le
      (κ := κ) P (hS_ne n) (hmS n) (hiS n)]
  have htend : Tendsto (fun n : ℕ ↦ ∫ x : κ → α, eSup P ↑(S n) x ∂πP) atTop (𝓝 (∫ x : κ → α, eSup P
      (range g) x ∂πP)) := by
    refine tendsto_integral_of_dominated_convergence (fun _ ↦ 2 * M) (fun n ↦
        (measurable_empiricalSupExcess P (S n).finite_toSet.countable (hmS n)).aestronglyMeasurable)
        (integrable_const _) (fun n ↦ ae_of_all _ fun x ↦ (Real.norm_eq_abs _).trans_le
        (abs_empiricalSupExcess_le_of_osc P (hiS n) (mul_nonneg zero_le_two hM) (fun f hf ↦ hosc f
        (hS_sub n hf)) x)) (ae_of_all _ fun x ↦ ?_); rw [show (fun n : ℕ ↦ eSup P ↑(S n) x) = fun n
        ↦ (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one fun k ↦ eExp x (g k) - ∫ a, g k
        a ∂P from funext fun n ↦ by
        rw [empiricalSupExcess_coe_finset_eq_sup' P (hS_ne n), Finset.sup'_image]; rfl,
      empiricalSupExcess_def, ← range_comp]
    exact tendsto_sup'_range g (fun f ↦ eExp x f - ∫ a, f a ∂P) ⟨2 * M, fun _ ⟨k, hk⟩ ↦ hk ▸
      (le_abs_self _).trans (abs_empiricalExpectation_sub_integral_le_of_osc P (hint_f (g k)
      (mem_range_self k)) (hosc (g k) (mem_range_self k)) x)⟩
  exact le_of_tendsto htend (Eventually.of_forall hstep)
/-- **Gini–Vapnik–Chervonenkis two-sided symmetrization** for countable bounded classes. -/
theorem integral_empiricalSupDiscrepancy_le_two_mul_of_bdd (hcount : ℱ.Countable)
    (hm : ∀ f ∈ ℱ, Measurable f) {M : ℝ} (hM : 0 ≤ M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M) : ∫ x : κ
    → α, empiricalSupDiscrepancy P ℱ x ∂Measure.pi (fun _ : κ ↦ P) ≤ 2 *
    absPopulationRademacherComplexity κ P ℱ := by
  simp_rw [empSupDisc_eq_pm, absPopulationRademacherComplexity_def, aeRad_un, ←
    populationRademacherComplexity_def]
  exact integral_empiricalSupExcess_le_two_mul_of_bdd P (hcount.union (hcount.image _))
    (by rintro h (hf | ⟨f, hf, rfl⟩); exacts [hm h hf, (hm f hf).neg]) hM
    (by rintro h (hf | ⟨f, hf, rfl⟩) a; exacts [hbdd h hf a, (abs_neg _).trans_le (hbdd f hf a)])
end ProbSymmetrization
end Symmetrization
/-! ### `[Nontrivial]` Separation and Strict-Contraction Witnesses on `Fin 2 → ℝ` -/
section Witnesses
private lemma rad_finTwo_pair :
    radC ({(-1 : Fin 2 → ℝ), (1 : Fin 2 → ℝ)} : Set (Fin 2 → ℝ)) = 1 / 2 := by
  rw [pair_comm, ← singleton_union, ← image_singleton (f := (- · : (Fin 2 → ℝ) → Fin 2 → ℝ)), show
    radC ({1} ∪ _) = eRad ({1} ∪ _) id from rfl, ← aeRad_un, absEmpRad_eq]
  let e : ℤˣ × ℤˣ ≃ (Fin 2 → ℤˣ) := (finTwoArrowEquiv ℤˣ).symm; simp only [image_singleton,
    csSup_singleton, radPair, Fintype.card_fin, Nat.cast_ofNat, Fin.sum_univ_two,
    Function.comp_apply, id_eq, Pi.one_apply, mul_one]
  rw [← Fintype.expect_equiv e (fun p ↦ |(2 : ℝ)⁻¹ * (z[e p 0] + z[e p 1])|)
    _ (fun _ ↦ rfl), exp_div_card, ← Finset.univ_product_univ, Finset.sum_product,
    show Fintype.card (ℤˣ × ℤˣ) = 4 by decide, show (Finset.univ : Finset ℤˣ) = {1, -1} from rfl,
    Finset.sum_pair (by decide), Finset.sum_pair (by decide), Finset.sum_pair (by decide)]
  simp only [show ∀ a b : ℤˣ, e (a, b) 0 = a from fun _ _ ↦ rfl, show ∀ a b : ℤˣ, e (a, b) 1 = b
    from fun _ _ ↦ rfl, Units.val_one, Int.cast_one, Units.val_neg, Int.cast_neg]; norm_num
/-- `[Nontrivial]` positive and zero separation witness on `Fin 2 → ℝ`. -/
theorem exists_rademacherComplexity_pos_and_zero : ∃ Tpos Tzero : Set (Fin 2 → ℝ), Tpos.Nonempty ∧
    Bornology.IsBounded Tpos ∧ 0 < rademacherComplexity Tpos ∧ Tzero.Nonempty ∧ Bornology.IsBounded
    Tzero ∧ rademacherComplexity Tzero = 0 := ⟨{(-1 : Fin 2 → ℝ), 1}, {0}, ⟨-1, mem_insert _ _⟩,
  ((finite_singleton _).insert _).isBounded, by rw [rad_finTwo_pair]; norm_num,
  singleton_nonempty 0, (finite_singleton 0).isBounded, rademacherComplexity_singleton 0⟩
/-- `[Nontrivial]` strict contraction witness on `Fin 2 → ℝ` for the `1`-Lipschitz map `abs`. -/
theorem exists_strict_lipschitz_contraction : ∃ (T : Set (Fin 2 → ℝ)) (φ : ℝ → ℝ), T.Nonempty ∧
    Bornology.IsBounded T ∧ φ 0 = 0 ∧ (∀ a b, |φ a - φ b| ≤ 1 * |a - b|) ∧ rademacherComplexity
    ((fun v i ↦ φ (v i)) '' T) < 1 * rademacherComplexity T := by
  refine ⟨{(-1 : Fin 2 → ℝ), 1}, abs, ⟨-1, mem_insert _ _⟩,
    ((finite_singleton _).insert _).isBounded, abs_zero,
    fun a b ↦ by rw [one_mul]; exact abs_abs_sub_abs_le_abs_sub a b, ?_⟩
  have himg : ((fun v : Fin 2 → ℝ ↦ fun i ↦ |v i|) '' ({-1, 1} : Set (Fin 2 → ℝ))) = {1} := by
    ext w; simp only [mem_image, mem_insert_iff, mem_singleton_iff]
    exact ⟨by rintro ⟨_, rfl | rfl, rfl⟩ <;> ext i <;> norm_num,
      fun h ↦ ⟨1, Or.inr rfl, by subst h; ext i; norm_num⟩⟩
  rw [himg, rademacherComplexity_singleton, one_mul, rad_finTwo_pair]; norm_num
end Witnesses
end ProbabilityTheory
