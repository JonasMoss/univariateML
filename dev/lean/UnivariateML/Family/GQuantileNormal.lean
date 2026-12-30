module

public import UnivariateML.Family.GK
public import UnivariateML.Family.Gandh
public import UnivariateML.Family.ClosedForm

/-!
# Normal submodels for g-and-k and Tukey g-and-h

Fixing both shape parameters to zero gives an exactly solvable model in
the original location and scale coordinates, including either extra hold.

## Deviations

Only the joint zero-shape section is treated here.
-/

@[expose] public section

namespace UnivariateML.GQuantileNormal

open Real Set GQuantile

noncomputable section

/-- The two families, sharing the same normal reduction. -/
inductive Family where
  | gk
  | gandh

def model : Family → ℝ → Shape
  | .gk => GK.shape
  | .gandh => Gandh.shape

theorem forward_zero (F : Family) (μ σ z : ℝ) :
    forward (model F 0) μ σ 0 z = μ + σ * z := by
  cases F <;> norm_num [model, forward, GK.shape, Gandh.shape, Gandh.base]

theorem jac_zero (F : Family) (σ z : ℝ) : jac (model F 0) σ 0 z = σ := by
  cases F <;> norm_num [model, jac, GK.shape, Gandh.shape]

theorem inverse_zero (F : Family) (μ : ℝ) {σ : ℝ} (hs : 0 < σ) (x z : ℝ) :
    forward (model F 0) μ σ 0 z = x ↔ z = (x - μ) / σ := by
  rw [forward_zero, eq_div_iff hs.ne']
  constructor <;> intro h <;> linarith

/-- Actual normal log likelihood on the zero-shape graph. -/
def logDensity (F : Family) (x μ σ : ℝ) :=
  score (model F 0) σ 0 ((x - μ) / σ) - log (2 * π) / 2

variable {n : ℕ}

def logLik (F : Family) (x : Fin n → ℝ) (μ σ : ℝ) :=
  ∑ i, logDensity F (x i) μ σ

theorem reduction (F : Family) (x : Fin n → ℝ) (μ : ℝ) {σ : ℝ} (hs : 0 < σ) :
    logLik F x μ σ = Normal.logLik x μ σ := by
  rw [Normal.logLik_formula x μ hs]
  simp only [logLik, logDensity, score, jac_zero, mul_pow,
    Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, div_eq_mul_inv, ← Finset.sum_mul, Finset.sum_neg_distrib, Normal.residual]
  ring

theorem joint_mle (F : Family) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∃ i j, x i ≠ x j)
    (p : ℝ × ℝ) :
    p ∈ Normal.domain ∧ IsMaxOn (fun q : ℝ × ℝ ↦ logLik F x q.1 q.2) Normal.domain p ↔
      p = (Normal.mean x, Normal.sd x (Normal.mean x)) := by
  rw [← Normal.jointMLE hn hx]
  by_cases hp : p ∈ Normal.domain
  · simp only [hp, true_and, IsMaxOn, IsMaxFilter, Filter.eventually_principal]
    exact forall_congr' fun q ↦ forall_congr' fun hq ↦ by
      rw [reduction F x q.1 hq.2, reduction F x p.1 hp.2]
  · simp [hp]

theorem held_scale (F : Family) (hn : 0 < n) (x : Fin n → ℝ)
    {σ : ℝ} (hs : 0 < σ) (μ : ℝ) :
    IsMaxOn (fun t ↦ logLik F x t σ) univ μ ↔ μ = Normal.mean x := by
  simp only [reduction F x _ hs]
  exact Normal.heldSd hn x hs μ

theorem held_median (F : Family) (hn : 0 < n) {x : Fin n → ℝ} {μ : ℝ}
    (hx : ∃ i, x i ≠ μ) (σ : ℝ) :
    σ ∈ Ioi 0 ∧ IsMaxOn (logLik F x μ) (Ioi 0) σ ↔ σ = Normal.sd x μ := by
  rw [← Normal.heldMean hn hx]
  by_cases hs : σ ∈ Ioi (0 : ℝ)
  · simp only [hs, true_and, IsMaxOn, IsMaxFilter, Filter.eventually_principal]
    exact forall_congr' fun s ↦ forall_congr' fun h ↦ by
      rw [reduction F x μ h, reduction F x μ hs]
  · simp [hs]

end
end UnivariateML.GQuantileNormal
end
