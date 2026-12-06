module

public import UnivariateML.Family.NIG2Escape
public import UnivariateML.Generic.AE5Weighted
public import UnivariateML.Generic.UniqueAE

import Mathlib.Tactic

set_option linter.style.header false

/-! Fixed-count NIG uniqueness reduced to analyticity and identification of the
sample score. The concrete analyticity and identification proofs are supplied
in `NIG3Uniqueness`. The global-winner argument uses compact envelopes and Rademacher's theorem. -/

@[expose] public section

namespace UnivariateML.NIG3UniqueAE

open Set MeasureTheory Filter Finset Real
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse

noncomputable section

/-- Convert the four chart coordinates to the NIG parameter tuple. -/
def coords (a : Fin 4 → ℝ) : Param := (a 0,a 1,a 2,a 3)

private def toCoords (p : Param) : Fin 4 → ℝ := ![p.1,p.2.1,p.2.2.1,p.2.2.2]

private theorem coords_toCoords (p : Param) : coords (toCoords p) = p := by
  rcases p with ⟨a,b,d,z⟩
  rfl

/-- Scalar log density on the four-coordinate parameter chart. -/
def logKernel (v : (Fin 4 → ℝ) × ℝ) : ℝ :=
  log (density (v.1 0) (v.1 1) (v.1 2) (v.2-v.1 3))

/-- The parameter and observation domain of the scalar log density. -/
def chart : Set ((Fin 4 → ℝ) × ℝ) := {v | coords v.1 ∈ feasible}

private theorem isOpen_chart : IsOpen chart := by
  have h1 : Continuous (fun v : (Fin 4 → ℝ) × ℝ ↦ v.1 2) :=
    (continuous_apply 2).comp continuous_fst
  have h2 : Continuous (fun v : (Fin 4 → ℝ) × ℝ ↦ |v.1 1|) :=
    ((continuous_apply 1).comp continuous_fst).abs
  have h3 : Continuous (fun v : (Fin 4 → ℝ) × ℝ ↦ v.1 0) :=
    (continuous_apply 0).comp continuous_fst
  exact (isOpen_lt (continuous_const (y := (0:ℝ))) h1).inter (isOpen_lt h2 h3)

private theorem density_pos {p : Param} (hp : p ∈ feasible) (t : ℝ) :
    0 < density p.1 p.2.1 p.2.2.1 (t-p.2.2.2) := by
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.2
  have hd : 0 < p.2.2.1 := hp.1
  let Q := NIGExponent.q p.2.2.1 (t-p.2.2.2)
  have hQ : 0 < Q := by unfold Q NIGExponent.q; positivity
  have hs := zero_lt_one.trans_le
    (NIGBessel.scaled_small_bounds (show 0 ≤ p.1*Q by positivity)).1
  unfold density NIGBessel.prefactor
  change 0 < (p.2.2.1*NIGBessel.scaled (p.1*Q)/(π*Q^2))*exp _
  positivity

/-- Joint likelihood with each level repeated its fixed positive count. -/
def weightedJoint {k : ℕ} (w : Fin k → ℕ) (x : Fin k → ℝ) (p : Param) : ℝ :=
  ∏ i, (density p.1 p.2.1 p.2.2.1 (x i-p.2.2.2))^(w i)

private theorem log_weightedJoint {k : ℕ} (w : Fin k → ℕ) (x : Fin k → ℝ)
    {p : Param} (hp : p ∈ feasible) :
    log (weightedJoint w x p) =
      AE3WeightedChart.likelihood logKernel (fun _ ↦ 0) w (toCoords p) x := by
  unfold weightedJoint AE3WeightedChart.likelihood
  rw [Real.log_prod (fun i _ ↦ (pow_pos (density_pos hp (x i)) _).ne')]
  simp only [zero_add]
  apply sum_congr rfl
  intro i _
  rw [Real.log_pow]
  rfl

/-- Assuming the NIG log kernel is analytic and distinct parameters have
different score functions, every attained fit on a fixed positive-count
stratum with at least nine levels is unique almost everywhere. -/
theorem ae_weighted_unique_of_analytic_identification {k : ℕ} (hk : 9 ≤ k)
    (w : Fin k → ℕ) (hw : ∀ i, 0 < w i)
    (ha : AnalyticOnNhd ℝ logKernel chart)
    (hi : ∀ a b : Fin 4 → ℝ, coords a ∈ feasible → coords b ∈ feasible → a ≠ b →
      ∃ t, AE5Weighted.score logKernel a t ≠ AE5Weighted.score logKernel b t) :
    ∀ᵐ x : Fin k → ℝ ∂volume, ∀ p q : Param,
      p ∈ feasible → IsMaxOn (weightedJoint w x) feasible p →
      q ∈ feasible → IsMaxOn (weightedJoint w x) feasible q → p = q := by
  have hconn (a b : Fin 4 → ℝ) :
      IsPreconnected {t | (a,t) ∈ chart ∧ (b,t) ∈ chart} := by
    by_cases hab : coords a ∈ feasible ∧ coords b ∈ feasible
    · convert isPreconnected_univ (α := ℝ) using 1
      ext t
      simp [chart,hab]
    · convert isPreconnected_empty (α := ℝ) using 1
      ext t
      simp [chart,hab]
  have h := AE5Weighted.ae_unique_of_identifiable_germs (show 4+4 < k by omega)
    isOpen_chart ha (c := fun _ ↦ 0) continuousOn_const hconn
    (fun a b hne ⟨_,ha,hb⟩ ↦ by
      obtain ⟨t,ht⟩ := hi a b ha hb hne
      exact ⟨t,ha,hb,ht⟩) w hw
  filter_upwards [h] with x hx p q hp hpm hq hqm
  have hwin (r : Param) (hr : r ∈ feasible) (hrm : IsMaxOn (weightedJoint w x) feasible r) :
      UniqueAE.Winner (AE3WeightedChart.domain chart)
        (AE3WeightedChart.likelihood logKernel (fun _ ↦ 0) w) x (toCoords r) := by
    refine ⟨fun _ ↦ by change coords (toCoords r) ∈ feasible; rwa [coords_toCoords], ?_⟩
    intro a ha
    have hf : coords a ∈ feasible := ha ⟨0,by omega⟩
    have ha' : toCoords (coords a) = a := by
      funext i
      fin_cases i <;> rfl
    rw [← log_weightedJoint w x hr, ← ha', ← log_weightedJoint w x hf]
    exact log_le_log (prod_pos fun i _ ↦ pow_pos (density_pos hf (x i)) _)
      (hrm hf)
  simpa only [coords_toCoords] using congrArg coords (hx _ _ (hwin p hp hpm) (hwin q hq hqm))

end
end UnivariateML.NIG3UniqueAE
end
