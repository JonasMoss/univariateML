module

public import Asymptotics.Families.NIGIGHeldCompetitor
public import Asymptotics.Families.NIGIGDecision
public import UnivariateML.Family.ClosedForm
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact restricted fit at a held inverse Gaussian threshold

With positive data the usual inverse Gaussian mean and shape estimates
give the restricted winner. The rate is shape divided by twice the
squared mean. The likelihood identity below retains all normalizing
constants, allowing comparison with the full finite NIG likelihood.

## Deviations

The data are oriented distances from the held threshold. The measurable
formulas are total, but the fit guarantee requires positive nonconstant
data. These conditions hold eventually almost surely at positive rate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIGFaces UnivariateML.InverseGaussian
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw
open NIGIGSelect (data)

variable {n : ℕ} {y : Fin n → ℝ} {H T μ : ℝ}

noncomputable def restrictedFit (y : Fin n → ℝ) : ℝ × ℝ :=
  let m := mean y
  let h := shape y m
  (h, h / (2 * m ^ 2))

noncomputable def restrictedLog (y : Fin n → ℝ) : ℝ :=
  ∑ i, log (igDensity (restrictedFit y).1 (restrictedFit y).2 (y i))

theorem restrictedLog_eq (y : Fin n → ℝ) :
    restrictedLog y = ∑ i, log (igDensity (restrictedFit y).1 (restrictedFit y).2 (y i)) := rfl

theorem restrictedFit_measurable (n : ℕ) : Measurable (restrictedFit (n := n)) := by
  unfold restrictedFit shape UnivariateML.InverseGaussian.residual mean
  fun_prop

theorem restrictedLog_measurable (n : ℕ) : Measurable (restrictedLog (n := n)) := by
  have hm := restrictedFit_measurable n
  unfold restrictedLog
  refine Finset.measurable_fun_sum _ fun i _ ↦ Measurable.log ?_
  unfold igDensity
  exact Measurable.ite (measurableSet_lt measurable_const (measurable_pi_apply i))
    (by fun_prop) measurable_const

private theorem normalizer (hH : 0 < H) (hm : 0 < μ) :
    √(2 * H * (H / (2 * μ ^ 2))) = H / μ := by
  rw [show 2 * H * (H / (2 * μ ^ 2)) = (H / μ) ^ 2 by field_simp,
    sqrt_sq (by positivity)]

private theorem one_log {x : ℝ} (hx : 0 < x) (hH : 0 < H) (hm : 0 < μ) :
    log (igDensity H (H / (2 * μ ^ 2)) x) = log H / 2 - log (2 * π) / 2 -
      3 / 2 * log x - H / 2 * ((x - μ) ^ 2 / (μ ^ 2 * x)) := by
  rw [igDensity, ite_eq_left hx, log_mul (by positivity) (exp_pos _).ne',
    log_exp, log_sqrt (by positivity), log_div hH.ne' (by positivity),
    log_mul (by positivity : 2 * π ≠ 0) (by positivity : x ^ 3 ≠ 0),
    log_pow, normalizer hH hm]
  field_simp
  ring

theorem restricted_identity (hy : ∀ i, 0 < y i) (hH : 0 < H) (hm : 0 < μ) :
    (∑ i, log (igDensity H (H / (2 * μ ^ 2)) (y i))) = logLik y μ H := by
  simp_rw [one_log (hy _) hH hm]
  rw [logLik_formula, UnivariateML.InverseGaussian.residual]
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, ← Finset.mul_sum]
  ring

private theorem mean_rate (hH : 0 < H) (hT : 0 < T) :
    H / (2 * (√(H / (2 * T))) ^ 2) = T := by
  rw [sq_sqrt (by positivity)]
  field_simp

theorem restrictedFit_spec (hy : ∀ i, 0 < y i) (hnc : ∃ i j, y i ≠ y j) :
    0 < (restrictedFit y).1 ∧ 0 < (restrictedFit y).2 ∧
      ∀ H T : ℝ, 0 < H → 0 < T → (∑ i, log (igDensity H T (y i))) ≤ restrictedLog y := by
  have hn : 0 < n := by obtain ⟨i, -⟩ := hnc; exact Nat.zero_lt_of_lt i.isLt
  obtain ⟨hp, hmax⟩ := (jointMLE hn hy hnc (mean y, shape y (mean y))).mpr rfl
  have hm : 0 < mean y := hp.1
  have hs : 0 < shape y (mean y) := hp.2
  refine ⟨hs, div_pos hs (by positivity), fun H T hH hT ↦ ?_⟩
  have hm' : 0 < √(H / (2 * T)) := by positivity
  have he := restricted_identity hy hH hm'
  rw [mean_rate hH hT] at he
  rw [he, restrictedLog_eq]
  change _ ≤ ∑ i, log (igDensity (shape y (mean y))
    (shape y (mean y) / (2 * mean y ^ 2)) (y i))
  rw [restricted_identity hy hs hm]
  exact hmax (show (√(H / (2 * T)), H) ∈ domain from ⟨hm', hH⟩)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {h t : ℝ}

theorem ae_data (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t)) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, (∀ i, 0 < s.obs i ω) ∧
      ∃ i j : Fin n, data s n ω i ≠ data s n ω j := by
  let _ : NullSingletonClass (law h t) :=
    ⟨fun x ↦ withDensity_absolutelyContinuous _ _ (measure_singleton x)⟩
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply ae_of_ae_map (p := fun x ↦ 0 < x) (s.law i).aemeasurable
    rw [(s.law i).map_eq]
    exact positive_side hh ht
  filter_upwards [hpos, Threshold.ae_injective_obs s] with ω hp hi
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact ⟨hp, ⟨0, by omega⟩, ⟨1, by omega⟩, fun he ↦ Nat.zero_ne_one (hi he)⟩

end Asymptotics.NIGIGHeld
