module

public import UnivariateML.Family.FellerParetoChart
public import UnivariateML.Family.FellerParetoMoments
public import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Removing the zero-power factors in the Feller–Pareto chart

Subtract the value of the transform at the mean log excess. Its divided
difference then has a denominator which stays positive at zero power,
and the exponential divided difference is analytic. Centering this
quantity again recovers T / a. Its covariance with y gives g / a².

## Deviations

The statements are real analytic. The identities for the chart variables
hold for every real power on the closed shape strip.
-/

@[expose] public section

namespace UnivariateML.FellerParetoChart

open Real Set Filter Topology
open FellerParetoScores (avg avg_const avg_sub avg_mul)
open FellerParetoMoments (moment)

noncomputable section

variable {n : ℕ} (y : Fin n → ℝ) {z : Point}

/-- Denominator at the mean log excess. -/
def base (z : Point) : ℝ := 1 + z.2 * (h y z - 1)

/-- Transform difference from its value at the mean, divided by the power. -/
def D (z : Point) (i : Fin n) : ℝ :=
  h y z * (y i - avg y) * dslope exp 0 (z.1 * (y i - avg y)) /
    (denom y z (h y z) i * base y z)

/-- Analytic normalization of T by the power a. -/
def X (z : Point) (i : Fin n) : ℝ := D y z i - avg (D y z)

/-- Analytic normalization of g by the squared power. -/
def G (z : Point) : ℝ := avg (fun i ↦ D y z i * (y i - avg y))

private theorem base_pos (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : 0 < base y z := by
  unfold base
  rcases hm.1.eq_or_lt with h₀ | h₀
  · rw [← h₀]; norm_num
  · linarith only [mul_pos h₀ (h_pos y hn hm), hm.2]

private theorem D_eq (hb : 0 < base y z) (hd : ∀ i, 0 < denom y z (h y z) i) (i : Fin n) :
    T y z i - (h y z - 1) / base y z = z.1 * D y z i := by
  have he := sub_smul_dslope exp 0 (z.1 * (y i - avg y))
  rw [sub_zero, smul_eq_mul, exp_zero] at he
  have hw : w y z (h y z) i - h y z =
      z.1 * (h y z * (y i - avg y) * dslope exp 0 (z.1 * (y i - avg y))) := by
    unfold w
    linear_combination -h y z * he
  have hdi := hd i
  unfold T transform D
  field_simp
  unfold denom base
  linear_combination hw

private theorem analytic_D (hh : AnalyticAt ℝ (h y) z) (hb : 0 < base y z)
    (hd : ∀ i, 0 < denom y z (h y z) i) (i : Fin n) :
    AnalyticAt ℝ (fun u ↦ D y u i) z := by
  have ha : AnalyticAt ℝ (fun u : Point ↦ u.1 * (y i - avg y)) z :=
    analyticAt_fst.mul analyticAt_const
  have hden : AnalyticAt ℝ (fun u ↦ denom y u (h y u) i) z :=
    analyticAt_const.add (analyticAt_snd.mul ((hh.mul ha.rexp').sub analyticAt_const))
  have hbase : AnalyticAt ℝ (base y) z :=
    analyticAt_const.add (analyticAt_snd.mul (hh.sub analyticAt_const))
  have hds := (analyticAt_rexp.dslope 0).comp ha
  exact ((hh.mul analyticAt_const).mul hds).div (hden.mul hbase) (mul_pos (hd i) hb).ne'

private theorem analytic_XG (hn : 0 < n) (hh : AnalyticAt ℝ (h y) z) (hb : 0 < base y z)
    (hd : ∀ i, 0 < denom y z (h y z) i) :
    (∀ i, AnalyticAt ℝ (fun u ↦ X y u i) z) ∧ AnalyticAt ℝ (G y) z := by
  have hD := analytic_D y hh hb hd
  constructor
  · intro i
    apply (hD i).sub
    apply AnalyticAt.div _ analyticAt_const (by exact_mod_cast hn.ne')
    exact Finset.analyticAt_fun_sum Finset.univ (fun j _ ↦ hD j)
  · unfold G avg
    apply AnalyticAt.fun_div _ analyticAt_const (by exact_mod_cast hn.ne')
    apply Finset.analyticAt_fun_sum
    intro i _
    exact (hD i).mul analyticAt_const

theorem analytic_X (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) (i : Fin n) :
    AnalyticAt ℝ (fun u ↦ X y u i) z :=
  (analytic_XG y hn (analytic_h y hn hm) (base_pos y hn hm) (h_spec y hn hm).1.2).1 i

theorem analytic_G (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) :
    AnalyticAt ℝ (G y) z :=
  (analytic_XG y hn (analytic_h y hn hm) (base_pos y hn hm) (h_spec y hn hm).1.2).2

/-- Even without restricting the shape fraction, both normalizations are
analytic near every point of the zero-power line. -/
theorem analytic_zero (hn : 0 < n) (m : ℝ) :
    (∀ i, AnalyticAt ℝ (fun u ↦ X y u i) (0, m)) ∧ AnalyticAt ℝ (G y) (0, m) := by
  have hc : centered y (0, m) 1 := by
    simp [centered, admissible, denom, transform, w, avg]
  exact analytic_XG y hn (analytic_h_of_centered y hn hc)
    (by simp [base, h_zero y hn]) (by simp [denom, w, h_zero y hn])

private theorem D_zero (hn : 0 < n) (m : ℝ) (i : Fin n) :
    D y (0, m) i = y i - avg y := by
  simp [D, h_zero y hn, denom, w, base, dslope_same, Real.deriv_exp]

theorem X_zero (hn : 0 < n) (m : ℝ) (i : Fin n) : X y (0, m) i = y i - avg y := by
  have he : D y (0, m) = fun i ↦ y i - avg y := funext (D_zero y hn m)
  simp only [X, he, avg_sub, avg_const hn, sub_self, sub_zero]

theorem G_zero (hn : 0 < n) (m : ℝ) :
    G y (0, m) = moment (fun i ↦ y i - avg y) 2 := by
  simp only [G, D_zero y hn, avg, moment, sq]

theorem G_zero_pos (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (m : ℝ) : 0 < G y (0, m) := by
  have he : ∃ i, y i - avg y ≠ 0 := by
    by_contra! h
    obtain ⟨i, j, hij⟩ := hy
    exact hij ((sub_eq_zero.mp (h i)).trans (sub_eq_zero.mp (h j)).symm)
  obtain ⟨i, hi⟩ := he
  rw [G_zero y hn]
  exact div_pos (Finset.sum_pos' (fun _ _ ↦ sq_nonneg _)
    ⟨i, Finset.mem_univ _, sq_pos_of_ne_zero hi⟩) (by exact_mod_cast hn)

theorem T_factor (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) (i : Fin n) :
    T y z i = z.1 * X y z i := by
  have he := D_eq y (base_pos y hn hm) (h_spec y hn hm).1.2
  have ha := congrArg avg (funext he)
  simp only [avg_sub, avg_const hn, avg_T y hn hm, avg_mul] at ha
  rw [X, mul_sub, ← ha, ← he i]
  ring

private theorem factor (hn : 0 < n) (hb : 0 < base y z)
    (hd : ∀ i, 0 < denom y z (h y z) i) : g y z = z.1 ^ 2 * G y z := by
  have he (i : Fin n) :
      T y z i * (y i - avg y) - ((h y z - 1) / base y z) * (y i - avg y) =
        z.1 * (D y z i * (y i - avg y)) := by
    rw [← sub_mul, D_eq y hb hd, mul_assoc]
  have ha := congrArg avg (funext he)
  simp only [avg_sub, avg_mul, avg_const hn, sub_self, mul_zero, sub_zero] at ha
  rw [g, ha, G, sq, mul_assoc]

theorem g_factor (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : g y z = z.1 ^ 2 * G y z :=
  factor y hn (base_pos y hn hm) (h_spec y hn hm).1.2

/-- The factorization extends to a full neighborhood, also at either
zero-power corner. No one-sided restriction on the shape fraction occurs. -/
theorem eventually_g_factor (hn : 0 < n) (m : ℝ) :
    ∀ᶠ u in 𝓝 ((0, m) : Point), g y u = u.1 ^ 2 * G y u := by
  have hc : centered y (0, m) 1 := by
    simp [centered, admissible, denom, transform, w, avg]
  have hh := analytic_h_of_centered y hn hc
  have hb : AnalyticAt ℝ (base y) (0, m) :=
    analyticAt_const.add (analyticAt_snd.mul (hh.sub analyticAt_const))
  have hp : ∀ᶠ u in 𝓝 ((0, m) : Point), 0 < base y u :=
    hb.continuousAt (Ioi_mem_nhds (by simp [base, h_zero y hn]))
  have hd : ∀ᶠ u in 𝓝 ((0, m) : Point), ∀ i, 0 < denom y u (h y u) i := by
    apply eventually_all.mpr
    intro i
    have hden : AnalyticAt ℝ (fun u ↦ denom y u (h y u) i) (0, m) :=
      analyticAt_const.add (analyticAt_snd.mul
        ((hh.mul (analyticAt_fst.mul analyticAt_const).rexp').sub analyticAt_const))
    exact hden.continuousAt (Ioi_mem_nhds (by simp [denom, w, h_zero y hn]))
  exact (hp.and hd).mono fun _ hu ↦ factor y hn hu.1 hu.2

theorem G_pos (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 ≤ z.1)
    (hm : z.2 ∈ Icc (0 : ℝ) 1) : 0 < G y z := by
  rcases ha.eq_or_lt with ha | ha
  · obtain ⟨a, m⟩ := z
    change 0 = a at ha
    subst a
    exact G_zero_pos y hn hy m
  · have h := g_pos y hn hy ha hm
    rw [g_factor y hn hm] at h
    exact pos_of_mul_pos_right h (sq_nonneg _)

end
end UnivariateML.FellerParetoChart
