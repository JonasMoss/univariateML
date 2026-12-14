module

public import Asymptotics.Families.ParetoClanMovingLaw
public import Asymptotics.Confine.Restriction
public import Asymptotics.Families.LocalRootDensityRatio
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Measurable global fits for a vanishing density

For each fixed observation, suppose that its density as a function of
the parameter is continuous and vanishes at infinity. A finite product
then attains its maximum on a nonempty parameter space. Joint continuity
and a sigma-compact Polish parameter space give a measurable rule
maximizing the extended likelihood.

## Deviations

The Pareto application takes joint continuity as input. This is the
condition used for a fixed lower exponent above one, with only the
threshold free. No uniqueness assertion is made.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics

section Vanishing

private theorem densityLog_eq_log (x : ℝ) :
    LocalRootExtended.densityLog x = ENNReal.log (ENNReal.ofReal x) := by
  rw [LocalRootExtended.densityLog, ENNReal.log_ofReal]
  split_ifs <;> first | rfl | linarith

variable {X Θ : Type*} [TopologicalSpace Θ] [Nonempty Θ]
    {g : X × Θ → ℝ}

/-- Nonempty finite products still vanish at infinity. If a positive value is
attained, all better values are confined to a compact set. -/
theorem density_attains_of_vanishing
    (hn : ∀ x q, 0 ≤ g (x, q)) (hc : ∀ x, Continuous (fun q ↦ g (x, q)))
    (hv : ∀ x, Tendsto (fun q ↦ g (x, q)) (cocompact Θ) (𝓝 0))
    {n : ℕ} (data : Fin n → X) :
    ∃ q ∈ (univ : Set Θ), IsMaxOn (fun u ↦ ∑ i,
      LocalRootExtended.densityLog (g (data i, u))) univ q := by
  classical
  inhabit Θ
  let f (q : Θ) := ∏ i, g (data i, q)
  have hmax : ∃ q, ∀ u, f u ≤ f q := by
    by_cases h : ∃ q, 0 < f q
    · obtain ⟨q, hq⟩ := h
      apply Continuous.exists_forall_ge' (f := f) _ q
      · cases n with
        | zero => simp [f]
        | succ n =>
          have hlim : Tendsto f (cocompact Θ) (𝓝 0) := by
            simpa [f] using tendsto_finsetProd Finset.univ fun i _ ↦ hv (data i)
          exact hlim.eventually (ge_mem_nhds hq)
      · exact continuous_finsetProd _ fun i _ ↦ hc (data i)
    · exact ⟨default, fun u ↦ (le_of_not_gt (fun hu ↦ h ⟨u, hu⟩)).trans
        (Finset.prod_nonneg (fun _ _ ↦ hn _ _))⟩
  have he (q : Θ) (s : Finset (Fin n)) :
      ∑ i ∈ s, LocalRootExtended.densityLog (g (data i, q)) =
      ENNReal.log (ENNReal.ofReal (∏ i ∈ s, g (data i, q))) := by
    induction s using Finset.induction_on with
    | empty => simp
    | @insert i s hi ih =>
      rw [Finset.sum_insert hi, Finset.prod_insert hi, ENNReal.ofReal_mul (hn _ _),
        ENNReal.log_mul_add, ih, densityLog_eq_log]
  obtain ⟨q, hq⟩ := hmax
  refine ⟨q, mem_univ _, isMaxOn_iff.mpr fun u _ ↦ ?_⟩
  simp only [he, ENNReal.log_le_log_iff]
  exact ENNReal.ofReal_le_ofReal (hq u)

variable [TopologicalSpace X] [SecondCountableTopology X]
    [MeasurableSpace X] [OpensMeasurableSpace X]
    [MeasurableSpace Θ] [BorelSpace Θ] [PolishSpace Θ] [SigmaCompactSpace Θ]

/-- One rule works on every data vector, including ties and empty data. -/
theorem exists_density_rule_of_vanishing
    (hn : ∀ x q, 0 ≤ g (x, q)) (hc : Continuous g)
    (hv : ∀ x, Tendsto (fun q ↦ g (x, q)) (cocompact Θ) (𝓝 0)) :
    ∀ n, ∃ a : (Fin n → X) → Θ, Measurable a ∧ ∀ data, a data ∈ univ ∧
      IsMaxOn (fun q ↦ ∑ i, LocalRootExtended.densityLog (g (data i, q))) univ (a data) := by
  obtain ⟨a, ha⟩ := exists_density_rule (L := fun x q ↦ LocalRootExtended.densityLog (g (x, q)))
    (g := g) isSigmaCompact_univ univ_nonempty (fun _ _ _ _ ↦ hc.continuousOn)
    (fun _ _ ↦ densityLog_eq_log _)
  exact fun n ↦ ⟨a n, (ha n).1, fun data ↦ ⟨mem_univ _, ((ha n).2 data).2
    (density_attains_of_vanishing hn
      (fun x ↦ hc.comp (continuous_const.prodMk continuous_id)) hv data)⟩⟩

end Vanishing

namespace ParetoThresholdGlobal
open ParetoClanMoving

theorem vanishing {p : GB2.Parameter} (hp : p ∈ GB2.domain) (x : ℝ) :
    Tendsto (fun q ↦ D x (q, p)) (cocompact ℝ) (𝓝 0) := by
  rw [cocompact_eq_atBot_atTop, tendsto_sup]
  constructor
  · have hy : Tendsto (fun q ↦ x - q) atBot atTop := by
      apply tendsto_atTop.2
      intro b
      filter_upwards [eventually_le_atBot (x - b)] with q hq
      linarith
    have hpow : 0 < p 2 * p 0 + 1 := by
      have := hp.1
      have := hp.2.2.1
      positivity
    have hlim := ((tendsto_rpow_neg_atTop hpow).comp hy).const_mul
      (exp (log (p 0) - UnivariateML.Beta.logBeta (p 1, p 2) + p 2 * p 0 * log (p 3)))
    rw [mul_zero] at hlim
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
      (Eventually.of_forall fun _ ↦ density_nonneg _ _ _ _ _ _)
    filter_upwards [eventually_lt_atBot x] with q hq
    simp only [Function.comp_apply, neg_add, ← neg_mul, ← sub_eq_add_neg]
    exact density_tail_bound hq hp.2.1 hp.2.2.1
  · apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop x] with q hq
    simp [D, density, not_lt.mpr hq]

theorem exists_rule {p : GB2.Parameter} (hp : p ∈ GB2.domain)
    (hc : Continuous (fun z : ℝ × ℝ ↦ D z.1 (z.2, p))) :
    ∀ n, ∃ a : (Fin n → ℝ) → ℝ, Measurable a ∧ ∀ data, a data ∈ univ ∧
      IsMaxOn (fun q ↦ ∑ i, LocalRootExtended.densityLog (D (data i) (q, p))) univ (a data) :=
  exists_density_rule_of_vanishing (g := fun z ↦ D z.1 (z.2, p))
    (fun _ _ ↦ density_nonneg _ _ _ _ _ _) hc (vanishing hp)

end ParetoThresholdGlobal
end Asymptotics

end
