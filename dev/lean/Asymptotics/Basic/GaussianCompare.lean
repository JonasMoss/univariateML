module

public import Asymptotics.Basic.IIDCompare
public import Asymptotics.Basic.NormalizedGaussian
import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

/-! # Signed orthant comparison for centered Gaussian laws

At a fixed grid size, both laws are unchanged by normalized iid summation.
Taking the number of copies to infinity in the replacement bound removes
the third moment term. The remaining error depends on covariance mismatch
and the chosen threshold shift.

## Deviations

The finite vectors are centered. No lower bound on variances or
invertibility of either covariance matrix is needed.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace

theorem gaussian_comparison :
    ∃ D > (0 : ℝ), ∀ {J : Type*} [Fintype J] {μ ν : Measure (J → ℝ)}
      [IsGaussian μ] [IsGaussian ν] {δ : ℝ},
      (∀ j, (∫ x, x j ∂μ) = 0) → (∀ j, (∫ x, x j ∂ν) = 0) →
      (∀ j k, |(∫ x, x j * x k ∂μ) - ∫ x, x j * x k ∂ν| ≤ δ) →
      ∀ σ : J → ℝ, (∀ j, |σ j| = 1) → ∀ (b : J → ℝ) (r : ℝ), 0 < r →
      let ε := (D / r) ^ 2 * (Fintype.card J : ℝ) ^ 2 * δ
      let p := μ.real {x | ∀ j, σ j * x j ≤ b j}
      ν.real {x | ∀ j, σ j * x j ≤ b j - r} - ε ≤ p ∧
        p ≤ ν.real {x | ∀ j, σ j * x j ≤ b j + r} + ε := by
  obtain ⟨D, hD, ho⟩ := orthant_sandwich
  refine ⟨D, hD, ?_⟩
  intro J _ μ ν _ _ δ hx hy hc σ hσ b r hr ε p
  let m (j : J) := (∫ x, |x j| ^ 3 ∂μ) + ∫ x, |x j| ^ 3 ∂ν
  obtain ⟨ρ, hρ⟩ := (Set.finite_range m).bddAbove
  have hm : MomentMatch μ ν id δ ρ :=
    ⟨measurable_id, fun j ↦ IsGaussian.memLp_dual μ (.proj j) 3 (by norm_num),
      fun j ↦ IsGaussian.memLp_dual ν (.proj j) 3 (by norm_num),
      fun j ↦ (hx j).trans (hy j).symm, hc, fun j ↦ hρ (Set.mem_range_self j)⟩
  let e (n : ℕ) := budget D r δ ρ (Fintype.card J) n
  have he : Tendsto e atTop (𝓝 ε) := by
    have ht := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
    simpa only [e, budget, ε, Function.comp_def, mul_zero, add_zero] using
      (((tendsto_const_nhds (x := ρ)).div_atTop ht).const_mul
        ((D / r) ^ 3 * (Fintype.card J : ℝ) ^ 3)).const_add ε
  have hb : ∀ᶠ n in atTop, ν.real {x | ∀ j, σ j * x j ≤ b j - r} - e n ≤ p ∧
      p ≤ ν.real {x | ∀ j, σ j * x j ≤ b j + r} + e n := by
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    let U := fun w : ℕ → (J → ℝ) × (J → ℝ) ↦ signedSum n σ id (fun i ↦ (w i).1)
    let V := fun w : ℕ → (J → ℝ) × (J → ℝ) ↦ signedSum n σ id (fun i ↦ (w i).2)
    have hu : Measurable U := (signedSum_measurable n σ measurable_id).comp (by fun_prop)
    have hv : Measurable V := (signedSum_measurable n σ measurable_id).comp (by fun_prop)
    have hh := ho (P := pairs μ ν) hu hv b r hr (e n) (fun _ ht ↦ hm.paired hn σ hσ ht)
    have ha := normalized_gaussian_pi hx hn
      ((leftSample μ ν).independent.precomp Fin.val_injective)
      (fun i : Fin n ↦ (leftSample μ ν).law i)
    have hb := normalized_gaussian_pi hy hn
      ((rightSample μ ν).independent.precomp Fin.val_injective)
      (fun i : Fin n ↦ (rightSample μ ν).law i)
    have hmeas (c : J → ℝ) : MeasurableSet {x : J → ℝ | ∀ j, σ j * x j ≤ c j} := by
      rw [ofPred_forall]
      exact MeasurableSet.iInter (fun j ↦ measurableSet_le (by fun_prop) measurable_const)
    have hU : (pairs μ ν).real {w | ∀ j, U w j ≤ b j} = p :=
      ha.measureReal_eq (p := fun x ↦ ∀ j, σ j * x j ≤ b j) (hmeas b)
    have hV (c : J → ℝ) : (pairs μ ν).real {w | ∀ j, V w j ≤ c j} =
        ν.real {x | ∀ j, σ j * x j ≤ c j} :=
      hb.measureReal_eq (p := fun x ↦ ∀ j, σ j * x j ≤ c j) (hmeas c)
    rw [hU, hV (fun j ↦ b j - r), hV (fun j ↦ b j + r)] at hh
    exact hh
  exact ⟨le_of_tendsto (tendsto_const_nhds.sub he) (hb.mono fun _ h ↦ h.1),
    ge_of_tendsto (tendsto_const_nhds.add he) (hb.mono fun _ h ↦ h.2)⟩

end Asymptotics.LindebergReplace
end
