module

public import Asymptotics.Intrinsic.ScoreChart
import Mathlib.Analysis.Calculus.LocalExtr.Basic
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

/-! # Centering from maximal square-root affinity

## Deviations

Positive normalized densities on a common carrier near the truth.
Only the density-weighted squared score needs a common integrable bound.
No differentiation of the score, or complexity hypothesis, enters here.
-/
@[expose] public section
open MeasureTheory Real Set Filter Topology RealInnerProductSpace
namespace Asymptotics.Intrinsic
variable {d : ℕ} {X : Type*} [MeasurableSpace X] {μ ν : Measure X}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- The derivative of twice the affinity with the truth vanishes at its maximum. -/
theorem centered_of_affinity (f : X → V → ℝ) (s : X → V → V)
    {p : V} {K : Set V} (hk : K ∈ 𝓝 p)
    (hlaw : ν = μ.withDensity fun x ↦ ENNReal.ofReal (f x p))
    (hf : ∀ q ∈ K, Measurable (fun x ↦ f x q)) (hs : Measurable (fun x ↦ s x p))
    (hi : Integrable (fun x ↦ s x p) ν)
    (hn : ∀ q ∈ K, (∫ x, f x q ∂μ) = 1) (hp : ∀ x q, q ∈ K → 0 < f x q)
    (hd : ∀ x q, q ∈ K → HasFDerivAt (f x) (f x q • innerSL ℝ (s x q)) q)
    {W : X → ℝ} (hw : Integrable W μ)
    (hb : ∀ x q, q ∈ K → f x q * ‖s x q‖^2 ≤ W x) :
    (∫ x, s x p ∂ν) = 0 := by
  let F (q : V) (x : X) := √(f x p) * (2 * √(f x q))
  let D (q : V) (x : X) := √(f x p) • (√(f x q) • innerSL ℝ (s x q))
  have hpk := mem_of_mem_nhds hk
  have hfi (q) (hq : q ∈ K) := Integrable.of_integral_ne_zero ((hn q hq).trans_ne one_ne_zero)
  have hr (q) (hq : q ∈ K) := root_mem (hfi q hq) (fun x ↦ (hp x q hq).le)
  have hF (q) (hq : q ∈ K) : Integrable (F q) μ :=
    (hr p hpk).integrable_mul ((hr q hq).const_mul 2)
  have hm : IsLocalMax (fun q ↦ ∫ x, F q x ∂μ) p := by
    filter_upwards [hk] with q hq
    have ht (t) (ht : t ∈ K) : (∫ x, f x p + f x t ∂μ) = 2 := by
      rw [integral_add (hfi p hpk) (hfi t ht), hn p hpk, hn t ht]; norm_num
    calc
      _ ≤ ∫ x, f x p + f x q ∂μ := integral_mono (hF q hq) ((hfi p hpk).add (hfi q hq))
        fun x ↦ by
          unfold F
          nlinarith only [sq_sqrt (hp x p hpk).le, sq_sqrt (hp x q hq).le,
            sq_nonneg (√(f x p) - √(f x q))]
      _ = ∫ x, f x p + f x p ∂μ := (ht q hq).trans (ht p hpk).symm
      _ = _ := integral_congr_ae (ae_of_all _ fun x ↦ by
        unfold F; nlinarith only [sq_sqrt (hp x p hpk).le])
  have hw0 (x) : 0 ≤ W x := (mul_nonneg (hp x p hpk).le (sq_nonneg _)).trans (hb x p hpk)
  have hfp := hf p hpk
  have hz := hm.hasFDerivAt_eq_zero (hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := F) (F' := D) hk
    (eventually_of_mem hk fun q hq ↦ (hF q hq).aestronglyMeasurable) (hF p hpk)
    (hfp.sqrt.smul (hfp.sqrt.smul ((innerSL ℝ).continuous.measurable.comp hs))).aestronglyMeasurable
    (ae_of_all _ fun x q hq ↦ by
      unfold D
      rw [norm_smul, Real.norm_of_nonneg (sqrt_nonneg _)]
      apply mul_le_mul_of_nonneg_left _ (sqrt_nonneg _)
      apply Real.le_sqrt_of_sq_le
      rw [norm_smul, innerSL_apply_norm, mul_pow, Real.norm_eq_abs, sq_abs, sq_sqrt (hp x q hq).le]
      exact hb x q hq)
    ((hr p hpk).integrable_mul (root_mem hw hw0))
    (ae_of_all _ fun x q hq ↦ ((doubledRootScore (hp x q hq) (hd x q hq)).1.const_smul (√(f x p)))))
  rw [hlaw, integrable_withDensity_iff_integrable_smul' hfp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
  rw [hlaw, integral_withDensity_eq_integral_toReal_smul hfp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he := (innerSL ℝ).integral_comp_comm hi
  simp only [D, smul_smul, ← sq, sq_sqrt (hp _ p hpk).le] at hz
  simp only [map_smul, ENNReal.toReal_ofReal (hp _ p hpk).le] at he ⊢
  exact norm_eq_zero.mp (by rw [← innerSL_apply_norm (𝕜 := ℝ), ← he, hz, norm_zero])

end Asymptotics.Intrinsic
