module

public import Mathlib.Probability.Distributions.Gaussian.Basic
public import Asymptotics.Basic.Model
import Mathlib.Probability.Distributions.Gaussian.Fernique
import Mathlib.Probability.Independence.CharacteristicFunction

set_option linter.style.header false

/-! # Exact stability of normalized independent Gaussian sums

Row replacement uses independent copies of a centered Gaussian law.
Their normalized sum has the same joint law, even for degenerate laws.

## Deviations

The rows must be independent, centered and identically distributed.
The sample size is positive.
-/

public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E]
  [BorelSpace E] [SecondCountableTopology E] [CompleteSpace E]

theorem normalized_gaussian_sum {μ : Measure E} [IsGaussian μ] (hm : (∫ x, x ∂μ) = 0)
    {n : ℕ} (hn : 0 < n) {X : Fin n → Ω → E}
    (hi : iIndepFun X P) (hl : ∀ i, HasLaw (X i) μ P) :
    HasLaw (fun ω ↦ (sqrt n)⁻¹ • ∑ i, X i ω) μ P := by
  let F := (sqrt n)⁻¹ • ContinuousLinearMap.id ℝ E
  have hs : AEMeasurable (fun ω ↦ ∑ i, X i ω) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ (hl i).aemeasurable
  refine ⟨F.measurable.comp_aemeasurable hs, ?_⟩
  change P.map (F ∘ (fun ω ↦ ∑ i, X i ω)) = μ
  rw [← AEMeasurable.map_map_of_aemeasurable F.measurable.aemeasurable hs]
  apply Measure.ext_of_charFunDual
  funext L
  have hF : L.comp F = (sqrt n)⁻¹ • L := by ext; simp [F]
  rw [charFunDual_map, hF, hi.charFunDual_map_fun_sum_eq_prod
    (fun i ↦ (hl i).aemeasurable)]
  simp_rw [fun i ↦ (hl i).map_eq]
  rw [Finset.prod_const, Finset.card_univ, Fintype.card_fin, Pi.pow_apply,
    IsGaussian.charFunDual_eq, IsGaussian.charFunDual_eq,
    integral_complex_ofReal, integral_complex_ofReal,
    ContinuousLinearMap.integral_comp_id_comm IsGaussian.integrable_id,
    ContinuousLinearMap.integral_comp_id_comm IsGaussian.integrable_id, hm, map_zero, map_zero,
    ← Complex.exp_nat_mul]
  have he : Var[(sqrt n)⁻¹ • L; μ] = (n : ℝ)⁻¹ * Var[L; μ] := by
    change Var[fun x ↦ (sqrt n)⁻¹ * L x; μ] = _
    rw [variance_const_mul, inv_pow, sq_sqrt (by positivity)]
  rw [he]
  push_cast
  congr 1
  have hn' : (n : ℂ) ≠ 0 := by exact_mod_cast hn.ne'
  field_simp
  ring

theorem normalized_gaussian_pi {J : Type*} [Finite J] {μ : Measure (J → ℝ)}
    [IsGaussian μ] (hm : ∀ j, (∫ x, x j ∂μ) = 0) {n : ℕ} (hn : 0 < n)
    {X : Fin n → Ω → J → ℝ} (hi : iIndepFun X P) (hl : ∀ i, HasLaw (X i) μ P) :
    HasLaw (fun ω j ↦ (∑ i, X i ω j) / sqrt n) μ P := by
  let := Fintype.ofFinite J
  have hm' : (∫ x, x ∂μ) = 0 := by
    ext j
    let f : StrongDual ℝ (J → ℝ) := .proj j
    change f (∫ x, x ∂μ) = 0
    rw [← f.integral_comp_id_comm IsGaussian.integrable_id]
    exact hm j
  convert normalized_gaussian_sum hm' hn hi hl using 1
  ext ω j
  simp [Finset.sum_apply, div_eq_inv_mul]

end Asymptotics
end
