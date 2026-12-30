module

public import UnivariateML.Family.SichelRecovery
import UnivariateML.Generic.MixedPoissonEntropy
public import Asymptotics.Families.DiscreteCommon
public import Asymptotics.Confine.MeanGapSlack

set_option linter.style.header false

/-! # Global consistency of Sichel likelihood maximizers

The five-cell separation bound is uniform over all positive χ and ψ,
and all real indices. It applies to each restricted domain containing
the true parameter.

## Deviations

Maximization is required with probability tending to one. No assertion
about the output of a local numerical solver follows without that premise.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Sichel
open scoped ENNReal
namespace Asymptotics.Sichel

noncomputable def logDensity (k : ℕ) (p : Coeff) := Real.log (mass (param p) k)

theorem exp_logDensity {p : Coeff} (hp : param p ∈ domain) (k : ℕ) :
    DiscreteCommon.mass logDensity p k = mass (param p) k :=
  Real.exp_log (mass_pos hp k)

private theorem first_moment {p : Parameter} (hp : p ∈ domain) :
    Summable (fun k : ℕ ↦ (k:ℝ) * mass p k) := by
  let q : Parameter := { p with index := p.index + 1 }
  have hq : q ∈ domain := hp
  have he (k : ℕ) :
      ((k + 1 : ℕ) : ℝ) * mass p (k + 1) = (Z q / Z p) * mass q k := by
    rw [mass_eq hp, mass_eq hq]
    have hh : ∫ w, weight q w * UnivariateML.MixedPoisson.pmf w k ∂base =
        ((k + 1 : ℕ) : ℝ) *
        ∫ w, weight p w * UnivariateML.MixedPoisson.pmf w (k+1) ∂base := by
      rw [← integral_const_mul]
      apply integral_congr_ae
      filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
      have hwt : weight q w = weight p w * w := by
        rw [weight,weight]
        conv_rhs => rhs; rw [← Real.exp_log (show 0 < w from hw)]
        rw [← Real.exp_add]
        dsimp [q]
        congr 1
        ring
      rw [hwt]
      unfold UnivariateML.MixedPoisson.pmf
      rw [pow_succ, Nat.factorial_succ, Nat.cast_mul]
      field_simp
    rw [hh]
    field_simp [(Z_pos hq).ne']
  rw [← summable_nat_add_iff 1]
  simp_rw [he]
  let _ := mix_probability hq
  exact (UnivariateML.MixedPoisson.normalized measurable_id (mix_ae_pos q)).summable.mul_left _

private theorem log_integrable {p : Coeff} (hp : param p ∈ domain) :
    Integrable (fun k ↦ logDensity k p) (law (param p)) := by
  let _ := mix_probability hp
  exact UnivariateML.MixedPoisson.integrable_log_of_summable
    measurable_id (mix_ae_pos (param p)) (first_moment hp)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Coeff}

theorem excludes_away {D : Set Coeff} (hD : D ⊆ param ⁻¹' domain) (hp : p ∈ D)
    (sample : IIDSample P (law (param p))) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (D ∩ {q | ε ≤ dist q p}) δ := by
  have hp' : param p ∈ domain := hD hp
  let _ := isProbability hp'
  obtain ⟨d,hd,h⟩ := finite_separation hp' hε
  apply DiscreteCommon.excludes_of_count_law sample
    (fun q hq ↦ by
      have hq' : param q ∈ domain := hD hq
      rw [funext (exp_logDensity hq')]
      let _ := mix_probability hq'
      exact UnivariateML.MixedPoisson.normalized measurable_id (mix_ae_pos (param q)))
    hp (log_integrable hp') (fun k ↦ by rw [exp_logDensity hp', singleton hp'])
    (Finset.range 5) hd
  intro q hq
  have hq' : param q ∈ domain := hD hq.1
  obtain ⟨j,hj,hj'⟩ := h q hq' hq.2
  exact ⟨hq.1,j,hj,by rw [exp_logDensity hp',exp_logDensity hq']; exact hj'⟩

theorem consistent {D : Set Coeff} (hD : D ⊆ param ⁻¹' domain) (hp : p ∈ D)
    (sample : IIDSample P (law (param p)))
    (m : EstimatorSequence Ω Coeff)
    (hm : MaximizesInProbability sample logDensity D m) :
    Consistent P m.estimate p := by
  have he := fun ε hε ↦ excludes_away hD hp sample (ε := ε) hε
  obtain ⟨d,hd,h⟩ := he 1 one_pos
  apply consistent_of_positive_excludes m (K := D) (domain := D) (slack := fun _ _ ↦ 0)
    ⟨d,hd,h.mono (by simp) le_rfl⟩ he
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
  exact hm.meanGap_le_slack hp fun _ _ ↦ le_rfl

end Asymptotics.Sichel
end
