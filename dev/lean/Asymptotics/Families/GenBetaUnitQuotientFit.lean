module

public import Asymptotics.Families.BetaUnitRoot
public import Asymptotics.Families.GenBetaUnitShapeLimit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GenBetaUnitQuotientFit

open GenBetaUnitConditional Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- At unit upper shape the deleted experiment estimates only the product of
power and lower shape. The endpoint statistic is in the original scale
coordinate (not log-distance). -/
theorem corrected_fit {p : GenBetaPowerLocal.V}
    (hp : p ∈ GenBetaPowerLocal.positiveDomain) (hu : p 2 = 1)
    {b : ℝ} (hb : 0 < b) (s : IIDSample P (GenBetaMoving.physicalLaw 0 p)) :
    let t := unitSample hp hu b s
    let r := p 0 * p 1
    let := isProbabilityMeasure_expMeasure (div_pos (mul_pos hp.1 hp.2.1) hb)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) * (b - (powerFit t n w).1), sqrt (n : ℝ) * (conditionalRate t n w - r)))
      atTop id (fun _ ↦ P) ((expMeasure (r/b)).prod (gaussianReal 0 (r^2).toNNReal)) ∧
    (∀ n ≥ 2, ∀ᵐ w ∂P, ∃ j : Fin n, t.obs j w = sampleMax t n w ∧
      (∀ i : Fin n, i ≠ j → t.obs i w < sampleMax t n w) ∧
      conditionalRate t n w ∈ Ioi 0 ∧
      IsMaxOn (fun z : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
        (log z - z * log (sampleMax t n w / t.obs i w))) (Ioi 0) (conditionalRate t n w)) ∧
    (∀ a > 0, a ≠ p 0 →
       ∃ q ∈ GenBetaPowerLocal.positiveDomain, q ≠ p ∧ q 2 = 1 ∧
        GenBetaMoving.physicalLaw 0 q = GenBetaMoving.physicalLaw 0 p) := by
  dsimp only
  refine ⟨conditional_limit hb (mul_pos hp.1 hp.2.1) _, ?_, ?_⟩
  · intro n hn
    exact conditional_fit_ae hb (mul_pos hp.1 hp.2.1) _ hn
  · intro a ha hne
    exact BetaUnitRoot.genBeta_unit_alias hp hu ha hne

/-- On the corrected unit stratum a held partner converts the quotient
back to an identified coefficient, with its correctly transformed variance.
This is not the fit with upper shape allowed to depart from one. -/
theorem held_partner_fit {p : GenBetaPowerLocal.V}
    (hp : p ∈ GenBetaPowerLocal.positiveDomain) (hu : p 2 = 1)
    {b c : ℝ} (hb : 0 < b) (hc : 0 < c)
    (s : IIDSample P (GenBetaMoving.physicalLaw 0 p)) :
    let t := unitSample hp hu b s
    let r := p 0 * p 1
    let := isProbabilityMeasure_expMeasure (div_pos (mul_pos hp.1 hp.2.1) hb)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) * (b - (powerFit t n w).1),
        sqrt (n : ℝ) * (conditionalRate t n w/c - r/c)))
      atTop id (fun _ ↦ P)
      ((expMeasure (r/b)).prod (gaussianReal 0 ((r/c)^2).toNNReal)) :=
  conditional_held_limit hb (mul_pos hp.1 hp.2.1) hc _

end Asymptotics.GenBetaUnitQuotientFit
