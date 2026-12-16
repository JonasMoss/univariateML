module

public import Asymptotics.Families.TukeyNearComparison
public import Asymptotics.Families.TukeyExactLimit

set_option linter.style.header false

/-! # Estimator laws for near maximizers of the Tukey likelihood

The total log likelihood slack may be signed and must tend to zero in
probability. Comparing to a measurable exact fit transfers the Gaussian
or projected Gaussian estimator limit to each near fit.

## Deviations

The projected limit gives no assertion about the frequency of exact
contact for near maximizers.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

variable (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (hl : p 2 < 1 / 2)
  (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
  (slack : ℕ → Ω → ℝ) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
  (hm : Frechet.ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z))
    (slice e p ⁻¹' trialDomain e) m slack)

include hp hl hs hm

theorem interior_near_limit (hint : 0 ∈ range e → 2 ∈ range e → -1 < p 2) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
    Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨⟨a, ha⟩, hcons⟩ := slice_global e hp (by linarith) s
  have h := (interior_exact_limit e hp hl s a ha hint).2.1
  have hdiff := slice_near_comparison e hp hl s m a slack hs hm ha
  refine ⟨hcons m slack hs hm, h.1, limit_of_sub_tendstoInMeasure h.2 ?_ hdiff⟩
  exact fun n ↦ (((m.measurable_estimate n).sub_const (Held.freeTruth e p)).const_smul
    (Real.sqrt (n : ℝ))).aemeasurable

theorem boundary_near_limit (hmu : 0 ∈ range e) (hb : p 2 = -1) (j : Fin k) (hj : e j = 2) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
    TendstoInDistribution (rootNError m.estimate (Held.freeTruth e p)) atTop
      (boundStep (p := p) e j) (fun _ ↦ P)
      (multivariateGaussian 0 ((information p).submatrix e e)⁻¹) := by
  obtain ⟨⟨a, ha⟩, hcons⟩ := slice_global e hp (by linarith) s
  have h := (boundary_exact_limit e hp hl s a ha hmu hb j hj).1.2.1
  have hdiff := slice_near_comparison e hp hl s m a slack hs hm ha
  refine ⟨hcons m slack hs hm, limit_of_sub_tendstoInMeasure h ?_ hdiff⟩
  exact fun n ↦ (((m.measurable_estimate n).sub_const (Held.freeTruth e p)).const_smul
    (Real.sqrt (n : ℝ))).aemeasurable

end Asymptotics.TukeyLambdaRegular.Seam
