module

public import Asymptotics.Families.GedUnitReportedLimit

set_option linter.style.header false

/-! # Independent derivation of the smooth GED endpoint

## Deviations

The truth has shape above two. The original full fit domain includes shape one.
This check uses the SGED theorem and the symmetry identities, so the GED library
module can stay upstream of the SGED chart.
-/

public section

open MeasureTheory ProbabilityTheory

namespace Asymptotics.GedRegular

open Asymptotics.Held

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem smooth_via_sged {p : V} (hp : p ∈ domain) (hv : 2 < p 2)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (chart (includeCoordinates e) p (freeTruth e p) t))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  have hq : symmetricPoint p ∈ SgedRegular.smoothDomain := ⟨hp.1,hv,by change (0:ℝ)<1; norm_num⟩
  revert hfit sample
  rw [← symmetricLaw (toFull hp)]
  intro sample hfit
  have h := SgedRegular.held_mle_limit_smooth hq sample (symmetricEmbedding e) m
    (symmetricMaximizes e sample m hfit)
  rwa [symmetricFreeTruth, symmetricInformation hp hv] at h

#print axioms smooth_via_sged

end Asymptotics.GedRegular
end
