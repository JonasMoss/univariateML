module

public import Asymptotics.Families.FKMLContactTripleInfo
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint limit of contact spacing and the two regular scores, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ}

omit [IsProbabilityMeasure P] in
theorem normalized_pairScore (t : ℝ) (n : ℕ) (w : Ω) :
    normalizedScore s (pairScore t) n w =
      !₂[normalizedScore s (anchoredScore t) n w, normalizedScore s (rightScore 1 t) n w] := by
  ext i
  fin_cases i <;> simp [normalizedScore, pairScore]

theorem pair_limit (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,normalizedScore s (pairScore t) n w))
      atTop id (fun _ ↦ P) (contactLaw.prod (multivariateGaussian 0 (info t))) :=
  gap_score s ⟨ht.1, by linarith [ht.2]⟩ (pair_measurable t) (pair_memLp ht) ((moments ht).clt s)

end Asymptotics.FKMLContact.Triple
