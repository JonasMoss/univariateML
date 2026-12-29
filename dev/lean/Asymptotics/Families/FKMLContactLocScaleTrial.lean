module

public import Asymptotics.Families.FKMLContactLocScaleBracket
public import Asymptotics.Families.FKMLContactGapTrial
import Mathlib.Tactic

set_option linter.style.header false

/-! # Normalized trial scores for profiled FKML scale, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)
    {n : ℕ} (hn : 0 < n) {w : Ω} (hp : ∀ j < n, s.obs j w ∈ Ioo (0:ℝ) 1)
    {q : Chart} (hq : q ∈ holds r locScale) (hm : IsMaxOn (logTotal s r n w) (holds r locScale) q)
    {t R : ℝ} (hσ : 0 < 1+t/√(n:ℝ))

include hr hp in
private theorem trial_repr (hv : ∀ j < n, ∃ v ∈ Ico (0:ℝ) 1, gap 1 r v =
    max 0 ((gap 1 r (s.obs j w) - R/(n:ℝ))/(1+t/√(n:ℝ)))) :
    ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ico (0:ℝ) 1 ∧ gap 1 r (v j) =
      max 0 (((leftGaps s 1 r).obs j w - R/(n:ℝ))/(1+t/√(n:ℝ)))) ∧
      normalizedScore s (anchoredTrial r t R n) n w =
        (√(n:ℝ))⁻¹ * ∑ j ∈ Finset.range n, anchoredScore r (v j) := by
  choose! v h using hv
  refine ⟨v,fun j hj ↦ ⟨(h j hj).1,?_⟩,?_⟩
  · have he : (leftGaps s 1 r).obs j w = gap 1 r (s.obs j w) := by
      change gap 1 r (inside (s.obs j w)) = _
      rw [inside,ite_eq_left (hp j hj)]
    rw [he,(h j hj).2]
  rw [normalizedScore,smul_eq_mul]
  congr 1
  refine Finset.sum_congr rfl fun j hj ↦ ?_
  have hj' := h j (Finset.mem_range.mp hj)
  rw [anchoredTrial,← hj'.2,loc_scale_cdf hr hj'.1]

include hr hn hp hq hm hσ in
theorem loc_scale_trial_lower (hd : sampleMin (leftGaps s 1 r) n w ≤ R/(n:ℝ))
    (hv : ∀ j < n, ∃ v ∈ Ico (0:ℝ) 1, gap 1 r v =
      max 0 ((gap 1 r (s.obs j w) - R/(n:ℝ))/(1+t/√(n:ℝ))))
    (hsum : 0 < normalizedScore s (anchoredTrial r t R n) n w) : 1+t/√(n:ℝ) < q.1.2 := by
  obtain ⟨v,h,he⟩ := trial_repr s hr hp hv
  rw [he] at hsum
  exact loc_scale_lower s hr hn hq hm hσ hd h (pos_of_mul_pos_right hsum (by positivity))

include hr hn hp hq hm hσ in
theorem loc_scale_trial_upper (hd : R/(n:ℝ) ≤ sampleMin (leftGaps s 1 r) n w)
    (hv : ∀ j < n, ∃ v ∈ Ico (0:ℝ) 1, gap 1 r v =
      max 0 ((gap 1 r (s.obs j w) - R/(n:ℝ))/(1+t/√(n:ℝ))))
    (hsum : normalizedScore s (anchoredTrial r t R n) n w < 0) : q.1.2 < 1+t/√(n:ℝ) := by
  obtain ⟨v,h,he⟩ := trial_repr s hr hp hv
  rw [he] at hsum
  exact loc_scale_upper s hr hn hq hm hσ hd h (neg_of_mul_neg_right hsum (by positivity))

end Asymptotics.FKMLContact
