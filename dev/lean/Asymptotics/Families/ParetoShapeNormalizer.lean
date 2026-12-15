module

public import UnivariateML.Family.GBHeldScaleShape1
import all UnivariateML.Family.GBHeldScaleShape1

set_option linter.style.header false

/-!
# Confinement of the upper beta shape under a linear penalty

The reciprocal beta normalizer vanishes at zero. At infinity its log
grows at most logarithmically, so a positive linear penalty excludes
the other end as well. The compact interval can contain any prescribed
positive reference shape.

## Deviations

The first beta shape stays fixed. A separate sample comparison must
supply a strictly positive penalty coefficient.
-/

public section

open Set Filter Real
namespace Asymptotics.ParetoShapeGlobal
open UnivariateML.GBHeldScaleShape1

/-- Outside a positive compact interval the penalized log normalizer
falls below any fixed benchmark. Inside it the unpenalized term is bounded. -/
theorem normalizer_bounds {p q₀ ε : ℝ} (hp : 0 < p) (hq₀ : 0 < q₀) (hε : 0 < ε) (B : ℝ) :
    ∃ l u C : ℝ, 0 < l ∧ q₀ ∈ Icc l u ∧
      (∀ q ∈ Icc l u, -UnivariateML.Beta.logBeta (p, q) ≤ C) ∧
      ∀ q : ℝ, 0 < q → q ∉ Icc l u → -UnivariateML.Beta.logBeta (p, q) - ε * q ≤ B := by
  obtain ⟨C, hsmall, hlarge⟩ := logBeta_bounds hp
  obtain ⟨Q, hQ⟩ := eventually_atTop.mp
    ((log_minus_linear (div_pos hε hp) 0).eventually_lt_atBot ((B - C) / p))
  let l := min q₀ (min 1 (exp (B - C)))
  let u := max q₀ (max 1 Q)
  have hl : 0 < l := lt_min hq₀ (lt_min one_pos (exp_pos _))
  have hu : 1 ≤ u := (le_max_left _ _).trans (le_max_right _ _)
  refine ⟨l, u, p * log u + C, hl, ⟨min_le_left _ _, le_max_left _ _⟩, ?_, ?_⟩
  · intro q hq
    have hpos := hl.trans_le hq.1
    rcases le_total q 1 with h | h
    · exact (hsmall q ⟨hpos, h⟩).trans (add_le_add_left
        ((log_nonpos hpos.le h).trans (mul_nonneg hp.le (log_nonneg hu))) C)
    · exact (hlarge q h).trans (add_le_add_left
        (mul_le_mul_of_nonneg_left (log_le_log hpos hq.2) hp.le) C)
  intro q hq hout
  by_cases h : l ≤ q
  · have hqu : u < q := lt_of_not_ge fun h' ↦ hout ⟨h, h'⟩
    have hqQ : Q ≤ q := (le_max_right _ _).trans ((le_max_right _ _).trans hqu.le)
    have hlin := (lt_div_iff₀ hp).mp (hQ q hqQ)
    rw [add_zero, sub_mul, mul_right_comm (ε / p), div_mul_cancel₀ _ hp.ne'] at hlin
    linarith only [hlin, hlarge q (hu.trans hqu.le)]
  · have hlow := (lt_of_not_ge h).trans_le (min_le_right _ _)
    have hq1 := (lt_min_iff.mp hlow).1
    have hlog := (log_lt_iff_lt_exp hq).mpr (lt_min_iff.mp hlow).2
    linarith only [hlog, hsmall q ⟨hq, hq1.le⟩, mul_pos hε hq]

end Asymptotics.ParetoShapeGlobal
end
