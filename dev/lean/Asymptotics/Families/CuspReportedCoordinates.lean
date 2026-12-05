module

public import Asymptotics.Families.GedRegularLimit
public import Asymptotics.Families.SgedReportedChart

set_option linter.style.header false
public section
open Real MeasureTheory Set Filter Topology

namespace Asymptotics.GedRegular

/-- Fitting a free GED shape below one is incompatible with the actual
fitted domain, even if the width or the location is held. -/
theorem subunit_truth_not_mem {p : V} (hv : p 2 < 1) : p ∉ fullDomain := by
  intro hp
  exact (not_le.mpr hv) hp.2

end Asymptotics.GedRegular

namespace Asymptotics.SgedRegular

theorem subunit_truth_not_mem {p : V} (hv : p 2 < 1) : p ∉ fullDomain := by
  intro hp
  exact (not_le.mpr hv) hp.2.1

/-- Mean minus join per unit of reported standard deviation. It depends
on both shape and skew, and vanishes at symmetry. -/
noncomputable def joinOffset (v ξ : ℝ) : ℝ :=
  halfMoment v * (1-2*fraction ξ) / sdFactor v (fraction ξ)

theorem chart_join_eq (p : V) :
    (chart p).2.1 = p 0 - joinOffset (p 2) (p 3) * p 1 := by
  unfold chart joinOffset
  dsimp
  ring

/-- Even with both shapes held, the super-root-n coordinate is the
join, not the reported mean if scale is free. This is an exact identity,
without any regularity or probability hypotheses. -/
theorem reported_mean_error_eq {p q : V} (hv : q 2 = p 2) (hξ : q 3 = p 3) :
    q 0-p 0 = (chart q).2.1-(chart p).2.1 + joinOffset (p 2) (p 3)*(q 1-p 1) := by
  rw [chart_join_eq, chart_join_eq,hv,hξ]
  ring

theorem joinOffset_symmetry (v : ℝ) : joinOffset v 1 = 0 := by
  unfold joinOffset fraction
  norm_num

theorem joinOffset_ne_zero {v ξ : ℝ} (hv : 0 < v) (hξ : 0 < ξ) (hn : ξ ≠ 1) :
    joinOffset v ξ ≠ 0 := by
  unfold joinOffset
  have hF := sdFactor_pos hv (fraction_mem hξ)
  have hM := (moment_pos hv).1
  apply div_ne_zero (mul_ne_zero hM.ne' _) hF.ne'
  intro he
  unfold fraction at he
  have hden : 1+ξ^2 ≠ 0 := by positivity
  field_simp at he
  apply hn
  nlinarith [sq_nonneg (ξ-1)]

end Asymptotics.SgedRegular
end
