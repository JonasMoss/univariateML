module

public import Asymptotics.Families.LeftEMGEdgeFullFit
public import Asymptotics.Families.LeftEMGEdgeLaw

set_option linter.style.header false

/-!
# Physical reports for the global EMG argmax set

The gain is computed against the sharp maximum and the likelihood ratio
against the fully specified truth. Location, width and rate are read
directly from the fitted physical model. The indicator records membership
of the sharp branch, including any exact ties.

## Deviations

The rate coordinate has no finite value on the Gaussian face. It is
assigned zero there to totalize the statistic. Under the hypotheses of
the all-winners theorem a Gaussian cannot maximize.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.LeftEMGEdgeFull
open EMGRegular LeftEMGEdge LeftEMGEdgeSample Twopiece4GedProfilePath
open LeftEMGEdgeWindow LeftEMGEdgeRecovery LeftEMGEdgeLaw

variable {n : ℕ} {e c : ℝ} {y : Fin n → ℝ}

/-- Location, scale, exponential rate and exact sharp-branch indicator. -/
noncomputable def parameters : Model → ℝ × ℝ × ℝ × ℝ
  | .smooth p => (p 0, p 1, p 2, 0)
  | .hard L a => (L, 0, a, 1)
  | .gaussian m s => (m, s, 0, 0)

/-- The estimate and the two likelihood contrasts in the physical model. -/
noncomputable def physicalReport (e c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) (z : Model) : Report :=
  let (μ, σ, a, b) := parameters z
  let v := likelihood y z
  ((n * c * (μ - e), n * c * σ, sqrt n * (a / c - 1), n * c * (first hn y - e)),
   v - hardValue c hn y, b, 2 * (v - likelihood y (.hard e c)),
   n * (a / c - (mean c hn y)⁻¹))

theorem physical_parameters (c : ℝ) (hn : 0 < n) (hm : 0 < mean c hn y)
    {p : Point} (hp : p ∈ insert 0 (chart n)) :
    parameters (physical c hn y p) =
      (first hn y + offset n (mean c hn y) p.1 p.2 / (n * c), p.2 / (n * c),
        c * rate (mean c hn y - p.1 / n) (p.2 / n), if p = 0 then 1 else 0) := by
  rcases hp with rfl | hp
  · rw [physical_zero c hn hm]
    simp [parameters, offset, rate_zero hm]
  · have hp0 : p ≠ 0 := by
      intro he
      have ht := hp.1
      rw [he] at ht
      exact lt_irrefl 0 ht
    unfold physical liftPoint
    simp only [decode, ite_eq_left hp.1, parameters, ite_eq_right hp0]
    rfl

theorem physical_report (e : ℝ) (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y)
    {p : Point} (hp : p ∈ insert 0 (chart n)) :
    physicalReport e c hn y (physical c hn y p) =
      report n (n * c * (first hn y - e)) (mean c hn y) p (objective c hn y p) := by
  have hN := mul_pos (Nat.cast_pos.mpr hn : (0 : ℝ) < n) hc
  have hg : likelihood y (physical c hn y p) - hardValue c hn y = objective c hn y p := by
    rw [physical_value hc hn hm hp, add_sub_cancel_left]
  have hl : likelihood y (physical c hn y p) - likelihood y (.hard e c) =
      objective c hn y p + n * c * (first hn y - e) +
        n * (bulk (mean c hn y) 0 (mean c hn y)⁻¹ - bulk (mean c hn y) 0 1) := by
    rw [likelihood.eq_2, truth_gain y e _ hc (mean_identity c hn y)]
    unfold hardValue at hg
    rw [hg]
  unfold physicalReport
  rw [physical_parameters c hn (by linarith) hp]
  simp only [report, hg, hl, mul_div_cancel₀ _ hN.ne', mul_div_cancel_left₀ _ hc.ne']
  have he (a : ℝ) : (n : ℝ) * c * (first hn y + a / (n * c) - e) =
      (n : ℝ) * c * (first hn y - e) + a := by
    rw [show first hn y + a / (n * c) - e = first hn y - e + a / (n * c) by ring,
      mul_add, mul_div_cancel₀ _ hN.ne']
  rw [he]

theorem estimate_report (e : ℝ) (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y) :
    physicalReport e c hn y (estimate c hn y) = statistic e c n y := by
  rw [statistic, dite_eq_left hn]
  exact physical_report e hc hn hm (fit_spec c hn y).1

/-- Every global maximizer gives precisely the chart report for some
maximizing displacement and width, with no prescribed tie-breaking. -/
theorem global_report (hc : 0 < c) (hn : 0 < n) (he : e < first hn y)
    (hm : 19 / 20 ≤ mean c hn y) (hfar : FarLoss e c y)
    {z : Model} (hz : z ∈ feasible hn y) (hmax : IsMaxOn (likelihood y) (feasible hn y) z) :
    ∃ p ∈ insert 0 (chart n), IsMaxOn (objective c hn y) (insert 0 (chart n)) p ∧
      physicalReport e c hn y z =
        report n (n * c * (first hn y - e)) (mean c hn y) p (objective c hn y p) := by
  obtain ⟨p,hp,h,rfl⟩ := (global_iff hc hn he hm hfar z).mp ⟨hz,hmax⟩
  exact ⟨p,hp,h,physical_report e hc hn hm hp⟩

#print axioms estimate_report
#print axioms global_report
end Asymptotics.LeftEMGEdgeFull
