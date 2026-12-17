module

public import Asymptotics.Families.NIGSideFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Changing the gap while respecting a held tilt

## Deviations

The auxiliary tilt in the side likelihood may lie outside the
fitting subspace. The equality is exact for every sample.
-/

@[expose] public section
open Set Real MeasureTheory
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGSide

noncomputable def shift (v : V) (t : ℝ) := v + t • EuclideanSpace.single 0 (1:ℝ)

theorem shift_mem {v : V} (hv : v ∈ domain) {t : ℝ} (ht : 0 ≤ t) :
    shift v t ∈ domain := by
  simpa [domain,shift] using And.intro (add_pos_of_pos_of_nonneg hv.1 ht) hv.2

theorem contrast_one (x : ℝ) {v : V} (hv : v ∈ domain) {t : ℝ} (ht : 0 ≤ t) :
    NIGDistinctEscape.nigLog x (point v t) = logDensity x (shift v t) +
      v 1 * sqrt (t*(2*v 0+t)) - t*(x-v 2) := by
  have h := NIGBoundaryProfiles.skew_log_ratio (y:=x-v 2) (a:=v 0+t)
    (add_pos_of_pos_of_nonneg hv.1 ht) hv.2 ht (by linarith [hv.1])
  rw [add_sub_cancel_right,show 2*(v 0+t)-t=2*v 0+t by ring] at h
  rw [logDensity,ite_eq_left (shift_mem hv ht)]
  simp only [NIGDistinctEscape.nigLog,NIGDistinctEscape.observationDensity,point,shift,
    PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
  norm_num
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}

theorem contrast (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) {v : V} (hv : v ∈ domain)
    {t : ℝ} (ht : 0 ≤ t) :
    sampleLogLikelihood s NIGDistinctEscape.nigLog n ω (point v t) =
      sampleLogLikelihood s logDensity n ω (shift v t) + n*v 1*sqrt (t*(2*v 0+t)) -
        t*((∑ i ∈ Finset.range n, s.obs i ω) - n*v 2) := by
  simp only [sampleLogLikelihood, contrast_one _ hv ht, Finset.sum_sub_distrib,
    Finset.sum_add_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul,
    ← Finset.mul_sum]
  ring

end Asymptotics.NIGSide
