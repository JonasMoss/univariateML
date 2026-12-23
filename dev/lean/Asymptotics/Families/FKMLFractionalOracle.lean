module

public import Asymptotics.Families.FKMLFractionalOptimal
public import Asymptotics.Families.FKMLFractionalRoot
public import Asymptotics.Families.FKMLFractionalLaw
public import Asymptotics.Families.FKMLFractionalPair
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The computed maximizer of the fractional power component

Take the unique zero of the centered finite inverse-distance score.
The zero and optimized log criterion converge jointly for either side.
With two fractional ends, the two zeros converge to independent roots.

## Deviations
The statistic is an oracle using true shape, distances and centering.
It is not the full FKML estimator. A separate argument must control
the other terms in the FKML objective at random optimizing shifts.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLFractional

attribute [local instance] poissonLaw_probability

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem poleFit_spec (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1) 1)
    (s : IIDSample P (gapLaw t r)) {n : ℕ} (hn : 0 < n) (w : Ω) :
    feasible (scale 1 (1 / t) n) n (fun i ↦ s.obs i w) (poleFit ht hr s n w) ∧
    score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n
      (fun i ↦ s.obs i w) (poleFit ht hr s n w) = 0 := by
  let R := Edge.scale 1 (1 / t) n
  let C := (n : ℝ) / R * (∫ x, x⁻¹ ∂gapLaw t r)
  have hR := Edge.scale_pos (gap_edge ht hr) hn
  have hC : 0 < C := mul_pos (div_pos (Nat.cast_pos.mpr hn) hR) (gap_mean_pos ht hr)
  have H := (finite_root hn (fun i ↦ R * s.obs i w) C hC).choose_spec
  simp only [poleFit, dite_eq_left hn]
  refine ⟨H.1, ?_⟩
  unfold score
  rw [H.2.1]
  unfold C R
  ring

theorem poleFit_gain (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1) 1)
    (s : IIDSample P (gapLaw t r)) (hm : ∀ i, Measurable (s.obs i)) :
    let ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
    let a := poleFit ht' hr s
    TendstoInDistribution (fun n w ↦ (a n w, Window.sampleLog 1 (1 / t) s (a n w) n w))
      atTop (fun w ↦ (poissonRoot (1 / t) w,
        poissonLogLimit (1 / t) w (poissonRoot (1 / t) w)))
      (fun _ ↦ P) (poissonLaw (1 / t)) := by
  intro ht' a
  apply power_maximum ht hr s a
  · intro n
    have ha : Measurable (a n) := measurable_poleFit ht' hr s hm n
    apply Measurable.aemeasurable
    unfold Window.sampleLog Window.logMark Window.sampleDistance
    fun_prop
  · filter_upwards [eventually_gt_atTop 0] with n hn
    have hobs : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := by
      apply ae_all_iff.mpr
      intro i
      exact ((s.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
        (gap_pos_ae ht'.1 hr)
    filter_upwards [hobs] with w hw
    have hs := poleFit_spec ht' hr s hn w
    exact ⟨hs.1, score_optimal (exponent ht).1 s hn (fun i _ ↦ hw i) hs.1 hs.2⟩

end Asymptotics.FKMLFractional
