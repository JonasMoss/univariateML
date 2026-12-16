module

public import Asymptotics.Families.EdgeContactField
public import Asymptotics.Families.EdgeHardPath

set_option linter.style.header false

/-! # A compact trial set with a separate hard branch

Positive widths use a compact index T, while hard trials vary only the
regular coordinate on a unit interval. The best feasible hard join at
each such scale is read from the sample. The random output retains this
join beside the continuous likelihood path, for reporting maximizers.

## Deviations

All joins are capped at cR. The positive-width component is compact
and bounded away from zero. The parametrizations can have aliases.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

local notation "U" => unitInterval
local notation "E" => EuclideanSpace ℝ (Fin 1)

structure Trials (T : Type*) [MetricSpace T] (c : ℝ) where
  R : ℝ
  pos : 0 < R
  D : C(T, ℝ)
  A : C(T, ℝ)
  η : C(T, E)
  κ : C(U, E)
  widths : ∀ t, 0 < A t
  cap : ∀ t, D t ≤ c * R

variable {T : Type*} [MetricSpace T] [CompactSpace T]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ}

namespace Trials

variable (q : Trials T c) (h : Family L c v)

noncomputable def mark :=
  crossingMark c h.joint q.D.continuous q.A.continuous continuous_const q.widths
    (fun _ ↦ h.shape)

omit [CompactSpace T] in
theorem mark_cont : Continuous (q.mark h) :=
  crossingMark_cont c h.joint q.D.continuous q.A.continuous continuous_const q.widths
    (fun _ ↦ h.shape)

omit [CompactSpace T] in
theorem mark_zero : ∀ x, q.R < x → q.mark h x = 0 :=
  fun _ hx ↦ crossingMark_zero h.joint q.D.continuous q.A.continuous continuous_const
    q.widths (fun _ ↦ h.shape) h.peak h.zero q.cap hx

noncomputable def law (I : ℝ) :=
  (compound c q.R (augment c q.R (q.mark h))).prod (multivariateGaussian 0 (scalarInfo I))

instance law_probability (I : ℝ) : IsProbabilityMeasure (q.law h I) := by
  let _ := compound_probability (c := c) q.pos
    (augment_cont c q.R (q.mark_cont h)).measurable
  unfold law
  infer_instance

noncomputable def limit (I : ℝ) :=
  windowField (c * q.R) I q.η q.κ q.D.continuous q.A.continuous

noncomputable def actual (s : IIDSample P ν) (hφ : Continuous φ) (n : ℕ) (ω : Ω) :
    ℝ × C(T ⊕ U, ℝ) :=
  (capDepth s c q.R n ω,
    glue (heldPath s h hφ q.η q.D.continuous q.A.continuous q.widths n ω)
      (hardPath s h hφ q.R q.κ n ω))

theorem actual_meas (s : IIDSample P ν) (hφ : Continuous φ) (n : ℕ) :
    AEMeasurable (q.actual h s hφ n) P :=
  (capDepth_meas s c q.R n).prodMk (glue_cont.measurable.comp_aemeasurable
    ((heldPath_meas s h hφ q.η q.D.continuous q.A.continuous q.widths n).prodMk
      (hardPath_meas s h hφ q.R q.κ n)))

end Trials
end Asymptotics.ThinEdge
