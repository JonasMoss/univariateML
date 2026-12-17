module

public import Asymptotics.Families.NIGLevyExact
public import Asymptotics.Families.NIGLevyGeometry
public import Asymptotics.Families.NIGLevyTransfer
public import Asymptotics.Families.NIGLevyRule
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint global fit at a Lévy corner

A raw measurable rule takes an ordinary NIG winner if available and
otherwise a supported positive-rate IG winner. The rule exists without
knowledge of the true orientation. The projected base and branch depend
on the Gaussian score alone. The independent Lévy total determines
the tempering gap, its square-root coordinate and the likelihood gain.

## Deviations

Location is free or fixed at the true threshold. The gain compares to
zero rate at the same fitted base. No uniqueness or numerical optimizer
guarantee is assumed.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGLevySelect
open NIGContinuationIGLaw NIGLevyExpansion Face
open NIGIGOrientation (sample)
open NIGIGSelect (data data_measurable)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {h ε μ : ℝ} {held : Bool} {d : ℕ}
  (he : ε = 1 ∨ ε = -1) (hh : 0 < h) (g : Geometry held h d)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h 0) ν) (s : IIDSample P ν)

theorem Exact.bound {n : ℕ} {y : Fin n → ℝ} {z δ : ℝ} {b : V}
    (hw : Exact held μ ε h y z b δ) (m : Rule held μ) :
    ‖√(n:ℝ) • baseShift h (m.base ε n y) - b‖ < δ := by
  unfold Rule.base
  split
  · next hf => exact (hw.ordinary _ (m.ordinary_spec n y hf)).2
  · next hf =>
    obtain ⟨hs,hi⟩ := m.face_spec n y (hw.win.resolve_left hf)
    exact (hw.face _ _ _ _ hs hi).2

def JointFit (m : Rule held μ) : Prop :=
  Limit hh g (sample hl s) (fun n ω ↦ m.base ε n (data s n ω))
    (fun n ω ↦ m.rate n (data s n ω)) (fun n ω ↦ Finite held μ (data s n ω))

include he

theorem Rule.global (m : Rule held μ) : JointFit hh g hl s m := by
  apply transfer
  · exact fun n ↦ (m.measurable_base ε n).comp_aemeasurable (data_measurable s n)
  · exact fun n ↦ (m.measurable_rate n).comp_aemeasurable (data_measurable s n)
  · exact fun n ↦ (data_measurable s n).nullMeasurable (measurable_finite held μ n)
  · rw [tendstoInMeasure_iff_norm]
    intro δ hd
    simpa only [sub_zero,not_lt] using highProbability_iff.mp
      ((exact_decision he hh g hl s hd).mono fun _ hw ↦ hw.bound m)
  · filter_upwards [exact_decision he hh g hl s one_pos] with i hw
    let y := data s i.1 i.2
    refine m.correct he y hw.win (fun hf ↦ (hw.ordinary _ (m.ordinary_spec _ y hf)).1) ?_
    intro hf
    obtain ⟨hs,hi⟩ := m.face_spec _ y (hw.win.resolve_left hf)
    exact (hw.face _ _ _ _ hs hi).1
  · exact (exact_decision he hh g hl s one_pos).mono fun _ hw ↦ hw.finite

theorem free (m : Rule false μ) : JointFit hh (freeModel hh) hl s m :=
  m.global he hh (freeModel hh) hl s

theorem location_held (m : Rule true μ) : JointFit hh (heldModel hh) hl s m :=
  m.global he hh (heldModel hh) hl s

open NIGLevyProfile (report target)

include hh g in
/-- The same Gaussian square supplies both the fitted exponent and
the doubled gain over zero tempering at the selected base. -/
theorem Rule.tempering (m : Rule held μ) :
    TendstoInDistribution (fun n ω ↦ report (NIGLevyProfile.data (sample hl s) n ω)
      (m.base ε n (data s n ω)) (m.rate n (data s n ω))) atTop
      (fun x : ℝ ↦ (x^4 / (2*h),x^2,x^2,(0 : ℝ))) (fun _ ↦ P) (gaussianReal 0 1) := by
  let _ := NIGLevyLaw.probability hh
  have hj := m.global he hh g hl s
  unfold JointFit Limit at hj
  have ht := hj.continuous_comp continuous_snd.snd
  let F := fun p : ℝ × ℝ ↦ (p.1,p.2,p.2,(0 : ℝ))
  have hf : Measurable F := by unfold F; fun_prop
  have hp := (NIGLevyGain.joint hh).fun_comp
    (measurePreserving_fst (μ := law h 0) (ν := multivariateGaussian 0 g.J)).hasLaw
  have hmap := (show HasLaw F (((gaussianReal 0 1).map
    (fun x ↦ (x^4 / (2*h),x^2))).map F)
    ((gaussianReal 0 1).map (fun x ↦ (x^4 / (2*h),x^2))) from
      ⟨hf.aemeasurable,rfl⟩).fun_comp hp
  rw [Measure.map_map hf (by fun_prop)] at hmap
  refine ⟨ht.forall_aemeasurable,by fun_prop,?_⟩
  convert ht.tendsto using 1
  have heq := hmap.map_eq
  simp only [Function.comp_def,F] at heq
  simp [target,← heq,Function.comp_def]

end Asymptotics.NIGLevySelect
