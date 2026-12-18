module

public import Asymptotics.Families.TukeyCriticalReport
import all Asymptotics.Families.TukeyCriticalChart
import all Asymptotics.Families.TukeyCriticalWindow
import all Asymptotics.Families.TukeyCriticalFit
import all Asymptotics.Families.TukeyCriticalReport
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyShapeLAN
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global Tukey MLE and gain at shape one half

One law covers every fitting mask with shape free. The first two
Gaussian coordinates have unit variance and the third has variance J.
Holding location pools the first two. Holding scale removes the third
and makes the shape error visible at the faster endpoint rate.

## Deviations

The result is pointwise. Global maximization is required with
probability tending to one. Existence of such a measurable sequence
is included. The gain law is given as an explicit Gaussian quadratic.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.Joint.Critical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ} {e : Fin k ↪ Fin 3}

def gaussian : Measure E :=
  (gaussianReal 0 1).prod ((gaussianReal 0 1).prod (gaussianReal 0 J.toNNReal))

instance : IsProbabilityMeasure gaussian := by unfold gaussian; infer_instance

theorem gain_formula (e : Fin k ↪ Fin 3) (g : E) :
    (limit e g).2.2.2 = (peak e g).1^2 + (peak e g).2.1^2 + J*(peak e g).2.2^2 := by
  have h := peak_gap (e := e) (z := 0) g (by exact ⟨fun _ ↦ rfl,fun _ ↦ rfl⟩)
  change 2 * quad g (peak e g) = _
  rw [show quad g 0 = 0 by simp [quad]] at h
  simp only [Prod.fst_zero,Prod.snd_zero,zero_sub,neg_sq,sub_zero] at h
  linarith

/-- The global fit exists with high probability. Every measurable global
choice has the same joint law of the reported statistics and gain. -/
theorem global_law (he : 2 ∈ range e) (hp : 0 < p 1) (hs : p 2 = 1 / 2)
    (s : IIDSample P (law p)) :
    (∃ m, Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m) ∧
    ∀ m, Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m →
      TendstoInDistribution (estimates s m e) atTop (limit e) (fun _ ↦ P) gaussian := by
  have h1 : p 2 < 1 := by linarith
  have hw : p ∈ trialDomain e := by
    unfold trialDomain
    split
    · exact ⟨hp,by linarith,h1.le⟩
    · exact ⟨hp,h1.le⟩
  refine ⟨(slice_global e hw h1 s).1,?_⟩
  intro m hm
  let Y := standard hp hs s
  obtain ⟨r,hr,hsel⟩ := selection_event e hp hs.ge h1 s
  have hclt : TendstoInDistribution (score Y) atTop id (fun _ ↦ P) gaussian :=
    criticalPair_shape_joint Y
  refine MovingPeak.transfer (D := Success hp hs s m e r) hclt
    (estimates_measurable s m e (trialDomain_wide e hw)) (limit_cont e) ?_
    (fun _ _ _ _ ↦ estimates_limit hp hs s m he hr)
  intro l
  have h := ((good Y l).add hsel).add hm
  rw [zero_add,zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le) ?_
  intro n
  apply le_trans _ ((measure_union_le (_ ∪ _) _).trans
    (add_le_add (measure_union_le _ _) le_rfl))
  apply measure_mono_ae
  filter_upwards [MovingShape.observations (by norm_num) (by norm_num) Y] with ω hx
  intro hbad
  by_contra hn
  obtain ⟨hpair,hglob⟩ := not_or.mp hn
  obtain ⟨hl,hs'⟩ := not_or.mp hpair
  exact hbad ⟨not_not.mp hl,not_not.mp hs',not_not.mp hglob,hx⟩

end Asymptotics.TukeyLambdaRegular.Joint.Critical
