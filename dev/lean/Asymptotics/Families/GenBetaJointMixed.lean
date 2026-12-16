module

public import Asymptotics.Families.GenBetaJointGlobal
public import Asymptotics.Families.GenBetaJointTransfer
public import Asymptotics.Families.GenBetaJointUnique

set_option linter.style.header false

/-!
# Global beta maximizers in the mixed-rate chart

The free parameter consists of negative log scale and an arbitrary
subset of power and opposite shape. A continuous recovery map transfers
the full-family exterior gap to every such chart. Its convex image
permits simultaneous uniqueness for all global maximizers.

## Deviations

The moving-edge shape is held strictly above one. Existence and
uniqueness hold with probability tending to one. The input is the
sample of log distances to the true endpoint.
-/

public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaJointMixed

open GenBetaPowerLocal GenBetaJoint GenBetaJointAgreement GenBetaJointTransfer

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

private noncomputable def recover (t : ℝ) (e : Fin k ↪ Fin 3) (z : ℝ × V) : ℝ × F :=
  (z.1 + t, Held.freeTruth e z.2)

theorem chart_continuous (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) :
    Continuous (chart t p e) :=
  (continuous_fst.sub continuous_const).prodMk ((continuous_nuisance p e).comp continuous_snd)

theorem chart_truth (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) :
    chart t p e (t, Held.freeTruth e p) = (0, p) := by
  rw [chart, nuisance_truth, sub_self]

private theorem recover_continuous (t : ℝ) (e : Fin k ↪ Fin 3) : Continuous (recover t e) := by
  refine (continuous_fst.add continuous_const).prodMk ?_
  apply (PiLp.continuous_toLp 2 _).comp
  exact continuous_pi fun i ↦ (PiLp.continuous_apply 2 _ (e i)).comp continuous_snd

private theorem left_inverse (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) :
    Function.LeftInverse (recover t e) (chart t p e) := by
  intro z
  simp only [recover, chart, free_nuisance, sub_add_cancel, Prod.mk.eta]

theorem exists_fit (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (t : ℝ) (s : IIDSample P (law p)) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion (chart t p e))) (region (chart t p e)) m :=
  exists_global_fit hp hq (chart_truth t p e) (fun z ↦ held_shape p e he z.2)
    (left_inverse t p e) (recover_continuous t e) (chart_continuous t p e) s

theorem consistent (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (t : ℝ) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω (ℝ × F))
    (hm : ExactMaximum P (extendedTotal s (criterion (chart t p e))) (region (chart t p e)) m) :
    Consistent P m.estimate (t, Held.freeTruth e p) :=
  global_consistent hp hq (chart_truth t p e) (fun z ↦ held_shape p e he z.2)
    (left_inverse t p e) (recover_continuous t e) (chart_continuous t p e) s m hm

theorem global_unique (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (t : ℝ) (s : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region (chart t p e) ∧
      IsMaxOn (extendedTotal s (criterion (chart t p e)) n ω) (region (chart t p e)) q})
      atTop (𝓝 0) := by
  have hh (z : ℝ × F) : (chart t p e z).2 2 = p 2 := held_shape p e he z.2
  exact GenBetaJointUnique.global_unique hp hq (chart_continuous t p e) (chart_truth t p e)
    hh (left_inverse t p e).injective (GenBetaJointUnique.mixed_segment t p e) s
    (exterior hp hq (chart_truth t p e) hh (left_inverse t p e) (recover_continuous t e) s)
    (exists_fit hp hq e he t s)

end Asymptotics.GenBetaJointMixed
end
