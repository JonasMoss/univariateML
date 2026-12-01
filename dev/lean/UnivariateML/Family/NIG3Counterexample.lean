module

public import UnivariateML.Family.NIG3Criterion
public import UnivariateML.Family.NIG3Reflection

import Mathlib.Tactic

set_option linter.style.header false

/-! Global reflected maximizers on the explicit distinct symmetric NIG sample. -/

@[expose] public section

namespace UnivariateML.NIG3Counterexample

open Set Finset
open UnivariateML.NIG2Escape UnivariateML.NIG3Criterion UnivariateML.NIG3Reflection

/-- The 2002 distinct observations in the symmetric example have at least
two different all-free global maximizers, paired by reflection. -/
theorem symmetricSample_reflected_global_maximizers :
    Function.Injective symmetricSample ∧
    ∃ p ∈ feasible, IsMaxOn (joint symmetricSample) feasible p ∧
      reflect p ≠ p ∧ reflect p ∈ feasible ∧ IsMaxOn (joint symmetricSample) feasible (reflect p) := by
  have hm : massSafe symmetricSample :=
    ⟨fun z ↦ (symmetricSample_strict_mass z).2.le, fun z _ ↦ (symmetricSample_strict_mass z).1.le⟩
  have hL : sSup {v | RetainedFace symmetricSample v} ≤ joint symmetricSample symmetricWitness := by
    apply csSup_le ⟨0, RetainedFace.zero⟩
    intro v hv
    change RetainedFace symmetricSample v at hv
    cases hv with
    | zero =>
      exact (prod_nonneg fun _ _ ↦ by positivity : 0 ≤ ∏ i,
        1/(|symmetricSample i| * Real.sqrt (2*Real.pi*Real.exp 1))).trans symmetricWitness_beats_fixed.le
    | normal κ c hκ => exact (symmetricWitness_beats_normal (c := c) hκ).le
    | inverseGaussian s h t z hs hh ht =>
      exact (symmetricWitness_beats_threshold_ig (z := z) hs hh ht.le).le
    | halfMass z h t heq _ _ =>
      have hstrict := (symmetricSample_strict_mass z).2
      omega
    | thirdMass z _ heq =>
      have hstrict := (symmetricSample_strict_mass z).1
      omega
  obtain ⟨p,hp,hmax⟩ := (attainment_iff_reduced_face_sup symmetricSample (by decide)).2
    ⟨hm,symmetricWitness,symmetricWitness_feasible,hL⟩
  have hmove : reflect p ≠ p := by
    intro he
    exact symmetricWitness_beats_fixed.not_ge
      ((hmax symmetricWitness_feasible).trans (fixed_likelihood_le symmetricSample sample_ne_zero hp he))
  refine ⟨symmetricSample_injective,p,hp,hmax,hmove,(reflect_mem_feasible p).2 hp,?_⟩
  intro q hq
  rw [show joint symmetricSample (reflect p) = joint symmetricSample p from
    joint_reflect symmetricSample swapSigns swapSigns_neg p]
  exact hmax hq

end UnivariateML.NIG3Counterexample
end
