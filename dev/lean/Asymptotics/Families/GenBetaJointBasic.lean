module

public import Asymptotics.Families.GenBetaEndpointGlobal
public import Asymptotics.Confine.Restriction
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Likelihood charts with a free beta endpoint

A candidate consists of a shift in negative log scale and three nuisance
coordinates (power, opposite shape, endpoint shape). A continuous chart
with a continuous left inverse can impose any holds on the first two
nuisance coordinates. The criterion takes the value minus infinity at contact.

## Deviations

The data here are log distances from the true endpoint. This choice
of coordinates centers the comparison at zero. The chart is responsible
for translating the trial endpoint to the same origin.
-/

@[expose] public section
open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GenBetaJoint

open GenBetaMoving GenBetaPowerLocal

variable {E Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {p : V} {φ : E → ℝ × V}

def region (φ : E → ℝ × V) : Set E := {z | (φ z).2 ∈ positiveDomain}

noncomputable def criterion (φ : E → ℝ × V) (y : ℝ) (z : E) : EReal :=
  LocalRootExtended.densityLog (density (φ z).1 (φ z).2 (exp y))

theorem criterion_eq (φ : E → ℝ × V) (y : ℝ) (z : E) :
    criterion φ y z = if (φ z).1 < exp y then
      (logKernel (φ z).2 (exp y - (φ z).1) : EReal) else ⊥ := by
  unfold criterion LocalRootExtended.densityLog
  split_ifs with h h' h'
  · rw [density_eq_kernel h', log_exp]
  · simp [density,h'] at h
  · exact False.elim (h (density_pos _ h'))
  · rfl

theorem total_eq (φ : E → ℝ × V) (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) (z : E) :
    extendedTotal s (criterion φ) n ω z = if ∀ i : Fin n, (φ z).1 < exp (s.obs i ω) then
      ((∑ i : Fin n, logKernel (φ z).2 (exp (s.obs i ω) - (φ z).1) : ℝ) : EReal) else ⊥ := by
  rw [extendedTotal, ← Fin.sum_univ_eq_sum_range (fun i ↦ criterion φ (s.obs i ω) z) n]
  split_ifs with h
  · rw [Frechet.coe_sum_ereal]
    exact Finset.sum_congr rfl fun i _ ↦ by rw [criterion_eq, ite_eq_left (h i)]
  · obtain ⟨i,hi⟩ := not_forall.mp h
    rw [← Finset.add_sum_erase _ _ (Finset.mem_univ i), criterion_eq, ite_eq_right hi,
      EReal.bot_add]

end Asymptotics.GenBetaJoint
end
