module

public import Asymptotics.Endpoint.GEVSelection
public import Asymptotics.Families.GEVHeldChordTransfer
import all Asymptotics.Families.GEVHeldChordLAN
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldShapeOracle

set_option linter.style.header false

/-!
# Attainment criteria for the GEV endpoint laws

On each of the four fitting domains, existence of a measurable sequence
satisfying the exact-fit hypothesis is equivalent to samplewise attainment
almost surely for each sample size starting at two.

## Deviations

These are equivalences. Finite-sample existence is still required.
The held fits use centered distances, as in their limit theorems.
-/

@[expose] public section
open Set Filter MeasureTheory

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a α : ℝ}

def AttainedFromTwo (s : IIDSample P (distanceLaw a α)) (S : Set Param) (e : ℝ) : Prop :=
  ∀ n > 1, ∀ᵐ ω ∂P, ∃ p ∈ S, IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω - e)) S p

theorem globalFitsAt_iff_attained (s : IIDSample P (distanceLaw a α)) (e : ℝ) :
    (∃ m, GlobalFitsAt e s m) ↔ AttainedFromTwo s fitDomain e := by
  constructor
  · rintro ⟨m,h⟩ n hn
    filter_upwards [h n hn] with ω hw
    exact ⟨m.estimate n ω, hw⟩
  · exact fits_of_attainment s Subset.rfl domain_locallyClosed
      ⟨(0,1,0), one_pos, by norm_num, by norm_num⟩ e

private theorem centered_iff_attained (s : IIDSample P (distanceLaw a α)) {S : Set Param}
    (hS : S ⊆ fitDomain) (hc : IsLocallyClosed S) (hne : S.Nonempty) :
    (∃ m : EstimatorSequence Ω Param, ∀ n > 1, ∀ᵐ ω ∂P, m.estimate n ω ∈ S ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω)) ↔
    AttainedFromTwo s S 0 := by
  constructor
  · rintro ⟨m,h⟩ n hn
    filter_upwards [h n hn] with ω hw
    exact ⟨m.estimate n ω, by simpa only [sub_zero] using hw⟩
  · intro h
    simpa only [sub_zero] using fits_of_attainment s hS hc hne 0 h

theorem heldShapeFits_iff_attained (ha : 0 < a) (hα : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    (∃ m, HeldShapeFits s m) ↔ AttainedFromTwo s (heldShapeDomain α) 0 := by
  apply centered_iff_attained s (S := heldShapeDomain α) (fun _ hp ↦ hp.1) _
    ⟨unchart (0,a,α), truth_mem ha hα, rfl⟩
  exact domain_locallyClosed.inter
    (isClosed_eq (show Continuous (fun p : Param ↦ p.2.2) by fun_prop)
      continuous_const).isLocallyClosed

theorem heldChordFits_iff_attained (ha : 0 < a) (hα : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (hold : Bool) :
    (∃ m, HeldChordFits (heldChordDomain a α hold) s m) ↔
      AttainedFromTwo s (heldChordDomain a α hold) 0 := by
  apply centered_iff_attained s _ _ ⟨_, heldChordDomain_truth ha hα hold⟩
  · cases hold <;> exact fun _ hp ↦ hp.1
  · cases hold
    · exact domain_locallyClosed.inter
        (isClosed_eq (show Continuous (fun p : Param ↦ p.1) by fun_prop)
          continuous_const).isLocallyClosed
    · exact domain_locallyClosed.inter
        (isClosed_eq (show Continuous (fun p : Param ↦ p.2.1) by fun_prop)
          continuous_const).isLocallyClosed

end Asymptotics.Endpoint.GEV
end
