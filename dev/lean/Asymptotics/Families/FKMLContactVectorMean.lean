module

public import Asymptotics.Families.FKMLContactTripleScaleMean
public import Asymptotics.Families.FKMLContactRegularVector
public import Asymptotics.Families.FKMLContactShiftFit
public import Asymptotics.Families.FKMLContactLocationMean
import Asymptotics.Families.FKMLContactScaleCore
import Asymptotics.Families.FKMLContactScaleMean
import Mathlib.Tactic

set_option linter.style.header false

/-! # Mean location score after pinning location

Issue #142. On each compact core the shifts are uniformly small.
The square-integrable score envelope controls both tails, including
observations at the fitted endpoint.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector
open Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

theorem location_mean_shift_perturbed (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.Perturbed (fun j ↦ s.obs j w) u t m n →
      |(∑ j ∈ Finset.range n, locationScore 1 t (u j)) - n/2| ≤ n*ε := by
  filter_upwards [location_mean_window s (ht.2.trans (by norm_num : (1:ℝ)/2 < 1)) hR he] with w hw
  filter_upwards [hw] with n hn m hm u hu
  apply hn m hm u
  intro i hi
  obtain ⟨hp,hv,_,hle,hd⟩ := hu i hi
  exact ⟨hp,hv,hle,hd⟩

theorem location_mean_shift (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n →
      |(∑ j ∈ Finset.range n, locationScore 1 t (u j)) - n/2| ≤ n*ε := by
  filter_upwards [location_mean_shift_perturbed s ht hR he] with w hw
  filter_upwards [hw] with n hn m hm u hu
  exact hn m hm u (hu.perturbed hm.1)

end Asymptotics.FKMLContact.Vector
