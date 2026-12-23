module

public import Asymptotics.Families.FKMLGlobalAttainment
public import Asymptotics.Families.FKMLGlobalDistinct
public import Asymptotics.Families.FKMLGlobalBridge
public import Asymptotics.Families.FKMLGlobalConsistency
public import Asymptotics.Families.FKMLGlobalSelector
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global fractional FKML endpoint theorem

All sufficiently competitive fits enter every neighborhood of the truth
with probability tending to one. Distinct observations guarantee attainment
from sample size three onward. Any measurable maximizing selection
has the joint endpoint limit.

## Deviations
The sample is in true left gap units. Both true shapes lie strictly between
one half and one. Attainment holds almost surely for n ≥ 3.
The limiting distribution here concerns the two endpoint coordinates.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {t r : ℝ}

def Maximizes {ν : Measure ℝ} (sample : IIDSample P ν) (Q : ℕ → Ω → Chart) : Prop :=
  ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ domain ∧
    IsMaxOn (extendedTotal sample logE i.1 i.2) domain (Q i.1 i.2)

theorem global_attainment (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (sample : IIDSample P (gapLaw t r)) :
    ∀ᵐ w ∂P, ∀ n ≥ 3, ∃ q ∈ domain, IsMaxOn (extendedTotal sample logE n w) domain q := by
  filter_upwards [distinct_ae ht hr sample] with w hw n hn
  exact distinct_attainment sample hn w (fun _ _ h ↦ Fin.ext (hw h))

theorem consistent_of_maximizes (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (sample : IIDSample P (gapLaw t r)) {Q : ℕ → Ω → Chart} (h : Maximizes sample Q) :
    Consistent P Q (trueParam t r) := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  have he := global_consistency ht hr sample Metric.isOpen_ball
    (Metric.mem_ball_self (x := trueParam t r) hε)
  have hd : ∀ᶠ i in highProbability P, dist (Q i.1 i.2) (trueParam t r) < ε := by
    filter_upwards [h,he] with i hi hall
    exact hall _ hi.1 ((hi.2 (true_mem ht hr)).trans (le_add_of_nonneg_right zero_le_one))
  simpa only [not_lt] using highProbability_iff.mp hd

/-- The endpoint law is independent of how likelihood ties are resolved. -/
theorem global_mle (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    Consistent P Q (trueParam t r) ∧ EndpointLimit t r P (fun n w ↦ toChart t r (Q n w)) := by
  have hc := consistent_of_maximizes ht hr _ h
  exact ⟨hc,endpoint_of_consistency s ht hr Q hm hc (h.mono fun _ hi ↦ hi.2)⟩

/-- An estimator that selects a maximum almost surely for every n ≥ 3 and obeys the
global endpoint law without a consistency or attainment hypothesis. -/
theorem exists_global_mle (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ m : EstimatorSequence Ω Chart,
      (∀ᵐ w ∂P, ∀ n ≥ 3, m.estimate n w ∈ domain ∧
        IsMaxOn (extendedTotal (leftGaps s t r) logE n w) domain (m.estimate n w)) ∧
      Maximizes (leftGaps s t r) m.estimate ∧ Consistent P m.estimate (trueParam t r) ∧
      EndpointLimit t r P (fun n w ↦ toChart t r (m.estimate n w)) := by
  let sample := leftGaps s t r
  obtain ⟨m,hm⟩ := global_selection sample
  have he : ∀ᵐ w ∂P, ∀ n ≥ 3, m.estimate n w ∈ domain ∧
      IsMaxOn (extendedTotal sample logE n w) domain (m.estimate n w) := by
    filter_upwards [ae_all_iff.mpr hm,global_attainment ht hr sample] with w hw ha n hn
    exact ⟨(hw n).1,(hw n).2 (ha n hn)⟩
  have h : Maximizes sample m.estimate := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    exact he.mono fun w hw ↦ hw n hn
  exact ⟨m,he,h,global_mle s ht hr (fun n ↦ (m.measurable_estimate n).aemeasurable) h⟩

end Asymptotics.FKMLGlobal
