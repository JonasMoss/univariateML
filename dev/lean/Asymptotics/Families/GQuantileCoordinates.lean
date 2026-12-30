module

public import Asymptotics.Families.GQuantilePointwise
public import Asymptotics.Families.LocScaleHeldSelection
public import Asymptotics.Families.LocScaleHeldLimit

set_option linter.style.header false

/-!
# Held median and held scale in the nonnormal quantile families

The information matrix in the free coordinates is the matching principal
submatrix of the joint information. Both the existence of a measurable
selection and the law for arbitrary maximizing sequences are included.

## Deviations

The shape pair is held throughout. The g-and-k tail may be zero.
Tukey g-and-h requires strictly positive tail in this file.
-/

@[expose] public section

open MeasureTheory UnivariateML
open Asymptotics.GQuantileWald Asymptotics.GQuantileTransport
open Asymptotics.GQuantileDerivatives

namespace Asymptotics.GQuantilePointwise

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {d : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin d)

def CoordinateResult {ν : Measure ℝ} (sample : IIDSample P ν) (f : ℝ → ℝ) (p : V)
    (e : Fin d ↪ Fin 2) : Prop :=
  let c := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
  let fits := MaximizesInProbability sample (fun x z ↦ L f x (c z)) (c ⁻¹' D)
  (∃ m : EstimatorSequence Ω F, fits m) ∧ ∀ m, fits m →
    Consistent P m.estimate (Held.freeTruth e p) ∧ Efficient P m.estimate (Held.freeTruth e p)
      ((information f ν p).submatrix e e)

theorem coordinate_result {ν : Measure ℝ} {f : ℝ → ℝ} {C r : ℝ}
    (hp : p ∈ D) (hs : FullSupport ν) (hl : Law f p ν)
    (hf : ContDiff ℝ 2 f) (ht : Tail f C r) (he : Dominated ν f p)
    (sample : IIDSample P ν) (e : Fin d ↪ Fin 2) :
    CoordinateResult sample f p e := by
  let _ := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨m,hm,_⟩ := coordinate_selection ht hl hp sample e
  exact ⟨⟨m,hm⟩, coordinate_limit hs hp hl hf ht he sample e⟩

theorem gk_coordinates (g : ℝ) {k : ℝ} (hk : 0 ≤ k) (hp : p ∈ D)
    (sample : IIDSample P (law (GK.shape g) k p)) (e : Fin d ↪ Fin 2) :
    CoordinateResult sample (base (GK.shape g) k) p e := by
  have h := GKConsistency.transport g hk
  obtain ⟨_,ht⟩ := GKConsistency.tail g hk (by norm_num : (1 : ℝ) < 2)
  exact coordinate_result hp (full_support h hp)
    (h.calibrated hp (fun z ↦ GKConsistency.entropy_bound g z hk) ht)
    (smooth_gk g hk) ht (dominated_gk g hk hp) sample e

theorem gandh_coordinates (g : ℝ) {k : ℝ} (hk : 0 < k) (hp : p ∈ D)
    (sample : IIDSample P (law (Gandh.shape g) k p)) (e : Fin d ↪ Fin 2) :
    CoordinateResult sample (base (Gandh.shape g) k) p e := by
  have h := GandhConsistency.transport g hk
  have hr : 1 < 1 + 1 / (2 * k) ∧ (1 + 1 / (2 * k)) * k < 1 + k :=
    ⟨lt_add_of_pos_right _ (by positivity), by field_simp; linarith⟩
  obtain ⟨_,ht⟩ := GandhConsistency.tail g hk hr.1 hr.2
  exact coordinate_result hp (full_support h hp)
    (h.calibrated hp (fun z ↦ GandhConsistency.entropy_bound g z hk) ht)
    (smooth_gandh g hk) ht (dominated_gandh g hk hp) sample e

end
end Asymptotics.GQuantilePointwise
end
