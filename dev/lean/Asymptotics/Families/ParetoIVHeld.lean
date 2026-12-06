module

public import Asymptotics.Families.ThresholdHeldCommon
public import Asymptotics.Families.BurrMargins
public import UnivariateML.Family.ShapeFacesParetoIV

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory
open Asymptotics.ThresholdHeld Asymptotics.Held

namespace Asymptotics.ParetoIV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

abbrev Parameter := Burr.Parameter

@[expose] noncomputable def law (a : ℝ) (p : Parameter) :=
  (Burr.physicalLaw p).map (shift a)

@[expose] noncomputable def logDensity (a : ℝ) (x : Ioi a) (p : Parameter) :=
  Burr.physicalLogDensity ((shift a).symm x) p

noncomputable abbrev information := Burr.information

theorem logDensity_eq (a : ℝ) (x : Ioi a) {p : Parameter} (hp : p ∈ Burr.reportedDomain) :
    logDensity a x p = UnivariateML.BurrHeld.logDensity (p 0) (p 1) (p 2) ((x : ℝ)-a) :=
  Burr.physicalLogDensity_eq ((shift a).symm x) hp

/-- The entire threshold-held domain is confined by the same escape events
as Burr XII, without restricting to a neighborhood of the truth. -/
theorem confines (a : ℝ) {p : Parameter} (hp : p ∈ Burr.reportedDomain)
    (s : IIDSample P (law a p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ Burr.reportedDomain ∧ ∃ δ > 0,
      Excludes P (meanGap s (logDensity a) p) (Burr.reportedDomain \ K) δ := by
  obtain ⟨K,hK,hKd,d,hd,hE⟩ := Burr.physical_confines hp (pullbackSample (shift a) s)
  exact ⟨K,hK,hKd,d,hd,excludes_pullback (shift a) s hE⟩

theorem mle_limit (a : ℝ) {p : Parameter} (hp : p ∈ Burr.reportedDomain)
    (s : IIDSample P (law a p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s (logDensity a) Burr.reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply transfer (shift a) (c := fun _ ↦ 0) (fun s m hm ↦ Burr.mle_limit hp s m hm) s m
  have he : (fun x z ↦ Burr.physicalLogDensity ((shift a).symm x) z + 0) = logDensity a := by
    funext x z
    rw [add_zero, logDensity]
  rw [he]
  exact hm

/-- Every coordinate hold in the shape1, shape2, scale chart. -/
theorem mle_limit_held (a : ℝ) {k : ℕ} (e : Fin k ↪ Fin 3) {p : Parameter}
    (hp : p ∈ Burr.reportedDomain) (s : IIDSample P (law a p))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity a x (chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (Burr.reportedInterior p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  apply transfer (shift a) (c := fun _ ↦ 0) (fun s m hm ↦ Burr.mle_limit_held e hp s m hm) s m
  have he : (fun x z ↦ Burr.physicalLogDensity ((shift a).symm x)
        (chart (includeCoordinates e) p (freeTruth e p) z) + 0) =
      (fun x z ↦ logDensity a x (chart (includeCoordinates e) p (freeTruth e p) z)) := by
    funext x z
    rw [add_zero, logDensity]
  rw [he]
  exact hm

end Asymptotics.ParetoIV

end
