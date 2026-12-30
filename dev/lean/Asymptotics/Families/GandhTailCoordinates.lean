module

public import Asymptotics.Families.GandhTailLimit
import Mathlib.LinearAlgebra.Matrix.Notation

/-!
# The three Tukey fits with fixed skew and variable positive tail

The maximum may range over h ≥ 0. At a positive true tail the free
coordinates are asymptotically Gaussian with covariance equal to
the inverse of their principal Fisher information matrix. The result
applies to every measurable fit maximizing with probability tending
to one. The earlier existence theorem supplies such fits.

## Deviations

The skew and at least one of median and scale must be held at truth.
These statements exclude a true tail on the zero boundary.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

open Asymptotics.Held

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {S : Hold}

def scaleTail : Fin 2 ↪ Fin 3 := ⟨![1,2],by decide⟩

def medianTail : Fin 2 ↪ Fin 3 := ⟨![0,2],by decide⟩

def tailOnly : Fin 1 ↪ Fin 3 := ⟨![2],by decide⟩

private theorem recover (p q : Param) (e : Fin d ↪ Fin 3)
    (h : ∀ i ∉ range e, unpack q i = unpack p i) :
    liftBlock e p (extract e q) = unpack q := by
  ext i
  by_cases hi : i ∈ range e
  · obtain ⟨j,rfl⟩ := hi
    exact chart_free e (unpack p) _ j
  · exact (chart_held e (unpack p) _ hi).trans (h i hi).symm

theorem slice_median (p : Param) : Slice p (fixedMedian p.1.1) scaleTail := by
  constructor
  · intro z
    exact chart_held scaleTail (unpack p) z (i := 0) (by
      rintro ⟨i,hi⟩
      fin_cases i <;> contradiction)
  · intro q hq
    apply recover
    intro i hi
    fin_cases i
    · exact hq.2
    · exact (hi ⟨0,rfl⟩).elim
    · exact (hi ⟨1,rfl⟩).elim

theorem slice_scale (p : Param) : Slice p (fixedScale p.1.2) medianTail := by
  constructor
  · intro z
    exact chart_held medianTail (unpack p) z (i := 1) (by
      rintro ⟨i,hi⟩
      fin_cases i <;> contradiction)
  · intro q hq
    apply recover
    intro i hi
    fin_cases i
    · exact (hi ⟨0,rfl⟩).elim
    · exact hq.2
    · exact (hi ⟨1,rfl⟩).elim

theorem slice_both (p : Param) : Slice p {p.1} tailOnly := by
  constructor
  · intro z
    exact Prod.ext (chart_held tailOnly (unpack p) z (i := 0) (by
      rintro ⟨i,hi⟩
      fin_cases i
      contradiction)) (chart_held tailOnly (unpack p) z (i := 1) (by
      rintro ⟨i,hi⟩
      fin_cases i
      contradiction))
  · intro q hq
    have h : q.1 = p.1 := hq.2
    apply recover
    intro i hi
    fin_cases i
    · exact congrArg Prod.fst h
    · exact congrArg Prod.snd h
    · exact (hi ⟨0,rfl⟩).elim

def GaussianFit (_s : IIDSample P (μ g p)) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω Param) :=
  Consistent P m.estimate p ∧
  Efficient P (projected e m).estimate (extract e p)
    ((information g (unpack p)).submatrix e e)

/-- Scale and tail free, median and skew held. -/
theorem scale_tail_limit (hp : p ∈ D) (ht : 0 < p.2) (s : IIDSample P (μ g p))
    (m : EstimatorSequence Ω Param) (hm : Fits s g (adm (fixedMedian p.1.1)) m) :
    GaussianFit s scaleTail m := by
  have hc := median_held (S := adm (fixedMedian p.1.1)) s m ⟨hp,rfl⟩ (subset_refl _) hm
  exact ⟨hc,limit ⟨hp.1,ht⟩ _ (slice_median p) s m hc hm⟩

/-- Median and tail free, scale and skew held. -/
theorem median_tail_limit (hp : p ∈ D) (ht : 0 < p.2) (s : IIDSample P (μ g p))
    (m : EstimatorSequence Ω Param) (hm : Fits s g (adm (fixedScale p.1.2)) m) :
    GaussianFit s medianTail m := by
  have hc := scale_held (S := adm (fixedScale p.1.2)) s m ⟨hp,rfl⟩ (subset_refl _) hm
  exact ⟨hc,limit ⟨hp.1,ht⟩ _ (slice_scale p) s m hc hm⟩

/-- Tail alone free. -/
theorem tail_only_limit (hp : p ∈ D) (ht : 0 < p.2) (s : IIDSample P (μ g p))
    (m : EstimatorSequence Ω Param) (hm : Fits s g (adm {p.1}) m) :
    GaussianFit s tailOnly m := by
  have hc := scale_held (S := adm {p.1}) s m ⟨hp,rfl⟩ (fun q hq ↦
    ⟨hq.1,congrArg Prod.snd (show q.1 = p.1 from hq.2)⟩) hm
  exact ⟨hc,limit ⟨hp.1,ht⟩ _ (slice_both p) s m hc hm⟩

end
end Asymptotics.GandhTail
end
