module

public import Asymptotics.Families.EdgeHinge
public import Asymptotics.Families.EdgeAugment
public import Asymptotics.Families.EdgeLikelihood

set_option linter.style.header false

/-! # One marked window for both branches of the held-shape likelihood

The first part of the mark records the penalties for positive-width
trials. The other part records hinge functions on the entire depth
window. Reading the capped first depth from their sum makes the best
hard join a continuous output of the same experiment.

## Deviations

The hard join is capped at B. The compact scale trials on the hard
face are parametrized by the unit interval. A window with no points
returns B, as required for the best admissible hard trial in the window.
-/

@[expose] public section

open MeasureTheory Set RealInnerProductSpace
namespace Asymptotics.ThinEdge
open HalfPoissonFiniteLaw

variable {T : Type*} [MetricSpace T] {D A : T → ℝ}
local notation "U" => unitInterval
local notation "E" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 1) (𝕜 := ℝ)

noncomputable def glue (f : C(T, ℝ)) (g : C(U, ℝ)) : C(T ⊕ U, ℝ) :=
  ⟨Sum.elim f g, f.continuous.sumElim g.continuous⟩

theorem glue_cont [CompactSpace T] :
    Continuous (fun p : C(T, ℝ) × C(U, ℝ) ↦ glue p.1 p.2) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  apply Homeomorph.prodSumDistrib.symm.comp_continuous_iff'.mp
  apply continuous_sum_dom.mpr
  exact ⟨continuous_eval.comp (continuous_fst.fst.prodMk continuous_snd),
    continuous_eval.comp (continuous_fst.snd.prodMk continuous_snd)⟩

noncomputable def windowField (B I : ℝ) (η : C(T, E)) (κ : C(U, E))
    (hD : Continuous D) (hA : Continuous A) (z : C(T ⊕ U, ℝ) × E) :
    ℝ × C(T ⊕ U, ℝ) :=
  let y := firstRead B (hingePart z.1)
  (y, glue (field (scalarInfo I) η hD hA (markPart z.1, z.2))
    (field (scalarInfo I) κ (continuous_const (y := y)) (continuous_const (y := 0)) (0, z.2)))

theorem windowField_cont [CompactSpace T] (B I : ℝ) (η : C(T, E)) (κ : C(U, E))
    (hD : Continuous D) (hA : Continuous A) :
    Continuous (windowField B I η κ hD hA) := by
  have hy := (firstRead_cont B).comp ((hingePart_cont T).comp
    (continuous_fst (Y := E)))
  refine hy.prodMk (glue_cont.comp (Continuous.prodMk
    ((field_cont (scalarInfo I) η hD hA).comp
      (((markPart_cont T).comp continuous_fst).prodMk continuous_snd)) ?_))
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun p : (C(T ⊕ U, ℝ) × E) × U ↦
    firstRead B (hingePart p.1.1) - 0 - (0 : ℝ) + ⟪p.1.2, κ p.2⟫ -
    ⟪op (scalarInfo I) (κ p.2), κ p.2⟫ / 2)
  have hz : Continuous (fun p : (C(T ⊕ U, ℝ) × E) × U ↦
      firstRead B (hingePart p.1.1)) := hy.comp continuous_fst
  fun_prop

theorem windowField_least {c R : ℝ} (hc : 0 < c) (hR : 0 < R)
    (g : ℝ → C(T, ℝ)) {k : ℕ} (x : Fin k → ℝ) (hx : ∀ i, 0 ≤ x i)
    (I : ℝ) (η : C(T, E)) (κ : C(U, E)) (hD : Continuous D) (hA : Continuous A) (w : E) :
    IsLeast (insert (c * R) (range fun i ↦ c * x i))
      (windowField (c * R) I η κ hD hA (sumMarks (augment c R g) x, w)).1 :=
  firstRead_spec (mul_pos hc hR) (fun i ↦ mul_nonneg hc.le (hx i))
    (hingePart_sumMarks c R g x)

end Asymptotics.ThinEdge
