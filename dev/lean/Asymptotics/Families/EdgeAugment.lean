module

public import Asymptotics.Families.EdgeJoint
public import Mathlib.Topology.MetricSpace.Gluing
public import Mathlib.Topology.UnitInterval

set_option linter.style.header false

/-! # Recording compact marks together with first contact

The extra unit interval records the accumulated positive parts of
threshold minus depth. Its zero set identifies the first arrival up
to the common cutoff. Both restrictions are continuous, so the same
marked path can supply the likelihood process and the contact information.

## Deviations

The cutoff is positive. Observations beyond it are indistinguishable
from one another in the added coordinate.
-/

@[expose] public section

open MeasureTheory
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

variable {T : Type*} [MetricSpace T]

noncomputable scoped instance augmentedMetric : MetricSpace (T ⊕ unitInterval) :=
  Metric.metricSpaceSum

noncomputable def augment (c R : ℝ) (g : ℝ → C(T, ℝ)) (x : ℝ) : C(T ⊕ unitInterval, ℝ) where
  toFun := Sum.elim (g x) (fun t ↦ max (c * R * (t : ℝ) - c * x) 0)
  continuous_toFun := (g x).continuous.sumElim (by fun_prop)

@[simp] theorem augment_inl (c R : ℝ) (g : ℝ → C(T, ℝ)) (x : ℝ) (t : T) :
    augment c R g x (.inl t) = g x t := rfl

@[simp] theorem augment_inr (c R : ℝ) (g : ℝ → C(T, ℝ)) (x : ℝ) (t : unitInterval) :
    augment c R g x (.inr t) = max (c * R * (t : ℝ) - c * x) 0 := rfl

theorem augment_zero {c R : ℝ} {g : ℝ → C(T, ℝ)} (hc : 0 < c) (hR : 0 < R)
    (hz : ∀ x, R < x → g x = 0) : ∀ x, R < x → augment c R g x = 0 := by
  intro x hx
  ext t
  cases t with
  | inl t => simp [hz x hx]
  | inr t =>
    have h := (mul_le_of_le_one_right (mul_pos hc hR).le t.2.2).trans
      (mul_le_mul_of_nonneg_left hx.le hc.le)
    simp [max_eq_right (sub_nonpos.mpr h)]

noncomputable def markPart (z : C(T ⊕ unitInterval, ℝ)) : C(T, ℝ) :=
  z.comp ⟨Sum.inl, continuous_inl⟩

noncomputable def hingePart (z : C(T ⊕ unitInterval, ℝ)) : C(unitInterval, ℝ) :=
  z.comp ⟨Sum.inr, continuous_inr⟩

theorem augment_cont [CompactSpace T] (c R : ℝ) {g : ℝ → C(T, ℝ)} (hg : Continuous g) :
    Continuous (augment c R g) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  apply Homeomorph.prodSumDistrib.symm.comp_continuous_iff'.mp
  apply continuous_sum_dom.mpr
  constructor
  · change Continuous (fun z : ℝ × T ↦ g z.1 z.2)
    exact continuous_eval.comp ((hg.comp continuous_fst).prodMk continuous_snd)
  · change Continuous (fun z : ℝ × unitInterval ↦ max (c * R * (z.2 : ℝ) - c * z.1) 0)
    fun_prop

theorem markPart_cont (T : Type*) [MetricSpace T] [CompactSpace T] :
    Continuous (markPart (T := T)) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  exact continuous_eval.comp (continuous_fst.prodMk (continuous_inl.comp continuous_snd))

theorem hingePart_cont (T : Type*) [MetricSpace T] [CompactSpace T] :
    Continuous (hingePart (T := T)) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  exact continuous_eval.comp (continuous_fst.prodMk (continuous_inr.comp continuous_snd))

theorem markPart_sumMarks (c R : ℝ) (g : ℝ → C(T, ℝ)) {k : ℕ} (x : Fin k → ℝ) :
    markPart (sumMarks (augment c R g) x) = sumMarks g x := by
  ext t
  change (sumMarks (augment c R g) x) (.inl t) = _
  simp [sumMarks, ContinuousMap.sum_apply]

theorem hingePart_sumMarks (c R : ℝ) (g : ℝ → C(T, ℝ)) {k : ℕ} (x : Fin k → ℝ)
    (t : unitInterval) :
    hingePart (sumMarks (augment c R g) x) t =
      ∑ i, max (c * R * (t : ℝ) - c * x i) 0 := by
  change (sumMarks (augment c R g) x) (.inr t) = _
  simp [sumMarks, ContinuousMap.sum_apply]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

theorem markPart_markPath (s : IIDSample P ν) (c R : ℝ) (g : ℝ → C(T, ℝ)) (n : ℕ) (ω : Ω) :
    markPart (markPath s (augment c R g) n ω) = markPath s g n ω :=
  markPart_sumMarks c R g (fun i : Fin n ↦ n * s.obs i ω)

theorem hingePart_markPath (s : IIDSample P ν) (c R : ℝ) (g : ℝ → C(T, ℝ)) (n : ℕ) (ω : Ω)
    (t : unitInterval) :
    hingePart (markPath s (augment c R g) n ω) t =
      ∑ i : Fin n, max (c * R * (t : ℝ) - c * n * s.obs i ω) 0 := by
  simpa only [markPath, sumMarks, mul_assoc] using
    hingePart_sumMarks c R g (fun i : Fin n ↦ n * s.obs i ω) t

end Asymptotics.ThinEdge
