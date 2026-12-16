module

public import Asymptotics.Basic.TouchSlopes
public import Asymptotics.Basic.MinGraph

set_option linter.style.header false

/-!
# Agreement of slopes at a common contact point

For two different supporting slopes, choose two rational intermediate
slopes and a common rational interval. Each such certificate can hold at
most at one point. For a jointly lower semicontinuous envelope the union
of the certificate graphs is measurable, so the result passes to products.

## Deviations

The conclusion is equality of the derivatives of touching functions.
It makes no differentiability claim for the envelope itself. The product
result assumes an atomless real coordinate.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.Envelope

/-- Any two differentiable functions touching the envelope from below
at this point have the same derivative. -/
@[expose] def SameSlope (f : ℝ → ℝ) (x : ℝ) : Prop :=
  ∀ {g h : ℝ → ℝ} {s t : ℝ}, HasDerivAt g s x → HasDerivAt h t x →
    g x = f x → h x = f x → g ≤ᶠ[𝓝 x] f → h ≤ᶠ[𝓝 x] f → s = t

private def corner (f : ℝ → ℝ) (a b r q : ℚ) : Set ℝ :=
  {x | r < q ∧ x ∈ Icc (a : ℝ) b ∧
    IsMinOn (fun y ↦ f y - (r : ℝ) * y) (Icc (a : ℝ) b) x ∧
    IsMinOn (fun y ↦ f y - (q : ℝ) * y) (Icc (a : ℝ) b) x}

private theorem unique_corner (f : ℝ → ℝ) (a b r q : ℚ) :
    (corner f a b r q).Subsingleton := by
  have hle {x y : ℝ} (hx : x ∈ corner f a b r q) (hy : y ∈ corner f a b r q) : x ≤ y := by
    have hr : (r : ℝ) < q := by exact_mod_cast hx.1
    have h₁ : f x - r * x ≤ f y - r * y := hx.2.2.1 hy.2.1
    have h₂ : f y - q * y ≤ f x - q * x := hy.2.2.2 hx.2.1
    by_contra! h
    linarith only [h₁, h₂, mul_pos (sub_pos.mpr hr) (sub_pos.mpr h)]
  exact fun _ hx _ hy ↦ le_antisymm (hle hx hy) (hle hy hx)

private def cover (f : ℝ → ℝ) : Set ℝ := ⋃ a, ⋃ b, ⋃ r, ⋃ q, corner f a b r q

private theorem countable_cover (f : ℝ → ℝ) : (cover f).Countable :=
  countable_iUnion fun a ↦ countable_iUnion fun b ↦ countable_iUnion fun r ↦
    countable_iUnion fun q ↦ (unique_corner f a b r q).countable

private theorem exceptions_subset (f : ℝ → ℝ) : {x | ¬ SameSlope f x} ⊆ cover f := by
  intro x hx
  by_contra hn
  apply hx
  intro g h s t hg hh hge hhe hgf hhf
  have hnone : ¬ ∃ a b r q : ℚ, x ∈ corner f a b r q := by
    simpa only [cover, mem_iUnion] using hn
  rcases lt_trichotomy s t with hlt | heq | hgt
  · exact False.elim (hnone (corner_of_touch hg hh hlt hge hhe hgf hhf))
  · exact heq
  · exact False.elim (hnone (corner_of_touch hh hg hgt hhe hge hhf hgf))

theorem countable_exceptions (f : ℝ → ℝ) : {x | ¬ SameSlope f x}.Countable :=
  (countable_cover f).mono (exceptions_subset f)

theorem ae_sameSlope {X : Type*} [TopologicalSpace X] [MeasurableSpace X]
    [BorelSpace X] [SecondCountableTopology X] (μ : Measure X) (ν : Measure ℝ)
    [SFinite μ] [SFinite ν] [NullSingletonClass ν] {f : X × ℝ → ℝ}
    (hf : LowerSemicontinuous f) :
    ∀ᵐ z ∂μ.prod ν, SameSlope (fun t ↦ f (z.1, t)) z.2 := by
  let D := {z : X × ℝ | z.2 ∈ cover (fun y ↦ f (z.1, y))}
  have hD : MeasurableSet D := by
    let C := fun a b r q : ℚ ↦ {z : X × ℝ | z.2 ∈ corner (fun y ↦ f (z.1, y)) a b r q}
    have hdc : D = ⋃ a, ⋃ b, ⋃ r, ⋃ q, C a b r q := by
      ext z
      simp only [D, cover, C, mem_ofPred_eq, mem_iUnion]
    rw [hdc]
    refine MeasurableSet.iUnion fun a ↦ MeasurableSet.iUnion fun b ↦
      MeasurableSet.iUnion fun r ↦ MeasurableSet.iUnion fun q ↦ ?_
    have hconst : MeasurableSet { _z : X × ℝ | r < q } := by
      by_cases h : r < q <;> simp [h]
    exact hconst.inter
      ((measurableSet_Icc.preimage measurable_snd).inter
        ((measurable_min_graph hf a b r).inter (measurable_min_graph hf a b q)))
  rw [ae_iff]
  refine measure_mono_null (fun z hz ↦ exceptions_subset (fun y ↦ f (z.1, y)) hz)
    (Measure.measure_prod_null_of_ae_null hD ?_)
  exact ae_of_all _ fun x ↦ (countable_cover (fun y ↦ f (x, y))).measure_zero ν

end Asymptotics.Envelope
end
