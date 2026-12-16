module

public import Asymptotics.Families.EdgeShapeKernel

set_option linter.style.header false

/-! # Upper semicontinuity for two-piece shape densities

On either open side of the fitted join, the uniform kernel tail gives
a continuous upper bound tending to zero as that side collapses.
At the join itself the unit kernel height controls all approaches.

## Deviations

The reciprocal-shape peak is assumed positive and continuous on its
closed parameter interval.
-/

@[expose] public section

open Set Filter Topology
namespace Asymptotics.ThinEdge

variable {K : ℝ → ℝ → ℝ} {m : ℝ}

private theorem ShapeKernel.side_usc (h : ShapeKernel K m)
    {X : Type*} [TopologicalSpace X] {D : Set X} {z : X} (hz : z ∈ D)
    {t u w : X → ℝ} (ht : Continuous t) (hu : Continuous u) (hw : Continuous w)
    (ht' : MapsTo t D (Icc 0 m⁻¹)) (hu' : ∀ y ∈ D, 0 ≤ u y)
    (hw' : ∀ y ∈ D, 0 ≤ w y) (hz' : 0 < u z) :
    UpperSemicontinuousWithinAt
      (fun y ↦ if w y = 0 then (0 : ℝ) else K (t y) (u y / w y)) D z := by
  by_cases h0 : w z = 0
  · obtain ⟨C, hc, htail⟩ := h.tail
    let g (y : X) := 2 * C * (w y / u y)^2
    have hg : ContinuousAt g z :=
      continuousAt_const.mul ((hw.continuousAt.div hu.continuousAt hz'.ne').pow 2)
    intro b hb
    have hgb : g z < b := by simpa [g, h0] using hb
    filter_upwards [hg.continuousWithinAt.tendsto.eventually (gt_mem_nhds hgb),
      hu.continuousWithinAt.tendsto.eventually (lt_mem_nhds hz'), self_mem_nhdsWithin]
      with y hy hyu hyd
    apply lt_of_le_of_lt _ hy
    split
    · dsimp [g]
      positivity
    · rename_i hn
      have hwy := lt_of_le_of_ne (hw' y hyd) (Ne.symm hn)
      have hd : 0 < (u y / w y)^2 / 2 := by positivity
      refine (htail (t y) (ht' hyd) _ (div_nonneg (hu' y hyd) hwy.le)).trans ?_
      refine (div_le_div_of_nonneg_left hc.le hd (le_add_of_nonneg_left zero_le_one)).trans_eq ?_
      dsimp [g]
      field_simp
  · let f (y : X) := (t y, u y / w y)
    have hf : ContinuousWithinAt f D z :=
      (ht.continuousAt.prodMk (hu.continuousAt.div hw.continuousAt h0)).continuousWithinAt
    have hm : MapsTo f D (Icc 0 m⁻¹ ×ˢ Ici 0) :=
      fun y hy ↦ ⟨ht' hy, div_nonneg (hu' y hy) (hw' y hy)⟩
    apply UpperSemicontinuousWithinAt.congr_of_eventuallyEq
      (UpperSemicontinuousWithinAt.comp (h.usc _ (hm hz)) hf hm) hz
    filter_upwards [hw.continuousWithinAt.tendsto.eventually (isOpen_ne.mem_nhds h0)] with y hy
    exact (ite_eq_right hy).symm

private noncomputable def shapeUnit (K : ℝ → ℝ → ℝ) (y : ℝ × ShapeTrial) : ℝ :=
  let (x, d, a, b, t) := y
  if (a = 0 ∧ x < d) ∨ (b = 0 ∧ d < x) then 0 else
    K t (max (x-d) 0 / b + max (d-x) 0 / a)

private theorem ShapeKernel.unit_usc (h : ShapeKernel K m) :
    UpperSemicontinuousOn (shapeUnit K) (univ ×ˢ {z | ValidShape m z}) := by
  let D : Set (ℝ × ShapeTrial) := univ ×ˢ {z | ValidShape m z}
  let t := fun y : ℝ × ShapeTrial ↦ y.2.2.2.2
  let u := fun y : ℝ × ShapeTrial ↦ y.1 - y.2.1
  have ht : Continuous t := by unfold t; fun_prop
  have hu : Continuous u := continuous_fst.sub continuous_snd.fst
  have ht' : MapsTo t D (Icc 0 m⁻¹) := fun _ hy ↦ hy.2.2.2.2
  intro z hz
  rcases lt_trichotomy z.1 z.2.1 with hlt | he | hgt
  · let v := fun y : ℝ × ShapeTrial ↦ y.2.1 - y.1
    have hv : Continuous v := continuous_snd.fst.sub continuous_fst
    have hs := h.side_usc (D := D) hz ht (hv.max continuous_const)
      continuous_snd.snd.fst ht' (fun _ _ ↦ le_max_right _ 0)
      (fun _ hy ↦ hy.2.1) (lt_max_of_lt_left (sub_pos.mpr hlt))
    apply UpperSemicontinuousWithinAt.congr_of_eventuallyEq hs hz
    filter_upwards [hv.continuousWithinAt.tendsto.eventually
      (lt_mem_nhds (show 0 < v z from sub_pos.mpr hlt))] with y hy
    have hy' : y.1 < y.2.1 := sub_pos.mp hy
    simp [v, t, shapeUnit, hy', not_lt.mpr hy'.le, max_eq_right (sub_nonpos.mpr hy'.le)]
  · intro b hb
    have ht0 := h.zero _ (ht' hz)
    dsimp [t] at ht0
    have hb' : 1 < b := by simpa [shapeUnit, he, ht0] using hb
    filter_upwards [self_mem_nhdsWithin] with y hy
    have hvalid : ValidShape m y.2 := hy.2
    dsimp only [shapeUnit]
    split
    · exact zero_lt_one.trans hb'
    · apply lt_of_le_of_lt _ hb'
      rw [← h.zero _ hvalid.2.2.2]
      exact h.decreasing _ hvalid.2.2.2 (show (0 : ℝ) ∈ Ici 0 from le_rfl)
        (add_nonneg (div_nonneg (le_max_right _ _) hvalid.2.1)
          (div_nonneg (le_max_right _ _) hvalid.1))
        (add_nonneg (div_nonneg (le_max_right _ _) hvalid.2.1)
          (div_nonneg (le_max_right _ _) hvalid.1))
  · have hs := h.side_usc (D := D) hz ht (hu.max continuous_const)
      continuous_snd.snd.snd.fst ht' (fun _ _ ↦ le_max_right _ 0)
      (fun _ hy ↦ hy.2.2.1) (lt_max_of_lt_left (sub_pos.mpr hgt))
    apply UpperSemicontinuousWithinAt.congr_of_eventuallyEq hs hz
    filter_upwards [hu.continuousWithinAt.tendsto.eventually
      (lt_mem_nhds (show 0 < u z from sub_pos.mpr hgt))] with y hy
    have hy' : y.2.1 < y.1 := sub_pos.mp hy
    simp [u, t, shapeUnit, hy', not_lt.mpr hy'.le, max_eq_right (sub_nonpos.mpr hy'.le)]

/-- Joint upper semicontinuity, including the join, zero widths and limiting shape. -/
theorem ShapeKernel.density_usc (h : ShapeKernel K m)
    (hp : ContinuousOn (shapePeak K) (Icc 0 m⁻¹))
    (hpos : ∀ t ∈ Icc 0 m⁻¹, 0 < shapePeak K t) :
    UpperSemicontinuousOn (Function.uncurry (shapeDensity K))
      (univ ×ˢ {z | ValidShape m z}) := by
  let D : Set (ℝ × ShapeTrial) := univ ×ˢ {z | ValidShape m z}
  let t := fun y : ℝ × ShapeTrial ↦ y.2.2.2.2
  let p := fun y : ℝ × ShapeTrial ↦ shapePeak K (t y) / (y.2.2.1 + y.2.2.2.1)
  have ht : Continuous t := by unfold t; fun_prop
  have ht' : MapsTo t D (Icc 0 m⁻¹) := fun _ hy ↦ hy.2.2.2.2
  have hp' : ContinuousOn p D :=
    (hp.comp ht.continuousOn ht').div
      (continuous_snd.snd.fst.add continuous_snd.snd.snd.fst).continuousOn
      (fun _ hy ↦ hy.2.2.2.1.ne')
  have hpos' (y) (hy : y ∈ D) : 0 < p y := div_pos (hpos _ (ht' hy)) hy.2.2.2.1
  have heq (y : ℝ × ShapeTrial) :
      Function.uncurry (shapeDensity K) y = p y * shapeUnit K y := by
    simp only [Function.uncurry, shapeDensity, shapeUnit, p, t]
    split <;> simp
  intro z hz b hb
  rw [heq, mul_comm, ← lt_div_iff₀ (hpos' z hz)] at hb
  obtain ⟨c, hc, hbc⟩ := exists_between hb
  have hc' : ContinuousWithinAt (fun y ↦ b / p y) D z :=
    continuousWithinAt_const.div (hp' z hz) (hpos' z hz).ne'
  filter_upwards [h.unit_usc z hz c hc, hc'.tendsto.eventually (lt_mem_nhds hbc),
    self_mem_nhdsWithin] with y hy hyc hyd
  rw [heq, mul_comm, ← lt_div_iff₀ (hpos' y hyd)]
  exact hy.trans hyc

end Asymptotics.ThinEdge
