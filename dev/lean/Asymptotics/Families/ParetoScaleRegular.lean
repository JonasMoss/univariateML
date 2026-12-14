module

public import Asymptotics.Families.ParetoScaleBasic
public import Asymptotics.Families.ParetoClanJointLimit

set_option linter.style.header false

/-!
# Joint regular law for a Pareto threshold and scale

A consistent global near maximizer restricts to any sufficiently small
neighbourhood in the free coordinates. In log excess observations the
physical likelihood then agrees with the regular moving-support slice.
The free coordinates in order are the lower endpoint and physical scale.

## Deviations

The lower exponent exceeds two. Shapes are fixed at truth. The transfer
uses consistency as an explicit input and allows total log likelihood
loss tending to zero in probability.
-/

public section
open Set Filter Topology MeasureTheory Real

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- A consistent near maximizer in a continuous chart is a near maximizer
on every neighbourhood of the charted truth covered by the original domain.
One null set for the likelihood identities suffices for all trials. -/
theorem NearMaximum.restrict_chart_of_consistent
    {X Y : Type*} [MeasurableSpace X] [MeasurableSpace Y]
    [NormedAddCommGroup X] [TopologicalSpace Y]
    {F : ℕ → Ω → X → EReal} {G : ℕ → Ω → Y → EReal}
    {D : Set X} {K : Set Y} {x : X} {m : EstimatorSequence Ω X}
    {u : EstimatorSequence Ω Y} {r : ℕ → Ω → ℝ}
    (hm : NearMaximum P F D m r) (hc : Consistent P m.estimate x)
    {v : X → Y} (hv : ContinuousAt v x) (ht : v x ∈ interior K)
    (hK : K ⊆ v '' D) (hu : ∀ n ω, u.estimate n ω = v (m.estimate n ω))
    (he : ∀ᵐ ω ∂P, ∀ n z, F n ω z = G n ω (v z)) :
    NearMaximum P G K u r := by
  obtain ⟨a, ha, hsub⟩ := Metric.mem_nhds_iff.mp
    (hv.preimage_mem_nhds (mem_interior_iff_mem_nhds.mp ht))
  have h := hm.congr_ae (g := fun n ω z ↦ G n ω (v z))
    (he.mono fun ω hw n ↦ funext (hw n))
  unfold NearMaximum at h
  have hb := h.add (tendstoInMeasure_iff_dist.mp hc a ha)
  rw [zero_add] at hb
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hb
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hbad
  by_contra hno
  simp only [mem_union, mem_ofPred_eq, not_or, not_not, not_le] at hno
  apply hbad
  rw [hu]
  refine ⟨hsub (Metric.mem_ball.mpr hno.2), ?_⟩
  intro y hy
  obtain ⟨z, hz, rfl⟩ := hK hy
  exact hno.1.2 z hz

namespace ParetoClanJoint

/-- Any consistent physical near fit can use the compact Gaussian theorem
if the chart covers the regular ball and represents the physical criterion
in log excess observations. The coordinate embedding selects the free block. -/
theorem regular_slice_of_consistent [IsProbabilityMeasure P]
    {X : Type*} [NormedAddCommGroup X] [MeasurableSpace X] [OpensMeasurableSpace X]
    {p : GB2.Parameter} (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1) (t : ℝ)
    {k : ℕ} (e : Fin k ↪ Fin 5) (v : X → EuclideanSpace ℝ (Fin k)) (hv : Continuous v)
    {x : X} {D : Set X} {L : ℝ → X → EReal}
    (hx : v x = Held.freeTruth e (report t p))
    (hD : Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp ha t) ⊆ v '' D)
    (hL : ∀ y z, fitLog t y (freeChart t p e (v z)) = L (t + exp y) z)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω X) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s L) D m slack)
    (hc : Consistent P m.estimate x) :
    Efficient P (fun n ω ↦ v (m.estimate n ω)) (v x)
      ((information p).submatrix e e) := by
  have hf : Measurable (fun y : ℝ ↦ t + exp y) := by fun_prop
  have hg : Measurable (fun z : ℝ ↦ log (z - t)) := by fun_prop
  obtain ⟨r, hr⟩ := IIDSample.lift_map (ν := GB2.law p) hf hg
    (by intro y; simp) (ParetoClanMoving.law_eq_map _ _ _ _ _) s
  obtain ⟨K, hK, hKD, ht⟩ := exists_compact_slice hp ha t e
  let u : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)) :=
    ⟨fun n ω ↦ v (m.estimate n ω), fun n ↦ hv.measurable.comp (m.measurable_estimate n)⟩
  let G (y : ℝ) (z : EuclideanSpace ℝ (Fin k)) := fitLog t y (freeChart t p e z)
  have hm' : NearMaximum P (extendedTotal r G) K u slack := by
    apply hm.restrict_chart_of_consistent hc hv.continuousAt
      (by rwa [hx]) (hKD.trans hD) (fun _ _ ↦ rfl)
    filter_upwards [hr] with ω hw
    intro n z
    apply Finset.sum_congr rfl
    intro i _
    rw [← hw i]
    exact (hL (r.obs i ω) z).symm
  rw [hx]
  exact (compact_slice_limit hp ha t e r hK hKD ht u slack hs0 hs hm').2.1

end ParetoClanJoint

namespace ParetoScaleGlobal

open ParetoClanJoint

local notation "V" => GB2.Parameter
local notation "U" => EuclideanSpace ℝ (Fin 2)

/-- Threshold and physical scale in the full joint information matrix. -/
@[expose] def jointCoords : Fin 2 ↪ Fin 5 :=
  ⟨![0, 4], by intro i j; fin_cases i <;> fin_cases j <;> decide⟩

@[expose] def jointVector (z : ℝ × ℝ) : U := !₂[z.1, z.2]

private theorem jointVector_continuous : Continuous jointVector := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact continuous_snd

private theorem jointVector_truth (t : ℝ) (p : V) :
    jointVector (t, p 3) = Held.freeTruth jointCoords (report t p) := by
  ext i
  fin_cases i <;> rfl

private theorem param_joint (t : ℝ) (p : V) (z : U) :
    param (freeChart t p jointCoords z) = (z 0, params p (z 1)) := by
  apply Prod.ext
  · exact Held.chart_free jointCoords (report t p) z 0
  · ext i
    fin_cases i
    · exact Held.chart_held jointCoords (report t p) z (i := 1)
        (by rintro ⟨j, hj⟩; fin_cases j <;> contradiction)
    · exact Held.chart_held jointCoords (report t p) z (i := 2)
        (by rintro ⟨j, hj⟩; fin_cases j <;> contradiction)
    · exact Held.chart_held jointCoords (report t p) z (i := 3)
        (by rintro ⟨j, hj⟩; fin_cases j <;> contradiction)
    · exact Held.chart_free jointCoords (report t p) z 1

private theorem fitLog_joint (t y : ℝ) (p : V) (z : ℝ × ℝ) :
    fitLog t y (freeChart t p jointCoords (jointVector z)) =
      criterion p (t + exp y) z := by
  rw [fitLog_eq, param_joint]
  rfl

private theorem regular_slice_region {p : V} (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) : Metric.closedBall (Held.freeTruth jointCoords (report t p)) (regularRadius hp ha t)
      ⊆ jointVector '' region := by
  intro z hz
  have h : freeChart t p jointCoords z ∈ domain := by
    apply (regularRadius_spec hp ha t).2.1
    rw [Metric.mem_closedBall, ← freeChart_truth t p jointCoords,
      (freeChart_isometry t p jointCoords).dist_eq]
    exact Metric.mem_closedBall.mp hz
  have hd := param_domain h
  rw [param_joint] at hd
  exact ⟨(z 0, z 1), hd.1.2.2.2, by ext i; fin_cases i <;> rfl⟩

/-- Regular joint asymptotics in the two physical free coordinates.
Any consistent global near maximizer has the inverse-information limit. -/
theorem regular_near_of_consistent [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1) (t : ℝ)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) region m slack)
    (hc : Consistent P m.estimate (t, p 3)) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p 3))
      ((information p).submatrix jointCoords jointCoords) :=
  regular_slice_of_consistent hp ha t jointCoords jointVector jointVector_continuous
    (jointVector_truth t p) (regular_slice_region hp ha t) (fun y ↦ fitLog_joint t y p)
    s m slack hs0 hs hm hc

end ParetoScaleGlobal
end Asymptotics
end
