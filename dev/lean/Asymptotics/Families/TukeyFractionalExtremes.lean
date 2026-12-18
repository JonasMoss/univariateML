module

public import Asymptotics.Families.TukeyFractionalProbes
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.General
import all Asymptotics.Edge.TwoEndpoint
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyFractionalPhysical
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyShapeTransfer
public import Asymptotics.Threshold.Extreme
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The nearest points of the two limiting Poisson processes

Binary tests at rational inward shifts bracket the scaled minimum
on each side. These tests can be interleaved with the likelihoods.

## Deviations

The first point is identified on the almost sure event of a positive
finite clearance.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.TwoEndpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Fractional
open Asymptotics.TukeyLambdaRegular.Fractional
attribute [local instance] poissonLaw_probability
variable {k n : ℕ} {e : Fin k ↪ Fin 3} {l : ℝ} {p : V}

open Edge.Window
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open Classical in
def firstPoint (α : ℝ) (w : PoissonSpace) :=
  ⨆ q : ℚ, if poissonFeasible α w (-(q:ℝ)) then (q:ℝ) else 0

theorem firstPoint_measurable (α : ℝ) : Measurable (firstPoint α) := by
  unfold firstPoint
  exact Measurable.iSup fun q ↦ Measurable.ite (measurableSet_poissonFeasible α _)
    measurable_const measurable_const

theorem firstPoint_eq {α : ℝ} {w : PoissonSpace} (h : PoissonContrast α w) :
    0 < firstPoint α w ∧ ∀ v, poissonFeasible α w v ↔ -firstPoint α w < v := by
  classical
  obtain ⟨b,hb,hf⟩ := h.clearance
  suffices he : firstPoint α w = b by rw [he]; exact ⟨hb,hf⟩
  let f := fun q : ℚ ↦ if poissonFeasible α w (-(q:ℝ)) then (q:ℝ) else 0
  have hle (q : ℚ) : f q ≤ b := by
    unfold f
    rw [hf]
    split <;> linarith
  refine le_antisymm (ciSup_le hle) ?_
  by_contra! hh
  obtain ⟨q,hq,hq'⟩ := exists_rat_btwn hh
  have hu : f q ≤ firstPoint α w :=
    le_ciSup (show BddAbove (range f) from ⟨b,forall_mem_range.mpr hle⟩) q
  rw [show f q = (q:ℝ) by unfold f; rw [ite_eq_left ((hf _).mpr (by linarith))]] at hu
  exact hq.not_ge hu

open Classical in
def mark (α : ℝ) (w : PoissonSpace) (q : ℚ) : ℝ :=
  if poissonFeasible α w (-(q:ℝ)) then 1 else 0

open Classical in
def sampleMark {ν : Measure ℝ} (s : IIDSample P ν) (l : ℝ) (n : ℕ) (ω : Ω) (q : ℚ) : ℝ :=
  if Edge.feasible (rate l n) n (fun i ↦ s.obs i ω) (-(q:ℝ)) then 1 else 0

omit [IsProbabilityMeasure P] in
private theorem feasible_iff {ν : Measure ℝ} (s : IIDSample P ν) (h0 : 0 < l)
    (hn : 0 < n) (ω : Ω) (q : ℚ) :
    Edge.feasible (rate l n) n (fun i ↦ s.obs i ω) (-(q:ℝ)) ↔
      (q:ℝ) < rate l n * Threshold.sampleMin s n ω := by
  rw [← div_lt_iff₀' (rate_pos h0 hn),Threshold.lt_sampleMin_iff s hn]
  simp only [Edge.feasible,div_lt_iff₀' (rate_pos h0 hn),← sub_eq_add_neg,sub_pos]

omit [IsProbabilityMeasure P] in
theorem minimum_limit {ν : Measure ℝ} (s : IIDSample P ν) (h0 : 0 < l)
    {w : PoissonSpace} (hw : PoissonContrast (1 / l) w)
    {N : ℕ → ℕ} {ω : ℕ → Ω} (hn : ∀ j, 0 < N j)
    (ht : ∀ q : ℚ, Tendsto (fun j ↦ sampleMark s l (N j) (ω j) q) atTop (𝓝 (mark (1/l) w q))) :
    Tendsto (fun j ↦ rate l (N j) * Threshold.sampleMin s (N j) (ω j))
      atTop (𝓝 (firstPoint (1/l) w)) := by
  classical
  have hf := (firstPoint_eq hw).2
  rw [tendsto_order]
  constructor
  · intro b hb
    obtain ⟨q,hq,hq'⟩ := exists_rat_btwn hb
    have h := ht q
    rw [mark,ite_eq_left ((hf _).mpr (by linarith))] at h
    filter_upwards [h.eventually (lt_mem_nhds zero_lt_one)] with j hj
    apply hq.trans
    apply (feasible_iff s h0 (hn j) _ _).mp
    by_contra hh
    simp [sampleMark,hh] at hj
  · intro b hb
    obtain ⟨q,hq,hq'⟩ := exists_rat_btwn hb
    have h := ht q
    rw [mark,ite_eq_right (show ¬poissonFeasible (1/l) w (-(q:ℝ)) by rw [hf]; linarith)] at h
    filter_upwards [h.eventually (gt_mem_nhds zero_lt_one)] with j hj
    apply lt_of_le_of_lt _ hq'
    apply le_of_not_gt
    intro hh
    have hh' := (feasible_iff s h0 (hn j) _ _).mpr hh
    simp [sampleMark,hh'] at hj

omit [IsProbabilityMeasure P] in
theorem read_marks (h0 : 0 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l)))
    (t : ℕ → plane e) {w : Space} {N : ℕ → ℕ} {ω : ℕ → Ω}
    (hv : ∀ i, Tendsto (fun j ↦ obsAt h0 h1 s t (N j) (ω j) i) atTop (𝓝 (limAt h0 t w i))) :
    (∀ q : ℚ, Tendsto (fun j ↦ sampleMark s l (N j) (ω j) q) atTop (𝓝 (mark (1/l) w.1 q))) ∧
    (∀ q : ℚ, Tendsto (fun j ↦ sampleMark (subuniformReflectedSample h0 h1 s)
      l (N j) (ω j) q) atTop (𝓝 (mark (1/l) w.2.1 q))) := by
  classical
  constructor
  · intro q
    by_cases H : poissonFeasible (1/l) w.1 (-(q:ℝ)) <;>
      simpa only [H,↓reduceIte,obsAt,limAt,readAt,sample_eq,limitRecord,pointAt,apply_ite Prod.fst,
      Prod.fst_zero,sampleMark,mark,rate] using! hv (.inr (.inl q))
  · intro q
    by_cases H : poissonFeasible (1/l) w.2.1 (-(q:ℝ)) <;>
      simpa only [H,↓reduceIte,obsAt,limAt,readAt,sample_eq,limitRecord,pointAt,apply_ite Prod.fst,
      Prod.fst_zero,sampleMark,mark,rate] using! hv (.inr (.inr q))

end Asymptotics.TukeyLambdaRegular.Joint.Fractional
