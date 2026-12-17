module

public import Asymptotics.Families.NIGSideSelector
public import Asymptotics.Families.NIGSideImprove
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global attainment in the open NIG family at skew-Cauchy truth

Every maximizer on the positive-scale cone has the correct tilt sign
with high probability. The strict improvement of a side point then
places all winners in the open family. Its entire argmax set agrees
with that on the cone.

## Deviations

The statements allow ties. The cone is the finite parameter cone
including equality in the shape constraint, with strictly positive scale.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGSide
open NIGDistinctEscape (nigLog)
open Face

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem finite (hp : p ∈ domain) (s : IIDSample P (law p)) (U : Submodule ℝ V) :
    ∀ᶠ i in highProbability P, (∃ q, Wins s U false i.1 i.2 q) ∧
      ∀ q, Wins s U false i.1 i.2 q → 0 < q.2.1 ∧ |q.2.1| < q.1 := by
  have ho : IsOpen {q : Param | 0 < q.2.1} :=
    isOpen_lt continuous_const continuous_snd.fst
  obtain ⟨δ,hd,hd'⟩ := Metric.isOpen_iff.mp ho (point p 0) hp.1
  filter_upwards [attainment hp s U false, localize hp s hd,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hl hn
  refine ⟨hi,fun q hq ↦ ?_⟩
  have ht := hq.2 (point_mem hp U false)
  have ha : 0 < q.2.1 := hd' (Metric.mem_ball.mpr
    (hl q hq.1.1 hq.1.2.1 (ht.trans (le_add_of_nonneg_right zero_le_one))))
  exact ⟨ha,interior hn hq ha⟩

theorem finite_iff (hp : p ∈ domain) (s : IIDSample P (law p)) (U : Submodule ℝ V) :
    ∀ᶠ i in highProbability P, ∀ q, Wins s U false i.1 i.2 q ↔
      q ∈ feasible ∧ base q - p ∈ U ∧
        IsMaxOn (sampleLogLikelihood s nigLog i.1 i.2) {r ∈ feasible | base r - p ∈ U} q := by
  have hsub : {r ∈ feasible | base r - p ∈ U} ⊆ feasibleSet p U false :=
    fun _ h ↦ ⟨h.1.1,h.1.2.le,h.2,by simp⟩
  filter_upwards [finite hp s U] with i hi q
  constructor
  · intro hq
    exact ⟨⟨hq.1.1,(hi.2 q hq).2⟩,hq.1.2.2.1,hq.2.of_subset hsub⟩
  · rintro ⟨hq,hu,hm⟩
    obtain ⟨r,hr⟩ := hi.1
    have hr' : r ∈ {r ∈ feasible | base r - p ∈ U} :=
      ⟨⟨hr.1.1,(hi.2 r hr).2⟩,hr.1.2.2.1⟩
    exact ⟨hsub ⟨hq,hu⟩,isMaxOn_iff.mpr fun _ h ↦ (hr.2 h).trans (hm hr')⟩

end Asymptotics.NIGSide
