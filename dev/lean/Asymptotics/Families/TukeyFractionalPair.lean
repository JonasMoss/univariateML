module

public import Asymptotics.Edge.FractionalPair
public import Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false

/-!
# The paired fractional Tukey scores

## Deviations

The scores are the centered inverse-distance terms at the two edges.
The remainder in the physical likelihood and the regular shape coordinate
are separate obligations.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular
open Endpoint Edge.Pair

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- At fractional Tukey truth the two compensated score tests at arbitrary
fixed displacements and levels have independent Poisson limits. -/
theorem subuniform_fractional_crossing_pair {l : ℝ} (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v a b : ℝ) :
    let r := Edge.scale 1 (1/l)
    let μ := law (subuniformParam l)
    Tendsto (fun n ↦ P.real {ω |
      (¬ Edge.feasible (r n) n (fun i ↦ s.obs i ω) u ∨
        a < Edge.score μ (1/l) (r n) n (fun i ↦ s.obs i ω) u) ∧
      (¬ Edge.feasible (r n) n (fun i ↦ 2-s.obs i ω) v ∨
        b < Edge.score μ (1/l) (r n) n (fun i ↦ 2-s.obs i ω) v)}) atTop
      (𝓝 ((poissonLaw (1/l)).real (poissonThresholdCrossing (1/l) u a) *
        (poissonLaw (1/l)).real (poissonThresholdCrossing (1/l) v b))) := by
  have hl' : 0 < l := by linarith
  have hα : 1 < 1/l := (lt_div_iff₀ hl').mpr (by linarith)
  have hα' : 1/l < 2 := (div_lt_iff₀ hl').mpr (by linarith)
  let := boundedCap_probability h1 (subuniformParam_cap hl' h1)
  let t : IIDSample P (law (subuniformParam l)) :=
    subuniform_reflect_law hl' h1 ▸ Threshold.mapSample s (fun x : ℝ ↦ 2-x) (by fun_prop)
  have ht (i : ℕ) (ω : Ω) : t.obs i ω = 2-s.obs i ω :=
    SupportEdge.transport_obs (subuniform_reflect_law hl' h1) _ i ω
  have h := subuniform_edge_law hl' h1
  have H := fractional_crossing_pair s s t (d:=id) (e:=fun x : ℝ ↦ 2-x)
    measurable_id (by fun_prop) (fun _ _ ↦ rfl) ht (w:=2) (by norm_num) (fun x ↦ by simp)
    h.1 h.2 hα hα' h.1 h.2 hα hα' u v a b
  simpa only [crossing,ht,Set.ofPred_and] using H

end Asymptotics.TukeyLambdaRegular

end
