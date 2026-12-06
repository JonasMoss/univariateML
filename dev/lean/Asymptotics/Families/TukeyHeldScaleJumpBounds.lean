module

public import Asymptotics.Families.TukeyHeldJumpEndpoints
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.TukeyLambdaRegular
open Threshold UnivariateML.LocScaleTukeyLambda

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- For held scale and shape the complete feasible location interval is
bounded by the two extremes; no likelihood stationarity is needed. -/
theorem held_scale_location_feasible_iff {m s l : ℝ} (hs : 0<s) (hl : 0<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (v : ℝ) :
    (∃ p : Fin n→ℝ, (v,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l s) ↔
      v∈Icc (sampleMax sample n ω-s/l) (sampleMin sample n ω+s/l) := by
  let x : Fin n→ℝ := fun i ↦ sample.obs i ω
  rw [sampleMin_eq_fin sample hn,sampleMax_eq_fin sample hn]
  constructor
  · rintro ⟨p,hp⟩
    have h := graph_bounds hl hs x hp
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn x).2
    obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn x).2
    constructor
    · rw [← hj]
      linarith only [(h j).2]
    · rw [← hi]
      linarith only [(h i).1]
  · intro hv
    apply ExistsUnique.exists ((held_positive_shape_scale_location_graph x hl hs v).mpr ?_)
    intro i
    apply abs_le.mpr
    exact ⟨by linarith only [hv.2,(UnivariateML.Endpoint.min_spec hn x).1 i],
      by linarith only [hv.1,(UnivariateML.Endpoint.max_spec hn x).1 i]⟩

/-- The n-scaled feasible location interval converges jointly to
the random interval with endpoints minus/plus independent exponentials.
This does not select a likelihood maximizer within the interval. -/
theorem held_scale_location_interval_limit {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*(sampleMax sample n ω-s/l-m),
       (n:ℝ)*(sampleMin sample n ω+s/l-m))) atTop id (fun _ ↦ P)
      (((expMeasure (1/s)).prod (expMeasure (1/s))).map (fun z : ℝ×ℝ ↦ (-z.2,z.1))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
  let f : ℝ×ℝ→ℝ×ℝ := fun z ↦ (-z.2,z.1)
  have hf : Continuous f := by unfold f; fun_prop
  let Q := ((expMeasure (1/s)).prod (expMeasure (1/s))).map f
  let : IsProbabilityMeasure Q := (Measure.isProbabilityMeasure_map_iff hf.measurable.aemeasurable).mpr inferInstance
  have h := (bounded_extreme_joint hs hl sample).continuous_comp hf
  have he (n : ℕ) : (f ∘ fun ω ↦ ((n:ℝ)*(sampleMin sample n ω-leftEdge m s l),
      (n:ℝ)*(rightEdge m s l-sampleMax sample n ω))) =ᵐ[P]
      (fun ω ↦ ((n:ℝ)*(sampleMax sample n ω-s/l-m),(n:ℝ)*(sampleMin sample n ω+s/l-m))) :=
    ae_of_all _ fun ω ↦ by
      apply Prod.ext <;> simp only [f,Function.comp_apply,Prod.fst,Prod.snd,rightEdge,leftEdge] <;> ring
  have H := h.congr he (ae_of_all _ fun _ ↦ rfl)
  refine ⟨H.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  simpa only [Measure.map_id,Function.comp_id] using H.tendsto

end Asymptotics.TukeyLambdaRegular
end
