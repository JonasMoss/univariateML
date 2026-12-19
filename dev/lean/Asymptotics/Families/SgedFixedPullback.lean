module
public import Asymptotics.Families.SgedFixedShapeJoint
public import Asymptotics.Chaining.TailShellPullback
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real Asymptotics.Chaining
open scoped ENNReal NNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law)
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem fixed_residual_integrable {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) (h : V) :
    Integrable (shellResidual (fixedCriterion p) (fixedScore p) (fixedTruth p) h) (law p) := by
  let := probability hp
  have hL := halfDelta_integrable hp hv1 true (h 0)
  have hR := halfDelta_integrable hp hv1 false (h 0)
  have hSL := (sideScore_memLp hp hv true).integrable (by norm_num)
  have hSR := (sideScore_memLp hp hv false).integrable (by norm_num)
  change Integrable (fun x ↦ shellResidual (fixedCriterion p) (fixedScore p) (fixedTruth p) h x) (law p)
  simp_rw [fixed_residual_eq]
  exact ((((integrable_const _).add (hL.sub (hSL.mul_const _))).add (hR.sub (hSR.mul_const _))).add
    (hL.const_mul _)).add (hR.const_mul _)

theorem fixed_pullback_consistent {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    (t : InteriorPoint F) (f : F → V) (g : V → F)
    (hf : Measurable f) (hdom : MapsTo f t.domain fixedRateDomain)
    (ht : f t.truth=fixedTruth p) (hg : ∀ u∈t.domain, g (f u)=u)
    (hgc : ContinuousAt g (fixedTruth p))
    (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x u ↦ fixedCriterion p x (f u)) t.domain m) :
    Consistent P m.estimate t.truth := by
  let mf : EstimatorSequence Ω V := ⟨fun n ↦ f ∘ m.estimate n,fun n ↦ hf.comp (m.measurable_estimate n)⟩
  let D := f '' t.domain
  have hD : D⊆fixedRateDomain := by
    rintro _ ⟨u,hu,rfl⟩
    exact hdom hu
  have htD : fixedTruth p∈D := ⟨t.truth,t.truth_mem,ht⟩
  have hmf : MaximizesInProbability sample (fixedCriterion p) D mf := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    refine ⟨⟨_,hgood.1,rfl⟩,?_⟩
    rintro _ ⟨u,hu,rfl⟩
    exact hgood.2 hu
  have hc := fixed_rate_consistent hp sample hD htD mf hmf
  have h' := consistent_map hc hgc
  have htt : g (fixedTruth p)=t.truth := ht ▸ hg _ t.truth_mem
  have hbad : Tendsto (fun n ↦ P {w | m.estimate n w∉t.domain}) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono (by intro w hw hfit;exact hw hfit.1))
  rw [tendstoInMeasure_iff_dist] at h'
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  have h := (h' ε hε).add hbad
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using h)
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply (measure_mono (s := {w | ε≤dist (m.estimate n w) t.truth})
    (t := {w | ε≤dist (g (mf.estimate n w)) (g (fixedTruth p))}∪
      {w | m.estimate n w∉t.domain}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_cases hfit : m.estimate n w∈t.domain
  · left
    change ε≤dist (g (f (m.estimate n w))) (g (fixedTruth p))
    rwa [hg _ hfit,htt]
  · exact Or.inr hfit

theorem fixed_pullback_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (sample : IIDSample P (law p)) (t : InteriorPoint F)
    (f : F → V) (g : V → F) (A : F →L[ℝ] V)
    (hf : Measurable f) (hdom : MapsTo f t.domain fixedRateDomain)
    (ht : f t.truth=fixedTruth p) (hg : ∀ u∈t.domain, g (f u)=u)
    (hgc : ContinuousAt g (fixedTruth p))
    (hder : HasFDerivAt f A t.truth) (hA : Function.Injective A)
    (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x u ↦ fixedCriterion p x (f u)) t.domain m) :
    Consistent P m.estimate t.truth ∧ Efficient P m.estimate t.truth (Held.information A (fixedInformation p)) := by
  let := probability hp
  obtain ⟨H,hTail⟩ := fixed_shell_witness hp hv hv1 sample
  have hs := fixedScore_moments hp hv
  obtain ⟨H',hPeel⟩ := pullback_peeling H hs (Held.matrixEquiv_operator _) sample hTail
    (fun h _ ↦ fixed_residual_integrable hp hv hv1 h) t f A hA ht hder
  exact (H'.efficient_mle_limit sample hPeel m _ (Held.scoreMoments_restrict hs A hA)
    (Held.matrixEquiv_operator _) (fixed_pullback_consistent hp sample t f g hf hdom ht hg hgc m hm) hm).2
end Asymptotics.SgedSubunit
end
