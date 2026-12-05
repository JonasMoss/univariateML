module

public import Asymptotics.Threshold.Uniform
public import UnivariateML.Family.AE10TukeyLambda
public import UnivariateML.Family.AE1TukeyLambda
import all UnivariateML.Family.Endpoint
import all UnivariateML.Family.AE10TukeyLambda
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.TukeyUniformSingular

open Threshold UnivariateML.Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- At a uniform truth with held scale, every positive sample size has
exactly shape one and the closed location interval as its maximizing set. -/
theorem held_scale_argmax {m s : ℝ} (hs : 0 < s)
    (sample : IIDSample P (uniformLaw (m-s) (m+s))) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ l a : ℝ,
      (∃ p : Fin n → ℝ, (l,a,p) ∈ UnivariateML.TLHeldScale.fittedGraph
          (fun i : Fin n ↦ sample.obs i ω) s ∧
        IsMaxOn (UnivariateML.TLHeldScale.fittedLikelihood s)
          (UnivariateML.TLHeldScale.fittedGraph (fun i : Fin n ↦ sample.obs i ω) s)
          (l,a,p)) ↔
      l = 1 ∧ a ∈ Icc (sampleMax sample n ω-s) (sampleMin sample n ω+s) := by
  have hsupp : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω ∈ Ioo (m-s) (m+s) := by
    apply ae_all_iff.mpr
    intro i
    have hz : (uniformLaw (m-s) (m+s)) (Ioo (m-s) (m+s))ᶜ = 0 := by
      rw [uniformLaw, smul_apply, Measure.restrict_apply measurableSet_Ioo.compl,
        compl_inter_self, measure_empty, smul_zero]
    change P {ω | sample.obs i ω ∉ Ioo (m-s) (m+s)} = 0
    rw [← (sample.law i).map_eq, Measure.map_apply_of_aemeasurable
      (sample.law i).aemeasurable measurableSet_Ioo.compl] at hz
    exact hz
  filter_upwards [hsupp] with ω hω
  intro n hn l a
  let x : Fin n → ℝ := fun i ↦ sample.obs i ω
  rw [UnivariateML.AE10TukeyLambda.held_scale_uniform hn x hs
    ⟨m,fun i ↦ abs_le.mpr ⟨by linarith [(hω i).1],by linarith [(hω i).2]⟩⟩]
  rw [sampleMax_eq_fin sample hn ω,sampleMin_eq_fin sample hn ω]
  constructor
  · rintro ⟨hl,ha⟩
    obtain ⟨i,hi⟩ := max_spec hn x |>.2
    obtain ⟨j,hj⟩ := min_spec hn x |>.2
    exact ⟨hl,⟨by linarith [(abs_le.mp (ha i)).2],by linarith [(abs_le.mp (ha j)).1]⟩⟩
  · rintro ⟨hl,ha⟩
    refine ⟨hl,fun i ↦ abs_le.mpr ⟨?_,?_⟩⟩
    · linarith [ha.2,(min_spec hn x).1 i]
    · linarith [ha.1,(max_spec hn x).1 i]

/-- The two inward errors of the maximizing location interval converge
jointly to independent exponentials. This describes the set, without
choosing an arbitrary maximizing location. -/
theorem held_scale_interval_limit {m s : ℝ} (hs : 0 < s)
    (sample : IIDSample P (uniformLaw (m-s) (m+s))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*s by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*(sampleMin sample n ω+s-m), (n:ℝ)*(m-(sampleMax sample n ω-s))))
      atTop id (fun _ ↦ P) ((expMeasure (1/(2*s))).prod (expMeasure (1/(2*s)))) := by
  let : IsProbabilityMeasure (expMeasure (1/(2*s))) := isProbabilityMeasure_expMeasure (one_div_pos.mpr (by positivity))
  have hw : m-s < m+s := by linarith
  have h := uniform_joint_limit hw sample
  dsimp only at h ⊢
  simp only [show m+s-(m-s)=2*s by ring] at h
  apply h.congr
  · intro n
    exact ae_of_all _ fun ω ↦ Prod.ext (by ring) (by ring)
  · exact ae_of_all _ fun _ ↦ rfl

/-- For either held uniform shape, the exact location argmax is the
intersection of the support intervals, with effective radius s/l. -/
theorem held_shape_scale_argmax {m s l : ℝ} (hs : 0 < s)
    (hl : l = 1 ∨ l = 2)
    (sample : IIDSample P (uniformLaw (m-s/l) (m+s/l))) :
    ∀ n : ℕ, 0 < n → ∀ ω a,
      (∃ p : Fin n → ℝ, (a,p) ∈ UnivariateML.LocScaleTukeyLambda.heldScaleGraph
          (fun i : Fin n ↦ sample.obs i ω) l s ∧
        IsMaxOn (UnivariateML.LocScaleTukeyLambda.graphLikelihood l s)
          (UnivariateML.LocScaleTukeyLambda.heldScaleGraph
            (fun i : Fin n ↦ sample.obs i ω) l s) (a,p)) ↔
      a ∈ Icc (sampleMax sample n ω-s/l) (sampleMin sample n ω+s/l) := by
  intro n hn ω a
  let x : Fin n → ℝ := fun i ↦ sample.obs i ω
  rw [UnivariateML.AE1TukeyLambda.held_uniform_shape_scale_locations x hl hs a,
    sampleMax_eq_fin sample hn ω,sampleMin_eq_fin sample hn ω]
  constructor
  · intro h
    obtain ⟨i,hi⟩ := (max_spec hn x).2
    obtain ⟨j,hj⟩ := (min_spec hn x).2
    exact ⟨by simpa [hi] using (h i).1,by simpa [hj] using (h j).2⟩
  · intro h i
    exact ⟨by linarith [h.1,(max_spec hn x).1 i],
      by linarith [h.2,(min_spec hn x).1 i]⟩

end Asymptotics.TukeyUniformSingular
end
