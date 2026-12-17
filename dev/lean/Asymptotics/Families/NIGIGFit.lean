module

public import Asymptotics.Families.NIGIGComparison
public import Asymptotics.Families.NIGIGApproxExist
public import Asymptotics.Local.OneBound
import Mathlib.Tactic

set_option linter.style.header false

/-! # A global projected Gaussian law at an inverse Gaussian truth

For actual finite fits within 1/n of the global supremum the chart
error equals the information projection of the unrestricted score
step up to an error tending to zero in probability. Such sequences
exist even for samples with no finite MLE.

## Deviations

The four coefficients are all free. The result concerns oriented
distances with a positive true rate. It does not assign exact branch
decisions to approximate maximizers.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGApprox
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGNoiseDecision

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t)) (m : EstimatorSequence Ω Param)
  (hm : Near s m)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

include hh ht hm

theorem approximation :
    TendstoInMeasure P (fun n ω ↦ scaled h t m n ω - projected s n ω) atTop (fun _ ↦ 0) := by
  let J := information h t
  let A := op J⁻¹
  let v : V := EuclideanSpace.single 3 1
  have hv : v ≠ 0 := by simp [v]
  have mom := scoreMoments hh ht
  have hinv (y : V) : op J (A y) = y := by
    unfold A
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp mom.posDef.isUnit), map_one]
    rfl
  have hb : BoundedInProbability P (projected s) :=
    boundedInProbability_of_limit ((mom.clt s).continuous_comp (continuous_fit J 3))
  refine Face.project_tendsto_of_relative (Face.matrixInformation mom.posDef)
    (b := fun n ω ↦ A (normalizedScore s (score h t) n ω)) (fun _ _ ↦ hinv _)
    (hinv v) (inverse_information_pos mom.posDef hv) (fun _ _ ↦ rfl) hb ?_
  intro R hR ε hε
  filter_upwards [comparison hh ht s m hm R hR ε hε] with i hi hi'
  exact ⟨by simpa [v,EuclideanSpace.inner_single_left] using (hi hi').1,
    (hi hi').2⟩

/-- The actual scaled fit converges jointly with the normalized score. -/
theorem joint :
    TendstoInDistribution (fun n ω ↦ (normalizedScore s (score h t) n ω,scaled h t m n ω))
      atTop (fun z ↦ (z,fit (information h t) 3 z)) (fun _ ↦ P)
      (multivariateGaussian 0 (information h t)) := by
  have hz := (scoreMoments hh ht).clt s
  have hu := hz.continuous_comp (continuous_id.prodMk (continuous_fit (information h t) 3))
  have he := approximation hh ht s m hm
  have hm' (n : ℕ) : AEMeasurable (fun ω ↦ scaled h t m n ω - projected s n ω) P :=
    (scaled_measurable h t m n).aemeasurable.sub (hu.forall_aemeasurable n).snd
  have hj := hu.prodMk_of_tendstoInMeasure_const _ _ _ he hm'
  have h := hj.continuous_comp (show Continuous (fun x : (V × V) × V ↦
    (x.1.1,x.2+x.1.2)) by fun_prop)
  exact h.congr (fun n ↦ ae_of_all _ fun ω ↦ by simp [projected])
    (ae_of_all _ fun z ↦ by simp)

theorem fit_limit :
    TendstoInDistribution (scaled h t m) atTop (fit (information h t) 3) (fun _ ↦ P)
      (multivariateGaussian 0 (information h t)) :=
  by
    have hl := (joint hh ht s m hm).continuous_comp continuous_snd
    exact hl

omit hm in
theorem exists_limit :
    ∃ e : EstimatorSequence Ω Param, Near s e ∧
      TendstoInDistribution (scaled h t e) atTop (fit (information h t) 3) (fun _ ↦ P)
        (multivariateGaussian 0 (information h t)) := by
  obtain ⟨e,he⟩ := exists_near s
  exact ⟨e,he,fit_limit hh ht s e he⟩

end Asymptotics.NIGIGApprox
