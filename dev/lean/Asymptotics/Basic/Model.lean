module

public import Mathlib.Probability.IdentDistrib
public import Mathlib.Probability.HasLaw
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.Probability.Distributions.Gaussian.Multivariate

set_option linter.style.header false

/-!
# Vocabulary for regular estimation

The parameter belongs to an open subset of a finite-dimensional Euclidean space.
Observations take values in an arbitrary measurable space. The observation law
is fixed at the true parameter; the sample and estimator live on the same
probability space. Limit laws may live on a separate canonical space.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics

/-- The law at the true parameter and an independent sample with that law. -/
structure IIDSample {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    (P : Measure Ω) (ν : Measure X) where
  obs : ℕ → Ω → X
  independent : iIndepFun obs P
  law : ∀ i, HasLaw (obs i) ν P

/-- A sequence of estimators with a measurable value for every sample size. -/
structure EstimatorSequence (Ω E : Type*) [MeasurableSpace Ω] [MeasurableSpace E] where
  estimate : ℕ → Ω → E
  measurable_estimate : ∀ n, Measurable (estimate n)

variable {Ω : Type*} [MeasurableSpace Ω]
variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E]

/-- Inference is local to an interior point of the parameter set. -/
structure InteriorPoint (E : Type*) [TopologicalSpace E] where
  domain : Set E
  isOpen_domain : IsOpen domain
  truth : E
  truth_mem : truth ∈ domain

/-- Convergence in probability at the true parameter. -/
@[expose] def Consistent (P : Measure Ω) (estimate : ℕ → Ω → E) (truth : E) : Prop :=
  TendstoInMeasure P estimate atTop (fun _ ↦ truth)

/-- Local coordinates on the root-sample-size scale. -/
@[expose] noncomputable def rootNError (estimate : ℕ → Ω → E) (truth : E) (n : ℕ) (ω : Ω) : E :=
  Real.sqrt (n : ℝ) • (estimate n ω - truth)

/-- The canonical Gaussian limit, specified directly by its covariance. -/
@[expose] def AsymptoticallyNormal {d : ℕ} (P : Measure Ω) [IsProbabilityMeasure P]
    (estimate : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (truth : EuclideanSpace ℝ (Fin d))
    (covariance : Matrix (Fin d) (Fin d) ℝ) : Prop :=
  TendstoInDistribution (rootNError estimate truth) atTop id (fun _ ↦ P)
    (multivariateGaussian 0 covariance)

/-- Regular efficiency expressed by the limiting inverse information covariance. -/
@[expose] noncomputable def Efficient {d : ℕ} (P : Measure Ω) [IsProbabilityMeasure P]
    (estimate : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (truth : EuclideanSpace ℝ (Fin d))
    (information : Matrix (Fin d) (Fin d) ℝ) : Prop :=
  information.PosDef ∧ AsymptoticallyNormal P estimate truth information⁻¹

theorem IIDSample.identDistrib {X : Type*} [MeasurableSpace X]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν) (i j : ℕ) :
    IdentDistrib (sample.obs i) (sample.obs j) P P :=
  ⟨(sample.law i).aemeasurable, (sample.law j).aemeasurable,
    (sample.law i).map_eq.trans (sample.law j).map_eq.symm⟩

/-- The summed log likelihood of the first `n` observations. -/
@[expose] def sampleLogLikelihood {X Θ : Type*} [MeasurableSpace X] {ν : Measure X} {P : Measure Ω}
    (sample : IIDSample P ν) (logDensity : X → Θ → ℝ) (n : ℕ) (ω : Ω) (θ : Θ) : ℝ :=
  ∑ i ∈ Finset.range n, logDensity (sample.obs i ω) θ

/-- The normalized sum in the asymptotic linear representation. -/
@[expose] noncomputable def normalizedScore {X : Type*} [MeasurableSpace X]
    {ν : Measure X} {P : Measure Ω} (sample : IIDSample P ν) (score : X → E) (n : ℕ) (ω : Ω) : E :=
  (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, score (sample.obs i ω)

/-- The same likelihood for a data vector indexed by `Fin n`. -/
@[expose] def finLogLikelihood {X Θ : Type*} {n : ℕ}
    (logDensity : X → Θ → ℝ) (data : Fin n → X) (θ : Θ) : ℝ :=
  ∑ i, logDensity (data i) θ

/-- The same normalized score for a data vector indexed by `Fin n`. -/
@[expose] noncomputable def finNormalizedScore {X : Type*} {n : ℕ}
    (score : X → E) (data : Fin n → X) : E :=
  (Real.sqrt (n : ℝ))⁻¹ • ∑ i, score (data i)

omit [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] in
theorem sampleLogLikelihood_eq_fin {X Θ : Type*} [MeasurableSpace X]
    {ν : Measure X} {P : Measure Ω} (sample : IIDSample P ν) (logDensity : X → Θ → ℝ)
    (n : ℕ) (ω : Ω) (θ : Θ) :
    sampleLogLikelihood sample logDensity n ω θ =
      finLogLikelihood logDensity (fun i : Fin n ↦ sample.obs i ω) θ :=
  (Fin.sum_univ_eq_sum_range (fun i ↦ logDensity (sample.obs i ω) θ) n).symm

omit [MeasurableSpace E] in
theorem normalizedScore_eq_fin {X : Type*} [MeasurableSpace X]
    {ν : Measure X} {P : Measure Ω} (sample : IIDSample P ν) (score : X → E)
    (n : ℕ) (ω : Ω) :
    normalizedScore sample score n ω = finNormalizedScore score (fun i : Fin n ↦ sample.obs i ω) :=
  congrArg ((Real.sqrt (n : ℝ))⁻¹ • ·)
    (Fin.sum_univ_eq_sum_range (fun i ↦ score (sample.obs i ω)) n).symm

/-- Failure of constrained maximization has probability tending to zero. -/
@[expose] def MaximizesInProbability {X Θ : Type*} [MeasurableSpace X] [MeasurableSpace Θ]
    {ν : Measure X} {P : Measure Ω} (sample : IIDSample P ν)
    (logDensity : X → Θ → ℝ) (domain : Set Θ) (m : EstimatorSequence Ω Θ) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω))}) atTop (𝓝 0)

theorem MaximizesInProbability.tendsto_failure_isMaxOn {X Θ : Type*}
    [MeasurableSpace X] [MeasurableSpace Θ] {ν : Measure X} {P : Measure Ω}
    {sample : IIDSample P ν} {logDensity : X → Θ → ℝ} {domain : Set Θ}
    {m : EstimatorSequence Ω Θ} (h : MaximizesInProbability sample logDensity domain m) :
    Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (sampleLogLikelihood sample logDensity n ω)
      domain (m.estimate n ω)}) atTop (𝓝 0) :=
  tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
    (Eventually.of_forall fun _ ↦ measure_mono fun _ hf hg ↦ hf hg.2)

/-- Sample mean of an observable, with the empty mean set to zero. -/
@[expose] noncomputable def empiricalMean {Ω X F : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] [AddCommMonoid F] [SMul ℝ F] {P : Measure Ω} {ν : Measure X}
    (sample : IIDSample P ν) (f : X → F) (n : ℕ) (ω : Ω) : F :=
  (n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, f (sample.obs i ω)

end Asymptotics

end
