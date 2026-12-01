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

open MeasureTheory ProbabilityTheory Filter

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

end Asymptotics

end
