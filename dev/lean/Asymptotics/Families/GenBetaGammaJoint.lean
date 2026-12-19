module

public import Asymptotics.Basic.ScoreCovariance

public import Asymptotics.Families.GenBetaGammaWindow

set_option linter.style.header false

/-! # Projected Gaussian fits and fourth-root physical errors

A common Gaussian score drives both projections, both negative gains
and the physical estimates. The limit uses the same cones for every
positive window radius.

## Deviations

The window theorem takes consistent maximizers as input. All coordinates
are expressed on the log-distance scale.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open GenBetaGammaScore (V raw score information)
open GenBetaGammaFaceChart (correction)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

open GenBetaGammaScore (scoreMoments)
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) (information q r)

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "L" => ell q r
local notation "S" => score q r

local notation "Q" => multivariateGaussian 0 (information q r)
variable {s : IIDSample P (gammaMeasure q r)} {m a : EstimatorSequence Ω V} {held restricted : Bool}

def projection (held restricted : Bool) (H : Information J) (z : V) : V :=
  argmax (cone_closed held restricted) (by simp [cone]) H z

def optimum (held restricted : Bool) (H : Information J) (z : V) :=
  let v := projection held restricted H z
  (v, criterion J z v)

theorem conePair_eq (held restricted : Bool) {R : ℝ} (hR : 0 < R)
    (H : Information J) (z : V) :
    conePair (window held restricted R) (window_zero hR) H z = optimum held restricted H z := by
  have ht := window_tangent held restricted hR
  have hs := argmax_spec isClosed_closure (zero_mem_tangent _ _
    (window_zero (held := held) (restricted := restricted) hR)) H z
  have hs' := argmax_spec (cone_closed held restricted) (by simp [cone]) H z
  have ha := argmax_unique (cone_convex held restricted) H
    (show _ ∈ cone held restricted by rw [← ht]; exact hs.1) hs'.1 (by rw [← ht]; exact hs.2) hs'.2
  exact congrArg (fun v ↦ (v, criterion J z v)) ha

def joint (s : IIDSample P μ) (m a : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  (normalizedScore s S n ω, fitPair s L 0 m n ω, fitPair s L 0 a n ω)

def limit (held : Bool) (H : Information J) (z : V) :=
  (z, optimum held false H z, optimum held true H z)

def report (s : IIDSample P μ) (m a : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  (joint s m a n ω, physical q m n ω)

def reportedLimit (held : Bool) (H : Information J) (z : V) :=
  (limit held H z, physicalLimit q (projection held false H z))

theorem joint_law (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) {R : ℝ} (hR : 0 < R)
    (hm : MaximizesInProbability s L (window held false R) m)
    (ha : MaximizesInProbability s L (window held true R) a)
    (hmc : Consistent P m.estimate 0) (hac : Consistent P a.estimate 0) :
    TendstoInDistribution (joint s m a) atTop
      (limit held (Chaining.faceInformation (scoreMoments hq hr h₁).posDef))
        (fun _ ↦ P) Q := by
  let H := Chaining.faceInformation (scoreMoments hq hr h₁).posDef
  have hs := ScoreMoments.clt (scoreMoments hq hr h₁) s
  have hj := peeling_nested (window_convex held false R) (window_convex held true R)
    (window_sub held R) (window_zero hR) (window_zero hR) H hs
    (peeling hq hr h₁ s (window_space _ _ _)) m a hm ha hmc hac
  have hmeas : ∀ b : EstimatorSequence Ω V, ∀ n,
      AEMeasurable (fun ω ↦ sampleLogLikelihood s L n ω (b.estimate n ω)) P := by
    intro b n
    unfold sampleLogLikelihood
    apply Finset.aemeasurable_fun_sum
    intro i _
    have hi := (ell_joint hq hr).comp_aemeasurable
      ((s.law i).aemeasurable.prodMk (b.measurable_estimate n).aemeasurable)
    exact hi
  have hzero (n : ℕ) : AEMeasurable (fun ω ↦ sampleLogLikelihood s L n ω 0) P := by
    simp [sampleLogLikelihood, ell_zero hq hr]
  simpa only [conePair_eq _ _ hR, id_eq] using! hj hmeas hzero

theorem window_law (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) {R : ℝ} (hR : 0 < R)
    (hm : MaximizesInProbability s L (window held false R) m)
    (ha : MaximizesInProbability s L (window held true R) a)
    (hmc : Consistent P m.estimate 0) (hac : Consistent P a.estimate 0) :
    TendstoInDistribution (report s m a) atTop
      (reportedLimit held (Chaining.faceInformation (scoreMoments hq hr h₁).posDef))
        (fun _ ↦ P) Q := by
  have ht := joint_law hq hr h₁ hR hm ha hmc hac
  exact joint_physical (m := m) q ht (f := fun y ↦ y.2.1.1) (by fun_prop) (fun _ _ ↦ rfl)

end
end Asymptotics.GenBetaGamma
end
