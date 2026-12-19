module
public import Asymptotics.Families.LeftLayerSmallSplice

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftLayerSmallJoint
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftGammaJointRace LeftLayerRace LeftLayerSmallSplice LeftLayerJoint
theorem splice_joint_of {E : Type*} [NormedAddCommGroup E] [SecondCountableTopology E]
    [MeasurableSpace E] [BorelSpace E] (F : ℕ→(ℕ→ℝ)→E) (G : (ℕ→ℝ)→E)
    (hF : ∀ n,Measurable (F n)) (hG : Measurable G)
    (B : ℕ→(ℕ→ℝ)→ℝ) (hBm : ∀ n,Measurable (B n))
    (hCLT : TendstoInDistribution B atTop id (fun _ ↦ stdExpSpace) (gaussianReal 0 1))
    (hBconv : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ B n (smallSplice n w)-B n (odd w)) atTop (𝓝 0))
    (hconv : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ F n (smallSplice n w)) atTop (𝓝 (G (even w)))) :
    TendstoInDistribution (fun n w ↦ (F n (smallSplice n w),B n (smallSplice n w)))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ (G z.1,z.2)) (fun _ ↦ stdExpSpace) LeftLayerJoint.jointLaw :=
  split_joint small_meas hF hG hBm hCLT hBconv hconv


#print axioms splice_joint_of
end Asymptotics.LeftLayerSmallJoint
