module

public import Asymptotics.Families.GenBetaGammaGlobal
public import Asymptotics.Families.GenBetaGammaAxis
public import Asymptotics.Families.GenBetaGammaGaussian

set_option linter.style.header false

/-! # The half chi-square law in both upper-shape masks

Twice the log gain is driven by the positive part of the efficient
power score. The full and gamma fits optimize the same nuisance model.

## Deviations

The statistic uses a total likelihood ratio on exceptional samples.
The identity with the physical log gain holds with high probability.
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

local notation "F" => trialLog q r

variable {w : V}

def gainMap (x : (V × (V × ℝ) × V × ℝ) × ℝ × ℝ) := 2 * (x.1.2.2.2 - x.1.2.1.2)

def gain (s : IIDSample P μ) (m a : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  gainMap (report s m a n ω)

omit [IsProbabilityMeasure P] in
theorem gain_eq (hq : 0 < q) (hr : 0 < r)
    (hm : MaximizesInProbability s F (domain q r held false) m)
    (ha : MaximizesInProbability s F (domain q r held true) a) :
    ∀ᶠ i in highProbability P, gain s m a i.1 i.2 =
      2 * (sampleLogLikelihood s F i.1 i.2 (m.estimate i.1 i.2) -
        sampleLogLikelihood s F i.1 i.2 (a.estimate i.1 i.2)) := by
  have he := sample_eq hq hr s
  have he' : ∀ᶠ i in highProbability P, ∀ n h, h ∈ trialDomain q r →
      sampleLogLikelihood s L n i.2 h = sampleLogLikelihood s F n i.2 h -
        ∑ j ∈ Finset.range n, log (gammaPDFReal q r (s.obs j i.2)) :=
    highProbability_iff.mpr (tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp he).symm)
  filter_upwards [he', wins_iff.mp hm, wins_iff.mp ha] with i hi hu hv
  simp only [gain, gainMap, report, joint, fitPair, hi _ _ hu.1.1, hi _ _ hv.1.1]
  ring

theorem gain_law (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (hm : MaximizesInProbability s F (domain q r held false) m)
    (ha : MaximizesInProbability s F (domain q r held true) a) :
    TendstoInDistribution (gain s m a) atTop id (fun _ ↦ P) FaceHessianCommon.chiBarLaw := by
  let H := Chaining.faceInformation (scoreMoments hq hr h₁).posDef
  obtain ⟨w, hw, hh, hj, ho⟩ := efficient_axis held H
  have hl : HasLaw (gainMap ∘ reportedLimit held H) FaceHessianCommon.chiBarLaw Q := by
    rw [show gainMap ∘ reportedLimit held H =
      fun z : V ↦ (max 0 ⟪z, w⟫)^2 / ⟪J w, w⟫ from funext fun z ↦
        (projection_formula H hw hh hj ho z).2]
    exact axis_gain hq hr h₁ hj
  have ht := (global_law hq hr h₁ hm ha).continuous_comp
    (show Continuous gainMap by unfold gainMap; fun_prop)
  refine ⟨ht.forall_aemeasurable, aemeasurable_id, ?_⟩
  simpa only [Measure.map_id, H, hl.map_eq] using! ht.tendsto

theorem depth_positive (H : Information J)
    (hw : w 2 = 1) (hh : held = true → w 1 = 0) (hj : 0 < ⟪J w, w⟫)
    (ho : ∀ x : V, (held = true → x 1 = 0) → ⟪J w, x⟫ = ⟪J w, w⟫ * x 2) (z : V) :
    0 < projection held false H z 2 ↔ 0 < ⟪z, w⟫ := by
  have hz : projection held true H z 2 = 0 :=
    (argmax_spec (cone_closed held true) (by simp [cone]) H z).1.2.2 rfl
  rw [(projection_formula H hw hh hj ho z).1]
  simp [hz, hw, div_pos_iff_of_pos_right hj]

end
end Asymptotics.GenBetaGamma
end
