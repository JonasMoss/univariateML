module

public import Asymptotics.Families.GB2CubicProfile
public import Asymptotics.Families.SgedFixedShapeJoint
public import Asymptotics.Chaining.SumExpansion

set_option linter.style.header false

/-! # The regular part of the double Pareto experiment

Identify the sharp likelihood in log observations with the existing
fixed-power asymmetric exponential model. Use a translated join and
two relative rates. The root-n quadratic expansion is simultaneous
over the entire bounded local set.

## Deviations

The two rate coordinates are ratios to the true rates. The true join
in log observations is zero.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set RealInnerProductSpace
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit
noncomputable section
abbrev Triple := EuclideanSpace ℝ (Fin 3)

def sharpModel (A B : ℝ) : SgedKernel.Parameter := (1,0,A⁻¹,B⁻¹)
def regular (A B : ℝ) (q : Triple) : Regular := (q 0,A*q 1,B*q 2)
def center : Triple := WithLp.toLp 2 ![0,1,1]

theorem regular_center (A B : ℝ) : regular A B center = (0,A,B) := by
  simp [regular, center]

variable {A B : ℝ}

theorem sharp_mem (hA : 0 < A) (hB : 0 < B) : sharpModel A B ∈ SgedSubunit.domain :=
  ⟨one_pos, inv_pos.mpr hA, inv_pos.mpr hB⟩

private theorem sharp_density {L R : ℝ} (hL : 0 < L) (hR : 0 < R) (x m : ℝ) :
    GB2DoubleParetoEnvelope.limitLog L R m x =
      SgedKernel.logDensity x (1,m,L⁻¹,R⁻¹) := by
  change _ = SgedKernel.logDensity x (DoubleParetoMoving.chart (L,R,m))
  rw [← DoubleParetoMoving.logDensity_eq
    (show (L,R,m) ∈ DoubleParetoMoving.domain from ⟨hL,hR⟩)]
  unfold DoubleParetoMoving.logDensity DoubleParetoHeld.logDensity
    UnivariateML.DoublePareto.objective
  simp [GB2DoubleParetoEnvelope.limitLog, DoubleParetoMoving.rates]

theorem sharp_law (hA : 0 < A) (hB : 0 < B) :
    law A B = SgedKernel.law (sharpModel A B) := by
  unfold law SgedKernel.law SgedKernel.density sharpModel
  simp_rw [sharp_density hA hB]

theorem sharp_criterion (hA : 0 < A) (hB : 0 < B) {q : Triple} (hq : q ∈ fixedRateDomain)
    (x : ℝ) :
    GB2DoubleParetoEnvelope.limitLog (A*q 1) (B*q 2) (q 0) x =
      fixedCriterion (sharpModel A B) x q := by
  rw [sharp_density (mul_pos hA hq.1) (mul_pos hB hq.2),
    fixedCriterion_eq (sharp_mem hA hB) hq]
  simp [fixedRateChart, sharpModel, mul_comm, Real.rpow_neg_one]

def score (A B : ℝ) := fixedScore (sharpModel A B)
def info (A B : ℝ) := Matrix.toEuclideanCLM (𝕜 := ℝ) (fixedInformation (sharpModel A B))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def quad (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (q : Triple) :=
  let a := sqrt (n : ℝ) • (q-center)
  ⟪normalizedScore s (score A B) n ω, a⟫ - ⟪info A B a, a⟫ / 2

theorem sharp_expansion (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    (M : ℝ) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ q ∈ fixedRateDomain, ‖q-center‖ ≤ M / sqrt (n : ℝ) ∧
      ε ≤ |(jointLog n (data s ω) 0 (regular A B q) - jointLog n (data s ω) 0 (0,A,B)) -
        quad s n ω q|}) atTop (𝓝 0) := by
  let p := sharpModel A B
  have hp := sharp_mem hA hB
  have hv : 1/2 < p.1 := by norm_num [p, sharpModel]
  let _ := SgedSubunit.probability hp
  let t : IIDSample P (SgedKernel.law p) :=
    ⟨s.obs, s.independent, fun i ↦ (sharp_law hA hB) ▸ s.law i⟩
  obtain ⟨H, ht⟩ := fixed_shell_witness hp hv le_rfl t
  have he := H.compact_expansion t ht (M := M) hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds he
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  rintro ω ⟨q,hq,hn,h⟩
  refine ⟨q,hn,?_⟩
  have ha (z : Triple) (hz : z ∈ fixedRateDomain) :
      jointLog n (data s ω) 0 (regular A B z) =
        sampleLogLikelihood t (fixedCriterion p) n ω z := by
    rw [jointLog_sharp]
    exact Finset.sum_congr rfl fun i _ ↦ sharp_criterion hA hB hz _
  rw [← regular_center, ha q hq, ha center (fixedTruth_mem p)] at h
  have hJ : (Held.matrixEquiv (fixedInformation_posDef hp hv) : Triple →L[ℝ] Triple) =
      info A B := Held.matrixEquiv_operator _
  unfold quad at h
  rw [← hJ] at h
  exact h

end
end Asymptotics.GB2Cubic
end
