module

public import Asymptotics.Families.Ged
public import Asymptotics.Families.LaplaceHeldScale
public import Asymptotics.Families.GedFixedShapeReported
import all Asymptotics.Families.GedCuspCoordinates
import all Asymptotics.Families.GedCuspL2
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Unit shape in the reported GED family

## Deviations

Shape is fixed at one. The Laplace conversion identities are retained.
Both MLE theorems use the fixed-shape GED chart with reported standard deviation.
-/
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Matrix Real
open scoped Matrix

namespace Asymptotics.GedUnitShape

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "lap" => NonSmooth.Laplace.loss

noncomputable def A : Matrix (Fin 2) (Fin 2) ℝ := Matrix.diagonal ![1, sqrt 2]
noncomputable def B : Matrix (Fin 2) (Fin 2) ℝ := Matrix.diagonal ![1, (sqrt 2)⁻¹]

noncomputable def encode (p : V) : V := op A p
noncomputable def decode (p : V) : V := op B p

theorem encode_coord (p : V) : encode p 0 = p 0 ∧ encode p 1 = sqrt 2*p 1 := by
  constructor <;> simp [encode,A,Matrix.ofLp_toEuclideanCLM,Matrix.mulVec_diagonal]

theorem decode_coord (p : V) : decode p 0 = p 0 ∧ decode p 1 = p 1/sqrt 2 := by
  constructor <;> simp [decode,B,Matrix.ofLp_toEuclideanCLM,Matrix.mulVec_diagonal,div_eq_mul_inv,mul_comm]

theorem encode_decode (p : V) : encode (decode p)=p := by
  have hs : 0<sqrt (2:ℝ) := by positivity
  ext i
  fin_cases i
  · change encode (decode p) 0 = p 0
    rw [(encode_coord _).1,(decode_coord _).1]
  · change encode (decode p) 1 = p 1
    rw [(encode_coord _).2,(decode_coord _).2]; field_simp

theorem decode_encode (p : V) : decode (encode p)=p := by
  have hs : 0<sqrt (2:ℝ) := by positivity
  ext i
  fin_cases i
  · change decode (encode p) 0 = p 0
    rw [(decode_coord _).1,(encode_coord _).1]
  · change decode (encode p) 1 = p 1
    rw [(decode_coord _).2,(encode_coord _).2]; field_simp

theorem decode_domain {p : V} (hp : p∈LocScale.domain) : decode p∈LocScale.domain := by
  change 0<decode p 1
  rw [(decode_coord p).2]
  exact div_pos hp (by positivity)

theorem encode_domain {p : V} (hp : p∈LocScale.domain) : encode p∈LocScale.domain := by
  change 0<encode p 1
  rw [(encode_coord p).2]
  exact mul_pos (by positivity) hp

noncomputable def logDensity (x : ℝ) (p : V) := Ged.reportedLogDensity x (p 0,p 1,1)
noncomputable def law (p : V) := Ged.reportedLaw (p 0,p 1,1)

theorem logDensity_eq {p : V} (_hp : p∈LocScale.domain) (x : ℝ) :
    logDensity x p = UnivariateML.Laplace.logDensity (decode p 0) (decode p 1) x := by
  have hF : Ged.reportFactor 1 = sqrt 2 := by
    unfold Ged.reportFactor UnivariateML.Ged.sdFactor
    norm_num [Gamma_nat_eq_factorial]
  unfold logDensity Ged.reportedLogDensity Ged.logDensity Ged.chart
  simp only [hF,one_div_one,Real.rpow_one]
  norm_num [Gamma_nat_eq_factorial]
  rw [(decode_coord p).1,(decode_coord p).2]
  rfl

theorem law_eq {p : V} (hp : p∈LocScale.domain) : law p = LocScale.law lap (decode p) := by
  unfold law Ged.reportedLaw Ged.law LocScale.law
  congr 1
  funext x
  rw [NonSmooth.Laplace.logDensity_eq (decode_domain hp)]
  exact congrArg (fun t : ℝ ↦ ENNReal.ofReal (exp t)) (logDensity_eq hp x)

theorem information_eq {p : V} (hp : p∈LocScale.domain) :
    Reparam.targetInformation A (NonSmooth.Laplace.information (decode p)) =
      Matrix.diagonal ![2/(p 1)^2,1/(p 1)^2] := by
  have hs : 0<sqrt (2:ℝ) := by positivity
  have hA : A⁻¹ = B := by
    apply Matrix.inv_eq_left_inv
    ext i j
    fin_cases i <;> fin_cases j <;> simp [A,B,Matrix.mul_apply,Fin.sum_univ_two,hs.ne']
  rw [Reparam.targetInformation,hA]
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [B,NonSmooth.Laplace.information,(decode_coord p).2,Matrix.mul_apply,Fin.sum_univ_two,
      div_pow,Real.sq_sqrt (by norm_num : 0≤(2:ℝ))]
  field_simp [hs.ne', (show 0<p 1 from hp).ne']
  nlinarith [Real.sq_sqrt (by norm_num : 0≤(2:ℝ))]

theorem A_unit : IsUnit A := by
  rw [Matrix.isUnit_iff_isUnit_det,A,Matrix.det_diagonal,Fin.prod_univ_two]
  simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem chart_one (μ σ : ℝ) :
    Ged.chart (μ,σ,1) = GedSubunit.heldReportedParam μ σ 1 := by
  simp [Ged.chart,Ged.reportFactor,GedSubunit.heldReportedParam]

private theorem info_one (μ σ : ℝ) :
    GedSubunit.locationInformation (GedSubunit.heldReportedParam μ σ 1) = 2/σ^2 := by
  have hf : UnivariateML.Ged.sdFactor 1 = sqrt 2 := by
    norm_num [UnivariateML.Ged.sdFactor,Gamma_nat_eq_factorial]
  unfold GedSubunit.locationInformation GedSubunit.heldReportedParam
  norm_num [hf,div_pow,sq_sqrt]

private theorem law_one (p : V) :
    law p = GedSubunit.law (GedSubunit.heldReportedParam (p 0) (p 1) 1) :=
  congrArg Ged.law (chart_one (p 0) (p 1))

/-- Both reported parameters are free at fixed shape one. -/
theorem mle_limit {p : V} (hp : p∈LocScale.domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Matrix.diagonal ![2/(p 1)^2,1/(p 1)^2]) := by
  have he : logDensity = GedSubunit.reportedCriterion 1 := by
    funext x u
    unfold logDensity Ged.reportedLogDensity
    rw [chart_one]
    rfl
  revert hm sample
  rw [law_one,he]
  intro sample hm
  have h := GedSubunit.held_shape_reported_mle_limit (μ := p 0) (σ := p 1)
    (v := 1) hp (by norm_num) le_rfl sample m hm
  have ht : (WithLp.toLp 2 ![p 0,p 1] : V) = p := by
    ext i
    fin_cases i <;> rfl
  simpa only [ht,info_one] using h

/-- Shape and standard deviation held, with the reported mean free. -/
theorem held_sd_mle_limit {p : V} (hp : p∈LocScale.domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (fun x z ↦ logDensity x (!₂[z 0,p 1])) univ m) :
    Consistent P m.estimate (Held.scalar (p 0)) ∧
      Efficient P m.estimate (Held.scalar (p 0)) (!![2/(p 1)^2]) := by
  have he : (fun x (z : U) ↦ logDensity x (!₂[z 0,p 1])) =
      GedSubunit.criterion (GedSubunit.heldReportedParam (p 0) (p 1) 1) := by
    funext x z
    unfold logDensity Ged.reportedLogDensity
    rw [chart_one]
    rfl
  revert hm sample
  rw [law_one,he]
  intro sample hm
  have h := GedSubunit.held_reported_mle_limit (μ := p 0) (σ := p 1)
    (v := 1) hp (by norm_num) le_rfl sample m hm
  rw [← info_one (p 0) (p 1)]
  exact h

end Asymptotics.GedUnitShape
end
