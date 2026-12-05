module

public import Asymptotics.Families.Ged
public import Asymptotics.Families.LaplaceHeldScale
import Mathlib.Tactic.FinCases

set_option linter.style.header false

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

/-- At held shape one, the GED mean and standard deviation are jointly
efficient, via the exact Laplace location-width reparameterization. -/
theorem mle_limit {p : V} (hp : p∈LocScale.domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Matrix.diagonal ![2/(p 1)^2,1/(p 1)^2]) := by
  let s : IIDSample P (LocScale.law lap (decode p)) :=
    ⟨sample.obs,sample.independent,fun i ↦ law_eq hp ▸ sample.law i⟩
  let ms : EstimatorSequence Ω V := ⟨fun n ↦ decode ∘ m.estimate n,
    fun n ↦ (op B).continuous.measurable.comp (m.measurable_estimate n)⟩
  have hms : MaximizesInProbability s
      (fun x q ↦ UnivariateML.Laplace.logDensity (q 0) (q 1) x) LocScale.domain ms := by
    unfold MaximizesInProbability at hm ⊢
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hfit
    have hEq (q : V) (hq : q∈LocScale.domain) :
        sampleLogLikelihood s (fun x q ↦ UnivariateML.Laplace.logDensity (q 0) (q 1) x) n ω (decode q) =
        sampleLogLikelihood sample logDensity n ω q := by
      apply Finset.sum_congr rfl
      intro i _
      change UnivariateML.Laplace.logDensity (decode q 0) (decode q 1) (sample.obs i ω) = _
      exact (logDensity_eq hq _).symm
    apply hbad
    refine ⟨decode_domain hfit.1,?_⟩
    intro q hq
    change sampleLogLikelihood s (fun x q ↦ UnivariateML.Laplace.logDensity (q 0) (q 1) x) n ω q ≤
      sampleLogLikelihood s (fun x q ↦ UnivariateML.Laplace.logDensity (q 0) (q 1) x) n ω (decode (m.estimate n ω))
    rw [← decode_encode q,hEq _ (encode_domain hq),hEq _ hfit.1]
    exact hfit.2 (encode_domain hq)
  have h := (NonSmooth.Laplace.mle_limit (decode_domain hp) s ms hms).2
  have hd : HasFDerivAt encode (op A) (decode p) := (op A).hasFDerivAt
  have H := Reparam.efficient_map (m := ms) hd (op A).continuous.measurable A_unit h
  have he : (fun n ↦ encode ∘ ms.estimate n)=m.estimate := by
    funext n ω
    exact encode_decode _
  rw [he,encode_decode,information_eq hp] at H
  exact ⟨consistent_of_rootN_limit H.2,H⟩

/-- Shape and standard deviation held, with the reported mean free. -/
theorem held_sd_mle_limit {p : V} (hp : p∈LocScale.domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (fun x z ↦ logDensity x (!₂[z 0,p 1])) univ m) :
    Consistent P m.estimate (Held.scalar (p 0)) ∧
      Efficient P m.estimate (Held.scalar (p 0)) (!![2/(p 1)^2]) := by
  let s : IIDSample P (LocScale.law lap (decode p)) :=
    ⟨sample.obs,sample.independent,fun i ↦ law_eq hp ▸ sample.law i⟩
  have hms : MaximizesInProbability s
      (fun x z ↦ UnivariateML.Laplace.logDensity (z 0) (decode p 1) x) univ m := by
    apply hm.congr
    intro n
    congr 1
    ext ω
    have hEq (q : U) :
        sampleLogLikelihood sample (fun x z ↦ logDensity x (!₂[z 0,p 1])) n ω q =
        sampleLogLikelihood s (fun x z ↦ UnivariateML.Laplace.logDensity (z 0) (decode p 1) x) n ω q := by
      apply Finset.sum_congr rfl
      intro i _
      change logDensity (sample.obs i ω) (!₂[q 0,p 1]) = _
      rw [logDensity_eq (show (!₂[q 0,p 1] : V)∈LocScale.domain from hp),
        (decode_coord _).1,(decode_coord _).2,(decode_coord p).2]
      rfl
    change (¬ (m.estimate n ω∈univ ∧ IsMaxOn _ univ _)) ↔
      (¬ (m.estimate n ω∈univ ∧ IsMaxOn _ univ _))
    have he := funext hEq
    rw [he]
  have h := NonSmooth.Laplace.heldScale_mle_limit (decode_domain hp) s m hms
  rw [(decode_coord p).1] at h
  have he : (NonSmooth.Laplace.information (decode p)).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0) =
      !![2/(p 1)^2] := by
    ext i j
    fin_cases i
    fin_cases j
    simp [NonSmooth.Laplace.information,(decode_coord p).2,div_pow,Real.sq_sqrt (by norm_num : 0≤(2:ℝ))]
  rwa [he] at h

end Asymptotics.GedUnitShape
end
