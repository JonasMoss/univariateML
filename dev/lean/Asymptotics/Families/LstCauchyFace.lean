module

public import Asymptotics.Families.StudentSmallDfConfine
public import Asymptotics.Families.StudentHeavyReported
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Data.Fin.Embedding

set_option linter.style.header false
set_option maxHeartbeats 600000

/-! # Location-scale Student at the Cauchy face, full and held-scale charts -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.LstCauchyFace

noncomputable section

open StudentCommon Asymptotics.Face Asymptotics.FaceHessianCommon
open Asymptotics.Face.StudentT (logDensity domain)

local notation "U" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def e : Fin 2 ↪ Fin 3 := (1 : Fin 3).succAboveEmb
def A : U →L[ℝ] V := Held.includeCoordinates e
def t (p : V) : U := Held.freeTruth e p
def chart (p : V) (z : U) : V := Held.chart A p (t p) z
def L (p : V) (x : ℝ) (z : U) : ℝ := logDensity x (chart p z)
def M (p : V) : Matrix (Fin 2) (Fin 2) ℝ := Held.information A (StudentCommon.information p)

theorem A_isometry : Isometry A := Held.includeCoordinates_isometry e
theorem chart_isometry (p : V) : Isometry (chart p) := Held.chart_isometry A A_isometry p (t p)

theorem chart_truth (p : V) : chart p (t p)=p := by simp [chart,Held.chart]

theorem chart_shape (p : V) (z : U) : chart p z 2=z 1 :=
  Held.chart_free e p z 1

theorem chart_scale (p : V) (z : U) : chart p z 1=p 1 := by
  apply Held.chart_held e p z
  rintro ⟨i,hi⟩
  fin_cases i <;> simp [e,Fin.succAboveEmb,Fin.succAbove] at hi

theorem t_shape (p : V) : t p 1 = p 2 := rfl

def fitDomain : Set U := {z | 0 ≤ z 1 ∧ z 1 ≤ 1}
def nullDomain : Set U := {z | z 1=1}

theorem fit_convex : Convex ℝ fitDomain := capDomain_convex 1 (1:ℝ)

theorem null_convex : Convex ℝ nullDomain := capFace_convex 1 (1:ℝ)

theorem positive_truth {p : V} (hp : p 2=1) : p ∈ StudentSmallDf.posDomain := by
  change 0<p 2
  rw [hp]
  norm_num

theorem fit_truth {p : V} (hp : p 2=1) : t p ∈ fitDomain := by
  change 0≤t p 1 ∧ t p 1≤1
  rw [t_shape,hp]
  norm_num

theorem null_truth {p : V} (hp : p 2=1) : t p ∈ nullDomain := by
  change t p 1=1
  rw [t_shape,hp]

theorem chart_mem {p : V} {z : U} (hz : z ∈ fitDomain) : chart p z ∈ StudentSmallDf.closedDomain 1 := by
  change 0≤chart p z 2 ∧ chart p z 2≤1
  rw [chart_shape]
  exact hz

theorem null_subset : nullDomain ⊆ fitDomain := by
  intro z hz
  change z 1=1 at hz
  change 0≤z 1 ∧ z 1≤1
  rw [hz]; norm_num

theorem M_eq_submatrix (p : V) :
    M p = (StudentCommon.information p).submatrix e e :=
  Held.includeCoordinates_information e _

/-- Every positive inverse-df point in the chart is an actual fitted LST,
with the ordinary scale held fixed. -/
theorem interior_report {p : V} {z : U} (hz : 0<z 1 ∧ z 1≤1) :
    lstReport (chart p z) ∈ lstDomain ∧
      lstChart (lstReport (chart p z)) = chart p z ∧
      lstReport (chart p z) 1 = Real.exp (p 1) := by
  have hq : chart p z ∈ lstChartDomain := by
    change 0<chart p z 2 ∧ chart p z 2≤1
    rw [chart_shape]
    exact hz
  exact ⟨lstReport_mem hq,lstChart_report _,congrArg Real.exp (chart_scale p z)⟩

theorem local_lower {p : V} (hp : p 2=1) (h : U) :
    ∀ᶠ n in atTop, 0≤Face.localMap (t p) n h 1 :=
  cap_local_lower 1 (c := 1) (by norm_num) (by rw [t_shape,hp]) h

theorem fit_tangent {p : V} (hp : p 2=1) :
    tangent fitDomain (t p) = {h | 0 ≤ ⟪-EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ} :=
  capDomain_tangent 1 (by norm_num) (by rw [t_shape,hp])

theorem null_tangent {p : V} (hp : p 2=1) :
    tangent nullDomain (t p) = {h | ⟪-EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0} :=
  capFace_tangent 1 (by rw [t_shape,hp])

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {p : V} (hp : p 2=1)
    {D : Set U} (hD : D ⊆ fitDomain) (ht : t p ∈ D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    Consistent P m.estimate (t p) :=
  Held.chart_consistent_of_ball_excludes s (L := logDensity) (chart_isometry p)
    (fun _ hq ↦ chart_mem (hD hq)) ht (fun ε hε ↦ by rw [chart_truth]; exact StudentSmallDf.excludes_outside_ball (positive_truth hp) s le_rfl hε) m hm

theorem sample_measurable {p : V} (s : IIDSample P (law p)) (f : Ω → U)
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s (L p) n ω (f ω)) P := by
  unfold sampleLogLikelihood L
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    Face.StudentT.logDensity_measurable.comp_aemeasurable
      ((s.law i).aemeasurable.prodMk ((chart_isometry p).continuous.measurable.comp_aemeasurable hf))

def heldPoint (p : V) (hp : p 2=1) : InteriorPoint U :=
  Held.point A (StudentSmallDf.parameter p (positive_truth hp)) (t p)

def grad (p : V) (x : ℝ) (z : U) : U := A.adjoint (gradient x (chart p z))
def Hess (p : V) (x : ℝ) (z : U) : U →L[ℝ] U := Held.compress A (hessian x (chart p z))

theorem localLikelihood {p : V} (hp : p 2=1) :
    Nonempty (LocalLikelihood (ν:=law p) (heldPoint p hp) (L p) (grad p) (Hess p)) := by
  obtain ⟨H⟩ := StudentSmallDf.localLikelihood (positive_truth hp)
  exact ⟨Held.local_restrict H A A_isometry (t p)⟩

theorem scoreMoments {p : V} (hp : p 2=1) :
    ScoreMoments (law p) (fun x ↦ grad p x (t p)) (M p) := by
  have S := Held.scoreMoments_restrict (StudentSmallDf.scoreMoments (positive_truth hp)) A A_isometry.injective
  simpa [grad,chart_truth,M] using S

theorem mean_hessian {p : V} (hp : p 2=1) :
    (∫ x,Hess p x (t p) ∂law p) = -op (M p) := by
  obtain ⟨H⟩ := StudentSmallDf.localLikelihood (positive_truth hp)
  have h := Held.mean_hessian_restrict H A (StudentSmallDf.mean_hessian (positive_truth hp))
  simpa [Hess,chart_truth,M,StudentSmallDf.parameter] using h

theorem mle_limit_restricted {p : V} (hp : p 2=1)
    {D : Set U} (hD : D ⊆ fitDomain) (hd : Convex ℝ D) (ht : t p ∈ D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    let S := scoreMoments hp
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent D (t p)) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate (t p) ∧
      TendstoInDistribution (rootNError m.estimate (t p)) atTop
        (b ∘ (op (M p) : U → U)) (fun _ ↦ P)
        (multivariateGaussian 0 (M p)⁻¹) := by
  obtain ⟨H⟩ := localLikelihood hp
  have S := scoreMoments hp
  let I := matrixInformation S.posDef
  have h := joint_expansions H (mean_hessian hp) I s (D:=D)
  have hc := consistent hp hD ht s m hm
  have hl := Face.local_mle_limit (sample:=s) (ℓ:=L p) (p:=t p) hd ht I
    (FaceHessianCommon.score_clt S s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ aemeasurable_const n))
  exact ⟨hc,hl.1⟩

theorem mle_limit_face {p : V} (hp : p 2=1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m) :
    let S := scoreMoments hp
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain (t p)) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    Consistent P m.estimate (t p) ∧
      TendstoInDistribution (rootNError m.estimate (t p)) atTop
        (b ∘ (op (M p) : U → U)) (fun _ ↦ P)
        (multivariateGaussian 0 (M p)⁻¹) :=
  mle_limit_restricted hp Subset.rfl fit_convex (fit_truth hp) s m hm

theorem profile_lr {p : V} (hp : p 2=1)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m)
    (hf : MaximizesInProbability s (L p) nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  obtain ⟨H⟩ := localLikelihood hp
  exact cap_lr H (scoreMoments hp) (mean_hessian hp) s 1 (c := 1) (by norm_num)
    (show t p 1 = 1 by rw [t_shape,hp]) m f hm hf
    (boundedInProbability_of_limit (mle_limit_face hp s m hm).2)
    (boundedInProbability_of_limit
      (mle_limit_restricted hp null_subset null_convex (null_truth hp) s f hf).2)
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ (f.measurable_estimate n).aemeasurable n))

end
end Asymptotics.LstCauchyFace

namespace Asymptotics.LstCauchyAllFree

noncomputable section

open StudentCommon Asymptotics.Face Asymptotics.FaceHessianCommon
open Asymptotics.Face.StudentT (logDensity domain)

local notation "U" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def e : Fin 3 ↪ Fin 3 := Function.Embedding.refl _
def A : U →L[ℝ] V := Held.includeCoordinates e
def t (p : V) : U := Held.freeTruth e p
def chart (p : V) (z : U) : V := Held.chart A p (t p) z
def L (p : V) (x : ℝ) (z : U) : ℝ := logDensity x (chart p z)
def M (p : V) : Matrix (Fin 3) (Fin 3) ℝ := Held.information A (StudentCommon.information p)

theorem A_isometry : Isometry A := Held.includeCoordinates_isometry e
theorem chart_isometry (p : V) : Isometry (chart p) := Held.chart_isometry A A_isometry p (t p)

theorem chart_truth (p : V) : chart p (t p)=p := by simp [chart,Held.chart]

theorem chart_shape (p : V) (z : U) : chart p z 2=z 2 :=
  Held.chart_free e p z 2

theorem t_eq (p : V) : t p=p := rfl

theorem chart_eq (p : V) (z : U) : chart p z=z := by
  ext i
  exact Held.chart_free e p z i

theorem t_shape (p : V) : t p 2 = p 2 := rfl

def fitDomain : Set U := {z | 0 ≤ z 2 ∧ z 2 ≤ 1}
def nullDomain : Set U := {z | z 2=1}

theorem fit_convex : Convex ℝ fitDomain := capDomain_convex 2 (1:ℝ)

theorem null_convex : Convex ℝ nullDomain := capFace_convex 2 (1:ℝ)

theorem positive_truth {p : V} (hp : p 2=1) : p ∈ StudentSmallDf.posDomain := by
  change 0<p 2
  rw [hp]
  norm_num

theorem fit_truth {p : V} (hp : p 2=1) : t p ∈ fitDomain := by
  change 0≤t p 2 ∧ t p 2≤1
  rw [t_shape,hp]
  norm_num

theorem null_truth {p : V} (hp : p 2=1) : t p ∈ nullDomain := by
  change t p 2=1
  rw [t_shape,hp]

theorem chart_mem {p : V} {z : U} (hz : z ∈ fitDomain) : chart p z ∈ StudentSmallDf.closedDomain 1 := by
  change 0≤chart p z 2 ∧ chart p z 2≤1
  rw [chart_shape]
  exact hz

theorem null_subset : nullDomain ⊆ fitDomain := by
  intro z hz
  change z 2=1 at hz
  change 0≤z 2 ∧ z 2≤1
  rw [hz]; norm_num

theorem M_eq_submatrix (p : V) :
    M p = (StudentCommon.information p).submatrix e e :=
  Held.includeCoordinates_information e _

theorem interior_report {p : V} {z : U} (hz : 0<z 2 ∧ z 2≤1) :
    lstReport (chart p z) ∈ lstDomain ∧
      lstChart (lstReport (chart p z)) = chart p z := by
  have hq : chart p z ∈ lstChartDomain := by
    change 0<chart p z 2 ∧ chart p z 2≤1
    rw [chart_shape]
    exact hz
  exact ⟨lstReport_mem hq,lstChart_report _⟩

theorem local_lower {p : V} (hp : p 2=1) (h : U) :
    ∀ᶠ n in atTop, 0≤Face.localMap (t p) n h 2 :=
  cap_local_lower 2 (c := 1) (by norm_num) (by rw [t_shape,hp]) h

theorem fit_tangent {p : V} (hp : p 2=1) :
    tangent fitDomain (t p) = {h | 0 ≤ ⟪-EuclideanSpace.basisFun (Fin 3) ℝ 2,h⟫_ℝ} :=
  capDomain_tangent 2 (by norm_num) (by rw [t_shape,hp])

theorem null_tangent {p : V} (hp : p 2=1) :
    tangent nullDomain (t p) = {h | ⟪-EuclideanSpace.basisFun (Fin 3) ℝ 2,h⟫_ℝ=0} :=
  capFace_tangent 2 (by rw [t_shape,hp])

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {p : V} (hp : p 2=1)
    {D : Set U} (hD : D ⊆ fitDomain) (ht : t p ∈ D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    Consistent P m.estimate (t p) :=
  Held.chart_consistent_of_ball_excludes s (L := logDensity) (chart_isometry p)
    (fun _ hq ↦ chart_mem (hD hq)) ht (fun ε hε ↦ by rw [chart_truth]; exact StudentSmallDf.excludes_outside_ball (positive_truth hp) s le_rfl hε) m hm

theorem sample_measurable {p : V} (s : IIDSample P (law p)) (f : Ω → U)
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s (L p) n ω (f ω)) P := by
  unfold sampleLogLikelihood L
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    Face.StudentT.logDensity_measurable.comp_aemeasurable
      ((s.law i).aemeasurable.prodMk ((chart_isometry p).continuous.measurable.comp_aemeasurable hf))

def heldPoint (p : V) (hp : p 2=1) : InteriorPoint U :=
  Held.point A (StudentSmallDf.parameter p (positive_truth hp)) (t p)

def grad (p : V) (x : ℝ) (z : U) : U := A.adjoint (gradient x (chart p z))
def Hess (p : V) (x : ℝ) (z : U) : U →L[ℝ] U := Held.compress A (hessian x (chart p z))

theorem localLikelihood {p : V} (hp : p 2=1) :
    Nonempty (LocalLikelihood (ν:=law p) (heldPoint p hp) (L p) (grad p) (Hess p)) := by
  obtain ⟨H⟩ := StudentSmallDf.localLikelihood (positive_truth hp)
  exact ⟨Held.local_restrict H A A_isometry (t p)⟩

theorem scoreMoments {p : V} (hp : p 2=1) :
    ScoreMoments (law p) (fun x ↦ grad p x (t p)) (M p) := by
  have S := Held.scoreMoments_restrict (StudentSmallDf.scoreMoments (positive_truth hp)) A A_isometry.injective
  simpa [grad,chart_truth,M] using S

theorem mean_hessian {p : V} (hp : p 2=1) :
    (∫ x,Hess p x (t p) ∂law p) = -op (M p) := by
  obtain ⟨H⟩ := StudentSmallDf.localLikelihood (positive_truth hp)
  have h := Held.mean_hessian_restrict H A (StudentSmallDf.mean_hessian (positive_truth hp))
  simpa [Hess,chart_truth,M,StudentSmallDf.parameter] using h

theorem mle_limit_restricted {p : V} (hp : p 2=1)
    {D : Set U} (hD : D ⊆ fitDomain) (hd : Convex ℝ D) (ht : t p ∈ D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    let S := scoreMoments hp
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent D (t p)) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate (t p) ∧
      TendstoInDistribution (rootNError m.estimate (t p)) atTop
        (b ∘ (op (M p) : U → U)) (fun _ ↦ P)
        (multivariateGaussian 0 (M p)⁻¹) := by
  obtain ⟨H⟩ := localLikelihood hp
  have S := scoreMoments hp
  let I := matrixInformation S.posDef
  have h := joint_expansions H (mean_hessian hp) I s (D:=D)
  have hc := consistent hp hD ht s m hm
  have hl := Face.local_mle_limit (sample:=s) (ℓ:=L p) (p:=t p) hd ht I
    (FaceHessianCommon.score_clt S s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ aemeasurable_const n))
  exact ⟨hc,hl.1⟩

theorem mle_limit_face {p : V} (hp : p 2=1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m) :
    let S := scoreMoments hp
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain (t p)) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    Consistent P m.estimate (t p) ∧
      TendstoInDistribution (rootNError m.estimate (t p)) atTop
        (b ∘ (op (M p) : U → U)) (fun _ ↦ P)
        (multivariateGaussian 0 (M p)⁻¹) :=
  mle_limit_restricted hp Subset.rfl fit_convex (fit_truth hp) s m hm

theorem profile_lr {p : V} (hp : p 2=1)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m)
    (hf : MaximizesInProbability s (L p) nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  obtain ⟨H⟩ := localLikelihood hp
  exact cap_lr H (scoreMoments hp) (mean_hessian hp) s 2 (c := 1) (by norm_num)
    (show t p 2 = 1 by rw [t_shape,hp]) m f hm hf
    (boundedInProbability_of_limit (mle_limit_face hp s m hm).2)
    (boundedInProbability_of_limit
      (mle_limit_restricted hp null_subset null_convex (null_truth hp) s f hf).2)
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ (f.measurable_estimate n).aemeasurable n))

end
end Asymptotics.LstCauchyAllFree
end
