module

public import Asymptotics.Families.StudentHeavyReported
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Data.Fin.Embedding

set_option linter.style.header false
set_option maxHeartbeats 600000

/-! # Standardized Student t with mean held, at the ordinary-scale t2 face -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.StdT2Face

noncomputable section

open StudentCommon Asymptotics.Face Asymptotics.FaceHessianCommon
open Asymptotics.Face.StudentT (logDensity domain)

local notation "U" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def e : Fin 2 ↪ Fin 3 := Fin.succEmb 2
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

theorem chart_location (p : V) (z : U) : chart p z 0=p 0 := by
  apply Held.chart_held e p z
  rintro ⟨i,hi⟩
  fin_cases i <;> simp [e,Fin.succEmb] at hi

theorem t_shape (p : V) : t p 1 = p 2 := rfl

def fitDomain : Set U := {z | 0 ≤ z 1 ∧ z 1 ≤ 1/2}
def nullDomain : Set U := {z | z 1=1/2}

theorem fit_convex : Convex ℝ fitDomain := capDomain_convex 1 (1/2:ℝ)

theorem null_convex : Convex ℝ nullDomain := capFace_convex 1 (1/2:ℝ)

theorem heavy_truth {p : V} (hp : p 2=1/2) : p ∈ heavyDomain := by
  change 0<p 2 ∧ p 2<1
  rw [hp]
  norm_num

theorem fit_truth {p : V} (hp : p 2=1/2) : t p ∈ fitDomain := by
  change 0≤t p 1 ∧ t p 1≤1/2
  rw [t_shape,hp]
  norm_num

theorem null_truth {p : V} (hp : p 2=1/2) : t p ∈ nullDomain := by
  change t p 1=1/2
  rw [t_shape,hp]

theorem chart_mem {p : V} {z : U} (hz : z ∈ fitDomain) : chart p z ∈ domain := by
  change 0≤chart p z 2 ∧ chart p z 2≤1
  rw [chart_shape]
  exact ⟨hz.1,hz.2.trans (by norm_num)⟩

theorem null_subset : nullDomain ⊆ fitDomain := by
  intro z hz
  change z 1=1/2 at hz
  change 0≤z 1 ∧ z 1≤1/2
  rw [hz]; norm_num

theorem M_eq_submatrix (p : V) :
    M p = (StudentCommon.information p).submatrix e e :=
  Held.includeCoordinates_information e _

/-- Every point of the open half of the chart is an actual physical
standardized Student fit, with exactly the held mean. -/
theorem interior_report {p : V} {z : U} (hz : 0<z 1 ∧ z 1<1/2) :
    stdReport (chart p z) ∈ stdDomain ∧
      stdChart (stdReport (chart p z)) = chart p z ∧
      stdReport (chart p z) 0 = p 0 := by
  have hq : chart p z ∈ regularDomain := by
    change 0<chart p z 2 ∧ chart p z 2<1/2
    rw [chart_shape]
    exact hz
  exact ⟨stdReport_mem hq,stdChart_report hq,chart_location p z⟩

theorem local_lower {p : V} (hp : p 2=1/2) (h : U) :
    ∀ᶠ n in atTop, 0≤Face.localMap (t p) n h 1 :=
  cap_local_lower 1 (c := 1/2) (by norm_num) (by rw [t_shape,hp]) h

theorem fit_tangent {p : V} (hp : p 2=1/2) :
    tangent fitDomain (t p) = {h | 0 ≤ ⟪-EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ} :=
  capDomain_tangent 1 (by norm_num) (by rw [t_shape,hp])

theorem null_tangent {p : V} (hp : p 2=1/2) :
    tangent nullDomain (t p) = {h | ⟪-EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0} :=
  capFace_tangent 1 (by rw [t_shape,hp])

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {p : V} (hp : p 2=1/2)
    {D : Set U} (hD : D ⊆ fitDomain) (ht : t p ∈ D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    Consistent P m.estimate (t p) :=
  Held.chart_consistent_of_ball_excludes s (L := logDensity) (chart_isometry p)
    (fun _ hq ↦ chart_mem (hD hq)) ht (fun ε hε ↦ by rw [chart_truth]; exact StudentHeavy.excludes_outside_ball (heavy_truth hp) s hε) m hm

theorem sample_measurable {p : V} (s : IIDSample P (law p)) (f : Ω → U)
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s (L p) n ω (f ω)) P := by
  unfold sampleLogLikelihood L
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    Face.StudentT.logDensity_measurable.comp_aemeasurable
      ((s.law i).aemeasurable.prodMk ((chart_isometry p).continuous.measurable.comp_aemeasurable hf))

def heldPoint (p : V) (hp : p 2=1/2) : InteriorPoint U :=
  Held.point A (StudentHeavy.parameter p (heavy_truth hp)) (t p)

def grad (p : V) (x : ℝ) (z : U) : U := A.adjoint (gradient x (chart p z))
def Hess (p : V) (x : ℝ) (z : U) : U →L[ℝ] U := Held.compress A (hessian x (chart p z))

theorem localLikelihood {p : V} (hp : p 2=1/2) :
    Nonempty (LocalLikelihood (ν:=law p) (heldPoint p hp) (L p) (grad p) (Hess p)) := by
  obtain ⟨H⟩ := StudentHeavy.localLikelihood (heavy_truth hp)
  exact ⟨Held.local_restrict H A A_isometry (t p)⟩

theorem scoreMoments {p : V} (hp : p 2=1/2) :
    ScoreMoments (law p) (fun x ↦ grad p x (t p)) (M p) := by
  have S := Held.scoreMoments_restrict (StudentHeavy.scoreMoments (heavy_truth hp)) A A_isometry.injective
  simpa [grad,chart_truth,M] using S

theorem mean_hessian {p : V} (hp : p 2=1/2) :
    (∫ x,Hess p x (t p) ∂law p) = -op (M p) := by
  obtain ⟨H⟩ := StudentHeavy.localLikelihood (heavy_truth hp)
  have h := Held.mean_hessian_restrict H A (StudentHeavy.mean_hessian (heavy_truth hp))
  simpa [Hess,chart_truth,M,StudentHeavy.parameter] using h

theorem mle_limit_restricted {p : V} (hp : p 2=1/2)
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

theorem mle_limit_face {p : V} (hp : p 2=1/2)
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

theorem profile_lr {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m)
    (hf : MaximizesInProbability s (L p) nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  obtain ⟨H⟩ := localLikelihood hp
  exact cap_lr H (scoreMoments hp) (mean_hessian hp) s 1 (c := 1/2) (by norm_num)
    (show t p 1 = 1/2 by rw [t_shape,hp]) m f hm hf
    (boundedInProbability_of_limit (mle_limit_face hp s m hm).2)
    (boundedInProbability_of_limit
      (mle_limit_restricted hp null_subset null_convex (null_truth hp) s f hf).2)
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ (f.measurable_estimate n).aemeasurable n))

end
end Asymptotics.StdT2Face
end
