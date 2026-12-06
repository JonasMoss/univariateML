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

theorem fit_convex : Convex ℝ fitDomain :=
  ((convex_Ici (0:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1).toLinearMap)).inter
    ((convex_Iic (1:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1).toLinearMap))

theorem null_convex : Convex ℝ nullDomain :=
  (convex_singleton (1:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1).toLinearMap)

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
    ∀ᶠ n in atTop, 0≤Face.localMap (t p) n h 1 := by
  have hs : Tendsto (fun n : ℕ ↦ (Face.scale n)⁻¹) atTop (𝓝 0) := by
    refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [Face.scale_eq hn]; rfl
  have hl : Tendsto (fun n : ℕ ↦ t p 1+(Face.scale n)⁻¹*h 1) atTop (𝓝 (t p 1)) := by
    simpa using tendsto_const_nhds.add (hs.mul_const (h 1))
  have hpos : 0<t p 1 := by rw [t_shape,hp]; norm_num
  exact (hl.eventually (Ioi_mem_nhds hpos)).mono fun _ hn ↦ hn.le

theorem fit_tangent {p : V} (hp : p 2=1) :
    tangent fitDomain (t p) = {h | 0 ≤ ⟪-EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ} := by
  have he : {h : U | 0≤⟪-EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ} = {h : U | h 1≤0} := by
    ext h
    rw [mem_ofPred_eq,mem_ofPred_eq,inner_neg_left,EuclideanSpace.basisFun_inner,neg_nonneg]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap (t p) n h ∈ fitDomain := hn
    have hshape : Face.localMap (t p) n h 1≤1 := hq.2
    change t p 1+(Face.scale n)⁻¹*h 1≤1 at hshape
    rw [t_shape,hp] at hshape
    exact nonpos_of_mul_nonpos_right (by linarith) (inv_pos.mpr (scale_pos n))
  · intro h hh
    obtain ⟨n,hn⟩ := (local_lower hp h).exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap (t p) n h ∈ fitDomain from ⟨hn,?_⟩⟩
    change t p 1+(Face.scale n)⁻¹*h 1≤1
    rw [t_shape,hp]
    linarith [mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (scale_pos n).le) hh]

theorem null_tangent {p : V} (hp : p 2=1) :
    tangent nullDomain (t p) = {h | ⟪-EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0} := by
  have he : {h : U | ⟪-EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0} = {h : U | h 1=0} := by
    ext h
    rw [mem_ofPred_eq,mem_ofPred_eq,inner_neg_left,EuclideanSpace.basisFun_inner,neg_eq_zero]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 _ 1) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap (t p) n h ∈ nullDomain := hn
    change t p 1+(Face.scale n)⁻¹*h 1=1 at hq
    rw [t_shape,hp] at hq
    have hh : (Face.scale n)⁻¹*h 1=0 := by linarith
    exact (mul_eq_zero.mp hh).resolve_left (inv_ne_zero (scale_pos n).ne')
  · intro h hh
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨1,show Face.localMap (t p) 1 h ∈ nullDomain from ?_⟩
    change t p 1+(Face.scale 1)⁻¹*h 1=1
    rw [t_shape,hp,show h 1=0 from hh,mul_zero,add_zero]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {p : V} (hp : p 2=1)
    {D : Set U} (hD : D ⊆ fitDomain) (ht : t p ∈ D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    Consistent P m.estimate (t p) := by
  apply consistent_of_positive_excludes m (domain:=D) (K:=D) (truth:=t p)
    (C:=meanGap s (L p) (t p)) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,hE⟩ := StudentSmallDf.excludes_outside_ball (positive_truth hp) s (T:=1) le_rfl hε
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw q hq
    have hh := hE n w hw (chart p q) ⟨chart_mem (hD hq.1),?_⟩
    · simpa [meanGap,L,chart_truth] using hh
    · intro he
      have hd : dist (chart p q) p < ε := he
      have heq := (chart_isometry p).dist_eq q (t p)
      rw [chart_truth p] at heq
      exact hq.2.not_gt (heq ▸ hd)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 ht) (by positivity))⟩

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
  have S := scoreMoments hp
  have hv : -EuclideanSpace.basisFun (Fin 2) ℝ 1 ≠ 0 := by
    intro h
    have hh := congrArg (fun q : U ↦ q 1) h
    simp [EuclideanSpace.basisFun_apply] at hh
  have hD := (mle_limit_face hp s m hm).2
  have hF := (mle_limit_restricted hp null_subset null_convex (null_truth hp) s f hf).2
  exact profiled_lr H S (mean_hessian hp) s fit_convex null_convex (fit_truth hp) (null_truth hp)
    hv (fit_tangent hp) (null_tangent hp) m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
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

theorem fit_convex : Convex ℝ fitDomain :=
  ((convex_Ici (0:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 2).toLinearMap)).inter
    ((convex_Iic (1:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 2).toLinearMap))

theorem null_convex : Convex ℝ nullDomain :=
  (convex_singleton (1:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 2).toLinearMap)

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
    ∀ᶠ n in atTop, 0≤Face.localMap (t p) n h 2 := by
  have hs : Tendsto (fun n : ℕ ↦ (Face.scale n)⁻¹) atTop (𝓝 0) := by
    refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [Face.scale_eq hn]; rfl
  have hl : Tendsto (fun n : ℕ ↦ t p 2+(Face.scale n)⁻¹*h 2) atTop (𝓝 (t p 2)) := by
    simpa using tendsto_const_nhds.add (hs.mul_const (h 2))
  have hpos : 0<t p 2 := by rw [t_shape,hp]; norm_num
  exact (hl.eventually (Ioi_mem_nhds hpos)).mono fun _ hn ↦ hn.le

theorem fit_tangent {p : V} (hp : p 2=1) :
    tangent fitDomain (t p) = {h | 0 ≤ ⟪-EuclideanSpace.basisFun (Fin 3) ℝ 2,h⟫_ℝ} := by
  have he : {h : U | 0≤⟪-EuclideanSpace.basisFun (Fin 3) ℝ 2,h⟫_ℝ} = {h : U | h 2≤0} := by
    ext h
    rw [mem_ofPred_eq,mem_ofPred_eq,inner_neg_left,EuclideanSpace.basisFun_inner,neg_nonneg]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap (t p) n h ∈ fitDomain := hn
    have hshape : Face.localMap (t p) n h 2≤1 := hq.2
    change t p 2+(Face.scale n)⁻¹*h 2≤1 at hshape
    rw [t_shape,hp] at hshape
    exact nonpos_of_mul_nonpos_right (by linarith) (inv_pos.mpr (scale_pos n))
  · intro h hh
    obtain ⟨n,hn⟩ := (local_lower hp h).exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap (t p) n h ∈ fitDomain from ⟨hn,?_⟩⟩
    change t p 2+(Face.scale n)⁻¹*h 2≤1
    rw [t_shape,hp]
    linarith [mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (scale_pos n).le) hh]

theorem null_tangent {p : V} (hp : p 2=1) :
    tangent nullDomain (t p) = {h | ⟪-EuclideanSpace.basisFun (Fin 3) ℝ 2,h⟫_ℝ=0} := by
  have he : {h : U | ⟪-EuclideanSpace.basisFun (Fin 3) ℝ 2,h⟫_ℝ=0} = {h : U | h 2=0} := by
    ext h
    rw [mem_ofPred_eq,mem_ofPred_eq,inner_neg_left,EuclideanSpace.basisFun_inner,neg_eq_zero]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 _ 2) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap (t p) n h ∈ nullDomain := hn
    change t p 2+(Face.scale n)⁻¹*h 2=1 at hq
    rw [t_shape,hp] at hq
    have hh : (Face.scale n)⁻¹*h 2=0 := by linarith
    exact (mul_eq_zero.mp hh).resolve_left (inv_ne_zero (scale_pos n).ne')
  · intro h hh
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨1,show Face.localMap (t p) 1 h ∈ nullDomain from ?_⟩
    change t p 2+(Face.scale 1)⁻¹*h 2=1
    rw [t_shape,hp,show h 2=0 from hh,mul_zero,add_zero]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {p : V} (hp : p 2=1)
    {D : Set U} (hD : D ⊆ fitDomain) (ht : t p ∈ D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    Consistent P m.estimate (t p) := by
  apply consistent_of_positive_excludes m (domain:=D) (K:=D) (truth:=t p)
    (C:=meanGap s (L p) (t p)) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,hE⟩ := StudentSmallDf.excludes_outside_ball (positive_truth hp) s (T:=1) le_rfl hε
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw q hq
    have hh := hE n w hw (chart p q) ⟨chart_mem (hD hq.1),?_⟩
    · simpa [meanGap,L,chart_truth] using hh
    · intro he
      have hd : dist (chart p q) p < ε := he
      have heq := (chart_isometry p).dist_eq q (t p)
      rw [chart_truth p] at heq
      exact hq.2.not_gt (heq ▸ hd)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 ht) (by positivity))⟩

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
  have S := scoreMoments hp
  have hv : -EuclideanSpace.basisFun (Fin 3) ℝ 2 ≠ 0 := by
    intro h
    have hh := congrArg (fun q : U ↦ q 2) h
    simp [EuclideanSpace.basisFun_apply] at hh
  have hD := (mle_limit_face hp s m hm).2
  have hF := (mle_limit_restricted hp null_subset null_convex (null_truth hp) s f hf).2
  exact profiled_lr H S (mean_hessian hp) s fit_convex null_convex (fit_truth hp) (null_truth hp)
    hv (fit_tangent hp) (null_tangent hp) m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ (f.measurable_estimate n).aemeasurable n))

end
end Asymptotics.LstCauchyAllFree
end
