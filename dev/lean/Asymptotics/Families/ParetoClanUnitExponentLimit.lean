module

public import Asymptotics.Families.ParetoClanUnitEndpointProfile
public import Asymptotics.Families.SupportExtremePlugIn
public import Asymptotics.Face.Halfspace
import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.ParetoClanUnitExponentLimit
open ParetoClanMixed ParetoClanCriticalJoint ParetoClanEdgeScore
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => GB2.Parameter
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def gradient (p : V) (e : Fin k ↪ Fin 4) : F :=
  (Held.includeCoordinates e).adjoint (WithLp.toLp 2 ![p 1,p 0,0,0])

theorem gradient_inner (p : V) (e : Fin k ↪ Fin 4) (v : F) :
    ⟪gradient p e,v⟫ = p 1*Held.includeCoordinates e v 0+p 0*Held.includeCoordinates e v 1 := by
  unfold gradient
  rw [ContinuousLinearMap.adjoint_inner_left]
  rw [PiLp.inner_apply]
  simp only [Real.inner_apply]
  rw [Fin.sum_univ_four]
  simp

theorem gradient_ne_zero {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4)
    (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e) : gradient p e≠0 := by
  intro h
  rcases hfree with ⟨j,hj⟩ | ⟨j,hj⟩
  · have H := gradient_inner p e (EuclideanSpace.single j 1)
    rw [h,Held.includeCoordinates_single,hj] at H
    simp at H
    exact hp.2.1.ne' H.symm
  · have H := gradient_inner p e (EuclideanSpace.single j 1)
    rw [h,Held.includeCoordinates_single,hj] at H
    simp at H
    exact hp.1.ne' H.symm

noncomputable def variance (p : V) (e : Fin k ↪ Fin 4) :=
  ⟪op (freeInformation p e)⁻¹ (gradient p e),gradient p e⟫

theorem variance_pos {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4)
    (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e) : 0<variance p e := by
  have hI := (freeMoments hp e).posDef
  let H := Face.matrixInformation (Matrix.posDef_inv_iff.mpr hI)
  have h := H.lower (gradient p e)
  exact (mul_pos H.positive (sq_pos_of_ne_zero (norm_ne_zero_iff.mpr (gradient_ne_zero hp e hfree)))).trans_le h

/-- The exponent estimate of the deleted unit-edge fit has a genuinely
nondegenerate first-order fluctuation whenever either factor is free. -/
theorem exponent_limit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (m : ℕ→Ω→F) (hlim : TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*
      (scaledNuisance p e n (m n w) 0*scaledNuisance p e n (m n w) 1-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (variance p e).toNNReal) := by
  let Q := multivariateGaussian 0 (freeInformation p e)⁻¹
  let L := innerSL ℝ (gradient p e)
  have hQ : Q.map L=gaussianReal 0 (variance p e).toNNReal := by
    have hI := Matrix.posDef_inv_iff.mpr (freeMoments hp e).posDef
    have hmean : (∫ x,L x ∂Q)=0 := by
      calc
        _ = L (∫ x : F,id x ∂Q) := L.integral_comp_comm (φ:=id) IsGaussian.integrable_id
        _ = 0 := by rw [integral_id_multivariateGaussian']; exact map_zero _
    have hvar : Var[L;Q]=variance p e := by
      have hi : MemLp (id : F→F) 2 Q := IsGaussian.memLp_two_id
      change Var[fun x ↦ ⟪gradient p e,x⟫;Q] = _
      rw [← covarianceBilin_self hi,covarianceBilin_multivariateGaussian hI.posSemidef,
        ← inner_toEuclideanCLM,real_inner_comm]
      rfl
    rw [IsGaussian.map_eq_gaussianReal L,hmean,hvar]
  have H := hlim.continuous_comp L.continuous
  have hbase : TendstoInDistribution (fun n w ↦ L (m n w)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (variance p e).toNNReal) := by
    refine ⟨fun n ↦ H.forall_aemeasurable n,aemeasurable_id,?_⟩
    have he : Q.map (L ∘ id)= (gaussianReal 0 (variance p e).toNNReal).map id := by
      rw [Measure.map_id,Function.comp_id,hQ]
    let : IsProbabilityMeasure (Q.map (L ∘ id)) := (Measure.isProbabilityMeasure_map_iff
      (L.continuous.measurable.comp measurable_id).aemeasurable).mpr inferInstance
    have hEq : (⟨Q.map (L ∘ id),inferInstance⟩ : ProbabilityMeasure ℝ) =
        ⟨(gaussianReal 0 (variance p e).toNNReal).map id,inferInstance⟩ := Subtype.ext he
    exact hEq ▸ H.tendsto
  have herr : TendstoInMeasure P (fun (n : ℕ) w ↦
      sqrt (n:ℝ)*(scaledNuisance p e n (m n w) 0*scaledNuisance p e n (m n w) 1-1)-
      L (m n w)) atTop (fun _ ↦ 0) := by
    let A := Held.includeCoordinates e
    have H0 := hlim.continuous_comp (g:=fun v : F ↦ A v 0*A v 1) (by fun_prop)
    have H1 := SupportExtremePlugIn.mul_vanishing (boundedInProbability_of_limit H0)
      (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
    apply H1.congr' _ EventuallyEq.rfl
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply ae_of_all
    intro w
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    change (sqrt (n:ℝ))⁻¹*(A (m n w) 0*A (m n w) 1)=
      sqrt (n:ℝ)*(scaledNuisance p e n (m n w) 0*scaledNuisance p e n (m n w) 1-1)-L (m n w)
    rw [show L (m n w)=p 1*A (m n w) 0+p 0*A (m n w) 1 from gradient_inner p e _]
    unfold scaledNuisance
    simp only [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
    change _=sqrt (n:ℝ)*((p 0+(sqrt (n:ℝ))⁻¹*A (m n w) 0)*
      (p 1+(sqrt (n:ℝ))⁻¹*A (m n w) 1)-1)-_
    rw [← ha]
    field_simp [hs.ne']
    <;> ring
  apply limit_of_sub_tendstoInMeasure hbase _ herr
  intro n
  have hm := hlim.forall_aemeasurable n
  have hq : Continuous (scaledNuisance p e n) := by unfold scaledNuisance; fun_prop
  exact ((((PiLp.continuous_apply 2 _ 0).comp hq).measurable.comp_aemeasurable hm).mul
    (((PiLp.continuous_apply 2 _ 1).comp hq).measurable.comp_aemeasurable hm)).sub_const 1 |>.const_mul _


theorem conditional_subunit_probability {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e)
    (s : IIDSample P (distanceLaw p)) (m : ℕ→Ω→F)
    (hlim : TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) :
    Tendsto (fun n ↦ P {w | scaledNuisance p e n (m n w) 0*scaledNuisance p e n (m n w) 1≤1})
      atTop (𝓝 (1/2:ℝ≥0∞)) := by
  let v := (variance p e).toNNReal
  have hv : v≠0 := (Real.toNNReal_pos.mpr (variance_pos hp e hfree)).ne'
  let := nullSingletonClass_gaussianReal (μ:=0) hv
  have H := exponent_limit hp ha e s m hlim
  have hnull : (gaussianReal 0 v).map id (frontier (Iic (0:ℝ)))=0 := by
    rw [Measure.map_id,frontier_Iic,measure_singleton]
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' H.tendsto hnull
  change Tendsto (fun (n : ℕ) ↦ (P.map (fun w ↦ sqrt (n:ℝ)*
    (scaledNuisance p e n (m n w) 0*scaledNuisance p e n (m n w) 1-1))) (Iic 0))
      atTop (𝓝 ((gaussianReal 0 v).map id (Iic 0))) at ht
  rw [Measure.map_id,Face.gaussian_half_nonpositive v hv] at ht
  apply ht.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [Measure.map_apply_of_aemeasurable (H.forall_aemeasurable n) measurableSet_Iic]
  congr 1
  ext w
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  change sqrt (n:ℝ)*(scaledNuisance p e n (m n w) 0*scaledNuisance p e n (m n w) 1-1)≤0 ↔ scaledNuisance p e n (m n w) 0*scaledNuisance p e n (m n w) 1≤1
  constructor
  · intro h
    by_contra! hh
    exact (not_lt_of_ge h) (mul_pos hs (sub_pos.mpr hh))
  · intro h
    exact mul_nonpos_of_nonneg_of_nonpos hs.le (sub_nonpos.mpr h)

end Asymptotics.ParetoClanUnitExponentLimit
