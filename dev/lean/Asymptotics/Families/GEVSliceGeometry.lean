module

public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.Reparam.Delta
import Mathlib.Analysis.InnerProductSpace.PiL2

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GEVRegular
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "F" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- Pull back the tangent plane in reported coordinates under an
invertible Jacobian, and equip it with orthonormal coordinates. -/
theorem exists_slice_basis (e : Fin 2 ↪ Fin 3) (J : Matrix (Fin 3) (Fin 3) ℝ)
    (hJ : IsUnit J) :
    ∃ A : F →L[ℝ] V, Isometry A ∧
      range A = range ((op J⁻¹).comp (Held.includeCoordinates e)) := by
  let C := (op J⁻¹).comp (Held.includeCoordinates e)
  have hJ' : Function.Injective (op J⁻¹) :=
    (ContinuousLinearMap.isUnit_iff_bijective.mp
      ((Matrix.isUnit_nonsing_inv_iff.mpr hJ).map (op))).1
  have hC : Function.Injective C := hJ'.comp (Held.includeCoordinates_isometry e).injective
  let S := C.toLinearMap.range
  have hdim : Module.finrank ℝ S=2 := by
    rw [LinearMap.finrank_range_of_inj hC]
    simp
  let b : OrthonormalBasis (Fin 2) ℝ S := (stdOrthonormalBasis ℝ S).reindex (finCongr hdim)
  let A := S.subtypeₗᵢ.comp b.repr.symm.toLinearIsometry
  refine ⟨A.toContinuousLinearMap,A.isometry,?_⟩
  ext v
  constructor
  · rintro ⟨z,rfl⟩
    exact (b.repr.symm z).property
  · rintro ⟨z,rfl⟩
    let w : S := ⟨C z,⟨z,rfl⟩⟩
    exact ⟨b.repr w,by change ((b.repr.symm (b.repr w):S):V)=C z; simp [w]⟩

theorem zero_held_iff_range (e : Fin 2 ↪ Fin 3) (v : V) :
    v∈range (Held.includeCoordinates e) ↔ ∀ i ∉ range e, v i=0 := by
  have h := Held.chart_range e (0:V)
  have he : Held.chart (Held.includeCoordinates e) 0 (Held.freeTruth e 0)=Held.includeCoordinates e := by
    funext z
    have hz : Held.freeTruth e (0:V)=0 := rfl
    simp [Held.chart,hz]
  rw [he] at h
  exact Set.ext_iff.mp h v

theorem slice_basis_mem {e : Fin 2 ↪ Fin 3} {J : Matrix (Fin 3) (Fin 3) ℝ}
    (hJ : IsUnit J) {A : F →L[ℝ] V}
    (hr : range A=range ((op J⁻¹).comp (Held.includeCoordinates e))) (v : V) :
    v∈range A ↔ op J v∈range (Held.includeCoordinates e) := by
  have hinv : (op J).comp (op J⁻¹) = ContinuousLinearMap.id ℝ V := by
    change op J * op J⁻¹=1
    rw [← map_mul,Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hJ),map_one]
  have hinv' : (op J⁻¹).comp (op J) = ContinuousLinearMap.id ℝ V := by
    change op J⁻¹ * op J=1
    rw [← map_mul,Matrix.nonsing_inv_mul _ ((Matrix.isUnit_iff_isUnit_det _).mp hJ),map_one]
  rw [hr]
  constructor
  · rintro ⟨z,rfl⟩
    exact ⟨z,by simpa using (DFunLike.congr_fun hinv (Held.includeCoordinates e z)).symm⟩
  · rintro ⟨z,hz⟩
    refine ⟨z,?_⟩
    change op J⁻¹ (Held.includeCoordinates e z)=v
    rw [hz]
    exact DFunLike.congr_fun hinv' v

theorem slice_basis_chart {e : Fin 2 ↪ Fin 3} {J : Matrix (Fin 3) (Fin 3) ℝ}
    (hJ : IsUnit J) {A : F →L[ℝ] V}
    (hr : range A=range ((op J⁻¹).comp (Held.includeCoordinates e))) (p q : V) :
    q∈range (Held.chart A p 0) ↔ ∀ i ∉ range e, (op J (q-p)) i=0 := by
  rw [← zero_held_iff_range,← slice_basis_mem hJ hr]
  constructor
  · rintro ⟨z,rfl⟩
    exact ⟨z,by simp [Held.chart]⟩
  · rintro ⟨z,hz⟩
    exact ⟨z,by simp [Held.chart,hz]⟩

@[expose] noncomputable def sliceJacobian (e : Fin 2 ↪ Fin 3)
    (J : Matrix (Fin 3) (Fin 3) ℝ) (A : F →L[ℝ] V) : Matrix (Fin 2) (Fin 2) ℝ :=
  (op).symm ((Held.includeCoordinates e).adjoint.comp ((op J).comp A))

theorem sliceJacobian_apply (e : Fin 2 ↪ Fin 3)
    (J : Matrix (Fin 3) (Fin 3) ℝ) (A : F →L[ℝ] V) (z : F) :
    op (sliceJacobian e J A) z=(Held.includeCoordinates e).adjoint (op J (A z)) := by
  simp [sliceJacobian]

theorem sliceJacobian_factor {e : Fin 2 ↪ Fin 3} {J : Matrix (Fin 3) (Fin 3) ℝ}
    (hJ : IsUnit J) {A : F →L[ℝ] V}
    (hr : range A=range ((op J⁻¹).comp (Held.includeCoordinates e))) :
    (op J).comp A=(Held.includeCoordinates e).comp (op (sliceJacobian e J A)) := by
  ext1 z
  have hz : op J (A z)∈range (Held.includeCoordinates e) :=
    (slice_basis_mem hJ hr _).mp ⟨z,rfl⟩
  obtain ⟨u,hu⟩ := hz
  change op J (A z)=Held.includeCoordinates e (op (sliceJacobian e J A) z)
  rw [sliceJacobian_apply,← hu]
  have h := (Held.includeCoordinates e).isometry_iff_adjoint_comp_self.mp
    (Held.includeCoordinates_isometry e)
  rw [show (Held.includeCoordinates e).adjoint (Held.includeCoordinates e u)=u from
    DFunLike.congr_fun h u]

theorem sliceJacobian_unit {e : Fin 2 ↪ Fin 3} {J : Matrix (Fin 3) (Fin 3) ℝ}
    (hJ : IsUnit J) {A : F →L[ℝ] V} (ha : Isometry A)
    (hr : range A=range ((op J⁻¹).comp (Held.includeCoordinates e))) :
    IsUnit (sliceJacobian e J A) := by
  have hi : Function.Injective (op J) :=
    (ContinuousLinearMap.isUnit_iff_bijective.mp (hJ.map op)).1
  have hB : Function.Injective (op (sliceJacobian e J A)) := by
    intro z w h
    apply ha.injective
    apply hi
    have hf := sliceJacobian_factor hJ hr
    exact (DFunLike.congr_fun hf z).trans (congrArg (Held.includeCoordinates e) h) |>.trans
      (DFunLike.congr_fun hf w).symm
  have hu : IsUnit (op (sliceJacobian e J A)) := by
    apply ContinuousLinearMap.isUnit_iff_bijective.mpr
    exact ⟨hB, LinearMap.injective_iff_surjective.mp hB⟩
  simpa using hu.map (op).symm

theorem slice_information_report {e : Fin 2 ↪ Fin 3} {J : Matrix (Fin 3) (Fin 3) ℝ}
    (hJ : IsUnit J) {A : F →L[ℝ] V} (ha : Isometry A)
    (hr : range A=range ((op J⁻¹).comp (Held.includeCoordinates e)))
    (I : Matrix (Fin 3) (Fin 3) ℝ) :
    Reparam.targetInformation (sliceJacobian e J A) (Held.information A I)=
      (Reparam.targetInformation J I).submatrix e e := by
  let B := sliceJacobian e J A
  have hB := sliceJacobian_unit hJ ha hr
  have hf := sliceJacobian_factor hJ hr
  have hinv : (op J⁻¹).comp (op J)=ContinuousLinearMap.id ℝ V := by
    change op J⁻¹ * op J=1
    rw [← map_mul,Matrix.nonsing_inv_mul _ ((Matrix.isUnit_iff_isUnit_det _).mp hJ),map_one]
  have hinvB : (op B).comp (op B⁻¹)=ContinuousLinearMap.id ℝ F := by
    change op B * op B⁻¹=1
    rw [← map_mul,Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hB),map_one]
  have hC : A.comp (op B⁻¹)=(op J⁻¹).comp (Held.includeCoordinates e) := by
    calc
      _ = (op J⁻¹).comp (((op J).comp A).comp (op B⁻¹)) := by rw [ContinuousLinearMap.comp_assoc,← ContinuousLinearMap.comp_assoc (op J⁻¹) (op J),hinv,ContinuousLinearMap.id_comp]
      _ = _ := by
        rw [hf]
        ext1 z
        have hz := DFunLike.congr_fun hinvB z
        change op B (op B⁻¹ z)=z at hz
        change op J⁻¹ (Held.includeCoordinates e (op B (op B⁻¹ z)))=_
        rw [hz]
        rfl
  rw [← Held.includeCoordinates_information]
  apply (op).injective
  change op (Reparam.targetInformation B (Held.information A I)) =
    op (Held.information (Held.includeCoordinates e) (Reparam.targetInformation J I))
  rw [Held.information_operator]
  simp only [Reparam.targetInformation, map_mul, ← Matrix.conjTranspose_eq_transpose_of_trivial,
    ← Matrix.star_eq_conjTranspose, map_star, ContinuousLinearMap.star_eq_adjoint,
    Held.information_operator]
  change ((op B⁻¹).adjoint.comp (A.adjoint.comp ((op I).comp A))).comp (op B⁻¹) =
    (Held.includeCoordinates e).adjoint.comp
      ((((op J⁻¹).adjoint.comp (op I)).comp (op J⁻¹)).comp (Held.includeCoordinates e))
  have hl : ((op B⁻¹).adjoint.comp (A.adjoint.comp ((op I).comp A))).comp (op B⁻¹) =
      (A.comp (op B⁻¹)).adjoint.comp ((op I).comp (A.comp (op B⁻¹))) := by
    rw [ContinuousLinearMap.adjoint_comp]
    simp only [ContinuousLinearMap.comp_assoc]
  have hr' : (Held.includeCoordinates e).adjoint.comp
      ((((op J⁻¹).adjoint.comp (op I)).comp (op J⁻¹)).comp (Held.includeCoordinates e)) =
      ((op J⁻¹).comp (Held.includeCoordinates e)).adjoint.comp
        ((op I).comp ((op J⁻¹).comp (Held.includeCoordinates e))) := by
    rw [ContinuousLinearMap.adjoint_comp]
    simp only [ContinuousLinearMap.comp_assoc]
  rw [hl,hC,hr']

end Asymptotics.GEVRegular
end
