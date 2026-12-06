module

public import Asymptotics.Families.GEVNegativeSliceTransfer
public import Asymptotics.Families.GEVSliceGeometry

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Negative
open Asymptotics.GEVRegular
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "F" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- Every reported coordinate level set pulls back to its affine
tangent plane in signed shape, threshold and scale coordinates. -/
theorem gevReport_level_iff {p q : V} (hp : p∈vectorDomain) (hq : q∈vectorDomain)
    (i : Fin 3) :
    gevReport q i=gevReport p i ↔ (op (gevJacobian p) (q-p)) i=0 := by
  have hk : p 0≠0 := by linarith [hp.1]
  have hk' : q 0≠0 := by linarith [hq.1]
  rw [show (op (gevJacobian p) (q-p)) i =
    (gevJacobian p *ᵥ (q-p).ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  fin_cases i <;> simp [gevReport,gevJacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_three]
  · constructor <;> intro h <;> linarith
  · constructor <;> intro h <;> (try field_simp [hk,hk'] at h ⊢) <;> nlinarith
  · constructor
    · intro h
      simp [h]
    · intro h
      field_simp [hk,hk'] at h
      rcases h with h|h
      · exact False.elim (hk h)
      · linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A reported two-free-coordinate GEV slice for every truth of this
regular sign component. Competitors can have any fitted shape in the
library domain, subject only to the specified held coordinate. -/
theorem gev_held_mle_limit_near {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (s : IIDSample P (law (physicalV p))) (e : Fin 2 ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ gevVectorLog x (Held.chart (Held.includeCoordinates e)
        (gevReport p) (Held.freeTruth e (gevReport p)) z))
      (Held.chart (Held.includeCoordinates e) (gevReport p)
        (Held.freeTruth e (gevReport p)) ⁻¹' gevVectorDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e (gevReport p)) ∧
    Efficient P m.estimate (Held.freeTruth e (gevReport p))
      ((Reparam.targetInformation (gevJacobian p) (Frechet.information (p 0) (p 2))).submatrix e e) := by
  have hpD := vectorInterior_subset hp
  have hJ := gevJacobian_isUnit hpD
  obtain ⟨A,ha,hr⟩ := exists_slice_basis e (gevJacobian p) hJ
  let f := Held.chart A p 0
  let g := Held.chart (Held.includeCoordinates e) (gevReport p) (Held.freeTruth e (gevReport p))
  have hplane (q : V) (hq : q∈vectorDomain) : gevReport q∈range g ↔ q∈range f := by
    rw [show range g = _ from Held.chart_range e (gevReport p),
      show range f = range (Held.chart A p 0) from rfl, slice_basis_chart hJ hr]
    exact forall_congr' (fun i ↦ forall_congr' (fun _ ↦ gevReport_level_iff hpD hq i))
  have hforward (v : F) (hv : f v∈vectorDomain) : gevReport (f v)∈range g :=
    (hplane _ hv).mpr ⟨v,rfl⟩
  have hback (q : V) (hq : q∈gevVectorDomain) (hξ : -1/2<q 2 ∧ q 2<0)
      (hrq : q∈range g) : gevBack q∈range f := by
    have hmem := gevBack_mem hq hξ.2 hξ.1
    apply (hplane _ hmem).mp
    rwa [gevReport_back hξ.2.ne]
  let B := sliceJacobian e (gevJacobian p) A
  have hB := sliceJacobian_unit hJ ha hr
  have hder : HasFDerivAt (fun v : F ↦ Held.freeTruth e (gevReport (f v))) (op B) 0 := by
    have hf : HasFDerivAt f A 0 := by
      unfold f Held.chart
      simpa using (A.hasFDerivAt (x:=(0:F))).const_add p
    have hft : f 0=p := by simp [f,Held.chart]
    have hd : HasFDerivAt gevReport (op (gevJacobian p)) (f 0) := by
      rw [hft]; exact gevReport_derivative hpD
    have hrep := hd.comp (0:F) hf
    have hproj : Held.freeTruth e = (Held.includeCoordinates e).adjoint := by
      funext v; ext i; exact (Held.includeCoordinates_adjoint_apply e v i).symm
    rw [hproj]
    have H := ((Held.includeCoordinates e).adjoint.hasFDerivAt (x:=gevReport (f 0))).comp (0:F) hrep
    have hBop : op B=(Held.includeCoordinates e).adjoint.comp ((op (gevJacobian p)).comp A) := by
      exact (op).apply_symm_apply _
    rw [hBop]
    exact H
  have H := gev_slice_transfer hp hzero s e A ha hforward hback B hB hder m slack hs0 hs hm
  rwa [slice_information_report hJ ha hr] at H

end Asymptotics.GEVRegular.Negative
end
