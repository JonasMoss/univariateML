module

public import Asymptotics.Families.LomaxRegular
public import Asymptotics.Families.BurrTransfer
import all Asymptotics.Families.LomaxConfine
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Derive the Lomax limit from a held Burr fit

## Deviations

Both Lomax coefficients are free and positive. Burr power is fixed at one.
The comparison uses log observations and restores rate by coordinate inversion.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal
namespace Asymptotics.Lomax.BurrCheck
open BurrTransfer

local notation "V" => Lomax.Parameter
local notation "W" => Burr.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
def e : Fin 2 ↪ Fin 3 := (1 : Fin 3).succAboveEmb
def b : Fin 2 → Bool := fun i ↦ i == 1
noncomputable def embed (p : V) : W := WithLp.toLp 2 ![p 0,1,(p 1)⁻¹]
noncomputable def A (p : V) := inversionJacobian b (Held.freeTruth e (embed p))
noncomputable def J (p : V) := (Burr.information (embed p)).submatrix e e

variable {p : V}

theorem mem (hp : p ∈ reportedDomain) : embed p ∈ Burr.reportedDomain :=
  ⟨hp.1,one_pos,inv_pos.mpr hp.2⟩

theorem nz (hp : p ∈ reportedDomain) :
    ∀ i, b i = true → Held.freeTruth e (embed p) i ≠ 0 := by
  intro i hi
  fin_cases i
  · contradiction
  · exact inv_ne_zero hp.2.ne'

theorem chart_eq (p : V) : Burr.toChart (embed p) = burrChart (toPair p) := by
  change (p 0,(1:ℝ),log (p 1)⁻¹) = (p 0,(1:ℝ),-log (p 1))
  rw [Real.log_inv]

theorem map_eq (hp : p ∈ reportedDomain) :
    (Burr.reportedLaw (embed p)).map exp = reportedLaw p := by
  rw [Burr.reportedLaw,chart_eq]
  exact burr_map_exp (p := toPair p) hp

theorem tangent (u : V) :
    Held.includeCoordinates e u = (WithLp.toLp 2 ![u 0,0,u 1] : W) := by
  ext i
  fin_cases i
  · exact Held.includeCoordinates_free e u 0
  · apply Held.includeCoordinates_held
    rintro ⟨i,hi⟩
    fin_cases i <;> contradiction
  · exact Held.includeCoordinates_free e u 1

theorem projection (hp : p ∈ reportedDomain) (u : V) (y : ℝ) :
    ⟪Burr.score y (embed p),Held.includeCoordinates e u⟫ =
    ⟪score (exp y) p,op (A p) u⟫ := by
  have h1 : 0 < p 1 := hp.2
  have ha : op (A p) u = (WithLp.toLp 2 ![u 0,-(p 1)^2 * u 1] : V) := by
    apply WithLp.ofLp_injective 2
    rw [Matrix.ofLp_toEuclideanCLM]
    funext i
    fin_cases i <;> simp [A,inversionJacobian,b,Held.freeTruth,
      embed,Matrix.mulVec,dotProduct,Fin.sum_univ_two,e,Fin.succAboveEmb,Fin.succAbove]
  rw [ha,tangent]
  simp [Burr.score,Burr.lin,Burr.slope,Burr.sigmoid,Burr.displacement,embed,
    score,shapeScore,rateScore,toPair,positiveObs,exp_pos,UnivariateML.BurrHeld.softplus,
    PiLp.inner_apply,Fin.sum_univ_succ,Real.log_inv,sub_neg_eq_add,
    exp_add,exp_log h1,mul_comm (exp y) (p 1)]
  field_simp

private theorem eq_information {I J : Matrix (Fin 2) (Fin 2) ℝ}
    (hi : I.PosDef) (hj : J.PosDef)
    (h : ∀ v : V, ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) I v,v⟫ = ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) J v,v⟫) : I = J := by
  apply (toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)).injective
  apply ContinuousLinearMap.ext
  intro u
  apply ext_inner_right ℝ
  intro v
  change ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) I u,v⟫ = ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) J u,v⟫
  have hh := h (u+v)
  simp only [map_add,inner_add_left,inner_add_right] at hh
  have sym {M : Matrix (Fin 2) (Fin 2) ℝ} (hm : M.PosDef) :
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) M v,u⟫ = ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) M u,v⟫ :=
    (information_inner_comm hm.isHermitian v u).trans (real_inner_comm _ _)
  rw [sym hi,sym hj,h u,h v] at hh
  linarith

theorem information_eq (hp : p ∈ reportedDomain) :
    Reparam.targetInformation (A p) (J p) = information p := by
  have hA : IsUnit (A p) := inversionJacobian_isUnit _ _ (nz hp)
  have he : J p = (A p)ᵀ * information p * A p := by
    apply eq_information
    · exact (Burr.information_posDef (mem hp)).submatrix e.injective
    · exact (Matrix.IsUnit.posDef_star_left_conjugate_iff hA).mpr (information_posDef hp)
    intro u
    rw [J,← Held.includeCoordinates_information,Held.information_quadratic,
      ← Burr.score_variance (mem hp)]
    have h := score_variance hp (op (A p) u)
    have hm : Measurable (fun x ↦ ⟪score x p,op (A p) u⟫) :=
      (show Continuous (fun z : V ↦ ⟪z,op (A p) u⟫) by fun_prop).measurable.comp (scoreMoments hp).measurable_score
    rw [← map_eq hp,variance_map hm.aemeasurable measurable_exp.aemeasurable] at h
    simp_rw [projection hp]
    simp only [Function.comp_def] at h
    rw [h]
    have ha : (op (A p)).adjoint = op (A p)ᵀ :=
      (map_star (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)) (A p)).symm
    simp only [map_mul,← ha]
    exact ((op (A p)).adjoint_inner_left u (op (information p) (op (A p) u))).symm
  rw [Reparam.targetInformation,he,← Matrix.mul_assoc,← Matrix.mul_assoc,← Matrix.transpose_mul,
    Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hA),Matrix.transpose_one,one_mul,Matrix.mul_assoc,
    Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hA),mul_one]

noncomputable def F (p z : V) :=
  Held.chart (Held.includeCoordinates e) (embed p) (Held.freeTruth e (embed p)) z

theorem F_eq (p z : V) : F p z = WithLp.toLp 2 ![z 0,1,z 1] := by
  ext i
  fin_cases i
  · exact Held.chart_free e (embed p) z 0
  · exact Held.chart_held e (embed p) z (i := 1) (by
      rintro ⟨j,hj⟩
      fin_cases j <;> contradiction)
  · exact Held.chart_free e (embed p) z 1

theorem domain_eq (p : V) :
    invert b ⁻¹' (F p ⁻¹' Burr.reportedDomain) = reportedDomain := by
  ext z
  change F p (invert b z) ∈ Burr.reportedDomain ↔ z ∈ reportedDomain
  rw [F_eq]
  change (0 < z 0 ∧ 0 < (1:ℝ) ∧ 0 < (z 1)⁻¹) ↔ 0 < z 0 ∧ 0 < z 1
  simp

theorem truth (p : V) : invert b (Held.freeTruth e (embed p)) = p := by
  ext i
  fin_cases i
  · rfl
  · exact inv_inv (p 1)

private theorem shift (p q : V) (hq : q ∈ reportedDomain) (x : ℝ) :
    Burr.reportedLogDensity (logObs x) (F p (invert b q)) =
    reportedLogDensity x q + logObs x := by
  rw [F_eq]
  change Burr.logDensity (logObs x) (Burr.toChart (embed q)) = _
  rw [chart_eq,burr_logDensity (p := toPair q) hq,logObs,exp_log (positiveObs_pos x)]
  rfl

theorem via_burr {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ reportedDomain) (sample : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample reportedLogDensity reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let s := burrSample (p := toPair p) hp sample
  let t : IIDSample P (Burr.reportedLaw (embed p)) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [Burr.reportedLaw,chart_eq]; exact s.law i⟩
  let L := fun y z ↦ Burr.reportedLogDensity y (F p z)
  have hm : MaximizesInProbability t (fun y z ↦ L y (invert b z))
      (invert b ⁻¹' (F p ⁻¹' Burr.reportedDomain)) m := by
    rw [domain_eq]
    refine (IIDSample.maximizes_shift_iff (s := sample) (t := t)
      (c := fun i w ↦ logObs (sample.obs i w)) ?_ m).mpr hmax
    exact fun i w q hq ↦ shift p q hq _
  have H := transfer_inversion (L := L) (D := F p ⁻¹' Burr.reportedDomain)
    (I := J p) t b (nz hp) (Burr.mle_limit_held_log e (mem hp) t) m hm
  rw [truth] at H
  rw [← information_eq hp]
  exact H

#print axioms information_eq
#print axioms via_burr

end Asymptotics.Lomax.BurrCheck
end
