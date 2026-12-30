module

public import Asymptotics.Families.PearsonIVCoordinates
public import Asymptotics.Families.PearsonIVPowerFace
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global pointwise limits for all Pearson IV fits

Every injection of the free coordinates defines the implemented fit.
The power bound is active only when fitting location, scale and power
together at power one. The limiting optimization then takes place on
the half-space with nonnegative free power displacement.

## Deviations

These are global likelihood results. The estimating sequence may fail to
maximize on events of vanishing probability. Measurable selections satisfy
this requirement. We do not certify any numerical optimization method.
-/

@[expose] public section

open Filter Topology MeasureTheory ProbabilityTheory Set

namespace Asymptotics.PearsonIV.Mixed.Slice

noncomputable section

open Face FaceHessianCommon

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem regular (hp : p ∈ proper) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (hb : bounded e → 1 < p 2) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability s (ℓ e p) (domain e p) m) :
    Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  held_mle_limit hp s e (interior hp e hb) m (consistent hp s e (fun h ↦ (hb h).le) m hm) hm

theorem exists_regular (hp : p ∈ proper) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (hb : bounded e → 1 < p 2) :
    ∃ m : EstimatorSequence Ω F, MaximizesInProbability s (ℓ e p) (domain e p) m ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 (Held.freeTruth e p))) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨m,_,hs,hm,_⟩ := selection hp s e (fun h ↦ (hb h).le)
  exact ⟨m,hm,hs,regular hp s e hb m hm⟩

theorem constrained (hp : p ∈ proper) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (hb : bounded e → 1 ≤ p 2) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability s (ℓ e p) (domain e p) m) :
    let M := (information p).submatrix e e
    let b := argmax (C := tangent (domain e p) (Held.freeTruth e p)) isClosed_closure
      (zero_mem_tangent _ _ (truth hp e hb))
      (matrixInformation ((moments hp).posDef.submatrix e.injective))
    TendstoInDistribution (rootNError m.estimate (Held.freeTruth e p)) atTop
      (b ∘ (op M : F → F)) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) :=
  convex_held_mle_limit hp s e (domain_convex e p) (truth hp e hb) m
    (consistent hp s e hb m hm) hm

theorem power_tangent (hp : p ∈ proper) (e : Fin k ↪ Fin 4) (hb : bounded e)
    (h1 : p 2 = 1) (i : Fin k) (hi : e i = 2) :
    tangent (domain e p) (Held.freeTruth e p) = {x : F | 0 ≤ x i} := by
  let t := Held.freeTruth e p
  have ht : t i = 1 := by change p (e i) = 1; rw [hi,h1]
  have he (n : ℕ) (x : F) : 1 ≤ chart e p (localMap t n x) 2 ↔ 0 ≤ x i := by
    rw [← hi,chart,Held.chart_free,localMap_apply,PiLp.add_apply,PiLp.smul_apply,ht]
    simp only [smul_eq_mul,le_add_iff_nonneg_right,
      mul_nonneg_iff_of_pos_left (inv_pos.mpr (Face.scale_pos n))]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const (PiLp.continuous_apply 2 _ i))
    intro x hx
    obtain ⟨n,hn⟩ := mem_iUnion.mp hx
    exact (he n x).mp (((mem_domain e p _).mp hn).2 hb)
  · intro x hx
    have hs : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    have hl : Tendsto (fun n : ℕ ↦ t + (Real.sqrt (n : ℝ))⁻¹ • x) atTop (𝓝 t) := by
      simpa using tendsto_const_nhds.add (hs.smul_const x)
    have hm : Tendsto (chart e p) (𝓝 t) (𝓝 p) := by
      simpa only [t,chart_truth] using ((iso e p).continuous.tendsto t)
    obtain ⟨n,hn,hn'⟩ := ((eventually_gt_atTop (0 : ℕ)).and
      ((hm.comp hl).eventually (open_proper.mem_nhds hp))).exists
    apply local_subset_tangent _ _ n
    apply (mem_domain e p (localMap t n x)).mpr
    refine ⟨?_,fun _ ↦ (he n x).mpr hx⟩
    rw [localMap_apply,scale_eq hn]
    exact hn'

open RealInnerProductSpace Matrix
open scoped Matrix InnerProductSpace

set_option maxHeartbeats 600000 in
-- Normalize the half-space projection and the inverse information in one statement.
theorem power_boundary (hp : p ∈ proper) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (hb : bounded e) (h1 : p 2 = 1) (i : Fin k) (hi : e i = 2)
    (m : EstimatorSequence Ω F) (hm : MaximizesInProbability s (ℓ e p) (domain e p) m) :
    let M := (information p).submatrix e e
    let w := op M⁻¹ (EuclideanSpace.basisFun (Fin k) ℝ i)
    TendstoInDistribution (rootNError m.estimate (Held.freeTruth e p)) atTop
      (fun z : F ↦ z + (max 0 (-(z i)) / w i) • w) (fun _ ↦ P)
      (multivariateGaussian 0 M⁻¹) := by
  let t := Held.freeTruth e p
  let C := tangent (domain e p) t
  let M := (information p).submatrix e e
  let v := EuclideanSpace.basisFun (Fin k) ℝ i
  let w := op M⁻¹ v
  have hM : M.PosDef := (moments hp).posDef.submatrix e.injective
  have hv : v ≠ 0 := (EuclideanSpace.basisFun (Fin k) ℝ).toBasis.ne_zero i
  have hw : op M w = v := by
    unfold w
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv M ((Matrix.isUnit_iff_isUnit_det _).mp hM.isUnit),map_one]
    rfl
  have hpos : 0 < ⟪v,w⟫_ℝ := by
    change 0 < ⟪v,op M⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr hM).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hc : C = {x : F | 0 ≤ ⟪v,x⟫_ℝ} := by
    simpa only [v,EuclideanSpace.basisFun_inner] using power_tangent hp e hb h1 i hi
  have ht := truth hp e (fun _ ↦ h1.ge)
  have h0 : 0 ∈ C := zero_mem_tangent _ _ ht
  let I := matrixInformation hM
  let b := argmax (C := C) isClosed_closure h0 I
  have he : (b ∘ (op M : F → F)) = (fun z : F ↦ z + (max 0 (-(z i)) / w i) • w) := by
    funext z
    obtain ⟨hu,hum,_⟩ := halfspace_quadratic I (rfl : op M z = op M z) hw hpos
    rw [← hc] at hu hum
    obtain ⟨ha,ham⟩ := argmax_spec (C := C) isClosed_closure h0 I (op M z)
    have heq := argmax_unique (tangent_convex _ _ (domain_convex e p) ht) I ha hu ham hum
    simpa only [Function.comp_apply,b,v,EuclideanSpace.basisFun_inner] using heq
  have hl := constrained hp s e (fun _ ↦ h1.ge) m hm
  change TendstoInDistribution (rootNError m.estimate t) atTop
    (b ∘ (op M : F → F)) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) at hl
  rw [he] at hl
  exact hl

end
end Asymptotics.PearsonIV.Mixed.Slice
end
