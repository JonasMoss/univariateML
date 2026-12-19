module

public import Asymptotics.Families.SkewTFaceDirect
public import Asymptotics.Families.FacePeelingJoint
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon

set_option linter.style.header false

/-! # Joint skew-t fit and likelihood ratio at nonzero skew-normal slant

Both global fits are driven by the same normal vector. Each fit reports
its root-n displacement and its negative log gain over truth. Twice the
difference of the two optimized log likelihoods has the half chi-square
mixture limit.

## Deviations

The truth has finite nonzero slant and positive scale. The atom of the
limiting statistic does not by itself establish exact branch selection.
The symmetric truth needs a different local parameterization.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTFace
open HalfSkewStudentConfine (D I selection density interior_subset density_interior)
open HalfNormalSelectionConfine (alpha)
open Singular.SkewNormal (directDomain density_pos)
open SkewNormalInterior (law)
open TwoPieceStudentRegular (V)
local notation "N" => SkewNormalInterior.V
local notation "f" => Singular.SkewNormal.density
noncomputable section
variable {p : N} {q : V}

open Twopiece3NormalDirect (domain ell truth truth_mem ell_joint_measurable ell_measurable)
open Face RealInnerProductSpace
open Supp3STDirectLip (domain_convex local_feasible localRadius radius_pos)
open SkewStudentNormalInformation (information score scoreMoments)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)
local notation "e" => EuclideanSpace.basisFun (Fin 4) ℝ 3
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {s : IIDSample P (law p)} {m r : EstimatorSequence Ω V}

theorem tangent_full (hp : p ∈ directDomain) :
    tangent domain (truth p) = {u | 0 ≤ ⟪e,u⟫} := by
  rw [Supp3STDirectLip.tangent_halfspace hp]
  simp only [EuclideanSpace.basisFun_inner]

theorem tangent_face (hp : p ∈ directDomain) :
    tangent (domain ∩ nullSet) (truth p) = {u | ⟪e,u⟫ = 0} := by
  simp only [EuclideanSpace.basisFun_inner]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3)
      continuous_const)
    intro u hu
    obtain ⟨n,hn⟩ := mem_iUnion.mp hu
    have h : (0 : ℝ) + (Face.scale n)⁻¹ * u 3 = 0 := hn.2
    rw [zero_add,mul_eq_zero] at h
    exact h.resolve_left (inv_ne_zero (Face.scale_pos n).ne')
  intro u hu
  have hz : u 3 = 0 := hu
  have ht : Tendsto (fun n : ℕ ↦ (sqrt (n : ℝ))⁻¹ * ‖u‖) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp
      (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).mul_const ‖u‖
  obtain ⟨n,hn,hn'⟩ := ((eventually_gt_atTop (0 : ℕ)).and
    (ht.eventually (Iio_mem_nhds (radius_pos hp)))).exists
  have h₀ : localMap (truth p) n u 3 = 0 := by
    change (0 : ℝ) + (Face.scale n)⁻¹ * u 3 = 0
    rw [hz,mul_zero,zero_add]
  apply subset_closure
  refine mem_iUnion.mpr ⟨n,local_feasible hp ?_ h₀.ge,h₀⟩
  rw [Metric.mem_closedBall,dist_eq_norm,localMap_apply,add_sub_cancel_left,norm_smul,
    Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le),Face.scale_eq hn]
  exact hn'.le

theorem face_convex : Convex ℝ (domain ∩ nullSet) :=
  domain_convex.inter (FaceHessianCommon.coordinateNull_convex 3)

theorem face_mem (hp : p ∈ directDomain) : truth p ∈ domain ∩ nullSet := ⟨truth_mem hp,rfl⟩

def joint (p : N) (s : IIDSample P (law p)) (m r : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  (normalizedScore s (score p) n ω,fitPair s ell (truth p) (reported m) n ω,
    fitPair s ell (truth p) (reported r) n ω)

def jointLimit (hp : p ∈ directDomain) (ha : p 2 ≠ 0) (z : V) :=
  let H := Chaining.faceInformation (scoreMoments hp ha).posDef
  let u := op (information p) z
  (u,conePair domain (truth_mem hp) H u,conePair (domain ∩ nullSet) (face_mem hp) H u)

theorem joint_law (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (hm : Choice univ s m) (hr : Choice nullSet s r) :
    TendstoInDistribution (joint p s m r) atTop (jointLimit hp ha)
      (fun _ ↦ P) (multivariateGaussian 0 (information p)⁻¹) := by
  obtain ⟨he,hu⟩ := Supp3STDirectLip.expansion_nonsymmetric hp ha s
  refine peeling_nested domain_convex face_convex inter_subset_left (truth_mem hp) (face_mem hp)
    (Chaining.faceInformation (scoreMoments hp ha).posDef) hu he (reported m) (reported r)
    (full_max hp hm) (maximizes hp (Or.inr rfl) hr)
    (consistent hp (mem_univ _) hm) (consistent hp rfl hr) ?_ ?_
  · intro a n
    exact Finset.aemeasurable_fun_sum _ fun i _ ↦ ell_joint_measurable.comp_aemeasurable
      ((s.law i).aemeasurable.prodMk (a.measurable_estimate n).aemeasurable)
  intro n
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    (ell_measurable _).comp_aemeasurable (s.law i).aemeasurable

def difference (z : V × (V × ℝ) × (V × ℝ)) := 2 * (z.2.2.2 - z.2.1.2)

theorem difference_law (hp : p ∈ directDomain) (ha : p 2 ≠ 0) :
    HasLaw (difference ∘ jointLimit hp ha) FaceHessianCommon.chiBarLaw
      (multivariateGaussian 0 (information p)⁻¹) := by
  let M := information p
  have hM : M.PosDef := (scoreMoments hp ha).posDef
  have hmid : op M (op M⁻¹ e) = e := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv M
      ((Matrix.isUnit_iff_isUnit_det _).mp hM.isUnit),map_one]
    rfl
  have hpos : 0 < ⟪e,op M⁻¹ e⟫ := by
    rw [Matrix.inner_toEuclideanCLM]
    have hv : e ≠ 0 := by simp
    simpa using (Matrix.posDef_inv_iff.mpr hM).dotProduct_mulVec_pos
      (show WithLp.ofLp e ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr hM).posSemidef hpos
  exact halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ domain_convex (truth_mem hp))
    (tangent_convex _ _ face_convex (face_mem hp))
    (zero_mem_tangent _ _ (truth_mem hp)) (zero_mem_tangent _ _ (face_mem hp))
    (Chaining.faceInformation hM) (tangent_full hp) (tangent_face hp)
    (fun z : V ↦ (rfl : op M z = op M z)) hmid hpos hN

/-- Twice the maximized log gain. On exceptional samples this uses the
total direct criterion. See `twiceGain_eq` for the product identity. -/
def twiceGain (s : IIDSample P (law p)) (m r : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  difference (joint p s m r n ω)

theorem twiceGain_eq (hp : p ∈ directDomain) (hm : Choice univ s m) (hr : Choice nullSet s r) :
    ∀ᶠ i in highProbability P, twiceGain s m r i.1 i.2 =
      2 * (log (likelihood s i.1 i.2 (m.estimate i.1 i.2)) -
        log (likelihood s i.1 i.2 (r.estimate i.1 i.2))) := by
  filter_upwards [hm,hr,winners hp s one_pos] with i hm' hr' hw
  have hd := (direct_log s i.1 i.2 (hw _ (mem_univ _) _ hm').1).2
  have hf := (direct_log s i.1 i.2 (hw nullSet rfl _ hr').1).2
  simp only [twiceGain,difference,joint,fitPair,reported,hd,hf]
  ring

theorem lr_law (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (hm : Choice univ s m) (hr : Choice nullSet s r) :
    TendstoInDistribution (twiceGain s m r) atTop id (fun _ ↦ P)
      FaceHessianCommon.chiBarLaw := by
  have hl := (joint_law hp ha hm hr).continuous_comp
    (show Continuous difference by unfold difference; fun_prop)
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  simpa only [Measure.map_id,(difference_law hp ha).map_eq] using! hl.tendsto

/-- Even allowing ties, the probability that a skew-normal fit attains
the full maximum has upper limit at most one half. -/
theorem face_upper (hp : p ∈ directDomain) (ha : p 2 ≠ 0) (s : IIDSample P (law p)) :
    limsup (fun n ↦ P {ω | ∃ q ∈ nullSet, Wins univ s n ω q}) atTop ≤ 1 / 2 := by
  obtain ⟨⟨m,hm⟩,⟨r,hr⟩⟩ := exists_both hp s
  have hl := lr_law hp ha hm hr
  have hg := hm.and (hr.and (twiceGain_eq hp hm hr))
  let B (n : ℕ) := {ω | ¬ (Wins univ s n ω (m.estimate n ω) ∧
    Wins nullSet s n ω (r.estimate n ω) ∧ twiceGain s m r n ω =
      2 * (log (likelihood s n ω (m.estimate n ω)) - log (likelihood s n ω (r.estimate n ω))))}
  have hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0) := highProbability_iff.mp hg
  have hle : ∀ᶠ n in atTop, P {ω | ∃ q ∈ nullSet, Wins univ s n ω q} ≤
      (P.map (twiceGain s m r n)) {0} + P (B n) := by
    refine Eventually.of_forall fun n ↦ ?_
    rw [Measure.map_apply_of_aemeasurable (hl.forall_aemeasurable n) (measurableSet_singleton _)]
    refine (measure_mono ?_).trans (measure_union_le _ _)
    rintro ω ⟨q,hq,hw⟩
    by_cases h : ω ∈ B n
    · exact Or.inr h
    obtain ⟨hx,hy,he⟩ := not_not.mp h
    have heq := le_antisymm ((hw.2 hx.1).trans (hy.2 ⟨hw.1.1,hq⟩))
      (hx.2 ⟨hy.1.1,mem_univ _⟩)
    left
    change twiceGain s m r n ω = 0
    rw [he,heq,sub_self,mul_zero]
  have h := limsup_le_limsup hle
  change _ ≤ limsup ((fun n ↦ (P.map (twiceGain s m r n)) {0}) + fun n ↦ P (B n)) atTop at h
  rw [ENNReal.limsup_add_of_right_tendsto_zero hb] at h
  refine h.trans ((ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hl.tendsto
    (isClosed_singleton (x := (0 : ℝ)))).trans ?_)
  change (FaceHessianCommon.chiBarLaw.map id) {0} ≤ 1 / 2
  rw [Measure.map_id,FaceHessianCommon.chiBarLaw,← gaussian_positive_square,
    Measure.map_apply (by fun_prop) (measurableSet_singleton _)]
  have hz : (fun x : ℝ ↦ (max 0 x)^2) ⁻¹' {0} ⊆ Iic 0 := by
    intro x hx
    exact (le_max_right 0 x).trans (sq_eq_zero_iff.mp hx).le
  exact (measure_mono hz).trans (gaussian_half_nonpositive 1 one_ne_zero).le

end
end Asymptotics.SkewTFace
end
