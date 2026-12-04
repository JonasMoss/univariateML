module

public import Asymptotics.Families.InvTrGamma
public import Asymptotics.Families.TrGammaHeld
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section

open Set MeasureTheory Filter Matrix Topology

namespace Asymptotics.InvTrGamma.Held

open Asymptotics.Held

noncomputable section

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def flipFree (e : Fin k ↪ Fin 3) (z : F) : F :=
  WithLp.toLp 2 (fun j ↦ if e j = 2 then (z j)⁻¹ else z j)

theorem flipFree_apply (e : Fin k ↪ Fin 3) (z : F) (i : Fin k) :
    flipFree e z i = if e i = 2 then (z i)⁻¹ else z i := rfl

theorem flipFree_flipFree (e : Fin k ↪ Fin 3) (z : F) : flipFree e (flipFree e z) = z := by
  ext i
  simp only [flipFree_apply]
  split <;> simp

theorem measurable_flipFree (e : Fin k ↪ Fin 3) : Measurable (flipFree e) := by
  unfold flipFree
  apply (WithLp.measurable_toLp 2 (Fin k → ℝ)).comp
  apply Measurable.of_eval
  intro i
  by_cases h : e i = 2 <;> simp only [h,ite_true,ite_false] <;> fun_prop

theorem freeTruth_flip (e : Fin k ↪ Fin 3) (p : Parameter) :
    freeTruth e (flip p) = flipFree e (freeTruth e p) := by
  ext j
  change flip p (e j) = if e j = 2 then (p (e j))⁻¹ else p (e j)
  generalize e j = i
  fin_cases i <;> rfl

theorem flip_chart (e : Fin k ↪ Fin 3) (p : Parameter) (z : F) :
    flip (chart (includeCoordinates e) p (freeTruth e p) z) =
      chart (includeCoordinates e) (flip p) (freeTruth e (flip p)) (flipFree e z) := by
  have hf (q : Parameter) (i : Fin 3) :
      flip q i = if i = 2 then (q i)⁻¹ else q i := by fin_cases i <;> rfl
  ext i
  by_cases hi : i ∈ range e
  · obtain ⟨j,rfl⟩ := hi
    rw [hf,chart_free,chart_free,flipFree_apply]
  · rw [hf,chart_held e p z hi,chart_held e (flip p) _ hi,hf]

def freeJacobian (e : Fin k ↪ Fin 3) (z : F) : Matrix (Fin k) (Fin k) ℝ :=
  Matrix.diagonal (fun i ↦ if e i = 2 then -((z i)^2)⁻¹ else 1)

theorem hasFDerivAt_flipFree (e : Fin k ↪ Fin 3) {z : F}
    (hz : ∀ i, z i ≠ 0) : HasFDerivAt (flipFree e) (op (freeJacobian e z)) z := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  apply HasFDerivAt.hasFDerivWithinAt
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin k ↦ ℝ) i
  have he (v : F) : (op (freeJacobian e z) v) i =
      (if e i = 2 then -((z i)^2)⁻¹ else 1) * v i := by
    rw [show (op (freeJacobian e z) v) i = (freeJacobian e z *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [freeJacobian,Matrix.mulVec_diagonal]
  by_cases h : e i = 2
  · have hd := (hasDerivAt_inv (hz i)).comp_hasFDerivAt z pr.hasFDerivAt
    change HasFDerivAt (fun w ↦ flipFree e w i) _ z
    simp_rw [flipFree_apply,h,ite_true]
    refine hd.congr_fderiv ?_
    ext v
    change _ = (op (freeJacobian e z) v) i
    rw [he,ite_eq_left h]
    rfl
  · change HasFDerivAt (fun w ↦ flipFree e w i) _ z
    simp_rw [flipFree_apply,h,ite_false]
    refine pr.hasFDerivAt.congr_fderiv ?_
    ext v
    change v i = (op (freeJacobian e z) v) i
    rw [he,ite_eq_right h,one_mul]

theorem freeJacobian_mul_flip (e : Fin k ↪ Fin 3) {z : F} (hz : ∀ i, z i ≠ 0) :
    freeJacobian e z * freeJacobian e (flipFree e z) = 1 := by
  unfold freeJacobian
  rw [Matrix.diagonal_mul_diagonal]
  ext i j
  by_cases h : i = j
  · subst j
    simp only [Matrix.diagonal_apply_eq,Matrix.one_apply_eq,flipFree_apply]
    by_cases he : e i = 2
    · simp [he,inv_pow,hz i]
    · simp [he]
  · simp [Matrix.diagonal_apply_ne _ h,Matrix.one_apply_ne h]

theorem freeJacobian_isUnit (e : Fin k ↪ Fin 3) {z : F} (hz : ∀ i, z i ≠ 0) :
    IsUnit (freeJacobian e z) := by
  refine ⟨⟨_,_,freeJacobian_mul_flip e hz,?_⟩,rfl⟩
  have h : ∀ i, flipFree e z i ≠ 0 := by
    intro i
    simp only [flipFree_apply]
    split <;> simp [hz i]
  simpa only [flipFree_flipFree] using freeJacobian_mul_flip e h

theorem information_submatrix {p : Parameter} (hp : p ∈ domain) (e : Fin k ↪ Fin 3) :
    (information p).submatrix e e =
      Reparam.targetInformation (freeJacobian e (freeTruth e (flip p)))
        ((TrGamma.information (flip p)).submatrix e e) := by
  have hz : ∀ i, freeTruth e p i ≠ 0 := by
    intro i
    change p (e i) ≠ 0
    generalize e i = j
    fin_cases j
    · exact hp.1.ne'
    · exact hp.2.1.ne'
    · exact hp.2.2.ne'
  have hinv : (freeJacobian e (freeTruth e (flip p)))⁻¹ =
      freeJacobian e (freeTruth e p) := by
    rw [freeTruth_flip]
    exact Matrix.inv_eq_left_inv (freeJacobian_mul_flip e hz)
  have hd : jacobian p = Matrix.diagonal (fun i : Fin 3 ↦
      if i = 2 then -((p i)^2)⁻¹ else 1) := by
    ext i j
    fin_cases i <;> fin_cases j <;> rfl
  rw [InvTrGamma.information_eq hp,Reparam.targetInformation,hinv,hd]
  unfold freeJacobian
  rw [Matrix.diagonal_transpose,Matrix.diagonal_transpose]
  ext i j
  simp [Matrix.mul_diagonal,Matrix.diagonal_mul,Matrix.submatrix_apply,freeTruth]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def flipEstimator (e : Fin k ↪ Fin 3) (m : EstimatorSequence Ω F) :
    EstimatorSequence Ω F where
  estimate n := flipFree e ∘ m.estimate n
  measurable_estimate n := (measurable_flipFree e).comp (m.measurable_estimate n)

def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter :=
  ⟨domain,TrGamma.isOpen_domain,p,hp⟩

theorem slice_mem_iff {p : Parameter} (hp : p ∈ domain) (e : Fin k ↪ Fin 3) (z : F) :
    flipFree e z ∈ (point (includeCoordinates e) (TrGamma.interior (flip p) (flip_mem hp))
      (freeTruth e (flip p))).domain ↔
    z ∈ (point (includeCoordinates e) (interior p hp) (freeTruth e p)).domain := by
  change chart (includeCoordinates e) (flip p) _ (flipFree e z) ∈ TrGamma.domain ↔
    chart (includeCoordinates e) p _ z ∈ domain
  rw [← flip_chart]
  exact flip_mem_iff

theorem slice_likelihood_eq {p : Parameter} (sample : IIDSample P (law p))
    (e : Fin k ↪ Fin 3) (n : ℕ) (ω : Ω) (z : F) :
    sampleLogLikelihood sample
      (fun y w ↦ logDensity y (chart (includeCoordinates e) p (freeTruth e p) w)) n ω z =
    sampleLogLikelihood (reflectedSample sample)
      (fun y w ↦ TrGamma.logDensity y
        (chart (includeCoordinates e) (flip p) (freeTruth e (flip p)) w)) n ω (flipFree e z) := by
  unfold sampleLogLikelihood
  simp_rw [reflectedSample_obs,logDensity_eq_flip,flip_chart]

theorem maximizes_slice_transfer {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity y (chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (interior p hp) (freeTruth e p)).domain m) :
    MaximizesInProbability (reflectedSample sample)
      (fun y z ↦ TrGamma.logDensity y
        (chart (includeCoordinates e) (flip p) (freeTruth e (flip p)) z))
      (point (includeCoordinates e) (TrGamma.interior (flip p) (flip_mem hp))
        (freeTruth e (flip p))).domain (flipEstimator e m) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨(slice_mem_iff hp e _).mpr hf.1,?_⟩
  intro q hq
  have hq' := (slice_mem_iff hp e (flipFree e q)).mp (by rwa [flipFree_flipFree])
  have hh := hf.2 hq'
  change sampleLogLikelihood sample _ n ω (flipFree e q) ≤
    sampleLogLikelihood sample _ n ω (m.estimate n ω) at hh
  rw [slice_likelihood_eq,slice_likelihood_eq,flipFree_flipFree] at hh
  exact hh

theorem mle_limit [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity y (chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (interior p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  have h := TrGamma.Held.mle_limit (flip_mem hp) (reflectedSample sample) e
    (flipEstimator e m) (maximizes_slice_transfer hp sample e m hm)
  have hz : ∀ i, freeTruth e (flip p) i ≠ 0 := by
    intro i
    change flip p (e i) ≠ 0
    have hf := flip_mem hp
    generalize e i = j
    fin_cases j
    · exact hf.1.ne'
    · exact hf.2.1.ne'
    · exact hf.2.2.ne'
  have he := Reparam.efficient_map (hasFDerivAt_flipFree e hz) (measurable_flipFree e)
    (freeJacobian_isUnit e hz) h.2
  have hest : (fun n ↦ flipFree e ∘ (flipEstimator e m).estimate n) = m.estimate := by
    funext n ω
    exact flipFree_flipFree e _
  have ht : flipFree e (freeTruth e (flip p)) = freeTruth e p := by
    rw [freeTruth_flip,flipFree_flipFree]
  rw [hest,ht,← information_submatrix hp e] at he
  exact ⟨consistent_of_rootN_limit he.2,he⟩

end
end Asymptotics.InvTrGamma.Held
