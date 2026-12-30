module

public import Asymptotics.Basic.ScoreCovariance
public import Asymptotics.Local.Gaussian

set_option linter.style.header false

/-!
# Information and efficiency for smooth positive finite laws

Differentiating the finite mass sum twice identifies the negative mean
Hessian with the score covariance. Full rank of the log mass derivatives
then gives the inverse information limit for consistent maximizers.

## Deviations

This result is local on an open parameter set. Identification at distant
parameters and attainment are separate model-specific questions.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.FiniteSmooth

variable {d n : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

noncomputable section

variable {p : InteriorPoint (EuclideanSpace ℝ (Fin d))}
  {L : Fin n → EuclideanSpace ℝ (Fin d) → ℝ} {ν : Measure (Fin n)}
  [IsProbabilityMeasure ν]

def grad (L : Fin n → E → ℝ) (x : Fin n) (q : E) : E :=
  (InnerProductSpace.toDual ℝ E).symm (fderiv ℝ (L x) q)

def hess (L : Fin n → E → ℝ) (x : Fin n) (q : E) := fderiv ℝ (grad L x) q

def information (ν : Measure (Fin n)) (L : Fin n → E → ℝ) (q : E) :=
  scoreCovariance ν (fun x ↦ grad L x q)

theorem grad_apply (x : Fin n) (q t : E) :
    ⟪grad L x q, t⟫ = fderiv ℝ (L x) q t := by
  change InnerProductSpace.toDual ℝ E ((InnerProductSpace.toDual ℝ E).symm (fderiv ℝ (L x) q)) t = _
  rw [LinearIsometryEquiv.apply_symm_apply]

structure Regular (ν : Measure (Fin n)) (p : InteriorPoint E) (L : Fin n → E → ℝ) : Prop where
  smooth : ∀ x q, q ∈ p.domain → ContDiffAt ℝ 2 (L x) q
  normalized : ∀ q ∈ p.domain, ∑ x, Real.exp (L x q) = 1
  law : ∀ x, ν.real {x} = Real.exp (L x p.truth)
  rank : ∀ t : E, (∀ x, fderiv ℝ (L x) p.truth t = 0) → t = 0

namespace Regular

variable (h : Regular ν p L)
include h

omit [IsProbabilityMeasure ν] in
theorem smooth_grad (x : Fin n) {q : E} (hq : q ∈ p.domain) :
    ContDiffAt ℝ 1 (grad L x) q :=
  ((InnerProductSpace.toDual ℝ E).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp q
    ((h.smooth x q hq).fderiv_right (m := 1) (by norm_num))

def localData (h : Regular ν p L) :
    LocalLikelihood (ν := ν) p L (grad L) (hess L) := by
  let existsBall := Metric.nhds_basis_closedBall.mem_iff.mp
    (p.isOpen_domain.mem_nhds p.truth_mem)
  let δ := existsBall.choose
  have hδ : 0 < δ := existsBall.choose_spec.1
  have hd : Metric.closedBall p.truth δ ⊆ p.domain := existsBall.choose_spec.2
  have hh (x : Fin n) : ContinuousOn (hess L x) (Metric.closedBall p.truth δ) := fun _ hq ↦
    ((h.smooth_grad x (hd hq)).continuousAt_fderiv (by norm_num)).continuousWithinAt
  choose b hb using fun x ↦ (isCompact_closedBall _ _).exists_bound_of_continuousOn (hh x)
  refine ⟨δ, hδ, hd, ?_, ?_, hh, fun _ _ ↦ Measurable.of_discrete, b, Integrable.of_finite, hb⟩
  · intro x q hq
    convert ((h.smooth x q (hd hq)).differentiableAt (by norm_num)).hasFDerivAt using 1
    exact ContinuousLinearMap.ext (grad_apply x q)
  · exact fun x _ hq ↦ ((h.smooth_grad x (hd hq)).differentiableAt (by norm_num)).hasFDerivAt

omit [IsProbabilityMeasure ν] in
theorem centered_sum {q : E} (hq : q ∈ p.domain) (t : E) :
    ∑ x, Real.exp (L x q) * ⟪grad L x q, t⟫ = 0 := by
  have hd := HasFDerivAt.fun_sum (u := Finset.univ) fun x _ ↦
    ((h.smooth x q hq).differentiableAt (by norm_num)).hasFDerivAt.exp
  have hc := hd.congr_of_eventuallyEq
    (f₁ := fun _ ↦ (1 : ℝ)) ((p.isOpen_domain.eventually_mem hq).mono fun z hz ↦
      (h.normalized z hz).symm)
  have he := congrArg (fun f : E →L[ℝ] ℝ ↦ f t) (hc.unique (hasFDerivAt_const _ _))
  simpa [sum_apply, grad_apply] using he

theorem centered (t : E) : (∫ x, ⟪grad L x p.truth, t⟫ ∂ν) = 0 := by
  rw [integral_fintype Integrable.of_finite]
  simpa [h.law] using h.centered_sum p.truth_mem t

theorem moments :
    ScoreMoments ν (fun x ↦ grad L x p.truth) (information ν L p.truth) := by
  refine ScoreMoments.of_projections Measurable.of_discrete
    (fun _ ↦ (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
      Integrable.of_finite) h.centered ?_
  intro t ht
  apply h.rank
  intro x
  rw [← grad_apply]
  apply ae_iff_of_countable.mp ht x
  have hpos := h.law x
  intro he
  rw [measureReal_def, he, ENNReal.toReal_zero] at hpos
  exact (Real.exp_pos _).ne hpos

omit [IsProbabilityMeasure ν] in
theorem centered_coord {q : E} (hq : q ∈ p.domain) (i : Fin d) :
    ∑ x, Real.exp (L x q) * grad L x q i = 0 := by
  simpa [EuclideanSpace.inner_single_right] using
    h.centered_sum hq (EuclideanSpace.single i 1)

omit [IsProbabilityMeasure ν] in
theorem second_sum (i j : Fin d) :
    ∑ x, Real.exp (L x p.truth) * (hess L x p.truth (EuclideanSpace.single j 1) i +
      grad L x p.truth i * grad L x p.truth j) = 0 := by
  let pr : E →L[ℝ] ℝ := EuclideanSpace.proj i
  have hd := HasFDerivAt.fun_sum (u := Finset.univ) fun x _ ↦
    (((h.smooth x _ p.truth_mem).differentiableAt (by norm_num)).hasFDerivAt.exp).mul
      (pr.hasFDerivAt.comp p.truth
        ((h.smooth_grad x p.truth_mem).differentiableAt (by norm_num)).hasFDerivAt)
  have hc := hd.congr_of_eventuallyEq
    (f₁ := fun _ ↦ (0 : ℝ)) ((p.isOpen_domain.eventually_mem p.truth_mem).mono fun z hz ↦
      (h.centered_coord hz i).symm)
  have he := congrArg (fun f : E →L[ℝ] ℝ ↦ f (EuclideanSpace.single j 1))
    (hc.unique (hasFDerivAt_const _ _))
  have he' : (∑ x, (Real.exp (L x p.truth) *
      hess L x p.truth (EuclideanSpace.single j 1) i +
      grad L x p.truth i * (Real.exp (L x p.truth) * grad L x p.truth j))) = 0 := by
    simpa [sum_apply, ← grad_apply, EuclideanSpace.inner_single_right, hess, pr] using he
  refine Eq.trans (Finset.sum_congr rfl fun x _ ↦ ?_) he'
  ring

theorem mean_hess :
    (∫ x, hess L x p.truth ∂ν) = -op (information ν L p.truth) := by
  let e (j : Fin d) : E := EuclideanSpace.single j 1
  have hh (i j : Fin d) :
      (∫ x, hess L x p.truth (e j) i ∂ν) = -information ν L p.truth i j := by
    have hz (k : Fin d) : (∫ x, grad L x p.truth k ∂ν) = 0 := by
      simpa [EuclideanSpace.inner_single_right, e] using h.centered (e k)
    have hl (k : Fin d) : MemLp (fun x ↦ grad L x p.truth k) 2 ν :=
      (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
        Integrable.of_finite
    have hc := covariance_eq_sub (hl i) (hl j)
    rw [hz i, hz j, zero_mul, sub_zero] at hc
    change information ν L p.truth i j = (∫ x, grad L x p.truth i * grad L x p.truth j ∂ν) at hc
    rw [hc, eq_neg_iff_add_eq_zero, ← integral_add Integrable.of_finite Integrable.of_finite,
      integral_fintype Integrable.of_finite]
    simpa only [h.law, smul_eq_mul] using h.second_sum i j
  have hb (j : Fin d) :
      (∫ x, hess L x p.truth ∂ν) (e j) = (-op (information ν L p.truth)) (e j) := by
    ext i
    let ev : (E →L[ℝ] E) →L[ℝ] ℝ :=
      (EuclideanSpace.proj i).comp (ContinuousLinearMap.apply ℝ E (e j))
    change ev (∫ x, hess L x p.truth ∂ν) = _
    rw [← ev.integral_comp_comm Integrable.of_finite]
    change (∫ x, hess L x p.truth (e j) i ∂ν) = -((op (information ν L p.truth) (e j)) i)
    rw [hh, show (op (information ν L p.truth) (e j)) i =
      (information ν L p.truth *ᵥ (e j).ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    simp [Matrix.mulVec, dotProduct, e, PiLp.single_apply]
  apply ContinuousLinearMap.ext
  intro v
  rw [← (EuclideanSpace.basisFun (Fin d) ℝ).toBasis.sum_repr v, map_sum, map_sum]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  rw [map_smul, map_smul]
  simpa only [OrthonormalBasis.coe_toBasis, EuclideanSpace.basisFun_apply] using
    congrArg (fun z : E ↦ ((EuclideanSpace.basisFun (Fin d) ℝ).toBasis.repr v j) • z) (hb j)

theorem efficient {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ν) (m : EstimatorSequence Ω E)
    (hc : Consistent P m.estimate p.truth)
    (hm : MaximizesInProbability sample L p.domain m) :
    Efficient P m.estimate p.truth (information ν L p.truth) := by
  have hs := h.moments
  exact (h.localData.efficient m hs.posDef h.mean_hess hs.measurable_score
    hs.square_integrable hs.centered hs.variance hc hm.tendsto_failure_isMaxOn).2

end Regular
end
end Asymptotics.FiniteSmooth
end
