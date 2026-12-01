module

public import Asymptotics.ExpFamily.Coordinates
public import UnivariateML.Family.Discrete3CMB
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-! # Conway–Maxwell–binomial maximum likelihood with size held -/

public section

open Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped Matrix

namespace Asymptotics.ExpFamily.Cmb

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def count {size : ℕ} (k : Fin (size + 1)) : ℝ := k.val

noncomputable def logChoose {size : ℕ} (k : Fin (size + 1)) : ℝ :=
  UnivariateML.Discrete3CMB.height size k

private noncomputable def statistic {size : ℕ} (k : Fin (size + 1)) : V :=
  !₂[count k, logChoose k]

private theorem statistic_inner {size : ℕ} (k : Fin (size + 1)) (q : V) :
    ⟪statistic k, q⟫ = q 0 * count k + q 1 * logChoose k := by
  simp [PiLp.inner_apply, RCLike.inner_apply, Fin.sum_univ_two]
  rfl

noncomputable def normalizer (size : ℕ) (η ν : ℝ) : ℝ :=
  ∑ k, UnivariateML.Discrete3CMB.weight size η ν k

private theorem normalizer_pos (size : ℕ) (η ν : ℝ) : 0 < normalizer size η ν :=
  Finset.sum_pos (fun _ _ ↦ Real.exp_pos _) ⟨0, Finset.mem_univ _⟩

private theorem exp_partition (size : ℕ) (q : V) (k : Fin (size + 1)) :
    Real.exp (⟪statistic k, q⟫ - Real.log (normalizer size (q 0) (q 1))) =
      UnivariateML.Discrete3CMB.weight size (q 0) (q 1) k / normalizer size (q 0) (q 1) := by
  rw [statistic_inner, Real.exp_sub, Real.exp_log (normalizer_pos size _ _)]
  rfl

noncomputable def model (size : ℕ) : Model (Fin (size + 1)) 2 where
  base := Measure.count
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := univ
  isOpen_domain := isOpen_univ
  convex_domain := convex_univ
  partition q := Real.log (normalizer size (q 0) (q 1))
  normalized q _ := by
    rw [lintegral_count]
    change (∑' k : Fin (size+1), ENNReal.ofReal (Real.exp (⟪statistic k, q⟫ -
      Real.log (normalizer size (q 0) (q 1))))) = 1
    simp_rw [exp_partition]
    have hn (k : Fin (size + 1)) :
        0 ≤ UnivariateML.Discrete3CMB.weight size (q 0) (q 1) k /
          normalizer size (q 0) (q 1) :=
      div_nonneg (Real.exp_pos _).le (normalizer_pos size _ _).le
    rw [← ENNReal.ofReal_tsum_of_nonneg hn (hasSum_fintype _).summable,
      tsum_fintype, ← Finset.sum_div]
    change ENNReal.ofReal
      (normalizer size (q 0) (q 1) / normalizer size (q 0) (q 1)) = 1
    rw [div_self (normalizer_pos size _ _).ne', ENNReal.ofReal_one]

theorem singleton_mass (size : ℕ) (q : V) (k : Fin (size + 1)) :
    (model size).law q {k} = ENNReal.ofReal
      (UnivariateML.Discrete3CMB.weight size (q 0) (q 1) k / normalizer size (q 0) (q 1)) := by
  rw [Model.law, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton,
    show (model size).base {k} = 1 from Measure.count_singleton k, mul_one]
  change ENNReal.ofReal (Real.exp (⟪statistic k, q⟫ -
    Real.log (normalizer size (q 0) (q 1)))) = _
  rw [exp_partition]

private theorem projection_eq (size : ℕ) (h : V) :
    (model size).projection h = fun k ↦ h 0 * count k + h 1 * logChoose k :=
  funext fun k ↦ statistic_inner k h

private theorem var_pos (size : ℕ) (hsize : 2 ≤ size) (q h : V) (hne : h ≠ 0) :
    0 < Var[(model size).projection h; (model size).law q] := by
  let _ := (model size).isProbabilityMeasure_law (mem_univ q)
  apply lt_of_le_of_ne (variance_nonneg _ _)
  intro hz
  have ha := ae_eq_integral_of_variance_eq_zero
    ((model size).directional_partition_moments (mem_univ q) h).1 hz.symm
  have he (k : Fin (size + 1)) :
      (model size).projection h k = ∫ x, (model size).projection h x ∂(model size).law q := by
    by_contra hn
    rw [ae_iff] at ha
    have hz' : (model size).law q {k} = 0 := measure_mono_null (singleton_subset_iff.mpr hn) ha
    rw [singleton_mass, ENNReal.ofReal_eq_zero] at hz'
    exact hz'.not_gt (div_pos (Real.exp_pos _) (normalizer_pos size _ _))
  have h0 : h 0 = 0 := by
    have h0n := (he 0).trans (he (Fin.last size)).symm
    simp [projection_eq, count, logChoose, UnivariateML.Discrete3CMB.height] at h0n
    exact h0n.resolve_right (by omega)
  have h1 : h 1 = 0 := by
    have h01 := (he 0).trans (he ⟨1, by omega⟩).symm
    have hs : 1 < (size : ℝ) := by exact_mod_cast (show 1 < size by omega)
    have hl := (Real.log_pos hs).ne'
    simpa [projection_eq, h0, logChoose, UnivariateML.Discrete3CMB.height, hl] using h01
  apply hne
  ext i
  fin_cases i
  · exact h0
  · exact h1

noncomputable def naturalInformation (size : ℕ) (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![Var[count; (model size).law q], cov[count, logChoose; (model size).law q];
     cov[count, logChoose; (model size).law q], Var[logChoose; (model size).law q]]

private theorem isHermitian_naturalInformation (size : ℕ) (q : V) :
    (naturalInformation size q).IsHermitian := by
  rw [Matrix.IsHermitian, Matrix.conjTranspose_eq_transpose_of_trivial]
  ext i j
  fin_cases i <;> fin_cases j <;> rfl

set_option maxHeartbeats 600000 in
-- Elaborating the covariance expansion over the size-indexed support exceeds the default limit.
theorem information_eq (size : ℕ) (q : V) :
    (model size).information q = naturalInformation size q := by
  let _ := (model size).isProbabilityMeasure_law (mem_univ q)
  have hm := (model size).statistic_memLp (mem_univ q)
  have hm₀ : MemLp count 2 ((model size).law q) := (memLp_piLp_iff.mp hm) 0
  have hm₁ : MemLp logChoose 2 ((model size).law q) := (memLp_piLp_iff.mp hm) 1
  apply (model size).information_eq_of_variance (mem_univ q) (isHermitian_naturalInformation size q)
  intro h
  rw [projection_eq size]
  change Var[(fun n ↦ h 0 * count n) + (fun n ↦ h 1 * logChoose n); (model size).law q] = _
  rw [variance_add (hm₀.const_mul _) (hm₁.const_mul _),
    variance_const_mul, variance_const_mul, covariance_const_mul_left,
    covariance_const_mul_right, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [naturalInformation, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  ring

private theorem minimal (size : ℕ) (hsize : 2 ≤ size) (q : V) : (model size).MinimalAt q := by
  change ((model size).information q).PosDef
  apply Matrix.posDef_iff_dotProduct_mulVec.mpr
  refine ⟨information_eq size q ▸ isHermitian_naturalInformation size q, ?_⟩
  intro x hx
  let h : V := WithLp.toLp 2 x
  have hh : h ≠ 0 := fun hz ↦ hx (congrArg WithLp.ofLp hz)
  have hv := var_pos size hsize q h hh
  rw [← (model size).information_form (mem_univ q) h, real_inner_comm,
    Matrix.inner_toEuclideanCLM] at hv
  simpa [h] using hv

@[expose] noncomputable def prob (q : V) : ℝ := Real.exp (q 0) / (1 + Real.exp (q 0))

private theorem prob_mem (q : V) : prob q ∈ Ioo 0 1 := by
  constructor
  · unfold prob
    positivity
  · unfold prob
    exact (div_lt_one (by positivity)).2 (by linarith)

private theorem failure_eq (q : V) : 1 - prob q = (1 + Real.exp (q 0))⁻¹ := by
  unfold prob
  have h : 0 < 1 + Real.exp (q 0) := by positivity
  field_simp
  ring

@[expose] def domain : Set V := {r | r 0 ∈ Ioo 0 1}

noncomputable def toNatural (r : V) : V := !₂[Real.log (r 0 / (1 - r 0)), r 1]
noncomputable def toProb (q : V) : V := !₂[prob q, q 1]

private theorem rightInverse {r : V} (hr : r ∈ domain) : toProb (toNatural r) = r := by
  have ha : 0 < r 0 := hr.1
  have hb : 0 < 1 - r 0 := sub_pos.mpr hr.2
  ext i
  fin_cases i
  · change Real.exp (Real.log (r 0 / (1 - r 0))) /
      (1 + Real.exp (Real.log (r 0 / (1 - r 0)))) = r 0
    rw [Real.exp_log (div_pos ha hb)]
    have hne : 1 + r 0 / (1 - r 0) ≠ 0 := by positivity
    field_simp
    ring
  · rfl

noncomputable def slope (q : V) : ℝ := prob q * (1 - prob q)

private theorem slope_pos (q : V) : 0 < slope q :=
  mul_pos (prob_mem q).1 (sub_pos.mpr (prob_mem q).2)

noncomputable def jacobian (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![slope q, 1]

private theorem derivative (q : V) : HasFDerivAt toProb (op (jacobian q)) q := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have hd := (Real.hasDerivAt_exp (q 0)).div ((Real.hasDerivAt_exp (q 0)).const_add 1)
      (by positivity)
    have hd' : HasDerivAt (fun x : ℝ ↦ Real.exp x / (1 + Real.exp x)) (slope q) (q 0) := by
      convert hd using 1
      rw [slope, failure_eq, prob]
      have hpos : 0 < 1 + Real.exp (q 0) := by positivity
      field_simp
      ring
    have h := hd'.comp_hasFDerivAt q (pr 0).hasFDerivAt
    convert h using 1
    · rfl
    ext z : 1
    change (op (jacobian q) z) 0 = _
    rw [show (op (jacobian q) z) 0 =
      (jacobian q *ᵥ z.ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  · apply HasFDerivAt.hasFDerivWithinAt
    convert (pr 1).hasFDerivAt (x := q) using 1
    · rfl
    ext z : 1
    change (op (jacobian q) z) 1 = _
    rw [show (op (jacobian q) z) 1 =
      (jacobian q *ᵥ z.ofLp) 1 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two]

noncomputable def law (size : ℕ) (r : V) : Measure (Fin (size + 1)) :=
  (model size).law (toNatural r)

noncomputable def information (size : ℕ) (r : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![Var[count; law size r] / (r 0 * (1 - r 0))^2,
      cov[count, logChoose; law size r] / (r 0 * (1 - r 0));
     cov[count, logChoose; law size r] / (r 0 * (1 - r 0)), Var[logChoose; law size r]]

theorem target_information_eq (size : ℕ) (q : V) :
    Reparam.targetInformation (jacobian q) ((model size).information q) =
      information size (toProb q) := by
  have he : toNatural (toProb q) = q := by
    ext i
    fin_cases i
    · change Real.log (prob q / (1 - prob q)) = q 0
      rw [failure_eq, prob, div_inv_eq_mul, div_mul_cancel₀ _ (by positivity), Real.log_exp]
    · rfl
  let B : Matrix (Fin 2) (Fin 2) ℝ := Matrix.diagonal ![(slope q)⁻¹, 1]
  have hinv : (jacobian q)⁻¹ = B := by
    apply Matrix.inv_eq_left_inv
    rw [jacobian, show B = Matrix.diagonal ![(slope q)⁻¹, 1] from rfl,
      Matrix.diagonal_mul_diagonal, ← Matrix.diagonal_one]
    congr 1
    funext i
    fin_cases i <;> simp [(slope_pos q).ne']
  rw [Reparam.targetInformation, hinv, information_eq, information, law, he]
  have hs : toProb q 0 * (1 - toProb q 0) = slope q := rfl
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [B, naturalInformation, Matrix.mul_apply, Fin.sum_univ_two, div_eq_mul_inv,
      hs, ← inv_pow] <;> ring

/-- Log mass written with binomial odds. The factor (1 - p)^size cancels in
the numerator and finite normalizer. -/
@[expose] noncomputable def logDensity {size : ℕ} (k : Fin (size + 1)) (r : V) : ℝ :=
  Real.log (r 0 / (1 - r 0)) * count k + r 1 * logChoose k -
    Real.log (normalizer size (Real.log (r 0 / (1 - r 0))) (r 1))

/-- Probability and dispersion are free, with integer size at least two held. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {size : ℕ} (hsize : 2 ≤ size) {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (law size r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information size r) := by
  let q := toNatural r
  have hA : (jacobian q).PosDef := by
    apply Matrix.posDef_diagonal_iff.mpr
    intro i
    fin_cases i <;> simp [slope_pos]
  have hm {f g : V → ℝ} (hf : Measurable f) (hg : Measurable g) :
      Measurable (fun x ↦ (!₂[f x, g x] : V)) := by
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact hf
    · exact hg
  have h0 := (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 2)).continuous.measurable
  have h1 := (EuclideanSpace.proj (𝕜 := ℝ) (1 : Fin 2)).continuous.measurable
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample logDensity n ω ∘ toProb)
      (fun p ↦ sampleLogLikelihood sample (model size).logDensity n ω p + c)
      (model size).domain := by
    apply ae_of_all
    intro ω
    refine ⟨0, ?_⟩
    intro p _
    change (∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (toProb p)) =
      (∑ i ∈ Finset.range n, (model size).logDensity (sample.obs i ω) p) + 0
    rw [add_zero]
    apply Finset.sum_congr rfl
    intro i _
    have hp : Real.log (prob p / (1 - prob p)) = p 0 := by
      rw [failure_eq, prob, div_inv_eq_mul, div_mul_cancel₀ _ (by positivity), Real.log_exp]
    change Real.log (prob p / (1 - prob p)) * count (sample.obs i ω) +
      p 1 * logChoose (sample.obs i ω) -
      Real.log (normalizer size (Real.log (prob p / (1 - prob p))) (p 1)) =
      ⟪statistic (sample.obs i ω), p⟫ - Real.log (normalizer size (p 0) (p 1))
    rw [hp, statistic_inner]
  have he := (model size).mle_limit_reparam (φ := toProb) (ψ := toNatural)
    (mem_univ q) (minimal size hsize q) sample
    (fun p _ ↦ prob_mem p) (fun _ _ ↦ mem_univ _) (fun _ hp ↦ rightInverse hp)
    (hm (h0.exp.div (measurable_const.add h0.exp)) h1)
    (hm (h0.div (measurable_const.sub h0)).log h1)
    hA.isUnit (derivative q) hl m hmax
  rwa [target_information_eq size, rightInverse hr] at he

end Asymptotics.ExpFamily.Cmb

end
