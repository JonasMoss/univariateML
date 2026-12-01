module

public import Asymptotics.ExpFamily.Coordinates
public import UnivariateML.Family.CMP
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-! # Conway–Maxwell–Poisson maximum likelihood at positive rate and dispersion -/

public section

open Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped Matrix

namespace Asymptotics.ExpFamily.Cmp

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def count (n : ℕ) : ℝ := n

noncomputable def negLogFactorial (n : ℕ) : ℝ := -UnivariateML.CMP.logFactorial n

private noncomputable def statistic (n : ℕ) : V := !₂[count n, negLogFactorial n]

private theorem statistic_inner (n : ℕ) (q : V) :
    ⟪statistic n, q⟫ = q 0 * count n + q 1 * negLogFactorial n := by
  simp [PiLp.inner_apply, RCLike.inner_apply, Fin.sum_univ_two]
  rfl

@[expose] def naturalDomain : Set V := {q | 0 < q 1}

private theorem natural_pos {q : V} (hq : q ∈ naturalDomain) : 0 < q 1 := hq

noncomputable def normalizer (η ν : ℝ) : ℝ := ∑' n, UnivariateML.CMP.weight η ν n

private theorem normalizer_pos (η : ℝ) {ν : ℝ} (hν : 0 < ν) : 0 < normalizer η ν :=
  (UnivariateML.CMP.summable_weight (Or.inl hν)).tsum_pos
    (fun _ ↦ (Real.exp_pos _).le) 0 (Real.exp_pos _)

noncomputable def model : Model ℕ 2 where
  base := Measure.count
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := naturalDomain
  isOpen_domain := isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous
  convex_domain := by
    intro x hx y hy a b ha hb hab
    change 0 < a * x 1 + b * y 1
    rcases eq_or_lt_of_le ha with rfl | ha
    · have : b = 1 := by linarith
      simpa [this] using natural_pos hy
    · have hx' := natural_pos hx
      have hy' := natural_pos hy
      positivity
  partition q := Real.log (normalizer (q 0) (q 1))
  normalized q hq := by
    have hp := normalizer_pos (q 0) (natural_pos hq)
    let Z := normalizer (q 0) (q 1)
    rw [lintegral_count]
    have hm (n : ℕ) :
        Real.exp (⟪statistic n, q⟫ - Real.log Z) = UnivariateML.CMP.weight (q 0) (q 1) n / Z := by
      rw [statistic_inner, Real.exp_sub, Real.exp_log hp, count, negLogFactorial,
        UnivariateML.CMP.weight]
      congr 2
      ring
    change (∑' n : ℕ, ENNReal.ofReal (Real.exp (⟪statistic n, q⟫ - Real.log Z))) = 1
    simp_rw [hm]
    have hs : Summable (fun n ↦ UnivariateML.CMP.weight (q 0) (q 1) n / Z) :=
      (UnivariateML.CMP.summable_weight (Or.inl (natural_pos hq))).div_const Z
    have hn (n : ℕ) : 0 ≤ UnivariateML.CMP.weight (q 0) (q 1) n / Z :=
      div_nonneg (Real.exp_pos _).le hp.le
    rw [← ENNReal.ofReal_tsum_of_nonneg hn hs,
      tsum_div_const]
    change ENNReal.ofReal (Z / Z) = 1
    rw [div_self hp.ne', ENNReal.ofReal_one]

theorem singleton_mass (q : V) (hq : q ∈ naturalDomain) (n : ℕ) :
    model.law q {n} = ENNReal.ofReal
      (UnivariateML.CMP.weight (q 0) (q 1) n / normalizer (q 0) (q 1)) := by
  rw [Model.law, withDensity_apply _ (measurableSet_singleton n), lintegral_singleton,
    show model.base {n} = 1 from Measure.count_singleton n, mul_one]
  change ENNReal.ofReal (Real.exp (⟪statistic n, q⟫ -
    Real.log (normalizer (q 0) (q 1)))) = _
  rw [statistic_inner, Real.exp_sub, Real.exp_log (normalizer_pos _ (natural_pos hq)),
    count, negLogFactorial, UnivariateML.CMP.weight]
  congr 3
  ring

private theorem projection_eq (h : V) :
    model.projection h = fun n ↦ h 0 * count n + h 1 * negLogFactorial n :=
  funext fun n ↦ statistic_inner n h

private theorem var_pos {q : V} (hq : q ∈ naturalDomain) (h : V) (hne : h ≠ 0) :
    0 < Var[model.projection h; model.law q] := by
  let _ := model.isProbabilityMeasure_law hq
  apply lt_of_le_of_ne (variance_nonneg _ _)
  intro hz
  have ha := ae_eq_integral_of_variance_eq_zero
    (model.directional_partition_moments hq h).1 hz.symm
  have he (n : ℕ) : model.projection h n = ∫ x, model.projection h x ∂model.law q := by
    by_contra hn
    rw [ae_iff] at ha
    have hz' : model.law q {n} = 0 := measure_mono_null (singleton_subset_iff.mpr hn) ha
    rw [singleton_mass q hq, ENNReal.ofReal_eq_zero] at hz'
    exact hz'.not_gt (div_pos (Real.exp_pos _) (normalizer_pos _ (natural_pos hq)))
  have h0 : h 0 = 0 := by
    have h01 := (he 0).trans (he 1).symm
    simpa [projection_eq, count, negLogFactorial, UnivariateML.CMP.logFactorial,
      Nat.factorial] using h01.symm
  have h1 : h 1 = 0 := by
    have hl : Real.log 2 ≠ 0 := (Real.log_pos (by norm_num : (1 : ℝ) < 2)).ne'
    have h02 := (he 0).trans (he 2).symm
    simpa [projection_eq, count, negLogFactorial, UnivariateML.CMP.logFactorial,
      Nat.factorial, h0, hl] using h02
  apply hne
  ext i
  fin_cases i
  · exact h0
  · exact h1

noncomputable def naturalInformation (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![Var[count; model.law q], cov[count, negLogFactorial; model.law q];
     cov[count, negLogFactorial; model.law q], Var[negLogFactorial; model.law q]]

private theorem isHermitian_naturalInformation (q : V) : (naturalInformation q).IsHermitian := by
  rw [Matrix.IsHermitian, Matrix.conjTranspose_eq_transpose_of_trivial]
  ext i j
  fin_cases i <;> fin_cases j <;> rfl

theorem information_eq {q : V} (hq : q ∈ naturalDomain) :
    model.information q = naturalInformation q := by
  let _ := model.isProbabilityMeasure_law hq
  have hm := model.statistic_memLp hq
  have hm₀ : MemLp count 2 (model.law q) := (memLp_piLp_iff.mp hm) 0
  have hm₁ : MemLp negLogFactorial 2 (model.law q) := (memLp_piLp_iff.mp hm) 1
  apply model.information_eq_of_variance hq (isHermitian_naturalInformation q)
  intro h
  rw [projection_eq]
  change Var[(fun n ↦ h 0 * count n) + (fun n ↦ h 1 * negLogFactorial n); model.law q] = _
  rw [variance_add (hm₀.const_mul _) (hm₁.const_mul _),
    variance_const_mul, variance_const_mul, covariance_const_mul_left,
    covariance_const_mul_right, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [naturalInformation, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  ring

private theorem minimal {q : V} (hq : q ∈ naturalDomain) : model.MinimalAt q := by
  change (model.information q).PosDef
  apply Matrix.posDef_iff_dotProduct_mulVec.mpr
  refine ⟨information_eq hq ▸ isHermitian_naturalInformation q, ?_⟩
  intro x hx
  let h : V := WithLp.toLp 2 x
  have hh : h ≠ 0 := fun hz ↦ hx (congrArg WithLp.ofLp hz)
  have hv := var_pos hq h hh
  rw [← model.information_form hq h, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
  simpa [h] using hv

@[expose] def domain : Set V := {r | 0 < r 0 ∧ 0 < r 1}

noncomputable def toNatural (r : V) : V := !₂[Real.log (r 0), r 1]
noncomputable def toRate (q : V) : V := !₂[Real.exp (q 0), q 1]

private theorem rightInverse {r : V} (hr : r ∈ domain) : toRate (toNatural r) = r := by
  ext i
  fin_cases i
  · exact Real.exp_log hr.1
  · rfl

noncomputable def jacobian (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![Real.exp (q 0), 1]

private theorem derivative (q : V) : HasFDerivAt toRate (op (jacobian q)) q := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (Real.hasDerivAt_exp (q 0)).comp_hasFDerivAt q (pr 0).hasFDerivAt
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

noncomputable def law (r : V) : Measure ℕ := model.law (toNatural r)

noncomputable def information (r : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![Var[count; law r] / (r 0)^2, cov[count, negLogFactorial; law r] / r 0;
     cov[count, negLogFactorial; law r] / r 0, Var[negLogFactorial; law r]]

theorem target_information_eq {q : V} (hq : q ∈ naturalDomain) :
    Reparam.targetInformation (jacobian q) (model.information q) = information (toRate q) := by
  have he : toNatural (toRate q) = q := by
    ext i
    fin_cases i
    · exact Real.log_exp (q 0)
    · rfl
  let B : Matrix (Fin 2) (Fin 2) ℝ := Matrix.diagonal ![(Real.exp (q 0))⁻¹, 1]
  have hinv : (jacobian q)⁻¹ = B := by
    apply Matrix.inv_eq_left_inv
    rw [jacobian, show B = Matrix.diagonal ![(Real.exp (q 0))⁻¹, 1] from rfl,
      Matrix.diagonal_mul_diagonal, ← Matrix.diagonal_one]
    congr 1
    funext i
    fin_cases i <;> simp
  rw [Reparam.targetInformation, hinv, information_eq hq, information, law, he]
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [B, naturalInformation, Matrix.mul_apply, Fin.sum_univ_two, div_eq_mul_inv,
      show toRate q 0 = Real.exp (q 0) from rfl] <;> ring

@[expose] noncomputable def logDensity (n : ℕ) (r : V) : ℝ :=
  Real.log (r 0) * count n + r 1 * negLogFactorial n -
    Real.log (normalizer (Real.log (r 0)) (r 1))

/-- Both rate lambda and dispersion nu are free and strictly positive. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
  let q := toNatural r
  have hq : q ∈ naturalDomain := hr.2
  have hA : (jacobian q).PosDef := by
    apply Matrix.posDef_diagonal_iff.mpr
    intro i
    fin_cases i <;> simp [Real.exp_pos]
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
      (sampleLogLikelihood sample logDensity n ω ∘ toRate)
      (fun p ↦ sampleLogLikelihood sample model.logDensity n ω p + c) model.domain := by
    apply ae_of_all
    intro ω
    refine ⟨0, ?_⟩
    intro p _
    change (∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (toRate p)) =
      (∑ i ∈ Finset.range n, model.logDensity (sample.obs i ω) p) + 0
    rw [add_zero]
    apply Finset.sum_congr rfl
    intro i _
    change Real.log (Real.exp (p 0)) * count (sample.obs i ω) +
      p 1 * negLogFactorial (sample.obs i ω) -
      Real.log (normalizer (Real.log (Real.exp (p 0))) (p 1)) =
      ⟪statistic (sample.obs i ω), p⟫ - Real.log (normalizer (p 0) (p 1))
    rw [Real.log_exp, statistic_inner]
  have he := model.mle_limit_reparam (φ := toRate) (ψ := toNatural) hq (minimal hq) sample
    (fun p hp ↦ show toRate p ∈ domain from ⟨Real.exp_pos _, hp⟩)
    (fun _ hp ↦ hp.2) (fun _ hp ↦ rightInverse hp) (hm h0.exp h1) (hm h0.log h1)
    hA.isUnit (derivative q) hl m hmax
  rwa [target_information_eq hq, rightInverse hr] at he

end Asymptotics.ExpFamily.Cmp

end
