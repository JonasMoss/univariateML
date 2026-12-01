module

public import Asymptotics.ExpFamily.Coordinates
import Mathlib.Analysis.Analytic.Binomial

set_option linter.style.header false

/-! # Nbinom maximum likelihood at a positive held size -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.ExpFamily.Nbinom

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private noncomputable def embed (r : ℝ) : V := WithLp.toLp 2 (fun _ ↦ r)

private theorem embed_apply (r : ℝ) (i : Fin 1) : embed r i = r := rfl

private noncomputable def statistic (n : ℕ) : V := embed n

private theorem statistic_inner (n : ℕ) (p : V) : ⟪statistic n, p⟫ = p 0 * n := by
  simp [PiLp.inner_apply, RCLike.inner_apply, statistic, embed_apply]

@[expose] def naturalDomain : Set V := {q | q 0 < 0}

@[expose] noncomputable def prob (q : V) : ℝ := 1 - Real.exp (q 0)

private theorem exp_lt {q : V} (hq : q ∈ naturalDomain) : Real.exp (q 0) < 1 :=
  Real.exp_lt_one_iff.mpr hq

/-- The generalized binomial coefficient for positive real size and count k. -/
noncomputable def coefficient (size : ℝ) (k : ℕ) : ℝ := Ring.multichoose size k

theorem coefficient_eq (size : ℝ) (k : ℕ) :
    coefficient size k = (∏ j ∈ Finset.range k, (size + (j : ℝ))) / k.factorial := by
  have hp (n : ℕ) :
      (ascPochhammer ℕ n).smeval size = ∏ j ∈ Finset.range n, (size + (j : ℝ)) := by
    induction n with
    | zero => simp
    | succ n ih =>
      rw [ascPochhammer_succ_right, Polynomial.smeval_mul, Finset.prod_range_succ, ih]
      simp [Polynomial.smeval_natCast]
  rw [← hp, ← Ring.factorial_nsmul_multichoose_eq_ascPochhammer, nsmul_eq_mul, coefficient]
  have h : (k.factorial : ℝ) ≠ 0 := by positivity
  field_simp

private theorem coefficient_pos {size : ℝ} (hsize : 0 < size) (k : ℕ) :
    0 < coefficient size k := by
  rw [coefficient_eq]
  apply div_pos _ (by positivity)
  exact Finset.prod_pos fun j _ ↦ by positivity

private noncomputable def base (size : ℝ) : Measure ℕ :=
  Measure.count.withDensity fun k ↦ ENNReal.ofReal (coefficient size k)

private theorem normalization (size : ℝ) (hsize : 0 < size) (q : V)
    (hq : q ∈ naturalDomain) :
    (∫⁻ k, ENNReal.ofReal
      (Real.exp (⟪statistic k, q⟫ - -(size * Real.log (prob q)))) ∂base size) = 1 := by
  let θ := Real.exp (q 0)
  have hp : 0 < prob q := sub_pos.mpr (exp_lt hq)
  have hb : θ ∈ Metric.eball (0 : ℝ) 1 := by
    simpa [Metric.mem_eball, Real.eNorm_eq_ofReal_abs, abs_of_pos (show 0 < θ from Real.exp_pos _)]
      using (show θ < 1 from exp_lt hq)
  have hs := (Real.one_div_one_sub_rpow_hasFPowerSeriesOnBall_zero size).hasSum_sub hb
  have hsum : HasSum (fun k : ℕ ↦ coefficient size k * θ ^ k) (1 / (prob q) ^ size) := by
    simpa [FormalMultilinearSeries.ofScalars_apply_eq, coefficient, ← Ring.multichoose_eq,
      θ, prob, mul_comm] using hs
  rw [base, lintegral_withDensity_eq_lintegral_mul _ Measurable.of_discrete
    Measurable.of_discrete, lintegral_count]
  change (∑' k : ℕ, ENNReal.ofReal (coefficient size k) * ENNReal.ofReal
    (Real.exp (⟪statistic k, q⟫ - -(size * Real.log (prob q))))) = 1
  have hm (k : ℕ) :
      ENNReal.ofReal (coefficient size k) * ENNReal.ofReal
        (Real.exp (⟪statistic k, q⟫ - -(size * Real.log (prob q)))) =
      ENNReal.ofReal ((coefficient size k * θ ^ k) * (prob q) ^ size) := by
    rw [← ENNReal.ofReal_mul (coefficient_pos hsize k).le, statistic_inner, sub_neg_eq_add,
      Real.exp_add, mul_comm (q 0), Real.exp_nat_mul, mul_comm size, ← Real.rpow_def_of_pos hp]
    congr 1
    ring
  simp_rw [hm]
  have hm' := hsum.mul_right ((prob q) ^ size)
  rw [← ENNReal.ofReal_tsum_of_nonneg (fun k ↦ by
    have ha := coefficient_pos hsize k
    have ht : 0 < θ := Real.exp_pos _
    positivity) hm'.summable, hm'.tsum_eq, one_div_mul_cancel (by positivity), ENNReal.ofReal_one]

noncomputable def model (size : ℝ) (hsize : 0 < size) : Model ℕ 1 where
  base := base size
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := naturalDomain
  isOpen_domain := isOpen_lt (EuclideanSpace.proj 0).continuous continuous_const
  convex_domain := by
    intro x hx y hy a b ha hb hab
    change x 0 < 0 at hx
    change y 0 < 0 at hy
    change a * x 0 + b * y 0 < 0
    rcases eq_or_lt_of_le ha with rfl | ha
    · have : b = 1 := by linarith
      simpa [this] using hy
    · exact add_neg_of_neg_of_nonpos (mul_neg_of_pos_of_neg ha hx)
        (mul_nonpos_of_nonneg_of_nonpos hb hy.le)
  partition q := -(size * Real.log (prob q))
  normalized := normalization size hsize

theorem information_eq (size : ℝ) (hsize : 0 < size) {q : V} (hq : q ∈ naturalDomain) :
    (model size hsize).information q =
      Matrix.diagonal (fun _ ↦ size * Real.exp (q 0) / (prob q)^2) := by
  have hp : 0 < prob q := sub_pos.mpr (exp_lt hq)
  have hpos : (Matrix.diagonal (fun _ : Fin 1 ↦ size * Real.exp (q 0) / (prob q)^2)).PosDef :=
    Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  apply (model size hsize).information_eq_of_variance hq hpos.isHermitian
  intro h
  rw [← ((model size hsize).directional_partition_moments (p := q) hq h).2.2]
  let e := fun t : ℝ ↦ Real.exp (q 0 + t * h 0)
  have hd (t : ℝ) : HasDerivAt e (e t * h 0) t := by
    simpa [e] using (((hasDerivAt_id t).mul_const (h 0)).const_add (q 0)).exp
  have ht : ∀ᶠ t in 𝓝 0, 1 - e t ≠ 0 :=
    ((continuous_const.sub (Real.continuous_exp.comp
      (continuous_const.add (continuous_id.mul continuous_const)))).continuousAt :
      ContinuousAt (fun t : ℝ ↦ 1 - e t) 0).eventually_ne (by simpa [e, prob] using hp.ne')
  change iteratedDeriv 2 (fun t : ℝ ↦ -(size * Real.log (1 - e t))) 0 = _
  have he : deriv (fun t : ℝ ↦ -(size * Real.log (1 - e t))) =ᶠ[𝓝 0]
      fun t ↦ size * (e t * h 0 / (1 - e t)) := by
    filter_upwards [ht] with t hne
    simpa only [Pi.neg_def, Pi.sub_def, zero_sub, neg_div, mul_neg, neg_neg] using
      ((((hasDerivAt_const t (1 : ℝ)).sub (hd t)).log hne).const_mul size |>.neg.deriv)
  have hs := ((hd 0).mul_const (h 0)).div ((hasDerivAt_const 0 (1 : ℝ)).sub (hd 0))
    (by simpa [e, prob] using hp.ne')
  have hs := hs.const_mul size
  simp only [Pi.div_def, Pi.sub_def, e] at hs
  rw [iteratedDeriv_succ, iteratedDeriv_one, he.deriv_eq]
  change deriv (fun t : ℝ ↦ size * (Real.exp (q 0 + t * h 0) * h 0 /
    (1 - Real.exp (q 0 + t * h 0)))) 0 = _
  rw [hs.deriv, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [Matrix.mulVec, dotProduct, prob, div_eq_mul_inv]
  ring

@[expose] def domain : Set V := {r | r 0 ∈ Ioo 0 1}

@[expose] noncomputable def logDensity (size : ℝ) (n : ℕ) (r : V) : ℝ :=
  Real.log (coefficient size n) + size * Real.log (r 0) + n * Real.log (1 - r 0)

private noncomputable def toProb (q : V) : V := embed (prob q)
noncomputable def toNatural (r : V) : V := embed (Real.log (1 - r 0))

private theorem rightInverse {r : V} (hr : r ∈ domain) : toProb (toNatural r) = r := by
  have hr₁ : r 0 < 1 := hr.2
  ext i
  have hi : i = 0 := Subsingleton.elim _ _
  subst i
  change 1 - Real.exp (Real.log (1 - r 0)) = r 0
  rw [Real.exp_log (sub_pos.mpr hr₁)]
  ring

private theorem hasFDerivAt_toProb (q : V) :
    HasFDerivAt toProb (op (Matrix.diagonal (fun _ ↦ -Real.exp (q 0)))) q := by
  let project := EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)
  let lift : ℝ →L[ℝ] V := (1 : ℝ →L[ℝ] ℝ).smulRight (embed 1)
  have he (x : ℝ) : lift x = embed x := by
    ext i
    change x * (1 : ℝ) = x
    ring
  have hd : HasDerivAt (fun x : ℝ ↦ 1 - Real.exp x) (-Real.exp (q 0)) (q 0) := by
    simpa only [Pi.sub_def, zero_sub] using
      (hasDerivAt_const (q 0) (1 : ℝ)).sub (Real.hasDerivAt_exp (q 0))
  have hc := lift.hasFDerivAt.comp q (hd.comp_hasFDerivAt q project.hasFDerivAt)
  convert hc using 1
  · funext x
    exact (he _).symm
  · ext x : 1
    ext i
    have hi : i = 0 := Subsingleton.elim _ _
    subst i
    simp [lift, project, Matrix.ofLp_toEuclideanCLM, Matrix.mulVec, dotProduct,
      embed_apply, mul_comm]

theorem target_information_eq (size : ℝ) (hsize : 0 < size) {q : V} (hq : q ∈ naturalDomain) :
    Reparam.targetInformation (Matrix.diagonal (fun _ ↦ -Real.exp (q 0)))
      ((model size hsize).information q) =
      Matrix.diagonal (fun _ ↦ size / (Real.exp (q 0) * (prob q)^2)) := by
  let a := -Real.exp (q 0)
  have hinv : (Matrix.diagonal (fun _ : Fin 1 ↦ a))⁻¹ =
      Matrix.diagonal (fun _ ↦ a⁻¹) := by
    apply Matrix.inv_eq_left_inv
    rw [Matrix.diagonal_mul_diagonal]
    simp [a, ← Matrix.diagonal_one]
  rw [Reparam.targetInformation, information_eq size hsize hq]
  change (Matrix.diagonal (fun _ ↦ a))⁻¹ᵀ * _ * (Matrix.diagonal (fun _ ↦ a))⁻¹ = _
  rw [hinv, Matrix.diagonal_transpose, Matrix.diagonal_mul_diagonal, Matrix.diagonal_mul_diagonal]
  congr 1
  funext i
  simp [a, div_eq_mul_inv, mul_inv_rev]
  field_simp

private theorem natural_mem {r : V} (hr : r ∈ domain) : toNatural r ∈ naturalDomain := by
  change Real.log (1 - r 0) < 0
  exact Real.log_neg (sub_pos.mpr hr.2) (by linarith [hr.1])

noncomputable def law (size : ℝ) (hsize : 0 < size) (r : V) : Measure ℕ :=
  (model size hsize).law (toNatural r)

/-- The normalized mass in success-probability coordinates. -/
theorem singleton_mass (size : ℝ) (hsize : 0 < size) {r : V} (hr : r ∈ domain) (k : ℕ) :
    law size hsize r {k} =
      ENNReal.ofReal (coefficient size k * (1 - r 0)^k * (r 0)^size) := by
  let q := toNatural r
  have hp : prob q = r 0 := congrFun (congrArg WithLp.ofLp (rightInverse hr)) 0
  have he : Real.exp (q 0) = 1 - r 0 := by unfold prob at hp; linarith
  rw [law, Model.law, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton]
  change ENNReal.ofReal (Real.exp (⟪statistic k, q⟫ - -(size * Real.log (prob q)))) *
    (base size) {k} = _
  rw [base, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton,
    Measure.count_singleton, mul_one, ← ENNReal.ofReal_mul (Real.exp_pos _).le, statistic_inner,
    sub_neg_eq_add, Real.exp_add, mul_comm (q 0), Real.exp_nat_mul, mul_comm size,
    hp, he, ← Real.rpow_def_of_pos hr.1]
  congr 1
  ring

/-- Success probability is free and the real size is held positive. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (size : ℝ) (hsize : 0 < size) {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (law size hsize r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample (logDensity size) domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ size / ((1 - r 0) * (r 0)^2))) := by
  let q := toNatural r
  have hq : q ∈ (model size hsize).domain := natural_mem hr
  let A : Matrix (Fin 1) (Fin 1) ℝ := Matrix.diagonal (fun _ ↦ -Real.exp (q 0))
  have hA : IsUnit A := by
    apply (Matrix.isUnit_iff_isUnit_det _).mpr
    simp [A]
  have hmin : (model size hsize).MinimalAt q := by
    change ((model size hsize).information q).PosDef
    rw [information_eq size hsize hq]
    have hp : 0 < prob q := sub_pos.mpr (exp_lt hq)
    exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample (logDensity size) n ω ∘ toProb)
      (fun p ↦ sampleLogLikelihood sample (model size hsize).logDensity n ω p + c)
      (model size hsize).domain := by
    apply ae_of_all
    intro ω
    refine ⟨∑ i ∈ Finset.range n, Real.log (coefficient size (sample.obs i ω)), ?_⟩
    intro p _
    change (∑ i ∈ Finset.range n, logDensity size (sample.obs i ω) (toProb p)) =
      (∑ i ∈ Finset.range n, (model size hsize).logDensity (sample.obs i ω) p) + _
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    change Real.log (coefficient size (sample.obs i ω)) + size * Real.log (prob p) +
      _ * Real.log (1 - prob p) =
      (⟪statistic (sample.obs i ω), p⟫ - -(size * Real.log (prob p))) + _
    rw [show 1 - prob p = Real.exp (p 0) by unfold prob; ring, Real.log_exp, statistic_inner]
    ring
  have hmeas {f : V → ℝ} (hf : Measurable f) : Measurable (fun x ↦ embed (f x)) :=
    (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ hf)
  have hproj := (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.measurable
  have h := (model size hsize).mle_limit_reparam hq hmin sample
    (fun p hp ↦ show prob p ∈ Ioo 0 1 from
      ⟨sub_pos.mpr (exp_lt hp), by unfold prob; linarith [Real.exp_pos (p 0)]⟩)
    (fun _ hp ↦ natural_mem hp) (fun _ hp ↦ rightInverse hp)
    (hmeas (measurable_const.sub hproj.exp)) (hmeas (measurable_const.sub hproj).log)
    hA (hasFDerivAt_toProb q) hl m hmax
  have hp : prob q = r 0 := congrFun (congrArg WithLp.ofLp (rightInverse hr)) 0
  have he : Real.exp (q 0) = 1 - r 0 := by unfold prob at hp; linarith
  change Consistent P m.estimate (toProb q) ∧
    Efficient P m.estimate (toProb q)
      (Reparam.targetInformation A ((model size hsize).information q)) at h
  dsimp only [A] at h
  rwa [target_information_eq size hsize hq, rightInverse hr, hp, he] at h

end Asymptotics.ExpFamily.Nbinom

end
