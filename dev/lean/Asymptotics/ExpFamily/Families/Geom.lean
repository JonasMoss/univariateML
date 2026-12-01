module

public import Asymptotics.ExpFamily.Coordinates
public import Mathlib.Probability.Distributions.Geometric

set_option linter.style.header false

/-! # Geom maximum likelihood at an interior success probability -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.ExpFamily.Geom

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

noncomputable def success (q : V) (hq : q ∈ naturalDomain) : unitInterval :=
  ⟨prob q, ⟨sub_nonneg.mpr (exp_lt hq).le, by unfold prob; linarith [Real.exp_pos (q 0)]⟩⟩

private noncomputable def mass (q : V) (n : ℕ) : ℝ≥0∞ :=
  ENNReal.ofReal (Real.exp (⟪statistic n, q⟫ + Real.log (prob q)))

private theorem withDensity_eq (q : V) (hq : q ∈ naturalDomain) :
    Measure.count.withDensity (mass q) = geometricMeasure (success q hq) := by
  have hp : 0 < prob q := sub_pos.mpr (exp_lt hq)
  have hn : success q hq ≠ 0 := fun h ↦ hp.ne' (congrArg Subtype.val h)
  apply Measure.ext_of_singleton
  intro n
  rw [withDensity_apply _ (measurableSet_singleton n), lintegral_singleton,
    Measure.count_singleton, mul_one, geometricMeasure_singleton hn, mass, statistic_inner,
    Real.exp_add, Real.exp_log hp, mul_comm (q 0) (n : ℝ), Real.exp_nat_mul]
  simp [success, prob]

noncomputable def model : Model ℕ 1 where
  base := Measure.count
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
  partition q := -Real.log (prob q)
  normalized q hq := by
    simp_rw [sub_neg_eq_add]
    change (∫⁻ n, mass q n ∂Measure.count) = 1
    rw [← Measure.restrict_univ (μ := Measure.count), ← withDensity_apply _ MeasurableSet.univ,
      withDensity_eq q hq]
    exact (inferInstance : IsProbabilityMeasure (geometricMeasure (success q hq))).measure_univ

theorem law_eq {q : V} (hq : q ∈ naturalDomain) :
    model.law q = geometricMeasure (success q hq) := by
  unfold Model.law
  change Measure.count.withDensity (fun n ↦
    ENNReal.ofReal (Real.exp (⟪statistic n, q⟫ - -Real.log (prob q)))) = _
  simp_rw [sub_neg_eq_add]
  exact withDensity_eq q hq

theorem information_eq {q : V} (hq : q ∈ naturalDomain) :
    model.information q = Matrix.diagonal (fun _ ↦ Real.exp (q 0) / (prob q)^2) := by
  have hp : 0 < prob q := sub_pos.mpr (exp_lt hq)
  have hpos : (Matrix.diagonal (fun _ : Fin 1 ↦ Real.exp (q 0) / (prob q)^2)).PosDef :=
    Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  apply model.information_eq_of_variance hq hpos.isHermitian
  intro h
  rw [← (model.directional_partition_moments (p := q) hq h).2.2]
  let e := fun t : ℝ ↦ Real.exp (q 0 + t * h 0)
  have hd (t : ℝ) : HasDerivAt e (e t * h 0) t := by
    simpa [e] using (((hasDerivAt_id t).mul_const (h 0)).const_add (q 0)).exp
  have ht : ∀ᶠ t in 𝓝 0, 1 - e t ≠ 0 :=
    ((continuous_const.sub (Real.continuous_exp.comp
      (continuous_const.add (continuous_id.mul continuous_const)))).continuousAt :
      ContinuousAt (fun t : ℝ ↦ 1 - e t) 0).eventually_ne (by simpa [e, prob] using hp.ne')
  change iteratedDeriv 2 (fun t : ℝ ↦ -Real.log (1 - e t)) 0 = _
  have he : deriv (fun t : ℝ ↦ -Real.log (1 - e t)) =ᶠ[𝓝 0]
      fun t ↦ e t * h 0 / (1 - e t) := by
    filter_upwards [ht] with t hne
    simpa only [Pi.neg_def, Pi.sub_def, zero_sub, neg_div, neg_neg] using
      ((((hasDerivAt_const t (1 : ℝ)).sub (hd t)).log hne).neg.deriv)
  have hs := ((hd 0).mul_const (h 0)).div ((hasDerivAt_const 0 (1 : ℝ)).sub (hd 0))
    (by simpa [e, prob] using hp.ne')
  simp only [Pi.div_def, Pi.sub_def, e] at hs
  rw [iteratedDeriv_succ, iteratedDeriv_one, he.deriv_eq]
  change deriv (fun t : ℝ ↦ Real.exp (q 0 + t * h 0) * h 0 /
    (1 - Real.exp (q 0 + t * h 0))) 0 = _
  rw [hs.deriv, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [Matrix.mulVec, dotProduct, prob, div_eq_mul_inv]
  ring

@[expose] def domain : Set V := {r | r 0 ∈ Ioo 0 1}

@[expose] noncomputable def logDensity (n : ℕ) (r : V) : ℝ :=
  Real.log (r 0) + n * Real.log (1 - r 0)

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

theorem target_information_eq {q : V} (hq : q ∈ naturalDomain) :
    Reparam.targetInformation (Matrix.diagonal (fun _ ↦ -Real.exp (q 0))) (model.information q) =
      Matrix.diagonal (fun _ ↦ (Real.exp (q 0) * (prob q)^2)⁻¹) := by
  let a := -Real.exp (q 0)
  have hinv : (Matrix.diagonal (fun _ : Fin 1 ↦ a))⁻¹ =
      Matrix.diagonal (fun _ ↦ a⁻¹) := by
    apply Matrix.inv_eq_left_inv
    rw [Matrix.diagonal_mul_diagonal]
    simp [a, ← Matrix.diagonal_one]
  rw [Reparam.targetInformation, information_eq hq]
  change (Matrix.diagonal (fun _ ↦ a))⁻¹ᵀ * _ * (Matrix.diagonal (fun _ ↦ a))⁻¹ = _
  rw [hinv, Matrix.diagonal_transpose, Matrix.diagonal_mul_diagonal, Matrix.diagonal_mul_diagonal]
  congr 1
  funext i
  simp [a, div_eq_mul_inv, mul_inv_rev]

private theorem natural_mem {r : V} (hr : r ∈ domain) : toNatural r ∈ naturalDomain := by
  change Real.log (1 - r 0) < 0
  exact Real.log_neg (sub_pos.mpr hr.2) (by linarith [hr.1])

noncomputable def law (r : V) (hr : r ∈ domain) : Measure ℕ :=
  geometricMeasure ⟨r 0, ⟨hr.1.le, hr.2.le⟩⟩

theorem law_eq_reported {r : V} (hr : r ∈ domain) :
    model.law (toNatural r) = law r hr := by
  rw [law_eq (natural_mem hr), law]
  congr 1
  apply Subtype.ext
  exact congrFun (congrArg WithLp.ofLp (rightInverse hr)) 0

/-- Success probability is the only free parameter. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r hr))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ ((1 - r 0) * (r 0)^2)⁻¹)) := by
  revert hmax sample
  rw [← law_eq_reported hr]
  intro sample hmax
  let q := toNatural r
  have hq : q ∈ model.domain := natural_mem hr
  let A : Matrix (Fin 1) (Fin 1) ℝ := Matrix.diagonal (fun _ ↦ -Real.exp (q 0))
  have hA : IsUnit A := by
    apply (Matrix.isUnit_iff_isUnit_det _).mpr
    simp [A]
  have hmin : model.MinimalAt q := by
    change (model.information q).PosDef
    rw [information_eq hq]
    have hp : 0 < prob q := sub_pos.mpr (exp_lt hq)
    exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample logDensity n ω ∘ toProb)
      (fun p ↦ sampleLogLikelihood sample model.logDensity n ω p + c) model.domain := by
    apply ae_of_all
    intro ω
    refine ⟨0, ?_⟩
    intro p _
    change (∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (toProb p)) =
      (∑ i ∈ Finset.range n, model.logDensity (sample.obs i ω) p) + 0
    rw [add_zero]
    apply Finset.sum_congr rfl
    intro i _
    change Real.log (prob p) + _ * Real.log (1 - prob p) =
      ⟪statistic (sample.obs i ω), p⟫ - -Real.log (prob p)
    rw [show 1 - prob p = Real.exp (p 0) by unfold prob; ring, Real.log_exp, statistic_inner]
    ring
  have hmeas {f : V → ℝ} (hf : Measurable f) : Measurable (fun x ↦ embed (f x)) :=
    (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ hf)
  have hproj := (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.measurable
  have h := model.mle_limit_reparam hq hmin sample
    (fun p hp ↦ show prob p ∈ Ioo 0 1 from
      ⟨sub_pos.mpr (exp_lt hp), by unfold prob; linarith [Real.exp_pos (p 0)]⟩)
    (fun _ hp ↦ natural_mem hp) (fun _ hp ↦ rightInverse hp)
    (hmeas (measurable_const.sub hproj.exp)) (hmeas (measurable_const.sub hproj).log)
    hA (hasFDerivAt_toProb q) hl m hmax
  have hp : prob q = r 0 := congrFun (congrArg WithLp.ofLp (rightInverse hr)) 0
  have he : Real.exp (q 0) = 1 - r 0 := by unfold prob at hp; linarith
  change Consistent P m.estimate (toProb q) ∧
    Efficient P m.estimate (toProb q) (Reparam.targetInformation A (model.information q)) at h
  dsimp only [A] at h
  rwa [target_information_eq hq, rightInverse hr, hp, he] at h

end Asymptotics.ExpFamily.Geom

end
