module

public import Asymptotics.Families.CountTilt

set_option linter.style.header false

/-! # Normalizing a count likelihood

Local unnormalized weights are divided by their own central values before
averaging under the true sampling law. Thus the normalizer also equals one
at the truth. The expected Hessian identity follows by cancellation of
the unnormalized second derivatives.

## Deviations

The information rank argument requires positive mass on every count
and a separate proof that only the zero direction annihilates the score.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.CountTilt

noncomputable section

variable {d : ℕ}
abbrev V (n : ℕ) := EuclideanSpace ℝ (Fin n)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)

def score (μ : Measure ℕ) (J : ℕ → Jet (V d)) (n : ℕ) (q : (V d)) :=
  (J n).score q - (marginal μ J).score q

def hessian (μ : Measure ℕ) (J : ℕ → Jet (V d)) (n : ℕ) (q : (V d)) :=
  (J n).curvature q - (marginal μ J).curvature q

structure Regular (μ : Measure ℕ) (p : (V d)) (U : Set (V d)) (J : ℕ → Jet (V d))
    (ℓ : ℕ → (V d) → ℝ) : Prop where
  openSet : IsOpen U
  mem : p ∈ U
  valid : ∀ n, Valid p U (J n)
  pos : ∀ n q, q ∈ U → 0 < (J n).val q
  one : ∀ n, (J n).val p = 1
  integrable : Integrable (fun n ↦ (J n).bound) μ
  equal : ∀ n q, q ∈ U → ℓ n q =
    Real.log ((J n).val q) - Real.log ((marginal μ J).val q) + ℓ n p

variable {μ : Measure ℕ} {p : (V d)} {U : Set (V d)} {J : ℕ → Jet (V d)} {ℓ : ℕ → (V d) → ℝ}

theorem Regular.family (h : Regular μ p U J ℓ) : Family μ p U J :=
  ⟨ae_of_all _ h.valid,h.integrable,fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
    fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
    fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
    fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable⟩

variable [IsProbabilityMeasure μ]

theorem Regular.marginal_pos (h : Regular μ p U J ℓ) (q : (V d)) (hq : q ∈ U) :
    0 < (marginal μ J).val q := by
  have hh : Function.support (fun n ↦ (J n).val q) = univ :=
    eq_univ_of_forall fun n ↦ (h.pos n q hq).ne'
  apply (integral_pos_iff_support_of_nonneg (fun n ↦ (h.pos n q hq).le)
    (h.family.val_i hq)).mpr
  rw [hh,measure_univ]
  exact one_pos

theorem Regular.marginal_one (h : Regular μ p U J ℓ) : (marginal μ J).val p = 1 := by
  simp [marginal,h.one]

theorem Regular.total (h : Regular μ p U J ℓ) : Valid p U (marginal μ J) :=
  h.family.marginal_valid h.openSet h.mem h.marginal_pos

theorem Regular.log_deriv (h : Regular μ p U J ℓ) (n : ℕ) (q : (V d)) (hq : q ∈ U) :
    HasFDerivAt (ℓ n) (innerSL ℝ (score μ J n q)) q := by
  rw [score,map_sub]
  apply ((((h.valid n).log hq (h.pos n q hq)).sub
    (h.total.log hq (h.marginal_pos q hq))).add_const (ℓ n p)).congr_of_eventuallyEq
  exact Filter.eventually_of_mem (h.openSet.mem_nhds hq) (h.equal n)

theorem Regular.local_likelihood (h : Regular μ p U J ℓ) :
    Nonempty (LocalLikelihood (ν := μ) ⟨U,h.openSet,p,h.mem⟩ ℓ (score μ J) (hessian μ J)) := by
  obtain ⟨r,hr,hs⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (h.openSet.mem_nhds h.mem)
  refine ⟨⟨r,hr,hs,fun n q hq ↦ h.log_deriv n q (hs hq),?_,?_,
    fun _ _ ↦ Measurable.of_discrete,fun n ↦ 2*(J n).bound + 2*(marginal μ J).bound,
    (h.integrable.const_mul _).add (integrable_const _),?_⟩⟩
  · exact fun n q hq ↦ ((h.valid n).dscore (hs hq) (h.pos n q (hs hq))).sub
      (h.total.dscore (hs hq) (h.marginal_pos q (hs hq)))
  · intro n q hq
    exact (((h.valid n).cc (hs hq) (h.pos n q (hs hq))).sub
      (h.total.cc (hs hq) (h.marginal_pos q (hs hq)))).continuousWithinAt
  · intro n q hq
    have b := (((h.valid n).bd q (hs hq)).log_bound (h.pos n p h.mem) (h.pos n q (hs hq))).2
    have c := ((h.total.bd q (hs hq)).log_bound (h.marginal_pos p h.mem)
      (h.marginal_pos q (hs hq))).2
    rw [h.one,div_one] at b
    rw [h.marginal_one,div_one] at c
    exact (norm_sub_le ..).trans (add_le_add b c)

theorem Regular.score_at (h : Regular μ p U J ℓ) (n : ℕ) :
    score μ J n p = (J n).grad p - ∫ i, (J i).grad p ∂μ := by
  rw [score,Jet.score,Jet.score,h.one,h.marginal_one,inv_one,one_smul,one_smul]
  rfl

omit [IsProbabilityMeasure μ] in
theorem Regular.grad_sq (h : Regular μ p U J ℓ) :
    Integrable (fun n ↦ ‖(J n).grad p‖ ^ 2) μ := by
  apply h.integrable.mono' Measurable.of_discrete.aestronglyMeasurable
  refine ae_of_all _ fun n ↦ ?_
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have b := (h.valid n).bd p h.mem
  have g := b.first
  rw [h.one,one_mul] at g
  exact g.trans b.mle

theorem Regular.project (h : Regular μ p U J ℓ) (v : (V d)) :
    MemLp (fun n ↦ ⟪score μ J n p,v⟫_ℝ) 2 μ := by
  have hp : MemLp (fun n ↦ ⟪(J n).grad p,v⟫_ℝ) 2 μ := by
    apply (memLp_two_iff_integrable_sq_norm Measurable.of_discrete.aestronglyMeasurable).mpr
    apply (h.grad_sq.mul_const (‖v‖^2)).mono' Measurable.of_discrete.aestronglyMeasurable
    refine ae_of_all _ fun n ↦ ?_
    rw [Real.norm_of_nonneg (sq_nonneg _),← mul_pow]
    exact pow_le_pow_left₀ (norm_nonneg _) (norm_inner_le_norm _ _) _
  simp_rw [h.score_at,inner_sub_left]
  exact hp.sub (memLp_const _)

theorem Regular.center (h : Regular μ p U J ℓ) (v : (V d)) :
    (∫ n, ⟪score μ J n p,v⟫_ℝ ∂μ) = 0 := by
  have hi := h.family.grad_i h.mem
  simp_rw [h.score_at,real_inner_comm v,inner_sub_right]
  rw [integral_sub (show Integrable (fun n ↦ ⟪v,(J n).grad p⟫_ℝ) μ from
    (innerSL ℝ v).integrable_comp hi) (integrable_const _),
    integral_inner hi,integral_const]
  simp

theorem Regular.moments (h : Regular μ p U J ℓ)
    (ha : ∀ n, μ {n} ≠ 0) (hr : ∀ v : (V d), (∀ n, ⟪score μ J n p,v⟫_ℝ = 0) → v = 0) :
    ScoreMoments μ (fun n ↦ score μ J n p) (scoreCovariance μ (fun n ↦ score μ J n p)) :=
  ScoreMoments.of_projections Measurable.of_discrete h.project h.center
    fun v hv ↦ hr v fun n ↦ ae_iff_of_countable.mp hv n (ha n)

private theorem clm_ext (A B : (V d) →L[ℝ] (V d))
    (h : ∀ i j, A (EuclideanSpace.single j 1) i = B (EuclideanSpace.single j 1) i) :
    A = B := by
  have he : A.toLinearMap = B.toLinearMap := by
    apply (EuclideanSpace.basisFun (Fin d) ℝ).toBasis.ext
    intro j
    change A (EuclideanSpace.basisFun (Fin d) ℝ j) = B (EuclideanSpace.basisFun (Fin d) ℝ j)
    rw [EuclideanSpace.basisFun_apply]
    ext i
    exact h i j
  exact ContinuousLinearMap.ext fun v ↦ LinearMap.congr_fun he v

theorem Regular.mean_hessian (h : Regular μ p U J ℓ) :
    (∫ n, hessian μ J n p ∂μ) = -op (scoreCovariance μ (fun n ↦ score μ J n p)) := by
  let g (n : ℕ) := (J n).grad p
  let G := ∫ n, g n ∂μ
  let H (n : ℕ) := (J n).hess p
  have hi : Integrable (fun n ↦ outer (g n)) μ :=
    h.grad_sq.mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun n ↦ norm_outer _)
  have hh : Integrable H μ := h.family.hess_i h.mem
  have he (n : ℕ) : hessian μ J n p =
      (H n - outer (g n)) - ((∫ i, H i ∂μ) - outer G) := by
    rw [hessian,Jet.curvature,Jet.curvature,Jet.score,Jet.score,h.one,h.marginal_one,
      inv_one,one_smul,one_smul,one_smul,one_smul]
    rfl
  simp_rw [he]
  rw [integral_sub (show Integrable (fun n ↦ H n - outer (g n)) μ from hh.sub hi)
    (integrable_const _),integral_sub hh hi,integral_const,
    probReal_univ,one_smul]
  have hop : op (scoreCovariance μ (fun n ↦ score μ J n p)) =
      (∫ n, outer (g n) ∂μ) - outer G := by
    apply clm_ext
    intro i j
    have hcoord (i : Fin d) : MemLp (fun n ↦ g n i) 2 μ := by
      apply (memLp_two_iff_integrable_sq_norm Measurable.of_discrete.aestronglyMeasurable).mpr
      apply h.grad_sq.mono' Measurable.of_discrete.aestronglyMeasurable
      refine ae_of_all _ fun n ↦ ?_
      rw [Real.norm_of_nonneg (sq_nonneg _)]
      exact pow_le_pow_left₀ (norm_nonneg _) (PiLp.norm_apply_le _ _) _
    have hg : Integrable g μ := h.family.grad_i h.mem
    have hG (i : Fin d) : (∫ n, g n i ∂μ) = G i :=
      (EuclideanSpace.proj i).integral_comp_comm hg
    have hc : scoreCovariance μ (fun n ↦ score μ J n p) i j =
        (∫ n, g n i * g n j ∂μ) - G i * G j := by
      unfold scoreCovariance
      simp_rw [h.score_at,PiLp.sub_apply,sub_eq_add_neg]
      rw [covariance_add_const_left ((hcoord i).integrable (by norm_num)),
        covariance_add_const_right ((hcoord j).integrable (by norm_num)),
        covariance_eq_sub (hcoord i) (hcoord j),hG,hG]
      rfl
    let v : (V d) := EuclideanSpace.single j 1
    let ev : ((V d) →L[ℝ] (V d)) →L[ℝ] ℝ :=
      (EuclideanSpace.proj i).comp (ContinuousLinearMap.apply ℝ (V d) v)
    have ev_eq (x : (V d)) : ev (outer x) = x i * x j := by
      change (outer x v) i = _
      simp [outer,v,EuclideanSpace.inner_single_right,mul_comm]
    change (op (scoreCovariance μ (fun n ↦ score μ J n p))
      (EuclideanSpace.single j 1)).ofLp i = ev ((∫ n, outer (g n) ∂μ) - outer G)
    rw [Matrix.ofLp_toEuclideanCLM,PiLp.ofLp_single,Matrix.mulVec_single_one,Matrix.col_apply,
      hc,map_sub,← ev.integral_comp_comm hi]
    simp_rw [ev_eq]
  rw [hop]
  abel

end
end Asymptotics.CountTilt
end
