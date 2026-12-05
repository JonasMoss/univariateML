module

public import PaperLib.Probability.CentralLimitTheorem.LindebergFeller
public import PaperLib.Probability.FunctionalLimit.Donsker
public import PaperLib.Probability.FunctionalLimit.Modulus

import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky
import PaperLib.Probability.FunctionalLimit.MaximalInequality
import Mathlib.MeasureTheory.Measure.LevyConvergence

/-!
# Triangular-Array Prokhorov–Lindeberg Functional Central Limit Theorem

Extends Donsker's functional central limit theorem to equal-step broken-line paths of row-dependent
real triangular arrays satisfying the Lindeberg condition: monotone uniform convergence on
`unitInterval`, active-entry `brokenLine` API, `IsLindebergArray` closure, finite-dimensional
convergence, path-space tightness, and convergence to `ProbabilityTheory.wienerMeasure v`.

## Main declarations

* `Filter.tendstoUniformly_unitInterval_of_monotone`,
  `ProbabilityTheory.tendstoUniformly_sum_range_floor_integral_sq`,
  `ProbabilityTheory.brokenLine_congr`, `ProbabilityTheory.brokenLine_const`,
  `ProbabilityTheory.norm_brokenLine_const`, `ProbabilityTheory.measurable_brokenLine_of_lt`,
  `ProbabilityTheory.aemeasurable_brokenLine_of_lt`, `ProbabilityTheory.IsLindebergArray.bdd_mul`,
  `ProbabilityTheory.IsLindebergArray.shift`,
  `ProbabilityTheory.tendsto_map_evalFinset_brokenLine_of_isLindebergArray`,
  `ProbabilityTheory.tendstoInDistribution_evalFinset_of_isLindebergArray`,
  `ProbabilityTheory.forall_modulusOfContinuity_brokenLine_le_of_isLindebergArray`,
  `ProbabilityTheory.isTightMeasureSet_range_map_brokenLine_of_isLindebergArray`,
  `ProbabilityTheory.tendsto_brokenLine_wienerMeasure_of_isLindebergArray`,
  `ProbabilityTheory.tendstoInDistribution_brokenLine_of_isLindebergArray`.
-/

public section

noncomputable section

open Filter MeasureTheory Set TopologicalSpace WithLp
open scoped ENNReal NNReal RealInnerProductSpace Topology

/-! ### Uniform convergence of monotone functions on `unitInterval` -/

namespace Filter

/-- **Uniform convergence of monotone functions on `unitInterval`.**
If `(F i)` is eventually monotone nondecreasing on `unitInterval` along `l`, `g` is continuous on
`unitInterval`, and `F i t → g t` along `l` for every `t : unitInterval`, then `F` converges
uniformly to `g` on `unitInterval` along `l`. -/
theorem tendstoUniformly_unitInterval_of_monotone {ι : Type*} {l : Filter ι}
    {F : ι → unitInterval → ℝ} {g : unitInterval → ℝ}
    (hmono : ∀ᶠ i in l, Monotone (F i)) (hcont : Continuous g)
    (hpt : ∀ t : unitInterval, Tendsto (fun i ↦ F i t) l (𝓝 (g t))) :
    TendstoUniformly F g l := by
  rw [Metric.tendstoUniformly_iff]; intro ε hε
  obtain ⟨δ, hδ_pos, hunif⟩ := Metric.uniformContinuous_iff.mp
    (CompactSpace.uniformContinuous_of_continuous hcont) (ε / 2) (half_pos hε)
  obtain ⟨m₀, hm₀⟩ := exists_nat_gt (1 / δ)
  let M : ℕ := m₀ + 1
  have hM_pos : (0 : ℝ) < M := Nat.cast_pos.mpr (Nat.succ_pos m₀)
  have hinv_lt : 1 / (M : ℝ) < δ :=
    (one_div_lt hM_pos hδ_pos).mpr (hm₀.trans (by exact_mod_cast Nat.lt_succ_self m₀))
  let u : Fin (M + 1) → unitInterval := fun r ↦ ⟨(r : ℝ) / M,
    unitInterval.div_mem (Nat.cast_nonneg r) hM_pos.le
      (Nat.cast_le.mpr (Nat.lt_succ_iff.mp r.isLt))⟩
  filter_upwards [hmono, Filter.eventually_all.mpr fun r ↦
    Metric.tendsto_nhds.mp (hpt (u r)) (ε / 2) (half_pos hε)] with i hi_mono hi_grid t
  rcases eq_or_lt_of_le t.2.2 with ht1 | ht_lt
  · rw [show t = u (Fin.last M) by ext; simp [u, ht1], dist_comm]
    exact (hi_grid (Fin.last M)).trans (half_lt_self hε)
  · let q : ℕ := ⌊(M : ℝ) * (t : ℝ)⌋₊
    have hq_lt : q < M := (Nat.floor_lt (mul_nonneg hM_pos.le t.2.1)).mpr
      (by simpa using mul_lt_mul_of_pos_left ht_lt hM_pos)
    let r₀ : Fin (M + 1) := ⟨q, Nat.lt_succ_of_lt hq_lt⟩
    let r₁ : Fin (M + 1) := ⟨q + 1, Nat.succ_lt_succ hq_lt⟩
    have hle₀ : (u r₀ : ℝ) ≤ (t : ℝ) := (div_le_iff₀ hM_pos).mpr
      (by simpa [u, r₀, q, mul_comm] using Nat.floor_le (mul_nonneg hM_pos.le t.2.1))
    have hle₁ : (t : ℝ) ≤ (u r₁ : ℝ) := (le_div_iff₀ hM_pos).mpr
      (by simpa [r₁, u, q, mul_comm] using (Nat.lt_floor_add_one ((M : ℝ) * (t : ℝ))).le)
    have hgap : (u r₁ : ℝ) - (u r₀ : ℝ) = 1 / (M : ℝ) := by
      dsimp only [u, r₀, r₁]; push_cast; field_simp; ring
    have hd₀ : dist t (u r₀) < δ := by
      rw [Subtype.dist_eq, Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr hle₀)]; linarith
    have hd₁ : dist t (u r₁) < δ := by
      rw [Subtype.dist_eq, Real.dist_eq, abs_sub_comm, abs_of_nonneg (sub_nonneg.mpr hle₁)]
      linarith
    rw [Real.dist_eq, abs_lt]
    exact ⟨by linarith [abs_lt.mp (Real.dist_eq (g t) (g (u r₁)) ▸ hunif hd₁),
        abs_lt.mp (Real.dist_eq (F i (u r₁)) (g (u r₁)) ▸ hi_grid r₁),
        hi_mono (Subtype.coe_le_coe.mp hle₁)],
      by linarith [abs_lt.mp (Real.dist_eq (g t) (g (u r₀)) ▸ hunif hd₀),
        abs_lt.mp (Real.dist_eq (F i (u r₀)) (g (u r₀)) ▸ hi_grid r₀),
        hi_mono (Subtype.coe_le_coe.mp hle₀)]⟩

end Filter

namespace ProbabilityTheory

/-! ### Step-variance uniform convergence, active-entry `brokenLine`, and Lindeberg closure -/

section StepVarianceAndBrokenLine

/-- **Uniform convergence of triangular-array step-variance functions on `unitInterval`.**
If the partial row second-moment sums `∑ j ∈ Finset.range ⌊k n * t⌋₊, ∫ (X n j)^2 ∂P n` converge
pointwise to `v * t` for every `t : unitInterval`, then they converge uniformly on
`unitInterval`. -/
theorem tendstoUniformly_sum_range_floor_integral_sq
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} {k : ℕ → ℕ} {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ}
    (hvar : ∀ t : unitInterval,
      Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊, ∫ ω, X n j ω ^ 2 ∂P n)
        atTop (𝓝 ((v : ℝ) * (t : ℝ)))) :
    TendstoUniformly (fun n (t : unitInterval) ↦
        ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊, ∫ ω, X n j ω ^ 2 ∂P n)
      (fun t : unitInterval ↦ (v : ℝ) * (t : ℝ)) atTop :=
  Filter.tendstoUniformly_unitInterval_of_monotone
    (.of_forall fun n _ _ hst ↦ Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_mono <|
        Nat.floor_mono (mul_le_mul_of_nonneg_left (Subtype.coe_le_coe.mpr hst)
          (Nat.cast_nonneg (k n))))
      fun _ _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _)
    (continuous_const.mul continuous_subtype_val) hvar

section BrokenLineActive

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]

/-- `brokenLine m x` depends only on the entries `x j` with `j < m`. -/
theorem brokenLine_congr {m : ℕ} {x y : ℕ → E} (h : ∀ j < m, x j = y j) :
    brokenLine m x = brokenLine m y := by
  rcases eq_or_lt_of_le (Nat.zero_le m) with rfl | hm
  · simp
  · ext t; rcases eq_or_lt_of_le t.2.2 with ht1 | ht_lt
    · rw [show t = 1 from Subtype.ext ht1, brokenLine_apply_one, brokenLine_apply_one]
      exact Finset.sum_congr rfl fun j hj ↦ h j (Finset.mem_range.mp hj)
    · have hfl : ⌊(m : ℝ) * (t : ℝ)⌋₊ < m := (brokenLine_sub_sum_range_of_lt_one hm x ht_lt).1
      rw [brokenLine_apply, brokenLine_apply,
        Finset.sum_congr rfl fun j hj ↦ h j ((Finset.mem_range.mp hj).trans hfl), h _ hfl]

/-- For a constant sequence `fun _ ↦ d`, `brokenLine m (fun _ ↦ d) t = ((m : ℝ) * (t : ℝ)) • d`. -/
@[simp]
theorem brokenLine_const (m : ℕ) (d : E) (t : unitInterval) :
    brokenLine m (fun _ ↦ d) t = ((m : ℝ) * (t : ℝ)) • d := by
  rw [brokenLine_apply, Finset.sum_const, Finset.card_range, ← Nat.cast_smul_eq_nsmul ℝ,
    ← add_smul, add_sub_cancel]

/-- The uniform norm of a constant-step broken-line path is
`‖brokenLine m (fun _ ↦ d)‖ = m * ‖d‖`. -/
@[simp]
theorem norm_brokenLine_const (m : ℕ) (d : E) :
    ‖brokenLine m (fun _ ↦ d)‖ = (m : ℝ) * ‖d‖ := by
  refine le_antisymm ((ContinuousMap.norm_le _ (by positivity)).mpr fun t ↦ ?_) ?_
  · rw [brokenLine_const, norm_smul, Real.norm_of_nonneg (mul_nonneg (Nat.cast_nonneg m) t.2.1)]
    exact mul_le_mul_of_nonneg_right (mul_le_of_le_one_right (Nat.cast_nonneg m) t.2.2)
      (norm_nonneg d)
  · have h1 := ContinuousMap.norm_coe_le_norm (brokenLine m (fun _ ↦ d)) 1
    rwa [brokenLine_const, show ((1 : unitInterval) : ℝ) = 1 from rfl, mul_one, norm_smul,
      Real.norm_of_nonneg (Nat.cast_nonneg m)] at h1

end BrokenLineActive

section BrokenLineMeasurable

variable {Ω E : Type*} [MeasurableSpace Ω] [NormedAddCommGroup E] [NormedSpace ℝ E]
  [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E]

/-- If `Z j : Ω → E` is measurable for every `j < m`, then `ω ↦ brokenLine m (fun j ↦ Z j ω)` is
Borel measurable into `C(unitInterval, E)`. -/
theorem measurable_brokenLine_of_lt {m : ℕ} {Z : ℕ → Ω → E} (hZ : ∀ j < m, Measurable (Z j)) :
    Measurable (fun ω ↦ brokenLine m (fun j ↦ Z j ω)) := by
  let Z' j ω := if j < m then Z j ω else 0
  have hZ' j : Measurable (Z' j) :=
    if hj : j < m then by simpa [Z', hj] using hZ j hj else by simp [Z', hj, measurable_const]
  rw [show (fun ω ↦ brokenLine m (fun j ↦ Z j ω)) = fun ω ↦ brokenLine m (fun j ↦ Z' j ω) from
      funext fun _ ↦ brokenLine_congr fun j hj ↦ by simp [Z', hj],
    ContinuousMap.measurable_iff_eval_of_dense dense_univ]
  intro t _; simp only [brokenLine_apply]
  exact (Finset.measurable_sum _ fun j _ ↦ hZ' j).add ((hZ' _).const_smul _)

/-- If `Z j : Ω → E` is `μ`-a.e. measurable for every `j < m`, then
`ω ↦ brokenLine m (fun j ↦ Z j ω)` is `μ`-a.e. measurable into `C(unitInterval, E)`. -/
theorem aemeasurable_brokenLine_of_lt {μ : Measure Ω} {m : ℕ} {Z : ℕ → Ω → E}
    (hZ : ∀ j < m, AEMeasurable (Z j) μ) :
    AEMeasurable (fun ω ↦ brokenLine m (fun j ↦ Z j ω)) μ := by
  let Z' j ω := if j < m then Z j ω else 0
  have hZ' j : AEMeasurable (Z' j) μ :=
    if hj : j < m then by simpa [Z', hj] using hZ j hj else by simp [Z', hj, aemeasurable_const]
  rw [show (fun ω ↦ brokenLine m (fun j ↦ Z j ω)) = fun ω ↦ brokenLine m (fun j ↦ Z' j ω) from
      funext fun _ ↦ brokenLine_congr fun j hj ↦ by simp [Z', hj],
    ContinuousMap.aemeasurable_iff_eval_of_dense dense_univ]
  intro t _; simp only [brokenLine_apply]
  exact (Finset.aemeasurable_fun_sum _ fun j _ ↦ hZ' j).add ((hZ' _).const_smul _)

end BrokenLineMeasurable

section LindebergClosure

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]

/-- Multiplying a Lindeberg array `X` by uniformly bounded deterministic weights `|c n j| ≤ C`
(`j < k n`) preserves `IsLindebergArray`. -/
theorem IsLindebergArray.bdd_mul {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} {c : ℕ → ℕ → ℝ} {C : ℝ}
    (hlind : IsLindebergArray X k P) (hc : ∀ n, ∀ j < k n, |c n j| ≤ C) :
    IsLindebergArray (fun n j ω ↦ c n j * X n j ω) k P := by
  rw [isLindebergArray_iff]
  refine ⟨fun n j hj ↦ (hlind.memLp n hj).const_mul (c n j), fun ε hε ↦ ?_⟩
  let M : ℝ := max C 0 + 1; have hM_pos : 0 < M := by positivity
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (by simpa using (hlind.tendsto_sum_setIntegral (div_pos hε hM_pos)).const_mul (M ^ 2))
    (fun _ ↦ Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _) fun n ↦ ?_
  rw [Finset.mul_sum]; refine Finset.sum_le_sum fun j hj ↦ ?_
  have hjk := Finset.mem_range.mp hj
  have hcj_le : |c n j| ≤ M := (hc n j hjk).trans ((le_max_left C 0).trans (by dsimp [M]; linarith))
  have hsub : {ω : Ω n | ε < |c n j * X n j ω|} ⊆ {ω : Ω n | ε / M < |X n j ω|} := fun ω hω ↦ by
    simp only [Set.mem_ofPred_eq, abs_mul] at hω ⊢
    exact (div_lt_iff₀' hM_pos).mpr (hω.trans_le (mul_le_mul_of_nonneg_right hcj_le (abs_nonneg _)))
  refine (setIntegral_mono_set ((hlind.memLp n hjk).const_mul (c n j)).integrable_sq.integrableOn
    (.of_forall fun _ ↦ sq_nonneg _) (.of_forall hsub)).trans ?_
  refine (setIntegral_mono ((hlind.memLp n hjk).const_mul (c n j)).integrable_sq.integrableOn
    ((hlind.integrable_sq n hjk).const_mul (M ^ 2)).integrableOn fun ω ↦ ?_).trans_eq
    (integral_const_mul _ _)
  rw [mul_pow, ← sq_abs (c n j)]
  exact mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (abs_nonneg _) hcj_le 2) (sq_nonneg _)

/-- Restricting a Lindeberg array `X` to shifted row blocks `i ↦ X n (a n + i)` of length `L n`
with `a n + L n ≤ k n` preserves `IsLindebergArray`. -/
theorem IsLindebergArray.shift {X : (n : ℕ) → ℕ → Ω n → ℝ} {k a L : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} (hlind : IsLindebergArray X k P)
    (haL : ∀ n, a n + L n ≤ k n) :
    IsLindebergArray (fun n i ω ↦ X n (a n + i) ω) L P := by
  rw [isLindebergArray_iff]
  refine ⟨fun n i hi ↦ hlind.memLp n (by have := haL n; omega), fun ε hε ↦ ?_⟩
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (hlind.tendsto_sum_setIntegral hε)
    (fun _ ↦ Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _) fun n ↦ ?_
  rw [show (∑ i ∈ Finset.range (L n), ∫ ω in {ω | ε < |X n (a n + i) ω|}, X n (a n + i) ω ^ 2 ∂P n)
      = ∑ j ∈ Finset.Ico (a n) (a n + L n), ∫ ω in {ω | ε < |X n j ω|}, X n j ω ^ 2 ∂P n by
    rw [Finset.sum_Ico_eq_sum_range, Nat.add_sub_cancel_left]]
  exact Finset.sum_le_sum_of_subset_of_nonneg
    (fun j hj ↦ Finset.mem_range.mpr ((Finset.mem_Ico.mp hj).2.trans_le (haL n)))
    fun _ _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _

end LindebergClosure

end StepVarianceAndBrokenLine

/-! ### Finite-dimensional convergence of Lindeberg broken-line arrays -/

section FDDConvergence

private def fddNode (J : Finset unitInterval) : Fin (J.card + 1) → unitInterval :=
  Fin.cases 0 (fun ℓ ↦ (J.orderIsoOfFin rfl ℓ : J).1)

private lemma monotone_fddNode (J : Finset unitInterval) : Monotone (fddNode J) := by
  intro i j; refine Fin.cases (fun _ ↦ (fddNode J j).2.1) (fun ℓ₁ ↦ Fin.cases
    (fun h ↦ (Fin.not_lt_zero _ (Fin.lt_of_lt_of_le (Fin.succ_pos ℓ₁) h)).elim)
    (fun ℓ₂ h ↦ Subtype.coe_le_coe.mpr
      ((J.orderIsoOfFin rfl).monotone (Fin.succ_le_succ_iff.mp h))) j) i

private lemma filter_castSucc_lt_succ' {r : ℕ} (q : Fin r) :
    Finset.univ.filter (fun ℓ : Fin r ↦ ℓ.castSucc < q.succ) =
      insert q (Finset.univ.filter (fun ℓ : Fin r ↦ ℓ.castSucc < q.castSucc)) := by
  ext ℓ; simp [Fin.castSucc_lt_succ_iff, le_iff_eq_or_lt]

private lemma sum_sub_fddNode_lt (J : Finset unitInterval) : ∀ i : Fin (J.card + 1),
    (∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ.castSucc < i),
      ((fddNode J ℓ.succ : ℝ) - (fddNode J ℓ.castSucc : ℝ))) = (fddNode J i : ℝ) :=
  Fin.induction (by simp [fddNode]) fun q ih ↦ by
    rw [filter_castSucc_lt_succ' q, Finset.sum_insert (by simp), ih, sub_add_cancel]

private lemma sum_sub_fddNode_mul_sq_eq_sum_min (J : Finset unitInterval) (ξ : EuclideanSpace ℝ J) :
    (∑ ℓ : Fin J.card, ((fddNode J ℓ.succ : ℝ) - (fddNode J ℓ.castSucc : ℝ)) *
      (∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q),
        ξ.ofLp (J.orderIsoOfFin rfl q)) ^ 2) =
      ∑ s : J, ∑ t : J, ξ.ofLp s * ξ.ofLp t * min (s : ℝ) (t : ℝ) := by
  let e : Fin J.card ≃o J := J.orderIsoOfFin rfl
  let δ (ℓ : Fin J.card) : ℝ := (fddNode J ℓ.succ : ℝ) - (fddNode J ℓ.castSucc : ℝ)
  have hmin (p q : Fin J.card) :
      min ((e p : J) : ℝ) ((e q : J) : ℝ) = (fddNode J (min p q).succ : ℝ) := by
    rcases le_total p q with hpq | hqp
    · rw [min_eq_left hpq, fddNode, Fin.cases_succ,
        min_eq_left (Subtype.coe_le_coe.mpr (Subtype.coe_le_coe.mpr (e.monotone hpq)))]
    · rw [min_eq_right hqp, fddNode, Fin.cases_succ,
        min_eq_right (Subtype.coe_le_coe.mpr (Subtype.coe_le_coe.mpr (e.monotone hqp)))]
  have hsum_eq (q : Fin J.card) :
      (∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ ≤ q), δ ℓ) = (fddNode J q.succ : ℝ) := by
    rw [show Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ ≤ q) = Finset.univ.filter
      (fun ℓ : Fin J.card ↦ ℓ.castSucc < q.succ) by ext ℓ; simp [Fin.castSucc_lt_succ_iff],
      sum_sub_fddNode_lt]
  have hterm (p q : Fin J.card) : ξ.ofLp (e p) * ξ.ofLp (e q) * (fddNode J (min p q).succ : ℝ) =
      ∑ ℓ : Fin J.card, if ℓ ≤ p ∧ ℓ ≤ q then δ ℓ * (ξ.ofLp (e p) * ξ.ofLp (e q)) else 0 := by
    rw [← hsum_eq (min p q), Finset.mul_sum, Finset.sum_filter]
    refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
    by_cases hp : ℓ ≤ p <;> by_cases hq : ℓ ≤ q <;> simp [le_min_iff, hp, hq]; ring
  rw [← e.toEquiv.sum_comp]; simp_rw [← e.toEquiv.sum_comp, e.coe_toEquiv, hmin, hterm]
  conv_rhs => arg 2; ext p; rw [Finset.sum_comm]
  rw [Finset.sum_comm]; refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
  simp_rw [Finset.sum_filter, sq, Finset.sum_mul, Finset.mul_sum]
  refine Finset.sum_congr rfl fun p _ ↦ Finset.sum_congr rfl fun q _ ↦ ?_
  by_cases hp : ℓ ≤ p <;> by_cases hq : ℓ ≤ q <;> simp [δ, e, hp, hq]

private noncomputable def fddIdx (J : Finset unitInterval) (m : ℕ) (i : Fin (J.card + 1)) : ℕ :=
  ⌊(m : ℝ) * (fddNode J i : ℝ)⌋₊

private lemma monotone_fddIdx (J : Finset unitInterval) (m : ℕ) : Monotone (fddIdx J m) :=
  fun _ _ hij ↦ Nat.floor_mono <| mul_le_mul_of_nonneg_left
    (Subtype.coe_le_coe.mpr (monotone_fddNode J hij)) (Nat.cast_nonneg m)

private lemma fddIdx_le (J : Finset unitInterval) (m : ℕ) (i : Fin (J.card + 1)) :
    fddIdx J m i ≤ m :=
  Nat.floor_le_of_le (mul_le_of_le_one_right (Nat.cast_nonneg m) (fddNode J i).2.2)

private lemma pairwiseDisjoint_Ico_fddIdx (J : Finset unitInterval) (m : ℕ) :
    (↑(Finset.univ : Finset (Fin J.card)) : Set (Fin J.card)).PairwiseDisjoint
      (fun ℓ ↦ Finset.Ico (fddIdx J m ℓ.castSucc) (fddIdx J m ℓ.succ)) := by
  intro ℓ₁ _ ℓ₂ _ hne; rw [Function.onFun, Finset.disjoint_left]; intro j hj₁ hj₂
  rcases lt_or_gt_of_ne hne with h | h
  · exact ((Finset.mem_Ico.mp hj₁).2.trans_le
      (monotone_fddIdx J m (Fin.succ_le_castSucc_iff.mpr h))).not_ge (Finset.mem_Ico.mp hj₂).1
  · exact ((Finset.mem_Ico.mp hj₂).2.trans_le
      (monotone_fddIdx J m (Fin.succ_le_castSucc_iff.mpr h))).not_ge (Finset.mem_Ico.mp hj₁).1

private lemma sum_Ico_fddIdx_lt {M : Type*} [AddCommMonoid M] (J : Finset unitInterval)
    (m : ℕ) (z : ℕ → M) : ∀ i : Fin (J.card + 1),
      (∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ.castSucc < i),
        ∑ j ∈ Finset.Ico (fddIdx J m ℓ.castSucc) (fddIdx J m ℓ.succ), z j) =
        ∑ j ∈ Finset.range (fddIdx J m i), z j :=
  Fin.induction (by simp [fddIdx, fddNode]) fun q ih ↦ by
    rw [filter_castSucc_lt_succ' q, Finset.sum_insert (by simp), ih, add_comm,
      Finset.sum_range_add_sum_Ico z (monotone_fddIdx J m q.castSucc_le_succ)]

private noncomputable def fddWeight (J : Finset unitInterval) (m : ℕ)
    (ξ : EuclideanSpace ℝ J) (j : ℕ) : ℝ :=
  ∑ ℓ : Fin J.card, if j ∈ Finset.Ico (fddIdx J m ℓ.castSucc) (fddIdx J m ℓ.succ) then
    ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q), ξ.ofLp (J.orderIsoOfFin rfl q) else 0

private lemma fddWeight_of_mem (J : Finset unitInterval) (m : ℕ) (ξ : EuclideanSpace ℝ J)
    (ℓ₀ : Fin J.card) {j : ℕ} (hj : j ∈ Finset.Ico (fddIdx J m ℓ₀.castSucc) (fddIdx J m ℓ₀.succ)) :
    fddWeight J m ξ j =
      ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ₀ ≤ q), ξ.ofLp (J.orderIsoOfFin rfl q) := by
  dsimp only [fddWeight]; rw [Finset.sum_eq_single ℓ₀]
  · simp [hj]
  · intro ℓ _ hne; simp [Finset.disjoint_left.mp (pairwiseDisjoint_Ico_fddIdx J m
      (Finset.mem_coe.mpr (Finset.mem_univ ℓ₀)) (Finset.mem_coe.mpr (Finset.mem_univ ℓ)) hne.symm)
      hj]
  · simp

private lemma fddWeight_eq_zero_of_notMem (J : Finset unitInterval) (m : ℕ)
    (ξ : EuclideanSpace ℝ J) {j : ℕ} (hj : j ∉ Finset.univ.biUnion
      (fun ℓ : Fin J.card ↦ Finset.Ico (fddIdx J m ℓ.castSucc) (fddIdx J m ℓ.succ))) :
    fddWeight J m ξ j = 0 :=
  Finset.sum_eq_zero fun _ _ ↦ ite_eq_right fun h ↦
    hj (Finset.mem_biUnion.mpr ⟨_, Finset.mem_univ _, h⟩)

private lemma abs_fddWeight_le (J : Finset unitInterval) (m : ℕ) (ξ : EuclideanSpace ℝ J) (j : ℕ) :
    |fddWeight J m ξ j| ≤ ∑ ℓ : Fin J.card,
      |∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q), ξ.ofLp (J.orderIsoOfFin rfl q)| :=
  (Finset.abs_sum_le_sum_abs _ _).trans <| Finset.sum_le_sum fun ℓ _ ↦ by
    by_cases hj : j ∈ Finset.Ico (fddIdx J m ℓ.castSucc) (fddIdx J m ℓ.succ) <;> simp [hj]

private lemma inner_discrete_eq_sum_range (J : Finset unitInterval) (m : ℕ)
    (z : ℕ → ℝ) (ξ : EuclideanSpace ℝ J) :
    ⟪(toLp 2 fun s : J ↦ ∑ j ∈ Finset.range ⌊(m : ℝ) * (s : ℝ)⌋₊, z j), ξ⟫ =
      ∑ j ∈ Finset.range m, fddWeight J m ξ j * z j := by
  let e := J.orderIsoOfFin rfl
  let I (ℓ : Fin J.card) := Finset.Ico (fddIdx J m ℓ.castSucc) (fddIdx J m ℓ.succ)
  have hU_sub : Finset.univ.biUnion I ⊆ Finset.range m := fun j hj ↦ by
    rcases Finset.mem_biUnion.mp hj with ⟨ℓ, -, hjℓ⟩
    exact Finset.mem_range.mpr ((Finset.mem_Ico.mp hjℓ).2.trans_le (fddIdx_le J m ℓ.succ))
  rw [← Finset.sum_subset hU_sub fun j _ hj ↦ by
      rw [fddWeight_eq_zero_of_notMem J m ξ hj, zero_mul],
    Finset.sum_biUnion (pairwiseDisjoint_Ico_fddIdx J m),
    Finset.sum_congr rfl fun ℓ _ ↦ by
      rw [Finset.sum_congr rfl fun j hj ↦ by rw [fddWeight_of_mem J m ξ ℓ hj], ← Finset.mul_sum],
    PiLp.inner_apply, ← e.toEquiv.sum_comp]
  simp_rw [e.coe_toEquiv]
  rw [Finset.sum_congr rfl fun q _ ↦ by
    simp only [RCLike.inner_apply, conj_trivial]
    rw [show ⌊(m : ℝ) * ((e q : J) : ℝ)⌋₊ = fddIdx J m q.succ by simp [fddIdx, fddNode, e],
      ← sum_Ico_fddIdx_lt J m z q.succ, show Finset.univ.filter (fun ℓ : Fin J.card ↦
        ℓ.castSucc < q.succ) = Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ ≤ q) by
          ext ℓ; simp [Fin.castSucc_lt_succ_iff], Finset.mul_sum, Finset.sum_filter],
    Finset.sum_comm]
  exact Finset.sum_congr rfl fun ℓ _ ↦ by rw [Finset.sum_mul, Finset.sum_filter]

private lemma tendstoInDistribution_fddSum_of_isLindebergArray
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {k : ℕ → ℕ} {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ}
    (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval,
      Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊, ∫ ω, X n j ω ^ 2 ∂P n)
        atTop (𝓝 ((v : ℝ) * (t : ℝ))))
    (J : Finset unitInterval) :
    TendstoInDistribution
      (fun n ω ↦ toLp 2 fun s : J ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (s : ℝ)⌋₊, X n j ω)
      atTop (toLp 2) P (wienerFDD v J) := by
  have hU_ae n : AEMeasurable
      (fun ω ↦ toLp 2 fun s : J ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (s : ℝ)⌋₊, X n j ω) (P n) :=
    (PiLp.continuous_toLp 2 _).measurable.comp_aemeasurable <|
      aemeasurable_pi_iff.mpr fun s ↦ Finset.aemeasurable_fun_sum _ fun j hj ↦
        (hlind.memLp n ((Finset.mem_range.mp hj).trans_le
          (Nat.floor_le_of_le (mul_le_of_le_one_right (Nat.cast_nonneg _) s.1.2.2)))).aemeasurable
  refine TendstoInDistribution.of_tendsto_charFun hU_ae (by fun_prop) fun ξ ↦ ?_
  rw [charFun_map_toLp_wienerFDD v J ξ]
  let Y n j ω := fddWeight J (k n) ξ j * X n j ω
  have hY_indep n : iIndepFun ((Finset.range (k n)).restrict (Y n)) (P n) :=
    ((hindep n).precomp (g := fun j : Finset.range (k n) ↦
        (⟨j.1, Finset.mem_range.mp j.2⟩ : Fin _)) fun _ _ h ↦ Subtype.ext (Fin.mk.inj h)).comp
      (fun j x ↦ fddWeight J (k n) ξ j.1 * x) (fun _ ↦ measurable_const_mul _)
  let η (ℓ : Fin J.card) : ℝ :=
    ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q), ξ.ofLp (J.orderIsoOfFin rfl q)
  let w : ℝ := (v : ℝ) * ∑ s : J, ∑ t : J, ξ.ofLp s * ξ.ofLp t * min (s : ℝ) (t : ℝ)
  have hw_nn : 0 ≤ w := by
    dsimp only [w]; rw [← sum_sub_fddNode_mul_sq_eq_sum_min J ξ]
    exact mul_nonneg v.coe_nonneg (Finset.sum_nonneg fun ℓ _ ↦ mul_nonneg
      (sub_nonneg.mpr (Subtype.coe_le_coe.mpr (monotone_fddNode J ℓ.castSucc_le_succ)))
      (sq_nonneg _))
  have hY_var : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, Y n j ω ^ 2 ∂P n)
      atTop (𝓝 (w.toNNReal : ℝ)) := by
    rw [Real.coe_toNNReal w hw_nn]
    have hsum_eq n : (∑ j ∈ Finset.range (k n), ∫ ω, Y n j ω ^ 2 ∂P n) =
        ∑ ℓ : Fin J.card, η ℓ ^ 2 *
          ((∑ j ∈ Finset.range ⌊(k n : ℝ) * (fddNode J ℓ.succ : ℝ)⌋₊, ∫ ω, X n j ω ^ 2 ∂P n) -
            ∑ j ∈ Finset.range ⌊(k n : ℝ) * (fddNode J ℓ.castSucc : ℝ)⌋₊,
              ∫ ω, X n j ω ^ 2 ∂P n) := by
      let I (ℓ : Fin J.card) := Finset.Ico (fddIdx J (k n) ℓ.castSucc) (fddIdx J (k n) ℓ.succ)
      have hU_sub : Finset.univ.biUnion I ⊆ Finset.range (k n) := fun j hj ↦ by
        rcases Finset.mem_biUnion.mp hj with ⟨ℓ, -, hjℓ⟩
        exact Finset.mem_range.mpr ((Finset.mem_Ico.mp hjℓ).2.trans_le (fddIdx_le J (k n) ℓ.succ))
      rw [← Finset.sum_subset hU_sub fun j _ hj ↦ by
          dsimp only [Y]; rw [fddWeight_eq_zero_of_notMem J (k n) ξ hj]; simp,
        Finset.sum_biUnion (pairwiseDisjoint_Ico_fddIdx J (k n))]
      refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
      rw [Finset.sum_congr rfl (g := fun j ↦ η ℓ ^ 2 * ∫ ω, X n j ω ^ 2 ∂P n) (fun j hj ↦ by
            simp_rw [Y, mul_pow, fddWeight_of_mem J (k n) ξ ℓ hj, integral_const_mul]; rfl),
        ← Finset.mul_sum, Finset.sum_Ico_eq_sub _ (monotone_fddIdx J (k n) ℓ.castSucc_le_succ)]
      rfl
    simp_rw [hsum_eq]
    refine (tendsto_finsetSum _ fun ℓ _ ↦
      ((hvar (fddNode J ℓ.succ)).sub (hvar (fddNode J ℓ.castSucc))).const_mul _).trans_eq
      (congrArg nhds ?_)
    dsimp only [w]; rw [← sum_sub_fddNode_mul_sq_eq_sum_min J ξ, Finset.mul_sum]
    exact Finset.sum_congr rfl fun ℓ _ ↦ by dsimp only [η]; ring
  have hcf : Tendsto (fun n ↦ charFun ((P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), Y n j ω)) 1)
      atTop (𝓝 (Complex.exp (-(w : ℂ) / 2))) := by
    convert (hlind.bdd_mul fun n j _ ↦ abs_fddWeight_le J (k n) ξ j).tendsto_charFun_sum_exp
      hY_indep (fun n j hj ↦ by rw [integral_const_mul, hmean n j hj, mul_zero]) hY_var 1 using 3
    rw [Real.coe_toNNReal w hw_nn]; push_cast; ring
  refine hcf.congr fun n ↦ ?_
  rw [charFun_map_eq_charFun_map_inner_one (hU_ae n) ξ]; congr 2; ext ω
  exact (inner_discrete_eq_sum_range J (k n) (fun j ↦ X n j ω) ξ).symm

/-- **Finite-dimensional convergence of Lindeberg broken-line arrays (`ProbabilityMeasure`).** -/
theorem tendsto_map_evalFinset_brokenLine_of_isLindebergArray
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {k : ℕ → ℕ} {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ}
    (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval,
      Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊, ∫ ω, X n j ω ^ 2 ∂P n)
        atTop (𝓝 ((v : ℝ) * (t : ℝ))))
    (J : Finset unitInterval) :
    Tendsto (β := ProbabilityMeasure (J → ℝ)) (fun n ↦ ⟨(P n).map
      (ContinuousMap.evalFinset J ∘ fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω)), inferInstance⟩)
      atTop (𝓝 ⟨wienerFDD v J, inferInstance⟩) := by
  let U n ω : EuclideanSpace ℝ J :=
    toLp 2 fun s : J ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (s : ℝ)⌋₊, X n j ω
  let W_E n ω : EuclideanSpace ℝ J :=
    toLp 2 (ContinuousMap.evalFinset J (brokenLine (k n) (fun j ↦ X n j ω)))
  have hWE_ae n : AEMeasurable (W_E n) (P n) := (PiLp.continuous_toLp 2 _).measurable
    |>.comp_aemeasurable <| (ContinuousMap.measurable_evalFinset J).comp_aemeasurable
      (aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable)
  have hWE_dist : TendstoInDistribution W_E atTop (toLp 2) P (wienerFDD v J) := by
    refine tendstoInDistribution_of_tendsto_measure_dist_ge
      (tendstoInDistribution_fddSum_of_isLindebergArray hindep hmean hlind hvar J) hWE_ae
      fun ε hε ↦ ?_
    let δ : ℝ := ε / (√(J.card : ℝ) + 1); have hδ_pos : 0 < δ := by positivity
    let M n := (Finset.range (k n)).fold max (0 : ℝ) fun j ↦ ∫ ω, X n j ω ^ 2 ∂P n
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (by simpa using hlind.tendsto_fold_max_integral_sq.const_mul ((J.card : ℝ) * (δ ^ 2)⁻¹))
      (fun _ ↦ measureReal_nonneg) fun n ↦ ?_
    have hsub : {ω : Ω n | ε ≤ dist (W_E n ω) (U n ω)} ⊆
        ⋃ s : J, {ω : Ω n | δ ≤ |(W_E n ω - U n ω).ofLp s|} := fun ω hω ↦ by
      by_contra hnot; simp only [Set.mem_iUnion, Set.mem_ofPred_eq, not_exists, not_le] at hnot
      have hsq : ∑ s : J, ‖(W_E n ω - U n ω).ofLp s‖ ^ 2 ≤ (J.card : ℝ) * δ ^ 2 :=
        (Finset.sum_le_sum fun s _ ↦ pow_le_pow_left₀ (norm_nonneg _)
          (Real.norm_eq_abs _ ▸ (hnot s).le) 2).trans_eq (by simp)
      have hnorm : dist (W_E n ω) (U n ω) ≤ √(J.card : ℝ) * δ := by
        rw [dist_eq_norm, PiLp.norm_eq_of_L2]
        exact (Real.sqrt_le_sqrt hsq).trans_eq
          (by rw [Real.sqrt_mul (Nat.cast_nonneg _), Real.sqrt_sq hδ_pos.le])
      have hlt : √(J.card : ℝ) * δ < ε := by
        dsimp only [δ]; rw [mul_div_assoc', div_lt_iff₀ (by positivity)]; linarith
      exact (hnorm.trans_lt hlt).not_ge hω
    have hterm (s : J) : (P n).real {ω | δ ≤ |(W_E n ω - U n ω).ofLp s|} ≤ (δ ^ 2)⁻¹ * M n := by
      have hM_nn : 0 ≤ M n := (Finset.le_fold_max (b := (0 : ℝ)) _).mpr (Or.inl le_rfl)
      rcases eq_or_lt_of_le (Nat.zero_le (k n)) with hkn0 | hkn_pos
      · rw [show {ω : Ω n | δ ≤ |(W_E n ω - U n ω).ofLp s|} = ∅ by
          ext ω; simp [W_E, U, ← hkn0, hδ_pos.not_ge], measureReal_empty]; positivity
      rcases eq_or_lt_of_le s.1.2.2 with hs1 | hs_lt
      · rw [show {ω : Ω n | δ ≤ |(W_E n ω - U n ω).ofLp s|} = ∅ by
          ext ω; simp [W_E, U, brokenLine_sub_sum_range_eq_zero _ (Or.inl hs1), hδ_pos.not_ge],
          measureReal_empty]; positivity
      let q : ℕ := ⌊(k n : ℝ) * (s.1 : ℝ)⌋₊
      have hq_lt : q < k n := (Nat.floor_lt (mul_nonneg (Nat.cast_nonneg _) s.1.2.1)).mpr
        (by simpa using mul_lt_mul_of_pos_left hs_lt (Nat.cast_pos.mpr hkn_pos))
      have hsub_sq : {ω : Ω n | δ ≤ |(W_E n ω - U n ω).ofLp s|} ⊆
          {ω : Ω n | δ ^ 2 ≤ X n q ω ^ 2} := fun ω hω ↦ by
        simp only [Set.mem_ofPred_eq, W_E, U, PiLp.sub_apply,
          ContinuousMap.evalFinset_apply] at hω ⊢
        have hrem : |brokenLine (k n) (fun j ↦ X n j ω) s.1 -
            ∑ j ∈ Finset.range q, X n j ω| ≤ |X n q ω| := by
          simpa only [Real.norm_eq_abs, q] using
            norm_brokenLine_sub_sum_range_le (k n) (fun j ↦ X n j ω) s.1
        exact (pow_le_pow_left₀ hδ_pos.le (hω.trans hrem) 2).trans_eq (sq_abs _)
      exact (measureReal_mono hsub_sq).trans <| (le_inv_mul_iff₀ (pow_pos hδ_pos 2)).mpr <|
        (mul_meas_ge_le_integral_of_nonneg (.of_forall fun _ ↦ sq_nonneg _)
          (hlind.integrable_sq n hq_lt) (δ ^ 2)).trans <|
        (Finset.le_fold_max (b := (0 : ℝ)) _).mpr (Or.inr ⟨q, Finset.mem_range.mpr hq_lt, le_rfl⟩)
    exact (measureReal_mono hsub).trans <| (measureReal_iUnion_fintype_le _).trans <|
      (Finset.sum_le_sum fun s _ ↦ hterm s).trans_eq (by
        rw [Finset.sum_const, Finset.card_univ, Fintype.card_coe, nsmul_eq_mul, mul_assoc])
  simpa only [Function.comp_def, W_E, ofLp_toLp, Measure.map_id'] using
    (hWE_dist.continuous_comp (PiLp.continuous_ofLp 2 _)).tendsto

/-- **Finite-dimensional convergence of Lindeberg broken-line arrays (`TendstoInDistribution`).** -/
theorem tendstoInDistribution_evalFinset_of_isLindebergArray
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {Ω' : Type*} [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {k : ℕ → ℕ} {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ} {J : Finset unitInterval}
    {Z : Ω' → J → ℝ}
    (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval,
      Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊, ∫ ω, X n j ω ^ 2 ∂P n)
        atTop (𝓝 ((v : ℝ) * (t : ℝ))))
    (hZ : HasLaw Z (wienerFDD v J) P') :
    TendstoInDistribution
      (fun n ω ↦ ContinuousMap.evalFinset J (brokenLine (k n) (fun j ↦ X n j ω)))
      atTop Z P P' where
  forall_aemeasurable n := (ContinuousMap.measurable_evalFinset J).comp_aemeasurable
    (aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable)
  aemeasurable_limit := hZ.aemeasurable
  tendsto := by
    change Tendsto _ atTop (𝓝 (P'.map Z).toProbabilityMeasure)
    rw [show (P'.map Z).toProbabilityMeasure = ⟨wienerFDD v J, inferInstance⟩ from
      ProbabilityMeasure.toMeasure_injective hZ.map_eq]
    exact tendsto_map_evalFinset_brokenLine_of_isLindebergArray hindep hmean hlind hvar J

end FDDConvergence

/-! ### Path-space tightness and the Prokhorov–Lindeberg functional central limit theorem -/

section TightnessAndFCLT

private lemma measureReal_gaussianReal_abs_ge_le (w : ℝ≥0) {α : ℝ} (hα : 0 < α) :
    (gaussianReal 0 w).real {x : ℝ | α ≤ |x|} ≤
      (∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1) * (w : ℝ) ^ 2 / α ^ 4 := by
  have hint4 : Integrable (fun z : ℝ ↦ z ^ 4) (gaussianReal 0 1) := by
    simpa only [id_eq, Real.norm_eq_abs, show ∀ z : ℝ, |z| ^ 4 = z ^ 4 from fun z ↦ by
      rw [show (4 : ℕ) = 2 * 2 from rfl, pow_mul, pow_mul, sq_abs]] using
      (by simpa using memLp_id_gaussianReal (μ := 0) (v := 1) 4 :
        MemLp (id : ℝ → ℝ) (4 : ℕ) (gaussianReal 0 1)).integrable_norm_pow'
  have hmap : (gaussianReal 0 1).map (fun z : ℝ ↦ √(w : ℝ) * z) = gaussianReal 0 w := by
    rw [gaussianReal_map_const_mul]; congr 1 <;> [simp; (ext; simp [Real.sq_sqrt w.coe_nonneg])]
  rw [← hmap, Measure.real, Measure.map_apply (measurable_const_mul _)
    (isClosed_le continuous_const continuous_abs).measurableSet, ← Measure.real]
  have hsub : (fun z : ℝ ↦ √(w : ℝ) * z) ⁻¹' {x : ℝ | α ≤ |x|} ⊆
      {z : ℝ | α ^ 4 ≤ (w : ℝ) ^ 2 * z ^ 4} := fun z (hz : α ≤ |√(w : ℝ) * z|) ↦
    (pow_le_pow_left₀ hα.le hz 4).trans_eq <| by
      rw [show (4 : ℕ) = 2 * 2 from rfl, pow_mul, pow_mul, sq_abs, mul_pow,
        Real.sq_sqrt w.coe_nonneg]; ring
  have hmarkov := mul_meas_ge_le_integral_of_nonneg (μ := gaussianReal 0 1)
    (f := fun z : ℝ ↦ (w : ℝ) ^ 2 * z ^ 4) (.of_forall fun _ ↦ by positivity)
    (hint4.const_mul ((w : ℝ) ^ 2)) (α ^ 4)
  rw [integral_const_mul, mul_comm ((w : ℝ) ^ 2)] at hmarkov
  exact (measureReal_mono hsub).trans ((le_div_iff₀' (pow_pos hα 4)).mpr hmarkov)

private lemma iIndepFun_ite_lt_shift {Ω₀ : Type*} [MeasurableSpace Ω₀]
    {μ : Measure Ω₀} [IsProbabilityMeasure μ] {r a L : ℕ} {Z : ℕ → Ω₀ → ℝ}
    (hindep : iIndepFun (fun j : Fin r ↦ Z j) μ) (haL : a + L ≤ r) :
    iIndepFun (fun i ω ↦ if i < L then Z (a + i) ω else 0) μ := by
  rw [iIndepFun_iff_measure_inter_preimage_eq_mul]; intro S sets hsets
  by_cases h0 : ∃ i ∈ S, ¬ i < L ∧ (0 : ℝ) ∉ sets i
  · rcases h0 with ⟨i₀, hi₀S, hi₀L, h0not⟩
    have hemp : (fun ω ↦ if i₀ < L then Z (a + i₀) ω else 0) ⁻¹' sets i₀ = ∅ := by
      ext ω; simp [hi₀L, h0not]
    have hsub : (⋂ i ∈ S, (fun ω ↦ if i < L then Z (a + i) ω else 0) ⁻¹' sets i) = ∅ :=
      Set.eq_empty_of_subset_empty fun ω hω ↦ by
        simpa [hi₀L, h0not] using Set.mem_iInter₂.mp hω i₀ hi₀S
    rw [hsub, measure_empty, eq_comm]; exact Finset.prod_eq_zero hi₀S (by simp [hemp])
  push Not at h0; let S' := S.subtype (· < L)
  have hInter : (⋂ i ∈ S, (fun ω ↦ if i < L then Z (a + i) ω else 0) ⁻¹' sets i) =
      ⋂ j ∈ S', Z (a + j.1) ⁻¹' sets j.1 := by
    ext ω; simp only [Set.mem_iInter, Finset.mem_subtype, Subtype.forall, Set.mem_preimage, S']
    exact ⟨fun h i hiL hiS ↦ by simpa [hiL] using h i hiS, fun h i hiS ↦
      if hiL : i < L then by simpa [hiL] using h i hiL hiS
      else by simpa [hiL] using h0 i hiS (Nat.le_of_not_lt hiL)⟩
  have hProd : (∏ i ∈ S, μ ((fun ω ↦ if i < L then Z (a + i) ω else 0) ⁻¹' sets i)) =
      ∏ j ∈ S', μ (Z (a + j.1) ⁻¹' sets j.1) := by
    rw [← Finset.prod_subset (Finset.filter_subset _ S) fun i hiS hn ↦ by
      have hiL : ¬ i < L := fun h ↦ hn (Finset.mem_filter.mpr ⟨hiS, h⟩)
      rw [show (fun ω ↦ if i < L then Z (a + i) ω else 0) ⁻¹' sets i = Set.univ by
        ext ω; simp [hiL, h0 i hiS (Nat.le_of_not_lt hiL)], measure_univ]]
    exact Finset.prod_bij (fun i hi ↦ ⟨i, (Finset.mem_filter.mp hi).2⟩)
      (fun i hi ↦ Finset.mem_subtype.mpr (Finset.mem_filter.mp hi).1)
      (fun _ _ _ _ h ↦ congrArg Subtype.val h)
      (fun j hj ↦ ⟨j.1, Finset.mem_filter.mpr ⟨Finset.mem_subtype.mp hj, j.2⟩, rfl⟩)
      (fun i hi ↦ by congr 1; ext ω; simp [(Finset.mem_filter.mp hi).2])
  rw [hInter, hProd]
  exact (iIndepFun_iff_measure_inter_preimage_eq_mul.mp <|
    hindep.precomp (g := fun j : {i : ℕ // i < L} ↦ (⟨a + j.1, by omega⟩ : Fin r))
      fun _ _ h ↦ Subtype.ext (Nat.add_left_cancel (Fin.mk.inj h)))
    S' (sets := fun j ↦ sets j.1) fun j hj ↦ hsets j.1 (Finset.mem_subtype.mp hj)

private noncomputable def lindebergGridA (m : ℕ) (j : Fin m) (r : ℕ) : ℕ :=
  ⌊(j : ℝ) * r / m⌋₊

private noncomputable def lindebergGridL (m : ℕ) (j : Fin m) (r : ℕ) : ℕ :=
  min r (⌊((j : ℝ) + 1) * r / m⌋₊ + 1) - lindebergGridA m j r

private lemma lindebergGridA_add_L_le {m : ℕ} (hm : 1 ≤ m) (j : Fin m) (r : ℕ) :
    lindebergGridA m j r + lindebergGridL m j r ≤ r := by
  have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr hm
  have ha_le_r : lindebergGridA m j r ≤ r := Nat.floor_le_of_le <| (div_le_iff₀ hm_pos).mpr <| by
    rw [mul_comm (r : ℝ) (m : ℝ)]
    exact mul_le_mul_of_nonneg_right (Nat.cast_le (α := ℝ).mpr j.isLt.le) (Nat.cast_nonneg r)
  have ha_le_q : lindebergGridA m j r ≤ ⌊((j : ℝ) + 1) * r / m⌋₊ + 1 :=
    (Nat.floor_mono <| div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right (by linarith)
      (Nat.cast_nonneg r)) hm_pos.le).trans (Nat.le_succ _)
  exact (Nat.add_sub_of_le (le_min ha_le_r ha_le_q)).trans_le (Nat.min_le_left _ _)

private lemma tendsto_sum_lindebergGridL_integral_sq {Ω : ℕ → Type*}
    [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {k : ℕ → ℕ} {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ} (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ))))
    {m : ℕ} (hm : 1 ≤ m) (j : Fin m) :
    Tendsto (fun n ↦ ∑ i ∈ Finset.range (lindebergGridL m j (k n)),
        ∫ ω, X n (lindebergGridA m j (k n) + i) ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) / (m : ℝ))) := by
  have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr hm
  let t₀ : unitInterval :=
    ⟨(j : ℝ) / m, unitInterval.div_mem (Nat.cast_nonneg j) hm_pos.le (Nat.cast_le.mpr j.isLt.le)⟩
  let t₁ : unitInterval := ⟨((j : ℝ) + 1) / m, unitInterval.div_mem (by positivity) hm_pos.le
    (by exact_mod_cast Nat.succ_le_of_lt j.isLt)⟩
  let main n := (∑ r ∈ Finset.range ⌊(k n : ℝ) * (t₁ : ℝ)⌋₊, ∫ ω, X n r ω ^ 2 ∂P n) -
    ∑ r ∈ Finset.range ⌊(k n : ℝ) * (t₀ : ℝ)⌋₊, ∫ ω, X n r ω ^ 2 ∂P n
  have hmain : Tendsto main atTop (𝓝 ((v : ℝ) / (m : ℝ))) := by
    have hdiff : (v : ℝ) * (t₁ : ℝ) - (v : ℝ) * (t₀ : ℝ) = (v : ℝ) / (m : ℝ) := by
      dsimp only [t₀, t₁]; have := hm_pos.ne'; field_simp; ring
    simpa only [hdiff] using (hvar t₁).sub (hvar t₀)
  let M n := (Finset.range (k n)).fold max (0 : ℝ) (fun r ↦ ∫ ω, X n r ω ^ 2 ∂P n)
  have ht₀ n : ⌊(k n : ℝ) * (t₀ : ℝ)⌋₊ = lindebergGridA m j (k n) :=
    congrArg Nat.floor (by dsimp only [t₀]; ring)
  have ht₁ n : ⌊(k n : ℝ) * (t₁ : ℝ)⌋₊ = ⌊((j : ℝ) + 1) * (k n) / m⌋₊ :=
    congrArg Nat.floor (by dsimp only [t₁]; ring)
  have hq_kn n : ⌊((j : ℝ) + 1) * (k n) / m⌋₊ ≤ k n :=
    ht₁ n ▸ Nat.floor_le_of_le (mul_le_of_le_one_right (Nat.cast_nonneg _) t₁.2.2)
  have ha_q n : lindebergGridA m j (k n) ≤ ⌊((j : ℝ) + 1) * (k n) / m⌋₊ := Nat.floor_mono <|
    div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right (by linarith) (Nat.cast_nonneg _))
      hm_pos.le
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le hmain
    (by simpa using hmain.add hlind.tendsto_fold_max_integral_sq) (fun n ↦ ?_) (fun n ↦ ?_) <;>
    dsimp only [main, lindebergGridL] <;>
    rw [ht₀ n, ht₁ n, ← Finset.sum_Ico_eq_sub _ (ha_q n),
      ← Finset.sum_Ico_eq_sum_range (fun r ↦ ∫ ω, X n r ω ^ 2 ∂P n) (lindebergGridA m j (k n))]
  · exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.Ico_subset_Ico_right
      (le_min (hq_kn n) (Nat.le_succ _))) fun _ _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _
  · rcases eq_or_lt_of_le (hq_kn n) with hq_eq | hq_lt
    · rw [hq_eq, min_eq_left (Nat.le_succ _)]
      have hM_nn : 0 ≤ M n := (Finset.le_fold_max (b := (0 : ℝ)) _).mpr (Or.inl le_rfl); linarith
    · rw [min_eq_right (Nat.succ_le_of_lt hq_lt), Finset.sum_Ico_succ_top (ha_q n)]
      have hq_le_M : ∫ ω, X n ⌊((j : ℝ) + 1) * (k n) / m⌋₊ ω ^ 2 ∂P n ≤ M n :=
        (Finset.le_fold_max (b := (0 : ℝ)) _).mpr (Or.inr ⟨_, Finset.mem_range.mpr hq_lt, le_rfl⟩)
      linarith

private lemma exists_pos_measure_modulusOfContinuity_le' {T E : Type*} [PseudoMetricSpace T]
    [CompactSpace T] [PseudoMetricSpace E] (μ : Measure C(T, E)) [IsFiniteMeasure μ]
    {η : ℝ} (hη : 0 < η) {ε : ℝ≥0∞} (hε : ε ≠ 0) :
    ∃ δ > 0, μ {γ : C(T, E) | η ≤ γ.modulusOfContinuity δ} ≤ ε := by
  let s : ℕ → Set C(T, E) := fun r ↦ {γ : C(T, E) | η ≤ γ.modulusOfContinuity (1 / (r + 1 : ℝ))}
  have hs_inter : ⋂ r : ℕ, s r = ∅ := by
    ext γ; simp only [Set.mem_iInter, Set.mem_empty_iff_false, iff_false, not_forall, s,
      Set.mem_ofPred_eq, not_le]
    exact ((γ.tendsto_modulusOfContinuity_nhdsWithin_zero.comp <|
      tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _
        tendsto_one_div_add_atTop_nhds_zero_nat (.of_forall fun _ ↦
          Set.mem_Ioi.mpr (by positivity))).eventually (gt_mem_nhds hη)).exists
  have hlim := tendsto_measure_iInter_atTop (μ := μ) (s := s)
    (fun r ↦ (measurableSet_le measurable_const
      (ContinuousMap.measurable_modulusOfContinuity _)).nullMeasurableSet)
    (fun r₁ r₂ hr γ hγ ↦ hγ.trans <| γ.modulusOfContinuity_mono <|
      one_div_le_one_div_of_le (add_pos_of_nonneg_of_pos (Nat.cast_nonneg r₁) zero_lt_one)
        (by gcongr : (r₁ : ℝ) + 1 ≤ r₂ + 1)) ⟨0, measure_ne_top μ _⟩
  rw [hs_inter, measure_empty] at hlim
  obtain ⟨r, hr⟩ := (hlim.eventually (Iio_mem_nhds (pos_iff_ne_zero.mpr hε))).exists
  exact ⟨1 / (r + 1 : ℝ), by positivity, hr.le⟩

private lemma eventually_block_var_and_tail_le {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {k : ℕ → ℕ} {v : ℝ≥0}
    {X : (n : ℕ) → ℕ → Ω n → ℝ} (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ))))
    {η ε : ℝ} (hη : 0 < η) (hε : 0 < ε) {m : ℕ} (hm : 1 ≤ m)
    (hm_var : (v : ℝ) / (m : ℝ) < (η / 6) ^ 2 / 8)
    (hm_tail : 2 * (∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1) * (v : ℝ) ^ 2 * 12 ^ 4 /
      ((m : ℝ) * η ^ 4) ≤ ε / 2) (j : Fin m) :
    ∀ᶠ n : ℕ in atTop, (∑ i ∈ Finset.range (lindebergGridL m j (k n)),
        ∫ ω, X n (lindebergGridA m j (k n) + i) ω ^ 2 ∂P n ≤ (η / 6) ^ 2 / 8) ∧
      (P n) {ω | η / 12 ≤ |∑ i ∈ Finset.range (lindebergGridL m j (k n)),
          X n (lindebergGridA m j (k n) + i) ω|} < ENNReal.ofReal (ε / (2 * (m : ℝ))) := by
  have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr hm
  let a n := lindebergGridA m j (k n); let L n := lindebergGridL m j (k n)
  have haL n : a n + L n ≤ k n := lindebergGridA_add_L_le hm j (k n)
  have hvar_j := tendsto_sum_lindebergGridL_integral_sq hlind hvar hm j
  let w : ℝ≥0 := v / (m : ℝ≥0); have hw_coe : (w : ℝ) = (v : ℝ) / (m : ℝ) := by simp [w]
  have hclt := (hlind.shift haL).tendsto_probabilityMeasure_map_sum
    (fun n ↦ (hindep n).precomp (g := fun i : Finset.range (L n) ↦
        (⟨a n + i.1, by have := Finset.mem_range.mp i.2; have := haL n; omega⟩ : Fin (k n)))
      fun _ _ h ↦ Subtype.ext (Nat.add_left_cancel (Fin.mk.inj h)))
    (fun n i _ ↦ hmean n (a n + i) (by have := haL n; omega)) (hw_coe.symm ▸ hvar_j)
  let F : Set ℝ := {x : ℝ | η / 12 ≤ |x|}
  have hF_closed : IsClosed F := isClosed_le continuous_const continuous_abs
  have hlimsup : (atTop.limsup fun n : ℕ ↦
      (P n) {ω | η / 12 ≤ |∑ i ∈ Finset.range (L n), X n (a n + i) ω|}) ≤ ENNReal.ofReal
        ((∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1) * ((v : ℝ) / (m : ℝ)) ^ 2 / (η / 12) ^ 4) := by
    rw [show (fun n : ℕ ↦ (P n) {ω | η / 12 ≤ |∑ i ∈ Finset.range (L n), X n (a n + i) ω|}) =
        fun n ↦ ((P n).map (fun ω ↦ ∑ i ∈ Finset.range (L n), X n (a n + i) ω)) F from
      funext fun n ↦ (Measure.map_apply_of_aemeasurable (Finset.aemeasurable_fun_sum _ fun i hi ↦
        (hlind.memLp n (by have := Finset.mem_range.mp hi; have := haL n; omega)).aemeasurable)
        hF_closed.measurableSet).symm]
    refine (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hclt hF_closed).trans ?_
    change (gaussianReal 0 w) F ≤ _; rw [← MeasureTheory.ofReal_measureReal, ← hw_coe]
    exact ENNReal.ofReal_le_ofReal (measureReal_gaussianReal_abs_ge_le w (by positivity))
  have hnum_lt : (∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1) * ((v : ℝ) / (m : ℝ)) ^ 2 / (η / 12) ^ 4 <
      ε / (2 * (m : ℝ)) := by
    rw [show (∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1) * ((v : ℝ) / (m : ℝ)) ^ 2 / (η / 12) ^ 4 =
      (2 * (∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1) * (v : ℝ) ^ 2 * 12 ^ 4 / ((m : ℝ) * η ^ 4)) /
        (2 * (m : ℝ)) by have := hm_pos.ne'; have := hη.ne'; field_simp]
    exact (div_le_div_of_nonneg_right hm_tail (by positivity)).trans_lt
      (div_lt_div_of_pos_right (half_lt_self hε) (by positivity))
  exact ((hvar_j.eventually (gt_mem_nhds hm_var)).mono fun _ hlt ↦ hlt.le).and
    (eventually_lt_of_limsup_lt
      (hlimsup.trans_lt ((ENNReal.ofReal_lt_ofReal_iff (by positivity)).mpr hnum_lt)))

/-- **Uniform modulus-of-continuity bound for Lindeberg broken-line arrays.** -/
theorem forall_modulusOfContinuity_brokenLine_le_of_isLindebergArray
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {k : ℕ → ℕ} (hk : Tendsto k atTop atTop) {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ}
    (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ))))
    {η : ℝ} (hη : 0 < η) {ε : ℝ≥0∞} (hε : ε ≠ 0) :
    ∃ δ > 0, ∀ n : ℕ, ((P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω)))
      {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ≤ ε := by
  by_cases htop : ε = ⊤
  · subst htop; exact ⟨1, zero_lt_one, fun _ ↦ le_top⟩
  have hε_pos : 0 < ε.toReal := ENNReal.toReal_pos hε htop
  let C₄ : ℝ := ∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1
  obtain ⟨m₀, hm₀⟩ := exists_nat_gt
    (max (576 * ((v : ℝ) + 1) / η ^ 2) (4 * C₄ * (v : ℝ) ^ 2 * 12 ^ 4 / (ε.toReal * η ^ 4)))
  let m : ℕ := m₀ + 1; have hm : 1 ≤ m := Nat.succ_pos m₀
  have hm_pos : (0 : ℝ) < m := by positivity
  have hm_gt := hm₀.trans (by exact_mod_cast Nat.lt_succ_self m₀ : (m₀ : ℝ) < (m : ℝ))
  have hm_var_lt : (v : ℝ) / (m : ℝ) < (η / 6) ^ 2 / 8 := by
    rw [div_lt_iff₀ hm_pos]
    nlinarith [(div_lt_iff₀ (sq_pos_of_pos hη)).mp ((le_max_left _ _).trans_lt hm_gt), v.coe_nonneg]
  have hm_tail : 2 * C₄ * (v : ℝ) ^ 2 * 12 ^ 4 / ((m : ℝ) * η ^ 4) ≤ ε.toReal / 2 := by
    rw [div_le_div_iff₀ (mul_pos hm_pos (pow_pos hη 4)) zero_lt_two]
    linarith [(div_lt_iff₀ (mul_pos hε_pos (pow_pos hη 4))).mp ((le_max_right _ _).trans_lt hm_gt)]
  obtain ⟨N₀, hN₀⟩ := Filter.eventually_atTop.mp <| (hk.eventually (Filter.Ici_mem_atTop m)).and <|
    Filter.eventually_all.mpr
      (eventually_block_var_and_tail_le hindep hmean hlind hvar hη hε_pos hm hm_var_lt hm_tail)
  have htail_large {n : ℕ} (hn : N₀ ≤ n) {δ : ℝ} (hδ : 0 < δ) (hδm : δ ≤ 1 / (m : ℝ)) :
      ((P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω)))
        {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ≤ ε := by
    obtain ⟨hm_kn, hblocks⟩ := hN₀ n hn
    rw [Measure.map_apply_of_aemeasurable
      (aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable)
      (measurableSet_le measurable_const (ContinuousMap.measurable_modulusOfContinuity δ))]
    have hsub : (fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω)) ⁻¹'
        {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ⊆
        ⋃ j : Fin m, {ω | ∃ r ≤ lindebergGridL m j (k n),
          η / 6 ≤ |∑ i ∈ Finset.range r, X n (lindebergGridA m j (k n) + i) ω|} := fun ω hω ↦ by
      rcases Set.mem_iUnion.mp
        (ContinuousMap.setOf_modulusOfContinuity_ge_subset_iUnion_unitInterval hm hδ.le hδm η hω)
        with ⟨j, t, ⟨ht₁, ht₂⟩, _⟩
      obtain ⟨r, hr_le, hr_dist⟩ := exists_le_sub_dist_brokenLine_le_two_mul_norm_sum_Ico hm hm_kn
        j.isLt (fun i ↦ X n i ω)
        (unitInterval.div_mem (Nat.cast_nonneg j) hm_pos.le (Nat.cast_le.mpr j.isLt.le)) ht₁ ht₂
      rw [Real.norm_eq_abs, Finset.sum_Ico_eq_sum_range, Nat.add_sub_cancel_left] at hr_dist
      exact Set.mem_iUnion.mpr ⟨j, r, hr_le, by dsimp only [lindebergGridA]; linarith⟩
    have hterm_le (j : Fin m) : (P n) {ω | ∃ r ≤ lindebergGridL m j (k n),
          η / 6 ≤ |∑ i ∈ Finset.range r, X n (lindebergGridA m j (k n) + i) ω|} ≤
          ENNReal.ofReal (ε.toReal / (m : ℝ)) := by
      let a := lindebergGridA m j (k n); let L := lindebergGridL m j (k n)
      have haL : a + L ≤ k n := lindebergGridA_add_L_le hm j (k n)
      let Y : ℕ → Ω n → ℝ := fun i ω ↦ if i < L then X n (a + i) ω else 0
      have hY_var : ∑ i ∈ Finset.range L, Var[Y i; P n] ≤ (η / 6) ^ 2 / 8 := by
        rw [Finset.sum_congr rfl fun i hi ↦ by
          have hiL := Finset.mem_range.mp hi; simp only [Y, hiL, ↓reduceIte]
          exact variance_of_integral_eq_zero (hlind.memLp n (by omega)).aemeasurable
            (hmean n (a + i) (by omega))]; exact (hblocks j).1
      have hott := measureReal_exists_le_abs_sum_ge_le_two_mul_of_variance (X := Y)
        (iIndepFun_ite_lt_shift (hindep n) haL)
        (fun i hi ↦ by simp only [Y, hi, ↓reduceIte]; exact hlind.memLp n (by omega))
        (fun i hi ↦ by simp only [Y, hi, ↓reduceIte]; exact hmean n (a + i) (by omega))
        (by positivity : 0 < η / 6) hY_var
      have hmax_eq : {ω : Ω n | ∃ r ≤ L, η / 6 ≤ |∑ i ∈ Finset.range r, X n (a + i) ω|} =
          {ω : Ω n | ∃ r ≤ L, η / 6 ≤ |∑ i ∈ Finset.range r, Y i ω|} := by
        ext ω; exact exists_congr fun r ↦ and_congr_right fun hr ↦ by
          rw [Finset.sum_congr rfl (g := fun i ↦ Y i ω) fun i hi ↦ by
            simp [Y, (Finset.mem_range.mp hi).trans_le hr]]
      have hreal_le : (P n).real {ω | η / 12 ≤ |∑ i ∈ Finset.range L, X n (a + i) ω|} ≤
          ε.toReal / (2 * (m : ℝ)) := by
        simpa only [measureReal_def, ENNReal.toReal_ofReal
          (by positivity : 0 ≤ ε.toReal / (2 * (m : ℝ)))] using
          ENNReal.toReal_mono ENNReal.ofReal_ne_top (hblocks j).2.le
      rw [← MeasureTheory.ofReal_measureReal]; refine ENNReal.ofReal_le_ofReal ?_; rw [hmax_eq]
      refine hott.trans ?_
      have hend (ω) : ∑ i ∈ Finset.range L, Y i ω = ∑ i ∈ Finset.range L, X n (a + i) ω :=
        Finset.sum_congr rfl fun i hi ↦ by simp [Y, Finset.mem_range.mp hi]
      simp_rw [show (η / 6) / 2 = η / 12 by ring, hend]
      exact (mul_le_mul_of_nonneg_left hreal_le zero_le_two).trans_eq (by field_simp)
    calc (P n) ((fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω)) ⁻¹'
          {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ})
        ≤ ∑ j : Fin m, (P n) {ω | ∃ r ≤ lindebergGridL m j (k n),
            η / 6 ≤ |∑ i ∈ Finset.range r, X n (lindebergGridA m j (k n) + i) ω|} :=
          (measure_mono hsub).trans (measure_iUnion_fintype_le (P n) _)
      _ ≤ (m : ℝ≥0∞) * ENNReal.ofReal (ε.toReal / (m : ℝ)) := by
          simpa using Finset.sum_le_sum (s := (Finset.univ : Finset (Fin m))) fun j _ ↦ hterm_le j
      _ = ε := by rw [← ENNReal.ofReal_natCast, ← ENNReal.ofReal_mul (Nat.cast_nonneg m),
          mul_div_cancel₀ _ hm_pos.ne', ENNReal.ofReal_toReal htop]
  choose δ_seq hδ_pos hδ_le using fun n : ℕ ↦ exists_pos_measure_modulusOfContinuity_le'
    ((P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω))) hη hε
  let S : Finset ℝ := insert (1 / (m : ℝ)) ((Finset.range N₀).image δ_seq)
  let δ : ℝ := S.min' (Finset.insert_nonempty _ _)
  have hδ_gt : 0 < δ := (Finset.lt_min'_iff _ _).mpr fun r hr ↦ by
    rcases Finset.mem_insert.mp hr with rfl | hr_im <;>
      [positivity; exact (Finset.mem_image.mp hr_im).elim fun n h ↦ h.2 ▸ hδ_pos n]
  refine ⟨δ, hδ_gt, fun n ↦ ?_⟩
  rcases lt_or_ge n N₀ with hn | hn
  · have hsub : {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ⊆
        {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity (δ_seq n)} := fun γ hγ ↦
      hγ.trans (γ.modulusOfContinuity_mono <| S.min'_le _ <|
        Finset.mem_insert_of_mem <| Finset.mem_image_of_mem _ (Finset.mem_range.mpr hn))
    exact (measure_mono hsub).trans (hδ_le n)
  · exact htail_large hn hδ_gt (S.min'_le _ (Finset.mem_insert_self _ _))

/-- **Tightness of Lindeberg broken-line laws on `C(unitInterval, ℝ)`.** -/
theorem isTightMeasureSet_range_map_brokenLine_of_isLindebergArray
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {k : ℕ → ℕ} (hk : Tendsto k atTop atTop) {v : ℝ≥0}
    {X : (n : ℕ) → ℕ → Ω n → ℝ} (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ)))) :
    IsTightMeasureSet
      (Set.range fun n : ℕ ↦ (P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω))) := by
  rw [MeasureTheory.isTightMeasureSet_continuousMap_unitInterval_iff_eval_zero_and_modulus]
  refine ⟨isTightMeasureSet_singleton (μ := Measure.dirac (0 : ℝ)).subset ?_, fun η hη ε hε ↦ ?_⟩
  · rintro _ ⟨_, ⟨n, rfl⟩, rfl⟩; dsimp only
    rw [Set.mem_singleton_iff, AEMeasurable.map_map_of_aemeasurable
      (ContinuousMap.measurable_eval 0).aemeasurable
      (aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable),
      show ((fun γ : C(unitInterval, ℝ) ↦ γ 0) ∘ fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω)) =
        fun _ : Ω n ↦ (0 : ℝ) by ext; simp, Measure.map_const, measure_univ, one_smul]
  · obtain ⟨δ, hδ, hb⟩ := forall_modulusOfContinuity_brokenLine_le_of_isLindebergArray hk hindep
      hmean hlind hvar hη hε.ne'
    exact ⟨δ, hδ, by rintro _ ⟨n, rfl⟩; exact hb n⟩

/-- **Prokhorov–Lindeberg Functional Central Limit Theorem (`ProbabilityMeasure` form).** -/
theorem tendsto_brokenLine_wienerMeasure_of_isLindebergArray
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {k : ℕ → ℕ} (hk : Tendsto k atTop atTop) {v : ℝ≥0}
    {X : (n : ℕ) → ℕ → Ω n → ℝ} (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ)))) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨(P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω)), inferInstance⟩)
      atTop (𝓝 (wienerMeasure v)) := by
  let Ps : ℕ → ProbabilityMeasure C(unitInterval, ℝ) :=
    fun n ↦ ((P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω))).toProbabilityMeasure
  change Tendsto Ps atTop (𝓝 (wienerMeasure v))
  rw [ProbabilityMeasure.tendsto_continuousMap_iff_isTightMeasureSet_and_forall_finset]
  refine ⟨isTightMeasureSet_range_map_brokenLine_of_isLindebergArray hk hindep hmean hlind hvar,
    fun I ↦ ?_⟩
  rw [show (wienerMeasure v).map (ContinuousMap.evalFinset I) = ⟨wienerFDD v I, inferInstance⟩ from
    ProbabilityMeasure.toMeasure_injective (map_evalFinset_wienerMeasure v I)]
  refine (tendsto_map_evalFinset_brokenLine_of_isLindebergArray hindep hmean hlind hvar I).congr
    fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
  exact (AEMeasurable.map_map_of_aemeasurable (ContinuousMap.measurable_evalFinset I).aemeasurable
    (aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable)).symm

/-- **Prokhorov–Lindeberg Functional Central Limit Theorem (`TendstoInDistribution` form).** -/
theorem tendstoInDistribution_brokenLine_of_isLindebergArray
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*} [MeasurableSpace Ω'] {P' : Measure Ω'}
    [IsProbabilityMeasure P'] {k : ℕ → ℕ} (hk : Tendsto k atTop atTop) {v : ℝ≥0}
    {X : (n : ℕ) → ℕ → Ω n → ℝ} {W : Ω' → C(unitInterval, ℝ)}
    (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ))))
    (hW : HasLaw W (wienerMeasure v) P') :
    TendstoInDistribution (fun n ω ↦ brokenLine (k n) (fun j ↦ X n j ω)) atTop W P P' where
  forall_aemeasurable n := aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable
  aemeasurable_limit := hW.aemeasurable
  tendsto := by
    change Tendsto _ atTop (𝓝 (P'.map W).toProbabilityMeasure)
    rw [show (P'.map W).toProbabilityMeasure = wienerMeasure v from
      ProbabilityMeasure.toMeasure_injective hW.map_eq]
    exact tendsto_brokenLine_wienerMeasure_of_isLindebergArray hk hindep hmean hlind hvar

end TightnessAndFCLT

end ProbabilityTheory
