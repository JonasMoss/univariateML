module

public import PaperLib.Probability.FunctionalLimit.BrokenLine
public import PaperLib.Probability.FunctionalLimit.PathFunctionals

import PaperLib.Probability.FunctionalLimit.MaximalInequality
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.CentralLimitTheorem
import Mathlib.Probability.Independence.CharacteristicFunction
import TauCeti.Probability.Independence.InfinitePi

/-!
# Vertex Extrema of Broken-Line Paths and Marginal Convergence of Donsker Walks

This module establishes two pillars connecting discrete partial sums to continuous-path functionals
and finite-dimensional Gaussian marginals on `unitInterval`:

1. **Exact deterministic vertex-extrema identities (`supVal_brokenLine`, `infVal_brokenLine`,
   `norm_brokenLine_eq_sup'_abs`, `oscVal_brokenLine`)**: for every sequence `x : ℕ → ℝ` and step
   count `1 ≤ n`, piecewise affine convexity of `brokenLine n x` on `[k / n, (k + 1) / n]` together
   with exact node interpolation at `k / n` (`0 ≤ k ≤ n`) identifies the continuous-path maximum,
   minimum, uniform norm, and oscillation identically with the discrete partial-sum extrema over
   `k ∈ Finset.range (n + 1)`, together with scaled `donskerWalk` forms.
2. **Finite-dimensional convergence of normalized broken-line walks
   (`tendsto_map_evalFinset_donskerWalk`, `tendsto_map_evalFinset_donskerWalk_of_variance`,
   `tendstoInDistribution_evalFinset_donskerWalk`)**: for mutually independent, identically
   distributed centered `L²` real random variables `X : ℕ → Ω → ℝ`, the finite-dimensional
   marginal laws `P.map (ContinuousMap.evalFinset J ∘ donskerWalk n X)` converge weakly in
   `ProbabilityMeasure (J → ℝ)` to `wienerFDD Var[X 0; P].toNNReal J` for every
   `J : Finset unitInterval`. The proof combines fractional-step remainder negligibility via
   `tendstoInMeasure_maxNormDivSqrt`, Slutsky's theorem on `EuclideanSpace ℝ J`, summation by parts
   into disjoint index blocks, one-dimensional central limit convergence of scaled block sums, and
   Lévy's characteristic-function convergence theorem.

## Main declarations

* `ProbabilityTheory.supVal_brokenLine`, `ProbabilityTheory.infVal_brokenLine`,
  `ProbabilityTheory.norm_brokenLine_eq_sup'_abs`, `ProbabilityTheory.oscVal_brokenLine`.
* `ProbabilityTheory.supVal_donskerWalk`, `ProbabilityTheory.infVal_donskerWalk`,
  `ProbabilityTheory.norm_donskerWalk_eq_mul_sup'_abs`, `ProbabilityTheory.oscVal_donskerWalk`.
* `ProbabilityTheory.tendsto_map_evalFinset_donskerWalk`,
  `ProbabilityTheory.tendsto_map_evalFinset_donskerWalk_of_variance`,
  `ProbabilityTheory.tendstoInDistribution_evalFinset_donskerWalk`,
  `ProbabilityTheory.exists_iid_tendsto_evalFinset_donskerWalk_and_brokenLine_extrema`.
-/

public section

open Filter MeasureTheory Set WithLp
open scoped ENNReal NNReal RealInnerProductSpace Topology

namespace ProbabilityTheory

/-! ### Deterministic vertex-extrema identities for broken-line paths and Donsker walks -/

section VertexExtrema

private lemma brokenLine_apply_le_sup'_range {n : ℕ} (hn : 1 ≤ n) (x : ℕ → ℝ)
    (t : unitInterval) :
    brokenLine n x t ≤
      (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
        (fun k ↦ ∑ j ∈ Finset.range k, x j) := by
  let M : ℝ := (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
    (fun k ↦ ∑ j ∈ Finset.range k, x j)
  have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  rcases eq_or_lt_of_le t.2.2 with ht1 | ht_lt
  · rw [show t = 1 from Subtype.ext ht1, brokenLine_apply_one]
    exact Finset.le_sup' (fun k ↦ ∑ j ∈ Finset.range k, x j)
      (Finset.mem_range.mpr (Nat.lt_succ_self n))
  · let k : ℕ := ⌊(n : ℝ) * (t : ℝ)⌋₊
    have hnt_nonneg : 0 ≤ (n : ℝ) * (t : ℝ) := mul_nonneg hn_pos.le t.2.1
    have hk_lt : k < n :=
      (Nat.floor_lt hnt_nonneg).mpr (by simpa using mul_lt_mul_of_pos_left ht_lt hn_pos)
    have ht₁ : (k : ℝ) / n ≤ (t : ℝ) :=
      (div_le_iff₀ hn_pos).mpr (by linarith [Nat.floor_le hnt_nonneg])
    have ht₂ : (t : ℝ) ≤ ((k : ℝ) + 1) / n :=
      (le_div_iff₀ hn_pos).mpr (by linarith [Nat.lt_floor_add_one ((n : ℝ) * (t : ℝ))])
    obtain ⟨hθ₀, hθ₁, hconv⟩ := brokenLine_convex_on_subinterval hk_lt x ht₁ ht₂
    have hSk : ∑ j ∈ Finset.range k, x j ≤ M :=
      Finset.le_sup' (fun m ↦ ∑ j ∈ Finset.range m, x j)
        (Finset.mem_range.mpr (hk_lt.trans (Nat.lt_succ_self n)))
    have hSk1 : ∑ j ∈ Finset.range (k + 1), x j ≤ M :=
      Finset.le_sup' (fun m ↦ ∑ j ∈ Finset.range m, x j)
        (Finset.mem_range.mpr (Nat.succ_lt_succ hk_lt))
    rw [hconv, smul_eq_mul, smul_eq_mul]
    calc (1 - ((n : ℝ) * (t : ℝ) - k)) * ∑ j ∈ Finset.range k, x j +
          ((n : ℝ) * (t : ℝ) - k) * ∑ j ∈ Finset.range (k + 1), x j
        ≤ (1 - ((n : ℝ) * (t : ℝ) - k)) * M + ((n : ℝ) * (t : ℝ) - k) * M :=
          add_le_add (mul_le_mul_of_nonneg_left hSk (sub_nonneg.mpr hθ₁))
            (mul_le_mul_of_nonneg_left hSk1 hθ₀)
      _ = M := by ring

/-- **Exact vertex-maximum identity for broken-line paths.**
For `1 ≤ n` and `x : ℕ → ℝ`, the maximum `(brokenLine n x).supVal` over `unitInterval` equals the
maximum of the partial sums `∑ j ∈ Finset.range k, x j` over `k ∈ Finset.range (n + 1)`. -/
theorem supVal_brokenLine {n : ℕ} (hn : 1 ≤ n) (x : ℕ → ℝ) :
    (brokenLine n x).supVal =
      (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
        (fun k ↦ ∑ j ∈ Finset.range k, x j) := by
  have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  refine le_antisymm
    ((ContinuousMap.supVal_le_iff _ _).mpr (brokenLine_apply_le_sup'_range hn x)) ?_
  refine Finset.sup'_le Finset.nonempty_range_add_one _ fun k hk ↦ ?_
  have hkn : k ≤ n := Nat.lt_succ_iff.mp (Finset.mem_range.mp hk)
  have hmem : (k : ℝ) / n ∈ Set.Icc (0 : ℝ) 1 :=
    ⟨div_nonneg (Nat.cast_nonneg k) hn_pos.le,
      div_le_one_of_le₀ (Nat.cast_le.mpr hkn) hn_pos.le⟩
  rw [← brokenLine_node hn x hmem]
  exact (brokenLine n x).apply_le_supVal ⟨(k : ℝ) / n, hmem⟩

/-- **Exact vertex-minimum identity for broken-line paths.**
For `1 ≤ n` and `x : ℕ → ℝ`, the minimum `(brokenLine n x).infVal` over `unitInterval` equals the
minimum of the partial sums `∑ j ∈ Finset.range k, x j` over `k ∈ Finset.range (n + 1)`. -/
theorem infVal_brokenLine {n : ℕ} (hn : 1 ≤ n) (x : ℕ → ℝ) :
    (brokenLine n x).infVal =
      (Finset.range (n + 1)).inf' Finset.nonempty_range_add_one
        (fun k ↦ ∑ j ∈ Finset.range k, x j) := by
  have hneg : -(brokenLine n x).infVal =
      (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
        (fun k ↦ -∑ j ∈ Finset.range k, x j) := by
    rw [← ContinuousMap.supVal_neg, ← brokenLine_neg, supVal_brokenLine hn]
    simp only [Pi.neg_apply, Finset.sum_neg_distrib]
  refine le_antisymm ?_ ?_
  · refine Finset.le_inf' Finset.nonempty_range_add_one _ fun k hk ↦ ?_
    have hle := Finset.le_sup' (fun m ↦ -∑ j ∈ Finset.range m, x j) hk
    linarith
  · have hle : (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
        (fun k ↦ -∑ j ∈ Finset.range k, x j) ≤
        -(Finset.range (n + 1)).inf' Finset.nonempty_range_add_one
          (fun k ↦ ∑ j ∈ Finset.range k, x j) := by
      refine Finset.sup'_le Finset.nonempty_range_add_one _ fun k hk ↦ neg_le_neg ?_
      exact Finset.inf'_le (fun m ↦ ∑ j ∈ Finset.range m, x j) hk
    linarith

/-- **Exact vertex uniform-norm identity for broken-line paths.**
For `1 ≤ n` and `x : ℕ → ℝ`, the uniform norm `‖brokenLine n x‖` equals the maximum of
`|∑ j ∈ Finset.range k, x j|` over `k ∈ Finset.range (n + 1)`. -/
theorem norm_brokenLine_eq_sup'_abs {n : ℕ} (hn : 1 ≤ n) (x : ℕ → ℝ) :
    ‖brokenLine n x‖ =
      (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
        (fun k ↦ |∑ j ∈ Finset.range k, x j|) := by
  rw [← ContinuousMap.max_supVal_neg_infVal_eq_norm, ← ContinuousMap.supVal_neg,
    ← brokenLine_neg, supVal_brokenLine hn, supVal_brokenLine hn]
  simp only [Pi.neg_apply, Finset.sum_neg_distrib]
  refine le_antisymm (max_le ?_ ?_) ?_
  · refine Finset.sup'_le Finset.nonempty_range_add_one _ fun k hk ↦ ?_
    exact (le_abs_self _).trans
      (Finset.le_sup' (fun m ↦ |∑ j ∈ Finset.range m, x j|) hk)
  · refine Finset.sup'_le Finset.nonempty_range_add_one _ fun k hk ↦ ?_
    exact (neg_le_abs _).trans
      (Finset.le_sup' (fun m ↦ |∑ j ∈ Finset.range m, x j|) hk)
  · refine Finset.sup'_le Finset.nonempty_range_add_one _ fun k hk ↦ ?_
    rw [abs_eq_max_neg]
    exact max_le_max
      (Finset.le_sup' (fun m ↦ ∑ j ∈ Finset.range m, x j) hk)
      (Finset.le_sup' (fun m ↦ -∑ j ∈ Finset.range m, x j) hk)

/-- **Exact vertex-oscillation identity for broken-line paths.**
For `1 ≤ n` and `x : ℕ → ℝ`, `(brokenLine n x).oscVal` equals the discrete partial-sum range over
`k ∈ Finset.range (n + 1)`. -/
theorem oscVal_brokenLine {n : ℕ} (hn : 1 ≤ n) (x : ℕ → ℝ) :
    (brokenLine n x).oscVal =
      (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
          (fun k ↦ ∑ j ∈ Finset.range k, x j) -
        (Finset.range (n + 1)).inf' Finset.nonempty_range_add_one
          (fun k ↦ ∑ j ∈ Finset.range k, x j) := by
  rw [ContinuousMap.oscVal_def, supVal_brokenLine hn, infVal_brokenLine hn]

/-- Scaled discrete partial-sum maximum identity for `donskerWalk n X ω` (`1 ≤ n`). -/
theorem supVal_donskerWalk {Ω : Type*} {n : ℕ} (hn : 1 ≤ n) (X : ℕ → Ω → ℝ) (ω : Ω) :
    (donskerWalk n X ω).supVal =
      (√(n : ℝ))⁻¹ * (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
        (fun k ↦ ∑ j ∈ Finset.range k, X j ω) := by
  rw [donskerWalk_def,
    ContinuousMap.supVal_smul_of_nonneg _ (inv_nonneg.mpr (Real.sqrt_nonneg _)),
    supVal_brokenLine hn]

/-- Scaled discrete partial-sum minimum identity for `donskerWalk n X ω` (`1 ≤ n`). -/
theorem infVal_donskerWalk {Ω : Type*} {n : ℕ} (hn : 1 ≤ n) (X : ℕ → Ω → ℝ) (ω : Ω) :
    (donskerWalk n X ω).infVal =
      (√(n : ℝ))⁻¹ * (Finset.range (n + 1)).inf' Finset.nonempty_range_add_one
        (fun k ↦ ∑ j ∈ Finset.range k, X j ω) := by
  rw [donskerWalk_def,
    ContinuousMap.infVal_smul_of_nonneg _ (inv_nonneg.mpr (Real.sqrt_nonneg _)),
    infVal_brokenLine hn]

/-- Scaled discrete maximum absolute partial-sum identity for `‖donskerWalk n X ω‖` (`1 ≤ n`). -/
theorem norm_donskerWalk_eq_mul_sup'_abs {Ω : Type*} {n : ℕ} (hn : 1 ≤ n) (X : ℕ → Ω → ℝ)
    (ω : Ω) :
    ‖donskerWalk n X ω‖ =
      (√(n : ℝ))⁻¹ * (Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
        (fun k ↦ |∑ j ∈ Finset.range k, X j ω|) := by
  rw [donskerWalk_def, norm_smul, Real.norm_of_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _)),
    norm_brokenLine_eq_sup'_abs hn]

/-- Scaled discrete partial-sum range identity for `(donskerWalk n X ω).oscVal` (`1 ≤ n`). -/
theorem oscVal_donskerWalk {Ω : Type*} {n : ℕ} (hn : 1 ≤ n) (X : ℕ → Ω → ℝ) (ω : Ω) :
    (donskerWalk n X ω).oscVal =
      (√(n : ℝ))⁻¹ *
        ((Finset.range (n + 1)).sup' Finset.nonempty_range_add_one
            (fun k ↦ ∑ j ∈ Finset.range k, X j ω) -
          (Finset.range (n + 1)).inf' Finset.nonempty_range_add_one
            (fun k ↦ ∑ j ∈ Finset.range k, X j ω)) := by
  rw [donskerWalk_def,
    ContinuousMap.oscVal_smul_of_nonneg _ (inv_nonneg.mpr (Real.sqrt_nonneg _)),
    oscVal_brokenLine hn]

end VertexExtrema

/-! ### Ordered time partitions and block decompositions for finite-dimensional marginals -/

section OrderedPartition

private noncomputable def fddExtNode (J : Finset unitInterval) : Fin (J.card + 1) → ℝ :=
  Fin.cases 0 (fun ℓ ↦ ((J.orderIsoOfFin rfl ℓ : J) : ℝ))

private lemma fddExtNode_zero (J : Finset unitInterval) : fddExtNode J 0 = 0 :=
  Fin.cases_zero

private lemma fddExtNode_succ (J : Finset unitInterval) (ℓ : Fin J.card) :
    fddExtNode J ℓ.succ = ((J.orderIsoOfFin rfl ℓ : J) : ℝ) := by
  simp [fddExtNode]

private lemma fddExtNode_nonneg (J : Finset unitInterval) (i : Fin (J.card + 1)) :
    0 ≤ fddExtNode J i := by
  refine Fin.cases (le_refl 0) (fun ℓ ↦ ?_) i
  exact (J.orderIsoOfFin rfl ℓ : J).1.2.1

private lemma monotone_fddExtNode (J : Finset unitInterval) : Monotone (fddExtNode J) := by
  intro i j
  refine Fin.cases (fun _ ↦ fddExtNode_zero J ▸ fddExtNode_nonneg J j) (fun ℓ₁ ↦ ?_) i
  refine Fin.cases (fun h ↦ (Fin.not_lt_zero _ (Fin.lt_of_lt_of_le (Fin.succ_pos ℓ₁) h)).elim)
    (fun ℓ₂ h ↦ ?_) j
  rw [fddExtNode_succ, fddExtNode_succ]
  exact Subtype.coe_le_coe.mpr
    (Subtype.coe_le_coe.mpr ((J.orderIsoOfFin rfl).monotone (Fin.succ_le_succ_iff.mp h)))

private lemma filter_castSucc_lt_succ {r : ℕ} (q : Fin r) :
    Finset.univ.filter (fun ℓ : Fin r ↦ ℓ.castSucc < q.succ) =
      insert q (Finset.univ.filter (fun ℓ : Fin r ↦ ℓ.castSucc < q.castSucc)) := by
  ext ℓ
  simp only [Finset.mem_filter, Finset.mem_univ, true_and, Fin.castSucc_lt_succ_iff,
    Finset.mem_insert, Fin.castSucc_lt_castSucc_iff, le_iff_eq_or_lt]

private lemma sum_sub_fddExtNode_lt (J : Finset unitInterval) :
    ∀ i : Fin (J.card + 1),
      (∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ.castSucc < i),
        (fddExtNode J ℓ.succ - fddExtNode J ℓ.castSucc)) = fddExtNode J i := by
  refine Fin.induction ?_ fun q ih ↦ ?_
  · have hemp : Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ.castSucc < (0 : Fin (J.card + 1))) =
        ∅ := by ext ℓ; simp
    rw [hemp, Finset.sum_empty, fddExtNode_zero]
  · rw [filter_castSucc_lt_succ q, Finset.sum_insert (by simp), ih, sub_add_cancel]

private lemma sum_sub_fddExtNode_eq (J : Finset unitInterval) (q : Fin J.card) :
    (∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ ≤ q),
      (fddExtNode J ℓ.succ - fddExtNode J ℓ.castSucc)) = fddExtNode J q.succ := by
  have hfilt : Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ ≤ q) =
      Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ.castSucc < q.succ) := by
    ext ℓ; simp [Fin.castSucc_lt_succ_iff]
  rw [hfilt, sum_sub_fddExtNode_lt]

private lemma sum_sub_fddExtNode_mul_sq_eq_sum_min (J : Finset unitInterval)
    (ξ : EuclideanSpace ℝ J) :
    (∑ ℓ : Fin J.card,
      (fddExtNode J ℓ.succ - fddExtNode J ℓ.castSucc) *
        (∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q),
          ξ.ofLp (J.orderIsoOfFin rfl q)) ^ 2) =
      ∑ s : J, ∑ t : J, ξ.ofLp s * ξ.ofLp t * min (s : ℝ) (t : ℝ) := by
  let e : Fin J.card ≃o J := J.orderIsoOfFin rfl
  let δ (ℓ : Fin J.card) : ℝ := fddExtNode J ℓ.succ - fddExtNode J ℓ.castSucc
  have hmin (p q : Fin J.card) :
      min ((e p : J) : ℝ) ((e q : J) : ℝ) = fddExtNode J (min p q).succ := by
    rcases le_total p q with hpq | hqp
    · rw [min_eq_left hpq, fddExtNode_succ, min_eq_left]
      exact Subtype.coe_le_coe.mpr (Subtype.coe_le_coe.mpr (e.monotone hpq))
    · rw [min_eq_right hqp, fddExtNode_succ, min_eq_right]
      exact Subtype.coe_le_coe.mpr (Subtype.coe_le_coe.mpr (e.monotone hqp))
  have hreindex : (∑ s : J, ∑ t : J, ξ.ofLp s * ξ.ofLp t * min (s : ℝ) (t : ℝ)) =
      ∑ p : Fin J.card, ∑ q : Fin J.card,
        ξ.ofLp (e p) * ξ.ofLp (e q) * fddExtNode J (min p q).succ := by
    rw [← e.toEquiv.sum_comp]
    refine Finset.sum_congr rfl fun p _ ↦ ?_
    rw [← e.toEquiv.sum_comp]
    exact Finset.sum_congr rfl fun q _ ↦ by rw [e.coe_toEquiv, hmin p q]
  rw [hreindex]
  have hterm (p q : Fin J.card) :
      ξ.ofLp (e p) * ξ.ofLp (e q) * fddExtNode J (min p q).succ =
        ∑ ℓ : Fin J.card,
          if ℓ ≤ p ∧ ℓ ≤ q then δ ℓ * (ξ.ofLp (e p) * ξ.ofLp (e q)) else 0 := by
    rw [← sum_sub_fddExtNode_eq J (min p q), Finset.mul_sum, Finset.sum_filter]
    refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
    have hiff : (ℓ ≤ min p q) ↔ (ℓ ≤ p ∧ ℓ ≤ q) := le_min_iff
    by_cases hp : ℓ ≤ p
    · by_cases hq : ℓ ≤ q
      · simp only [hiff, hp, hq, and_self, ↓reduceIte, δ]; ring
      · simp only [hiff, hp, hq, and_false, ↓reduceIte]
    · simp only [hiff, hp, false_and, ↓reduceIte]
  simp_rw [hterm]
  conv_rhs =>
    arg 2; ext p
    rw [Finset.sum_comm]
  rw [Finset.sum_comm]
  refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
  have hinner :
      (∑ p : Fin J.card, ∑ q : Fin J.card,
        if ℓ ≤ p ∧ ℓ ≤ q then δ ℓ * (ξ.ofLp (e p) * ξ.ofLp (e q)) else 0) =
        δ ℓ * ((∑ p ∈ Finset.univ.filter (fun p : Fin J.card ↦ ℓ ≤ p), ξ.ofLp (e p)) *
          (∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q), ξ.ofLp (e q))) := by
    simp_rw [Finset.sum_filter, Finset.sum_mul, Finset.mul_sum]
    refine Finset.sum_congr rfl fun p _ ↦ Finset.sum_congr rfl fun q _ ↦ ?_
    by_cases hp : ℓ ≤ p <;> by_cases hq : ℓ ≤ q <;> simp [hp, hq]
  rw [hinner, ← sq]

private noncomputable def fddFloorIdx (J : Finset unitInterval) (n : ℕ)
    (i : Fin (J.card + 1)) : ℕ :=
  ⌊(n : ℝ) * fddExtNode J i⌋₊

private lemma fddFloorIdx_zero (J : Finset unitInterval) (n : ℕ) :
    fddFloorIdx J n 0 = 0 := by
  simp [fddFloorIdx, fddExtNode_zero]

private lemma fddFloorIdx_succ (J : Finset unitInterval) (n : ℕ) (ℓ : Fin J.card) :
    fddFloorIdx J n ℓ.succ = ⌊(n : ℝ) * ((J.orderIsoOfFin rfl ℓ : J) : ℝ)⌋₊ := by
  simp [fddFloorIdx, fddExtNode_succ]

private lemma monotone_fddFloorIdx (J : Finset unitInterval) (n : ℕ) :
    Monotone (fddFloorIdx J n) := fun _ _ hij ↦
  Nat.floor_mono (mul_le_mul_of_nonneg_left (monotone_fddExtNode J hij) (Nat.cast_nonneg n))

private lemma pairwiseDisjoint_Ico_fddFloorIdx (J : Finset unitInterval) (n : ℕ) :
    (↑(Finset.univ : Finset (Fin J.card)) : Set (Fin J.card)).PairwiseDisjoint
      (fun ℓ ↦ Finset.Ico (fddFloorIdx J n ℓ.castSucc) (fddFloorIdx J n ℓ.succ)) := by
  intro ℓ₁ _ ℓ₂ _ hne
  rw [Function.onFun, Finset.disjoint_left]
  intro j hj₁ hj₂
  rcases lt_or_gt_of_ne hne with hlt | hgt
  · have hle : fddFloorIdx J n ℓ₁.succ ≤ fddFloorIdx J n ℓ₂.castSucc :=
      monotone_fddFloorIdx J n (Fin.succ_le_castSucc_iff.mpr hlt)
    exact ((Finset.mem_Ico.mp hj₁).2.trans_le hle).not_ge (Finset.mem_Ico.mp hj₂).1
  · have hle : fddFloorIdx J n ℓ₂.succ ≤ fddFloorIdx J n ℓ₁.castSucc :=
      monotone_fddFloorIdx J n (Fin.succ_le_castSucc_iff.mpr hgt)
    exact ((Finset.mem_Ico.mp hj₂).2.trans_le hle).not_ge (Finset.mem_Ico.mp hj₁).1

private lemma sum_Ico_fddFloorIdx_lt {M : Type*} [AddCommMonoid M] (J : Finset unitInterval)
    (n : ℕ) (z : ℕ → M) :
    ∀ i : Fin (J.card + 1),
      (∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ.castSucc < i),
        ∑ j ∈ Finset.Ico (fddFloorIdx J n ℓ.castSucc) (fddFloorIdx J n ℓ.succ), z j) =
        ∑ j ∈ Finset.range (fddFloorIdx J n i), z j := by
  refine Fin.induction ?_ fun q ih ↦ ?_
  · have hemp : Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ.castSucc < (0 : Fin (J.card + 1))) =
        ∅ := by ext ℓ; simp
    rw [hemp, Finset.sum_empty, fddFloorIdx_zero, Finset.range_zero, Finset.sum_empty]
  · rw [filter_castSucc_lt_succ q, Finset.sum_insert (by simp), ih, add_comm,
      Finset.sum_range_add_sum_Ico z (monotone_fddFloorIdx J n q.castSucc_le_succ)]

private lemma sum_Ico_fddFloorIdx_eq {M : Type*} [AddCommMonoid M] (J : Finset unitInterval)
    (n : ℕ) (z : ℕ → M) (q : Fin J.card) :
    (∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ ≤ q),
      ∑ j ∈ Finset.Ico (fddFloorIdx J n ℓ.castSucc) (fddFloorIdx J n ℓ.succ), z j) =
      ∑ j ∈ Finset.range (fddFloorIdx J n q.succ), z j := by
  have hfilt : Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ ≤ q) =
      Finset.univ.filter (fun ℓ : Fin J.card ↦ ℓ.castSucc < q.succ) := by
    ext ℓ; simp [Fin.castSucc_lt_succ_iff]
  rw [hfilt, sum_Ico_fddFloorIdx_lt]

private noncomputable def fddBlockCoeff (J : Finset unitInterval) (n : ℕ)
    (ξ : EuclideanSpace ℝ J) (j : ℕ) : ℝ :=
  ∑ ℓ : Fin J.card,
    if j ∈ Finset.Ico (fddFloorIdx J n ℓ.castSucc) (fddFloorIdx J n ℓ.succ) then
      (√(n : ℝ))⁻¹ * ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q),
        ξ.ofLp (J.orderIsoOfFin rfl q)
    else 0

private lemma fddBlockCoeff_of_mem (J : Finset unitInterval) (n : ℕ) (ξ : EuclideanSpace ℝ J)
    (ℓ₀ : Fin J.card) {j : ℕ}
    (hj : j ∈ Finset.Ico (fddFloorIdx J n ℓ₀.castSucc) (fddFloorIdx J n ℓ₀.succ)) :
    fddBlockCoeff J n ξ j =
      (√(n : ℝ))⁻¹ * ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ₀ ≤ q),
        ξ.ofLp (J.orderIsoOfFin rfl q) := by
  have hdisj := pairwiseDisjoint_Ico_fddFloorIdx J n
  dsimp only [fddBlockCoeff]
  rw [Finset.sum_eq_single ℓ₀]
  · simp [hj]
  · intro ℓ _ hne
    have hnot : j ∉ Finset.Ico (fddFloorIdx J n ℓ.castSucc) (fddFloorIdx J n ℓ.succ) :=
      Finset.disjoint_left.mp (hdisj (Finset.mem_coe.mpr (Finset.mem_univ ℓ₀))
        (Finset.mem_coe.mpr (Finset.mem_univ ℓ)) hne.symm) hj
    simp [hnot]
  · simp

end OrderedPartition

/-! ### Finite-dimensional weak convergence of normalized Donsker walks -/

section FDDConvergence

private noncomputable def fddDiscreteVec {Ω : Type*} (J : Finset unitInterval) (n : ℕ)
    (X : ℕ → Ω → ℝ) (ω : Ω) : EuclideanSpace ℝ J :=
  toLp 2 fun s : J ↦ (√(n : ℝ))⁻¹ * ∑ j ∈ Finset.range ⌊(n : ℝ) * (s : ℝ)⌋₊, X j ω

private lemma aemeasurable_fddDiscreteVec {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : ℕ → Ω → ℝ} (hX : ∀ j, AEMeasurable (X j) P) (J : Finset unitInterval) (n : ℕ) :
    AEMeasurable (fddDiscreteVec J n X) P :=
  (PiLp.continuous_toLp 2 _).measurable.comp_aemeasurable
    (aemeasurable_pi_iff.mpr fun _ ↦
      (Finset.aemeasurable_fun_sum _ fun j _ ↦ hX j).const_mul _)

private lemma norm_toLp_evalFinset_donskerWalk_sub_fddDiscreteVec_le {Ω : Type*}
    (J : Finset unitInterval) (n : ℕ) (X : ℕ → Ω → ℝ) (ω : Ω) :
    ‖toLp 2 (ContinuousMap.evalFinset J (donskerWalk n X ω)) - fddDiscreteVec J n X ω‖ ≤
      √(J.card : ℝ) * maxNormDivSqrt X n ω := by
  have hcoord (s : J) :
      ‖(toLp 2 (ContinuousMap.evalFinset J (donskerWalk n X ω)) -
        fddDiscreteVec J n X ω).ofLp s‖ ≤ maxNormDivSqrt X n ω := by
    simp only [fddDiscreteVec, PiLp.sub_apply, ContinuousMap.evalFinset_apply]
    rw [donskerWalk_apply, smul_eq_mul, ← mul_sub, norm_mul,
      Real.norm_of_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _))]
    rcases eq_or_lt_of_le (Nat.zero_le n) with rfl | hn
    · simp
    · rcases eq_or_lt_of_le s.1.2.2 with hs1 | hs_lt
      · rw [brokenLine_sub_sum_range_eq_zero _ (Or.inl hs1), norm_zero, mul_zero]
        exact maxNormDivSqrt_nonneg X n ω
      · obtain ⟨hk, hrem⟩ := brokenLine_sub_sum_range_of_lt_one hn (fun j ↦ X j ω) hs_lt
        calc (√(n : ℝ))⁻¹ *
              ‖brokenLine n (fun j ↦ X j ω) s.1 -
                ∑ j ∈ Finset.range ⌊(n : ℝ) * (s.1 : ℝ)⌋₊, X j ω‖
            ≤ (√(n : ℝ))⁻¹ * ‖X ⌊(n : ℝ) * (s.1 : ℝ)⌋₊ ω‖ :=
              mul_le_mul_of_nonneg_left hrem (inv_nonneg.mpr (Real.sqrt_nonneg _))
          _ = ‖X ⌊(n : ℝ) * (s.1 : ℝ)⌋₊ ω‖ / √(n : ℝ) := (div_eq_inv_mul _ _).symm
          _ ≤ maxNormDivSqrt X n ω := norm_div_sqrt_le_maxNormDivSqrt X hk ω
  rw [PiLp.norm_eq_of_L2]
  have hsum : ∑ s : J,
      ‖(toLp 2 (ContinuousMap.evalFinset J (donskerWalk n X ω)) -
        fddDiscreteVec J n X ω).ofLp s‖ ^ 2 ≤
      (J.card : ℝ) * (maxNormDivSqrt X n ω) ^ 2 := by
    calc ∑ s : J,
          ‖(toLp 2 (ContinuousMap.evalFinset J (donskerWalk n X ω)) -
            fddDiscreteVec J n X ω).ofLp s‖ ^ 2
        ≤ ∑ _s : J, (maxNormDivSqrt X n ω) ^ 2 :=
          Finset.sum_le_sum fun s _ ↦ pow_le_pow_left₀ (norm_nonneg _) (hcoord s) 2
      _ = (J.card : ℝ) * (maxNormDivSqrt X n ω) ^ 2 := by simp
  calc √(∑ s : J,
        ‖(toLp 2 (ContinuousMap.evalFinset J (donskerWalk n X ω)) -
          fddDiscreteVec J n X ω).ofLp s‖ ^ 2)
      ≤ √((J.card : ℝ) * (maxNormDivSqrt X n ω) ^ 2) := Real.sqrt_le_sqrt hsum
    _ = √(J.card : ℝ) * maxNormDivSqrt X n ω := by
        rw [Real.sqrt_mul (Nat.cast_nonneg _), Real.sqrt_sq (maxNormDivSqrt_nonneg X n ω)]

private lemma tendstoInMeasure_toLp_evalFinset_donskerWalk_sub_fddDiscreteVec
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {X : ℕ → Ω → ℝ} (hident : ∀ k, IdentDistrib (X k) (X 0) P P) (hL2 : MemLp (X 0) 2 P)
    (J : Finset unitInterval) :
    TendstoInMeasure P
      ((fun n ω ↦ toLp 2 (ContinuousMap.evalFinset J (donskerWalk n X ω))) -
        fun n ω ↦ fddDiscreteVec J n X ω) atTop 0 := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let C : ℝ := √(J.card : ℝ) + 1
  have hC : 0 < C := by positivity
  have hmax := (tendstoInMeasure_iff_norm.mp (tendstoInMeasure_maxNormDivSqrt hident hL2))
    (ε / C) (div_pos hε hC)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax
    (fun _ ↦ by positivity) fun n ↦ measure_mono fun ω hω ↦ ?_
  simp only [Pi.sub_apply, Pi.zero_apply, sub_zero, mem_ofPred_eq] at hω ⊢
  have hle : ε ≤ C * maxNormDivSqrt X n ω :=
    hω.trans ((norm_toLp_evalFinset_donskerWalk_sub_fddDiscreteVec_le J n X ω).trans
      (mul_le_mul_of_nonneg_right (by dsimp [C]; linarith) (maxNormDivSqrt_nonneg X n ω)))
  rw [Real.norm_of_nonneg (maxNormDivSqrt_nonneg X n ω), div_le_iff₀' hC]
  exact hle

private lemma inner_fddDiscreteVec_eq_sum_biUnion {Ω : Type*} (J : Finset unitInterval)
    (n : ℕ) (X : ℕ → Ω → ℝ) (ξ : EuclideanSpace ℝ J) (ω : Ω) :
    ⟪fddDiscreteVec J n X ω, ξ⟫ =
      ∑ j ∈ Finset.univ.biUnion
          (fun ℓ : Fin J.card ↦ Finset.Ico (fddFloorIdx J n ℓ.castSucc) (fddFloorIdx J n ℓ.succ)),
        fddBlockCoeff J n ξ j * X j ω := by
  let e : Fin J.card ≃o J := J.orderIsoOfFin rfl
  let I (ℓ : Fin J.card) : Finset ℕ :=
    Finset.Ico (fddFloorIdx J n ℓ.castSucc) (fddFloorIdx J n ℓ.succ)
  let η (ℓ : Fin J.card) : ℝ :=
    ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q), ξ.ofLp (e q)
  rw [Finset.sum_biUnion (pairwiseDisjoint_Ico_fddFloorIdx J n)]
  have hrhs : (∑ ℓ : Fin J.card, ∑ j ∈ I ℓ, fddBlockCoeff J n ξ j * X j ω) =
      ∑ ℓ : Fin J.card, η ℓ * ((√(n : ℝ))⁻¹ * ∑ j ∈ I ℓ, X j ω) := by
    refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
    rw [← mul_assoc, mul_comm (η ℓ), Finset.mul_sum]
    exact Finset.sum_congr rfl fun j hj ↦ by rw [fddBlockCoeff_of_mem J n ξ ℓ hj]
  rw [hrhs, PiLp.inner_apply, ← e.toEquiv.sum_comp]
  simp_rw [e.coe_toEquiv]
  have hlhs : (∑ q : Fin J.card,
        inner ℝ ((fddDiscreteVec J n X ω).ofLp (e q)) (ξ.ofLp (e q))) =
      ∑ q : Fin J.card, ∑ ℓ : Fin J.card,
        if ℓ ≤ q then ξ.ofLp (e q) * ((√(n : ℝ))⁻¹ * ∑ j ∈ I ℓ, X j ω) else 0 := by
    refine Finset.sum_congr rfl fun q _ ↦ ?_
    simp only [fddDiscreteVec, ofLp_toLp, RCLike.inner_apply, conj_trivial]
    rw [← fddFloorIdx_succ J n q, ← sum_Ico_fddFloorIdx_eq J n (fun j ↦ X j ω) q,
      Finset.mul_sum, Finset.mul_sum, Finset.sum_filter]
  rw [hlhs, Finset.sum_comm]
  refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
  dsimp only [η]
  rw [Finset.sum_mul, Finset.sum_filter]

private lemma charFun_map_fddDiscreteVec {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : ℕ → Ω → ℝ} (hindep : iIndepFun X P)
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P) (J : Finset unitInterval) (n : ℕ)
    (ξ : EuclideanSpace ℝ J) :
    charFun (P.map (fddDiscreteVec J n X)) ξ =
      ∏ ℓ : Fin J.card,
        (charFun (P.map (X 0))
          ((√(n : ℝ))⁻¹ * ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q),
            ξ.ofLp (J.orderIsoOfFin rfl q))) ^
          (fddFloorIdx J n ℓ.succ - fddFloorIdx J n ℓ.castSucc) := by
  have hX_meas (j : ℕ) : AEMeasurable (X j) P := (hident j).aemeasurable_fst
  let I (ℓ : Fin J.card) : Finset ℕ :=
    Finset.Ico (fddFloorIdx J n ℓ.castSucc) (fddFloorIdx J n ℓ.succ)
  let Z (j : ℕ) (ω : Ω) : ℝ := fddBlockCoeff J n ξ j * X j ω
  have hZ_indep : iIndepFun Z P :=
    hindep.comp (fun j x ↦ fddBlockCoeff J n ξ j * x) (fun _ ↦ by fun_prop)
  have hZ_meas (j : ℕ) : AEMeasurable (Z j) P := (hX_meas j).const_mul (fddBlockCoeff J n ξ j)
  rw [charFun_map_eq_charFun_map_inner_one (aemeasurable_fddDiscreteVec hX_meas J n) ξ]
  have hinner_fun : (fun ω : Ω ↦ ⟪fddDiscreteVec J n X ω, ξ⟫) =
      fun ω ↦ ∑ j ∈ Finset.univ.biUnion I, Z j ω :=
    funext (inner_fddDiscreteVec_eq_sum_biUnion J n X ξ)
  rw [hinner_fun]
  have hprod := congrFun
    ((hZ_indep.restrict (Finset.univ.biUnion I)).charFun_map_fun_finsetSum_eq_prod
      (fun j _ ↦ hZ_meas j)) (1 : ℝ)
  simp only [Finset.prod_apply] at hprod
  rw [hprod, Finset.prod_biUnion (pairwiseDisjoint_Ico_fddFloorIdx J n)]
  refine Finset.prod_congr rfl fun ℓ _ ↦ ?_
  have hconst : (∏ j ∈ I ℓ, charFun (P.map (Z j)) 1) =
      ∏ _j ∈ I ℓ, charFun (P.map (X 0))
        ((√(n : ℝ))⁻¹ * ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q),
          ξ.ofLp (J.orderIsoOfFin rfl q)) := by
    refine Finset.prod_congr rfl fun j hj ↦ ?_
    dsimp only [Z]
    rw [charFun_map_mul_comp (hX_meas j), (hident j).map_eq,
      fddBlockCoeff_of_mem J n ξ ℓ hj, mul_one]
  rw [hconst, Finset.prod_const, Nat.card_Ico]

private lemma tendsto_floor_sub_floor_atTop_and_sqrt_div {t₀ t₁ : ℝ} (ht₀ : 0 ≤ t₀)
    (hlt : t₀ < t₁) :
    Tendsto (fun n : ℕ ↦ ⌊(n : ℝ) * t₁⌋₊ - ⌊(n : ℝ) * t₀⌋₊) atTop atTop ∧
      Tendsto (fun n : ℕ ↦ √(((⌊(n : ℝ) * t₁⌋₊ - ⌊(n : ℝ) * t₀⌋₊ : ℕ) : ℝ)) / √(n : ℝ))
        atTop (𝓝 √(t₁ - t₀)) := by
  let δ : ℝ := t₁ - t₀
  have hδ : 0 < δ := sub_pos.mpr hlt
  have ht₁ : 0 ≤ t₁ := ht₀.trans hlt.le
  let m (n : ℕ) : ℕ := ⌊(n : ℝ) * t₁⌋₊ - ⌊(n : ℝ) * t₀⌋₊
  have ha_le_b (n : ℕ) : ⌊(n : ℝ) * t₀⌋₊ ≤ ⌊(n : ℝ) * t₁⌋₊ :=
    Nat.floor_mono (mul_le_mul_of_nonneg_left hlt.le (Nat.cast_nonneg n))
  have hm_gt (n : ℕ) : (n : ℝ) * δ - 1 < (m n : ℝ) := by
    rw [Nat.cast_sub (ha_le_b n)]
    have hb := Nat.lt_floor_add_one ((n : ℝ) * t₁)
    have ha := Nat.floor_le (mul_nonneg (Nat.cast_nonneg n) ht₀)
    dsimp only [δ]
    linarith
  have hm_lt (n : ℕ) : (m n : ℝ) < (n : ℝ) * δ + 1 := by
    rw [Nat.cast_sub (ha_le_b n)]
    have hb := Nat.floor_le (mul_nonneg (Nat.cast_nonneg n) ht₁)
    have ha := Nat.lt_floor_add_one ((n : ℝ) * t₀)
    dsimp only [δ]
    linarith
  refine ⟨Filter.tendsto_atTop_atTop.mpr fun M ↦ ?_, ?_⟩
  · obtain ⟨N, hN⟩ := exists_nat_gt (((M : ℝ) + 1) / δ)
    refine ⟨N, fun n hn ↦ ?_⟩
    have h1 : (M : ℝ) + 1 < (n : ℝ) * δ :=
      (div_lt_iff₀ hδ).mp (hN.trans_le (Nat.cast_le.mpr hn))
    have h2 : (M : ℝ) < (m n : ℝ) := by linarith [hm_gt n]
    exact (Nat.cast_lt.mp h2).le
  · have hdiv : Tendsto (fun n : ℕ ↦ (m n : ℝ) / (n : ℝ)) atTop (𝓝 δ) := by
      have hinv : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹) atTop (𝓝 0) :=
        tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le'
        (by simpa using tendsto_const_nhds.sub hinv)
        (by simpa using tendsto_const_nhds.add hinv) ?_ ?_
      · filter_upwards [Filter.Ici_mem_atTop 1] with n hn
        have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
        rw [le_div_iff₀ hn_pos, sub_mul, inv_mul_cancel₀ hn_pos.ne', mul_comm]
        exact (hm_gt n).le
      · filter_upwards [Filter.Ici_mem_atTop 1] with n hn
        have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
        rw [div_le_iff₀ hn_pos, add_mul, inv_mul_cancel₀ hn_pos.ne', mul_comm]
        exact (hm_lt n).le
    have hsqrt := (Real.continuous_sqrt.tendsto δ).comp hdiv
    refine hsqrt.congr fun n ↦ ?_
    dsimp only [Function.comp_def, m]
    exact Real.sqrt_div (Nat.cast_nonneg _) (n : ℝ)

private lemma charFun_mul_sum_range {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : ℕ → Ω → ℝ} (hindep : iIndepFun X P)
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P) (s t : ℝ) (k : ℕ) :
    charFun (P.map (fun ω ↦ s * ∑ i ∈ Finset.range k, X i ω)) t =
      (charFun (P.map (X 0)) (s * t)) ^ k := by
  have mX (i : ℕ) : AEMeasurable (X i) P := (hident i).aemeasurable_fst
  rw [charFun_map_mul_comp (Finset.aemeasurable_fun_sum _ fun _ _ ↦ mX _),
    (hindep.restrict _).charFun_map_fun_finsetSum_eq_prod fun _ _ ↦ mX _]
  simp [fun i ↦ (hident i).map_eq]

private lemma tendsto_charFun_pow_sub_floor {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {X : ℕ → Ω → ℝ} (hindep : iIndepFun X P)
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P) (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0)
    {t₀ t₁ : ℝ} (ht₀ : 0 ≤ t₀) (hle : t₀ ≤ t₁) (η : ℝ) :
    Tendsto
      (fun n : ℕ ↦
        (charFun (P.map (X 0)) ((√(n : ℝ))⁻¹ * η)) ^ (⌊(n : ℝ) * t₁⌋₊ - ⌊(n : ℝ) * t₀⌋₊))
      atTop
      (𝓝 (Complex.exp (-(((Var[X 0; P].toNNReal : ℝ) * (t₁ - t₀) * η ^ 2 : ℝ) : ℂ) / 2))) := by
  let v : ℝ≥0 := Var[X 0; P].toNNReal
  rcases eq_or_lt_of_le hle with rfl | hlt
  · simp
  · obtain ⟨hm_atTop, hc_tendsto⟩ := tendsto_floor_sub_floor_atTop_and_sqrt_div ht₀ hlt
    let m (n : ℕ) : ℕ := ⌊(n : ℝ) * t₁⌋₊ - ⌊(n : ℝ) * t₀⌋₊
    let c (n : ℕ) : ℝ := √(m n : ℝ) / √(n : ℝ)
    let δ : ℝ := t₁ - t₀
    have hδ_nonneg : 0 ≤ δ := sub_nonneg.mpr hlt.le
    let W (k : ℕ) (ω : Ω) : ℝ := (√(k : ℝ))⁻¹ * ∑ i ∈ Finset.range k, X i ω
    have hZ_law : HasLaw (id : ℝ → ℝ) (gaussianReal 0 v) (gaussianReal 0 v) :=
      ⟨measurable_id.aemeasurable, Measure.map_id⟩
    have hclt0 := tendstoInDistribution_inv_sqrt_mul_sum_sub hZ_law hL2 hindep hident
    have hW_eq :
        (fun (k : ℕ) ω ↦ (√(k : ℝ))⁻¹ * (∑ i ∈ Finset.range k, X i ω - k * P[X 0])) = W := by
      ext k ω; simp [W, hmean]
    rw [hW_eq] at hclt0
    have hclt_m : TendstoInDistribution (fun n ↦ W (m n)) atTop (id : ℝ → ℝ)
        (fun _ ↦ P) (gaussianReal 0 v) :=
      ⟨fun n ↦ hclt0.forall_aemeasurable (m n), hclt0.aemeasurable_limit,
        hclt0.tendsto.comp hm_atTop⟩
    have hc_inMeas : TendstoInMeasure P (fun n (_ : Ω) ↦ c n) atTop (fun _ ↦ √δ) := by
      rw [tendstoInMeasure_iff_norm]
      intro ε hε
      have hnorm : Tendsto (fun n ↦ ‖c n - √δ‖) atTop (𝓝 0) :=
        tendsto_iff_norm_sub_tendsto_zero.mp hc_tendsto
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [hnorm.eventually (gt_mem_nhds hε)] with n (hn : ‖c n - √δ‖ < ε)
      have hemp : {ω : Ω | ε ≤ ‖c n - √δ‖} = ∅ :=
        Set.eq_empty_of_forall_notMem fun _ hge ↦ hn.not_ge hge
      exact (congrArg P hemp).trans measure_empty |>.symm
    have hslutsky := hclt_m.continuous_comp_prodMk_of_tendstoInMeasure_const
      continuous_mul hc_inMeas (fun _ ↦ aemeasurable_const)
    have hprod_eq : (fun (n : ℕ) ω ↦ W (m n) ω * c n) =
        fun (n : ℕ) ω ↦ (√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (m n), X i ω := by
      ext n ω
      by_cases hm0 : m n = 0
      · simp [W, hm0]
      · have hsq : √(m n : ℝ) ≠ 0 :=
          (Real.sqrt_pos.mpr (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hm0))).ne'
        dsimp only [W, c]
        field_simp [hsq]
    rw [hprod_eq] at hslutsky
    have hcf := hslutsky.tendsto_charFun η
    have hrhs_eq : charFun ((gaussianReal 0 v).map (fun x : ℝ ↦ id x * √δ)) η =
        Complex.exp (-(((v : ℝ) * δ * η ^ 2 : ℝ) : ℂ) / 2) := by
      rw [show (fun x : ℝ ↦ id x * √δ) = (√δ * ·) from funext fun x ↦ mul_comm x √δ,
        charFun_map_mul, charFun_gaussianReal]
      have hsq : (v : ℝ) * (√δ * η) ^ 2 = (v : ℝ) * δ * η ^ 2 := by
        rw [mul_pow, Real.sq_sqrt hδ_nonneg]; ring
      simp only [Complex.ofReal_zero, mul_zero, zero_mul, zero_sub]
      rw [← Complex.ofReal_pow, ← Complex.ofReal_mul, hsq, neg_div]
    rw [hrhs_eq] at hcf
    exact hcf.congr fun n ↦ charFun_mul_sum_range hindep hident (√(n : ℝ))⁻¹ η (m n)

private lemma tendstoInDistribution_fddDiscreteVec {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {X : ℕ → Ω → ℝ} (hindep : iIndepFun X P)
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P) (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0)
    (J : Finset unitInterval) :
    TendstoInDistribution (fun n ↦ fddDiscreteVec J n X) atTop (toLp 2)
      (fun _ ↦ P) (wienerFDD Var[X 0; P].toNNReal J) := by
  let v : ℝ≥0 := Var[X 0; P].toNNReal
  have hX_meas (j : ℕ) : AEMeasurable (X j) P := (hident j).aemeasurable_fst
  refine TendstoInDistribution.of_tendsto_charFun
    (fun n ↦ aemeasurable_fddDiscreteVec hX_meas J n) (by fun_prop) fun ξ ↦ ?_
  rw [charFun_map_toLp_wienerFDD v J ξ]
  let e : Fin J.card ≃o J := J.orderIsoOfFin rfl
  let η (ℓ : Fin J.card) : ℝ :=
    ∑ q ∈ Finset.univ.filter (fun q : Fin J.card ↦ ℓ ≤ q), ξ.ofLp (e q)
  let δ (ℓ : Fin J.card) : ℝ := fddExtNode J ℓ.succ - fddExtNode J ℓ.castSucc
  have hprod_lim :
      Tendsto
        (fun n : ℕ ↦ ∏ ℓ : Fin J.card,
          (charFun (P.map (X 0)) ((√(n : ℝ))⁻¹ * η ℓ)) ^
            (fddFloorIdx J n ℓ.succ - fddFloorIdx J n ℓ.castSucc))
        atTop
        (𝓝 (∏ ℓ : Fin J.card, Complex.exp (-(((v : ℝ) * δ ℓ * η ℓ ^ 2 : ℝ) : ℂ) / 2))) := by
    refine tendsto_finsetProd Finset.univ fun ℓ _ ↦ ?_
    exact tendsto_charFun_pow_sub_floor hindep hident hL2 hmean
      (fddExtNode_nonneg J ℓ.castSucc) (monotone_fddExtNode J ℓ.castSucc_le_succ) (η ℓ)
  have hlim_eq :
      (∏ ℓ : Fin J.card, Complex.exp (-(((v : ℝ) * δ ℓ * η ℓ ^ 2 : ℝ) : ℂ) / 2)) =
        Complex.exp (-(((v : ℝ) * ∑ s : J, ∑ t : J,
          ξ.ofLp s * ξ.ofLp t * min (s : ℝ) (t : ℝ) : ℝ) : ℂ) / 2) := by
    rw [← Complex.exp_sum, ← sum_sub_fddExtNode_mul_sq_eq_sum_min J ξ]
    congr 1
    rw [Finset.mul_sum, Complex.ofReal_sum, neg_div, Finset.sum_div, ← Finset.sum_neg_distrib]
    exact Finset.sum_congr rfl fun ℓ _ ↦ by
      dsimp only [δ, η, e]
      simp only [Complex.ofReal_mul]
      ring
  rw [hlim_eq] at hprod_lim
  exact hprod_lim.congr fun n ↦ (charFun_map_fddDiscreteVec hindep hident J n ξ).symm

/-- **Finite-dimensional weak convergence of normalized broken-line walks.**
For mutually independent, identically distributed real random variables `X : ℕ → Ω → ℝ` with
`MemLp (X 0) 2 P` and `P[X 0] = 0`, the finite-dimensional marginal laws
`P.map (ContinuousMap.evalFinset J ∘ donskerWalk n X)` converge weakly in
`ProbabilityMeasure (J → ℝ)` to `wienerFDD Var[X 0; P].toNNReal J` as `n → ∞`. -/
theorem tendsto_map_evalFinset_donskerWalk
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {X : ℕ → Ω → ℝ} (hindep : iIndepFun X P)
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0)
    (J : Finset unitInterval) :
    Tendsto (β := ProbabilityMeasure (J → ℝ))
      (fun n : ℕ ↦ ⟨P.map (ContinuousMap.evalFinset J ∘ donskerWalk n X), inferInstance⟩)
      atTop (𝓝 ⟨wienerFDD Var[X 0; P].toNNReal J, inferInstance⟩) := by
  have hX_meas (j : ℕ) : AEMeasurable (X j) P := (hident j).aemeasurable_fst
  let Y_E (n : ℕ) (ω : Ω) : EuclideanSpace ℝ J :=
    toLp 2 (ContinuousMap.evalFinset J (donskerWalk n X ω))
  have hYE_meas (n : ℕ) : AEMeasurable (Y_E n) P :=
    (PiLp.continuous_toLp 2 _).measurable.comp_aemeasurable
      (aemeasurable_evalFinset_comp_donskerWalk hX_meas J)
  have hYE_dist : TendstoInDistribution Y_E atTop (toLp 2)
      (fun _ ↦ P) (wienerFDD Var[X 0; P].toNNReal J) :=
    tendstoInDistribution_of_tendstoInMeasure_sub Y_E (toLp 2)
      (tendstoInDistribution_fddDiscreteVec hindep hident hL2 hmean J)
      (tendstoInMeasure_toLp_evalFinset_donskerWalk_sub_fddDiscreteVec hident hL2 J)
      hYE_meas
  have hpi := (hYE_dist.continuous_comp (PiLp.continuous_ofLp 2 (fun _ : J ↦ ℝ))).tendsto
  have htarget : (⟨(wienerFDD Var[X 0; P].toNNReal J).map (ofLp ∘ toLp 2), inferInstance⟩ :
      ProbabilityMeasure (J → ℝ)) = ⟨wienerFDD Var[X 0; P].toNNReal J, inferInstance⟩ :=
    Subtype.ext Measure.map_id
  rwa [htarget] at hpi

/-- Explicit variance-parameter form of `tendsto_map_evalFinset_donskerWalk`: when
`Var[X 0; P] = v` for `v : ℝ≥0`, the finite-dimensional marginal laws converge weakly to
`wienerFDD v J`. -/
theorem tendsto_map_evalFinset_donskerWalk_of_variance
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {X : ℕ → Ω → ℝ} (hindep : iIndepFun X P)
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0)
    {v : ℝ≥0} (hv : Var[X 0; P] = v) (J : Finset unitInterval) :
    Tendsto (β := ProbabilityMeasure (J → ℝ))
      (fun n : ℕ ↦ ⟨P.map (ContinuousMap.evalFinset J ∘ donskerWalk n X), inferInstance⟩)
      atTop (𝓝 ⟨wienerFDD v J, inferInstance⟩) := by
  have hv_nn : Var[X 0; P].toNNReal = v := by rw [hv, Real.toNNReal_coe]
  simpa only [hv_nn] using tendsto_map_evalFinset_donskerWalk hindep hident hL2 hmean J

/-- `TendstoInDistribution` form of finite-dimensional Donsker convergence: for any random vector
`Y : Ω' → J → ℝ` with `HasLaw Y (wienerFDD v J) P'` and `Var[X 0; P] = v`,
`ContinuousMap.evalFinset J ∘ donskerWalk n X` converges in distribution to `Y`. -/
theorem tendstoInDistribution_evalFinset_donskerWalk
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {X : ℕ → Ω → ℝ} {v : ℝ≥0} {J : Finset unitInterval} {Y : Ω' → J → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) (hv : Var[X 0; P] = v)
    (hY : HasLaw Y (wienerFDD v J) P') :
    TendstoInDistribution (fun n ↦ ContinuousMap.evalFinset J ∘ donskerWalk n X)
      atTop Y (fun _ ↦ P) P' where
  forall_aemeasurable _ :=
    aemeasurable_evalFinset_comp_donskerWalk (fun j ↦ (hident j).aemeasurable_fst) J
  aemeasurable_limit := hY.aemeasurable
  tendsto := by
    have hlim := tendsto_map_evalFinset_donskerWalk_of_variance hindep hident hL2 hmean hv J
    have hlim_eq : (⟨P'.map Y, inferInstance⟩ : ProbabilityMeasure (J → ℝ)) =
        ⟨wienerFDD v J, inferInstance⟩ :=
      Subtype.ext hY.map_eq
    rwa [hlim_eq]

end FDDConvergence

/-! ### Domain-authentic non-vacuity witness -/

section Witnesses

/-- **Non-vacuity witness on the nontrivial product space `ℕ → ℝ`.**
Standard Gaussian i.i.d. coordinates `X k ω = ω k` under
`Measure.infinitePi (fun _ : ℕ ↦ gaussianReal 0 1)` satisfy all hypotheses of
`tendsto_map_evalFinset_donskerWalk_of_variance` with unit variance and non-degenerate limit law
`wienerFDD 1 {1} ≠ Measure.dirac 0`, while the deterministic sequence `x 0 = 2`, `x k = -3`
(`k ≥ 1`) exhibits distinct non-zero broken-line extrema at `n = 2`. -/
theorem exists_iid_tendsto_evalFinset_donskerWalk_and_brokenLine_extrema :
    Nontrivial (ℕ → ℝ) ∧
      (∃ (P : Measure (ℕ → ℝ)) (_ : IsProbabilityMeasure P) (X : ℕ → (ℕ → ℝ) → ℝ),
        iIndepFun X P ∧ (∀ k, IdentDistrib (X k) (X 0) P P) ∧
          MemLp (X 0) 2 P ∧ P[X 0] = 0 ∧ Var[X 0; P] = 1 ∧
          wienerFDD 1 ({1} : Finset unitInterval) ≠ Measure.dirac 0 ∧
          ∀ J : Finset unitInterval,
            Tendsto (β := ProbabilityMeasure (J → ℝ))
              (fun n : ℕ ↦ ⟨P.map (ContinuousMap.evalFinset J ∘ donskerWalk n X), inferInstance⟩)
              atTop (𝓝 ⟨wienerFDD 1 J, inferInstance⟩)) ∧
      (∃ x : ℕ → ℝ,
        (brokenLine 2 x).supVal = 2 ∧ (brokenLine 2 x).infVal = -1 ∧
          (brokenLine 2 x).oscVal = 3 ∧ ‖brokenLine 2 x‖ = 2) := by
  refine ⟨inferInstance, ?_, ?_⟩
  · let μ : Measure ℝ := gaussianReal 0 1
    let P : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ μ
    let X (k : ℕ) (ω : ℕ → ℝ) : ℝ := ω k
    have hmp (k : ℕ) : MeasurePreserving (X k) P μ :=
      measurePreserving_eval_infinitePi (fun _ : ℕ ↦ μ) k
    have hindep : iIndepFun X P := TauCeti.Probability.iIndepFun_eval_infinitePi fun _ : ℕ ↦ μ
    have hident (k : ℕ) : IdentDistrib (X k) (X 0) P P := μ.identDistrib_eval_infinitePi k 0
    have hL2 : MemLp (X 0) 2 P :=
      (memLp_id_gaussianReal (μ := 0) (v := 1) 2).comp_measurePreserving (hmp 0)
    have hmean : P[X 0] = 0 := by
      have hmap : ∫ x, x ∂P.map (X 0) = P[X 0] :=
        integral_map (measurable_pi_apply 0).aemeasurable measurable_id'.aestronglyMeasurable
      rw [← hmap, (hmp 0).map_eq]
      exact integral_id_gaussianReal
    have hvar : Var[X 0; P] = ((1 : ℝ≥0) : ℝ) := by
      have h := (hmp 0).variance_fun_comp (f := id) measurable_id'.aemeasurable
      simpa only [id_eq, μ, variance_id_gaussianReal, NNReal.coe_one] using h
    refine ⟨P, inferInstance, X, hindep, hident, hL2, hmean, by simpa using hvar,
      exists_wienerFDD_ne_dirac_and_integral_brokenLine_pos.1, fun J ↦ ?_⟩
    exact tendsto_map_evalFinset_donskerWalk_of_variance hindep hident hL2 hmean hvar J
  · let x : ℕ → ℝ := fun k ↦ if k = 0 then 2 else -3
    refine ⟨x, ?_⟩
    have hn : 1 ≤ 2 := by decide
    let S (k : ℕ) : ℝ := ∑ j ∈ Finset.range k, x j
    have hsup : (Finset.range (2 + 1)).sup' Finset.nonempty_range_add_one S = 2 := by
      refine le_antisymm (Finset.sup'_le _ _ fun k hk ↦ ?_) ?_
      · rcases Finset.mem_range.mp hk with hklt
        interval_cases k <;> norm_num [S, x, Finset.sum_range_succ]
      · have hmem : 1 ∈ Finset.range (2 + 1) := by decide
        have h1 : S 1 = 2 := by norm_num [S, x]
        exact h1 ▸ Finset.le_sup' S hmem
    have hinf : (Finset.range (2 + 1)).inf' Finset.nonempty_range_add_one S = -1 := by
      refine le_antisymm ?_ (Finset.le_inf' _ _ fun k hk ↦ ?_)
      · have hmem : 2 ∈ Finset.range (2 + 1) := by decide
        have h2 : S 2 = -1 := by norm_num [S, x, Finset.sum_range_succ]
        exact h2 ▸ Finset.inf'_le S hmem
      · rcases Finset.mem_range.mp hk with hklt
        interval_cases k <;> norm_num [S, x, Finset.sum_range_succ]
    have hnorm :
        (Finset.range (2 + 1)).sup' Finset.nonempty_range_add_one (fun k ↦ |S k|) = 2 := by
      refine le_antisymm (Finset.sup'_le _ _ fun k hk ↦ ?_) ?_
      · rcases Finset.mem_range.mp hk with hklt
        interval_cases k <;> norm_num [S, x, Finset.sum_range_succ]
      · have hmem : 1 ∈ Finset.range (2 + 1) := by decide
        have h1 : |S 1| = 2 := by norm_num [S, x]
        exact h1 ▸ Finset.le_sup' (fun k ↦ |S k|) hmem
    rw [supVal_brokenLine hn, infVal_brokenLine hn, oscVal_brokenLine hn,
      norm_brokenLine_eq_sup'_abs hn]
    change (Finset.range (2 + 1)).sup' Finset.nonempty_range_add_one S = 2 ∧
      (Finset.range (2 + 1)).inf' Finset.nonempty_range_add_one S = -1 ∧
      (Finset.range (2 + 1)).sup' Finset.nonempty_range_add_one S -
        (Finset.range (2 + 1)).inf' Finset.nonempty_range_add_one S = 3 ∧
      (Finset.range (2 + 1)).sup' Finset.nonempty_range_add_one (fun k ↦ |S k|) = 2
    rw [hsup, hinf, hnorm]
    norm_num

end Witnesses

end ProbabilityTheory
