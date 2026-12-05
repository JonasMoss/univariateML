module

public import PaperLib.Probability.FunctionalLimit.MartingaleFCLT.Basic

import PaperLib.Probability.CentralLimitTheorem.MartingaleLindeberg
import PaperLib.Probability.CentralLimitTheorem.MultivariateDelta
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic

/-!
# Finite-Dimensional Multivariate Gaussian Convergence for Rescaled Martingales

Proves finite-dimensional convergence
(`PaperLib.ProbabilityTheory.tendstoInDistribution_evalFinset_rescaledMartingale`) of
`rescaledMartingalePath (V n) M τ` to any centered Gaussian process `G` with covariance
`E[G_s a * G_t b] = Vlim (min s t) a b` under Touati's hypotheses (H1) and (H2), via the
Cramér–Wold device and the univariate conditional Lindeberg martingale difference array CLT.

## Main declarations

* `PaperLib.ProbabilityTheory.tendstoInDistribution_evalFinset_rescaledMartingale`: convergence in
  distribution of all finite-dimensional marginals of `rescaledMartingalePath (V n) M τ` to `G`.
-/

public section

open Filter MeasureTheory ProbabilityTheory Set TopologicalSpace
open scoped ENNReal Matrix Nat NNReal RealInnerProductSpace Topology

namespace PaperLib.ProbabilityTheory

section FDDHelpers

private lemma martingale_diff_coord_condExp_zero' {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {d : ℕ}
    {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hM_L2 : ∀ k, MemLp (fun ω ↦ M (k + 1) ω - M k ω) 2 P)
    (hM_mart : Martingale M ℱ P) (k : ℕ) (a : Fin d) :
    P[fun ω ↦ M (k + 1) ω a - M k ω a | ℱ k] =ᵐ[P] 0 := by
  let proj : EuclideanSpace ℝ (Fin d) →L[ℝ] ℝ := EuclideanSpace.proj (𝕜 := ℝ) a
  have hp : P[fun ω ↦ proj (M (k + 1) ω - M k ω) | ℱ k] =ᵐ[P]
      fun ω ↦ proj (P[fun ω' ↦ M (k + 1) ω' - M k ω' | ℱ k] ω) :=
    (proj.comp_condExp_comm ((hM_L2 k).integrable one_le_two)).symm
  have hdiff_zero : P[fun ω' ↦ M (k + 1) ω' - M k ω' | ℱ k] =ᵐ[P] 0 := by
    have h1 := condExp_sub (hM_mart.integrable (k + 1)) (hM_mart.integrable k) (ℱ k)
    have hself : P[M k | ℱ k] = M k :=
      condExp_of_stronglyMeasurable (ℱ.le k) (hM_mart.stronglyAdapted k) (hM_mart.integrable k)
    have heq : (fun ω' ↦ M (k + 1) ω' - M k ω') = M (k + 1) - M k := rfl
    filter_upwards [h1, hM_mart.condExp_ae_eq (Nat.le_succ k)] with ω ha hm
    simp only [Pi.zero_apply]; rw [heq, ha]; simp only [Pi.sub_apply]; rw [hm, hself, sub_self]
  filter_upwards [hp, hdiff_zero] with ω h1 h2
  simpa [proj] using h1.trans (congrArg proj h2)

private lemma condExp_inner_mulVec_sq_eq {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} {ℱ : Filtration ℕ mΩ} {d : ℕ}
    {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hM_L2 : ∀ k, MemLp (fun ω ↦ M (k + 1) ω - M k ω) 2 P)
    (A : Matrix (Fin d) (Fin d) ℝ) (w : EuclideanSpace ℝ (Fin d)) (m₁ m₂ : ℕ) (hm : m₁ ≤ m₂) :
    ∀ᵐ ω ∂P,
      ∑ k ∈ Finset.Ico m₁ m₂,
        (P[fun ω' ↦ ⟪WithLp.toLp 2 (A.mulVec (M (k + 1) ω' - M k ω').ofLp), w⟫ ^ 2 | ℱ k]) ω =
          w.ofLp ⬝ᵥ (A * (predictableQuadVarMatrix M ℱ P m₂ ω -
            predictableQuadVarMatrix M ℱ P m₁ ω) * Aᵀ).mulVec w.ofLp := by
  have hterm (k : Fin m₂) : ∀ᵐ ω ∂P,
      (P[fun ω' ↦ ⟪WithLp.toLp 2 (A.mulVec (M (k.1 + 1) ω' - M k.1 ω').ofLp), w⟫ ^ 2 |
          ℱ k.1]) ω =
        ∑ a : Fin d, ∑ b : Fin d, w a * w b *
          (∑ i : Fin d, ∑ j : Fin d, A a i * A b j *
            (P[fun ω' ↦ (M (k.1 + 1) ω' i - M k.1 ω' i) *
              (M (k.1 + 1) ω' j - M k.1 ω' j) | ℱ k.1]) ω) := by
    let Y (a : Fin d) : Ω → ℝ := fun ω' ↦
      ∑ i : Fin d, A a i * (M (k.1 + 1) ω' i - M k.1 ω' i)
    have hY_mem (a : Fin d) : MemLp (Y a) 2 P :=
      memLp_finsetSum _ fun i _ ↦
        ((EuclideanSpace.proj (𝕜 := ℝ) i).comp_memLp' (hM_L2 k.1)).const_mul _
    have hprod_int (i j : Fin d) :
        Integrable (fun ω' ↦ (M (k.1 + 1) ω' i - M k.1 ω' i) *
          (M (k.1 + 1) ω' j - M k.1 ω' j)) P :=
      ((EuclideanSpace.proj (𝕜 := ℝ) i).comp_memLp' (hM_L2 k.1)).integrable_mul
        ((EuclideanSpace.proj (𝕜 := ℝ) j).comp_memLp' (hM_L2 k.1))
    have hprod_Y (a b : Fin d) :
        (fun ω' ↦ Y a ω' * Y b ω') =
          ∑ p : Fin d × Fin d, (A a p.1 * A b p.2) • fun ω' ↦
            (M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) * (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2) := by
      ext ω'
      simp only [Y, Finset.sum_apply, Pi.smul_apply, smul_eq_mul, Fintype.sum_prod_type]
      rw [Finset.sum_mul_sum]
      refine Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ ?_
      ring
    have hce_Y (a b : Fin d) :
        P[fun ω' ↦ Y a ω' * Y b ω' | ℱ k.1] =ᵐ[P] fun ω ↦ ∑ i : Fin d, ∑ j : Fin d,
          A a i * A b j * (P[fun ω' ↦ (M (k.1 + 1) ω' i - M k.1 ω' i) *
            (M (k.1 + 1) ω' j - M k.1 ω' j) | ℱ k.1]) ω := by
      have hsum := condExp_finsetSum (μ := P) (m := ℱ k.1) (s := Finset.univ)
        (f := fun p : Fin d × Fin d ↦ (A a p.1 * A b p.2) • fun ω' ↦
          (M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) * (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2))
        fun p _ ↦ (hprod_int p.1 p.2).const_mul _
      have hsm (p : Fin d × Fin d) :
          P[(A a p.1 * A b p.2) • fun ω' ↦ (M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) *
              (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2) | ℱ k.1] =ᵐ[P]
            fun ω ↦ A a p.1 * A b p.2 *
              (P[fun ω' ↦ (M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) *
                (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2) | ℱ k.1]) ω :=
        (condExp_smul (E := ℝ) (A a p.1 * A b p.2) _ (ℱ k.1)).mono fun ω hω ↦ by
          simpa only [Pi.smul_apply, smul_eq_mul] using hω
      filter_upwards [hsum, eventually_all.mpr hsm] with ω h1 h2
      rw [hprod_Y, h1, Finset.sum_apply, Fintype.sum_prod_type]
      exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ h2 (i, j)
    have hsq_eq :
        (fun ω' ↦ ⟪WithLp.toLp 2 (A.mulVec (M (k.1 + 1) ω' - M k.1 ω').ofLp), w⟫ ^ 2) =
          ∑ p : Fin d × Fin d, (w p.1 * w p.2) • fun ω' ↦ Y p.1 ω' * Y p.2 ω' := by
      ext ω'
      have hin : ⟪WithLp.toLp 2 (A.mulVec (M (k.1 + 1) ω' - M k.1 ω').ofLp), w⟫ =
          ∑ a : Fin d, w a * Y a ω' := by
        simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, Matrix.mulVec, dotProduct,
          Y, PiLp.sub_apply]
      rw [hin, sq, Finset.sum_mul_sum, Finset.sum_apply, Fintype.sum_prod_type]
      refine Finset.sum_congr rfl fun a _ ↦ Finset.sum_congr rfl fun b _ ↦ ?_
      simp only [Pi.smul_apply, smul_eq_mul]; ring
    have hsum_all := condExp_finsetSum (μ := P) (m := ℱ k.1) (s := Finset.univ)
      (f := fun p : Fin d × Fin d ↦ (w p.1 * w p.2) • fun ω' ↦ Y p.1 ω' * Y p.2 ω')
      fun p _ ↦ ((hY_mem p.1).integrable_mul (hY_mem p.2)).const_mul _
    have hsm_all (p : Fin d × Fin d) :
        P[(w p.1 * w p.2) • fun ω' ↦ Y p.1 ω' * Y p.2 ω' | ℱ k.1] =ᵐ[P]
          fun ω ↦ w p.1 * w p.2 * (P[fun ω' ↦ Y p.1 ω' * Y p.2 ω' | ℱ k.1]) ω :=
      (condExp_smul (E := ℝ) (w p.1 * w p.2) _ (ℱ k.1)).mono fun ω hω ↦ by
        simpa only [Pi.smul_apply, smul_eq_mul] using hω
    filter_upwards [hsum_all, eventually_all.mpr hsm_all,
      eventually_all.mpr fun p : Fin d × Fin d ↦ hce_Y p.1 p.2] with ω h1 h2 h3
    rw [hsq_eq, h1, Finset.sum_apply, Fintype.sum_prod_type]
    refine Finset.sum_congr rfl fun a _ ↦ Finset.sum_congr rfl fun b _ ↦ ?_
    rw [h2 (a, b), h3 (a, b)]
  filter_upwards [eventually_all.mpr hterm] with ω hω
  let c (k : ℕ) (i j : Fin d) : ℝ :=
    (P[fun ω' ↦ (M (k + 1) ω' i - M k ω' i) * (M (k + 1) ω' j - M k ω' j) | ℱ k]) ω
  have hsum_ω : ∑ k ∈ Finset.Ico m₁ m₂,
        (P[fun ω' ↦ ⟪WithLp.toLp 2 (A.mulVec (M (k + 1) ω' - M k ω').ofLp), w⟫ ^ 2 | ℱ k]) ω =
      ∑ k ∈ Finset.Ico m₁ m₂, ∑ a : Fin d, ∑ b : Fin d, w a * w b *
        (∑ i : Fin d, ∑ j : Fin d, A a i * A b j * c k i j) :=
    Finset.sum_congr rfl fun k hk ↦ hω ⟨k, (Finset.mem_Ico.mp hk).2⟩
  rw [hsum_ω]
  have hQ (a b : Fin d) :
      (A * (predictableQuadVarMatrix M ℱ P m₂ ω - predictableQuadVarMatrix M ℱ P m₁ ω) * Aᵀ) a b =
        ∑ k ∈ Finset.Ico m₁ m₂, ∑ i : Fin d, ∑ j : Fin d, A a i * A b j * c k i j := by
    have hdiff (i j : Fin d) :
        (predictableQuadVarMatrix M ℱ P m₂ ω - predictableQuadVarMatrix M ℱ P m₁ ω) i j =
          ∑ k ∈ Finset.Ico m₁ m₂, c k i j := by
      simp only [Matrix.sub_apply, predictableQuadVarMatrix_apply, c]
      exact (Finset.sum_Ico_eq_sub _ hm).symm
    simp only [Matrix.mul_apply, Matrix.transpose_apply, hdiff]
    have h_inner (i j : Fin d) :
        A a i * (∑ k ∈ Finset.Ico m₁ m₂, c k i j) * A b j =
          ∑ k ∈ Finset.Ico m₁ m₂, A a i * A b j * c k i j := by
      rw [Finset.mul_sum, Finset.sum_mul]
      exact Finset.sum_congr rfl fun k _ ↦ by ring
    have h_mid (j : Fin d) :
        (∑ i : Fin d, A a i * (∑ k ∈ Finset.Ico m₁ m₂, c k i j) * A b j) =
          ∑ k ∈ Finset.Ico m₁ m₂, ∑ i : Fin d, A a i * A b j * c k i j := by
      simp_rw [h_inner]; exact Finset.sum_comm
    calc (∑ j : Fin d, (∑ i : Fin d, A a i * (∑ k ∈ Finset.Ico m₁ m₂, c k i j)) * A b j)
        = ∑ j : Fin d, ∑ k ∈ Finset.Ico m₁ m₂, ∑ i : Fin d, A a i * A b j * c k i j := by
          refine Finset.sum_congr rfl fun j _ ↦ ?_
          rw [Finset.sum_mul, h_mid j]
      _ = ∑ k ∈ Finset.Ico m₁ m₂, ∑ j : Fin d, ∑ i : Fin d, A a i * A b j * c k i j :=
          Finset.sum_comm
      _ = ∑ k ∈ Finset.Ico m₁ m₂, ∑ i : Fin d, ∑ j : Fin d, A a i * A b j * c k i j :=
          Finset.sum_congr rfl fun k _ ↦ Finset.sum_comm
  have hterm_a (a : Fin d) :
      w.ofLp a * ∑ b : Fin d, (∑ k ∈ Finset.Ico m₁ m₂,
          ∑ i : Fin d, ∑ j : Fin d, A a i * A b j * c k i j) * w.ofLp b =
        ∑ k ∈ Finset.Ico m₁ m₂, ∑ b : Fin d, ∑ i : Fin d, ∑ j : Fin d,
          w a * w b * (A a i * A b j * c k i j) := by
    rw [Finset.mul_sum]
    have hb (b : Fin d) :
        w.ofLp a * ((∑ k ∈ Finset.Ico m₁ m₂,
            ∑ i : Fin d, ∑ j : Fin d, A a i * A b j * c k i j) * w.ofLp b) =
          ∑ k ∈ Finset.Ico m₁ m₂, ∑ i : Fin d, ∑ j : Fin d,
            w a * w b * (A a i * A b j * c k i j) := by
      rw [Finset.sum_mul, Finset.mul_sum]
      refine Finset.sum_congr rfl fun k _ ↦ ?_
      rw [Finset.sum_mul, Finset.mul_sum]
      refine Finset.sum_congr rfl fun i _ ↦ ?_
      rw [Finset.sum_mul, Finset.mul_sum]
      exact Finset.sum_congr rfl fun j _ ↦ by change w a * (_ * w b) = _; ring
    simp_rw [hb]
    exact Finset.sum_comm
  simp only [dotProduct, Matrix.mulVec, hQ]
  rw [Finset.sum_congr rfl fun a _ ↦ hterm_a a, Finset.sum_comm]
  refine Finset.sum_congr rfl fun k _ ↦ Finset.sum_congr rfl fun a _ ↦
    Finset.sum_congr rfl fun b _ ↦ ?_
  rw [Finset.mul_sum]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [Finset.mul_sum]

private lemma condExp_inner_mulVec_condExp_zero {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {d : ℕ}
    {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hM_L2 : ∀ k, MemLp (fun ω ↦ M (k + 1) ω - M k ω) 2 P)
    (hM_mart : Martingale M ℱ P) (A : Matrix (Fin d) (Fin d) ℝ) (w : EuclideanSpace ℝ (Fin d))
    (k : ℕ) :
    P[fun ω ↦ ⟪WithLp.toLp 2 (A.mulVec (M (k + 1) ω - M k ω).ofLp), w⟫ | ℱ k] =ᵐ[P] 0 := by
  let f (a : Fin d) : Ω → ℝ :=
    w a • fun ω ↦ ∑ i : Fin d, A a i * (M (k + 1) ω i - M k ω i)
  have heq : (fun ω ↦ ⟪WithLp.toLp 2 (A.mulVec (M (k + 1) ω - M k ω).ofLp), w⟫) =
      ∑ a : Fin d, f a := by
    ext ω; simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, Matrix.mulVec, dotProduct,
      Finset.sum_apply, Pi.smul_apply, smul_eq_mul, f, PiLp.sub_apply]
  have hf_int (a : Fin d) : Integrable (f a) P := by
    refine Integrable.const_mul (integrable_finsetSum _ fun i _ ↦ ?_) _
    exact (((EuclideanSpace.proj (𝕜 := ℝ) i).comp_memLp' (hM_L2 k)).integrable
      one_le_two).const_mul _
  have hsum := condExp_finsetSum (μ := P) (m := ℱ k) (s := Finset.univ) (f := f) fun a _ ↦ hf_int a
  have hsm (a : Fin d) : P[f a | ℱ k] =ᵐ[P] 0 := by
    let g (i : Fin d) : Ω → ℝ := A a i • fun ω ↦ M (k + 1) ω i - M k ω i
    have hg_int (i : Fin d) : Integrable (g i) P :=
      (((EuclideanSpace.proj (𝕜 := ℝ) i).comp_memLp' (hM_L2 k)).integrable
        one_le_two).const_mul _
    have hinner : P[fun ω ↦ ∑ i : Fin d, A a i * (M (k + 1) ω i - M k ω i) | ℱ k] =ᵐ[P] 0 := by
      have heq_g : (fun ω ↦ ∑ i : Fin d, A a i * (M (k + 1) ω i - M k ω i)) = ∑ i : Fin d, g i := by
        ext ω; simp [g]
      have hs := condExp_finsetSum (μ := P) (m := ℱ k) (s := Finset.univ) (f := g)
        fun i _ ↦ hg_int i
      have hsi (i : Fin d) : P[g i | ℱ k] =ᵐ[P] 0 :=
        (condExp_smul (E := ℝ) (A a i) _ (ℱ k)).trans
          ((martingale_diff_coord_condExp_zero' hM_L2 hM_mart k i).mono fun ω hω ↦ by
            simp only [Pi.smul_apply, smul_eq_mul, Pi.zero_apply] at hω ⊢; simp [hω])
      filter_upwards [hs, eventually_all.mpr hsi] with ω h1 h2
      rw [heq_g, h1, Finset.sum_apply]; exact Finset.sum_eq_zero fun i _ ↦ h2 i
    exact (condExp_smul (E := ℝ) (w a) _ (ℱ k)).trans
      (hinner.mono fun ω hω ↦ by simp only [Pi.zero_apply] at hω ⊢; simp [hω])
  filter_upwards [hsum, eventually_all.mpr hsm] with ω h1 h2
  rw [heq, h1, Finset.sum_apply]; exact Finset.sum_eq_zero fun a _ ↦ h2 a

private lemma tendsto_measureReal_abs_sub_ge_finsetSum {ι : Type*} {s : Finset ι}
    {Ω : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω} [IsProbabilityMeasure P]
    {X : ι → ℕ → Ω → ℝ} {c : ι → ℝ}
    (hX : ∀ i ∈ s, ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ P.real {ω | ε ≤ |X i n ω - c i|}) atTop (𝓝 0)) :
    ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ P.real {ω | ε ≤ |(∑ i ∈ s, X i n ω) - ∑ i ∈ s, c i|}) atTop (𝓝 0) := by
  classical
  induction s using Finset.induction with
  | empty =>
    intro ε hε; refine tendsto_const_nhds.congr fun n ↦ ?_
    rw [show {ω : Ω | ε ≤ |(∑ i ∈ (∅ : Finset ι), X i n ω) - ∑ i ∈ (∅ : Finset ι), c i|} = ∅ by
      ext ω; simp [not_le_of_gt hε], measureReal_empty]
  | insert a t hat ih =>
    intro ε hε
    have ha := hX a (Finset.mem_insert_self a t) (ε / 2) (half_pos hε)
    have ht := ih (fun i hi ↦ hX i (Finset.mem_insert_of_mem hi)) (ε / 2) (half_pos hε)
    refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ ?_) (by simpa using ha.add ht)
    refine (measureReal_mono fun ω hω ↦ ?_).trans (measureReal_union_le _ _)
    simp only [Set.mem_ofPred_eq, Finset.sum_insert hat] at hω
    simp only [Set.mem_union, Set.mem_ofPred_eq]
    by_contra hnot; push Not at hnot
    have htri : |(X a n ω + ∑ i ∈ t, X i n ω) - (c a + ∑ i ∈ t, c i)| ≤
        |X a n ω - c a| + |(∑ i ∈ t, X i n ω) - ∑ i ∈ t, c i| := by
      rw [show (X a n ω + ∑ i ∈ t, X i n ω) - (c a + ∑ i ∈ t, c i) =
        (X a n ω - c a) + ((∑ i ∈ t, X i n ω) - ∑ i ∈ t, c i) by ring]
      exact abs_add_le _ _
    linarith [hnot.1, hnot.2]

private lemma tendsto_measureReal_abs_sub_ge_const_mul {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} {X : ℕ → Ω → ℝ} {c α : ℝ}
    (hX : ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ P.real {ω | ε ≤ |X n ω - c|}) atTop (𝓝 0)) :
    ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ P.real {ω | ε ≤ |α * X n ω - α * c|}) atTop (𝓝 0) := by
  intro ε hε
  by_cases hα : α = 0
  · subst hα; refine tendsto_const_nhds.congr fun n ↦ ?_
    rw [show {ω : Ω | ε ≤ |(0 : ℝ) * X n ω - 0 * c|} = ∅ by ext ω; simp [not_le_of_gt hε],
      measureReal_empty]
  · have hα_pos : 0 < |α| := abs_pos.mpr hα
    refine (hX (ε / |α|) (div_pos hε hα_pos)).congr fun n ↦ ?_
    congr 1; ext ω; simp [← mul_sub, abs_mul, div_le_iff₀' hα_pos]

private lemma dotProduct_mulVec_sub_eq_sum {d : ℕ} (w : EuclideanSpace ℝ (Fin d))
    (B₁ B₀ : Matrix (Fin d) (Fin d) ℝ) :
    w.ofLp ⬝ᵥ (B₁ - B₀).mulVec w.ofLp =
      ∑ p : Fin d × Fin d, (w p.1 * w p.2) * (B₁ p.1 p.2 - B₀ p.1 p.2) := by
  simp only [dotProduct, Matrix.mulVec, Matrix.sub_apply, Finset.mul_sum, Fintype.sum_prod_type]
  refine Finset.sum_congr rfl fun a _ ↦ Finset.sum_congr rfl fun b _ ↦ ?_
  ring

private lemma diffQ_entry_tendsto_zero {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {d : ℕ}
    {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    {V : ℕ → Matrix (Fin d) (Fin d) ℝ} {τ : ℝ≥0 → ℕ}
    {Vlim : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ}
    (hH1 : ∀ (t : ℝ≥0) (a b : Fin d) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ P.real {ω | ε ≤ |(V n * predictableQuadVarMatrix M ℱ P
        (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) a b - Vlim t a b|}) atTop (𝓝 0))
    (s t : ℝ≥0) (a b : Fin d) (ε₁ : ℝ) (hε₁ : 0 < ε₁) :
    Tendsto (fun n ↦ P.real {ω | ε₁ ≤
      |(V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) a b -
        (V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ) a b -
        (Vlim t a b - Vlim s a b)|}) atTop (𝓝 0) := by
  have h1 := hH1 t a b (ε₁ / 2) (half_pos hε₁)
  have h0 := hH1 s a b (ε₁ / 2) (half_pos hε₁)
  refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ ?_)
    (by simpa only [add_zero] using h1.add h0)
  refine (measureReal_mono fun ω hω ↦ ?_).trans (measureReal_union_le _ _)
  simp only [Set.mem_union, Set.mem_ofPred_eq] at hω ⊢
  by_contra hnot; push Not at hnot
  have htri := abs_sub
    ((V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) a b - Vlim t a b)
    ((V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ) a b - Vlim s a b)
  have heq_sub :
      ((V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) a b - Vlim t a b) -
        ((V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ) a b - Vlim s a b) =
      (V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) a b -
        (V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ) a b -
        (Vlim t a b - Vlim s a b) := by ring
  rw [heq_sub] at htri
  linarith [hnot.1, hnot.2]

private lemma tendsto_measureReal_diffQ_sub_diffV {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {d : ℕ}
    {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    {V : ℕ → Matrix (Fin d) (Fin d) ℝ} {τ : ℝ≥0 → ℕ}
    {Vlim : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ}
    (hH1 : ∀ (t : ℝ≥0) (a b : Fin d) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ P.real {ω | ε ≤ |(V n * predictableQuadVarMatrix M ℱ P
        (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) a b - Vlim t a b|}) atTop (𝓝 0))
    (s t : ℝ≥0) (w : EuclideanSpace ℝ (Fin d)) :
    ∀ ε > 0, Tendsto (fun n ↦ P.real {ω | ε ≤
      |w.ofLp ⬝ᵥ (V n * (predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω -
        predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω) * (V n)ᵀ).mulVec w.ofLp -
        w.ofLp ⬝ᵥ (Vlim t - Vlim s).mulVec w.ofLp|}) atTop (𝓝 0) := by
  have hsum_main := tendsto_measureReal_abs_sub_ge_finsetSum (s := Finset.univ)
    (X := fun (p : Fin d × Fin d) n ω ↦ (w p.1 * w p.2) *
      ((V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) p.1 p.2 -
        (V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ) p.1 p.2))
    (c := fun p ↦ (w p.1 * w p.2) * (Vlim t p.1 p.2 - Vlim s p.1 p.2))
    (fun p _ ↦ tendsto_measureReal_abs_sub_ge_const_mul (diffQ_entry_tendsto_zero hH1 s t p.1 p.2))
  intro ε hε
  refine (hsum_main ε hε).congr fun n ↦ measureReal_congr (.of_forall fun ω ↦ ?_)
  have hQdiff : V n * (predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω -
        predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω) * (V n)ᵀ =
      V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ -
        V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ := by
    rw [Matrix.mul_sub, Matrix.sub_mul]
  simp only [Set.mem_ofPred_eq]
  rw [hQdiff, dotProduct_mulVec_sub_eq_sum, dotProduct_mulVec_sub_eq_sum]

end FDDHelpers

/-! ### 1. Finite-Dimensional Convergence to Centered Gaussian Process -/

section FDDConvergence

/-- **Finite-dimensional convergence** of `rescaledMartingalePath (V n) M τ` to a centered Gaussian
process `G` with covariance `E[G_s a * G_t b] = Vlim (min s t) a b`. -/
theorem tendstoInDistribution_evalFinset_rescaledMartingale
    {Ω Ω' : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω} [IsProbabilityMeasure P]
    {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P']
    {ℱ : Filtration ℕ mΩ} {d : ℕ}
    {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)} (hM_meas : ∀ k, Measurable (M k))
    (hM_L2 : ∀ k, MemLp (fun ω ↦ M (k + 1) ω - M k ω) 2 P)
    (hM_mart : Martingale M ℱ P) (hM0 : M 0 = 0)
    {V : ℕ → Matrix (Fin d) (Fin d) ℝ} {τ : ℝ≥0 → ℕ}
    (hτ0 : τ 0 = 0) (hτ_mono : Monotone τ)
    (hτ_rc : ∀ t : ℝ≥0, ∀ᶠ s in 𝓝[>] t, τ s = τ t)
    {Vlim : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ}
    (hH1 : ∀ (t : ℝ≥0) (a b : Fin d) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ P.real {ω | ε ≤ |(V n * predictableQuadVarMatrix M ℱ P
        (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) a b - Vlim t a b|}) atTop (𝓝 0))
    (hH2 : ∀ (t : ℝ≥0) (ε : ℝ), 0 < ε → ∀ δ : ℝ, 0 < δ →
      Tendsto (fun n ↦ P.real {ω | δ ≤ condLindebergSum M ℱ P (V n)
        (τ ((n : ℝ≥0) * t)) ε ω}) atTop (𝓝 0))
    {G : Ω' → C(ℝ≥0, EuclideanSpace ℝ (Fin d))}
    (hG_meas : Measurable G)
    (hG_gauss : IsGaussianProcess (fun t ω' ↦ G ω' t) P')
    (hG_mean : ∀ t : ℝ≥0, ∫ ω', G ω' t ∂P' = 0)
    (hG_cov : ∀ (s t : ℝ≥0) (a b : Fin d), s ≤ t →
      ∫ ω', G ω' s a * G ω' t b ∂P' = Vlim s a b)
    (I : Finset ℝ≥0) :
    TendstoInDistribution
      (fun n ω ↦ fun t : I ↦ rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω t.1)
      atTop (fun ω' ↦ fun t : I ↦ G ω' t.1) (fun _ ↦ P) P' := by
  classical
  let eI : EuclideanSpace ℝ (I × Fin d) ≃L[ℝ] (I → EuclideanSpace ℝ (Fin d)) :=
    { toFun := fun v t ↦ WithLp.toLp 2 (fun a ↦ v (t, a))
      invFun := fun f ↦ WithLp.toLp 2 (fun p : I × Fin d ↦ f p.1 p.2)
      left_inv := fun v ↦ by ext ⟨t, a⟩; simp
      right_inv := fun f ↦ by ext t a; simp
      map_add' := fun u v ↦ by ext t a; simp
      map_smul' := fun c u ↦ by ext t a; simp
      continuous_toFun := continuous_pi fun t ↦
        (PiLp.continuous_toLp 2 _).comp (continuous_pi fun a ↦ PiLp.continuous_apply _ _ (t, a))
      continuous_invFun := (PiLp.continuous_toLp 2 _).comp
        (continuous_pi fun p ↦ (PiLp.continuous_apply _ _ p.2).comp (continuous_apply p.1)) }
  let Zn (n : ℕ) (ω : Ω) : EuclideanSpace ℝ (I × Fin d) :=
    eI.symm (fun t : I ↦ rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω t.1)
  let Zlim (ω' : Ω') : EuclideanSpace ℝ (I × Fin d) := eI.symm (fun t : I ↦ G ω' t.1)
  have hZn_meas (n : ℕ) : Measurable (Zn n) := by
    refine eI.symm.continuous.measurable.comp (measurable_pi_iff.mpr fun t ↦ ?_)
    change Measurable (fun ω ↦ Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ) (V n)
      (M (τ ((n : ℝ≥0) * t.1)) ω))
    exact (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ) (V n)).continuous.measurable.comp
      (hM_meas (τ ((n : ℝ≥0) * t.1)))
  have hZlim_meas : Measurable Zlim := by
    refine eI.symm.continuous.measurable.comp (measurable_pi_iff.mpr fun t ↦ ?_)
    exact (continuous_eval_const t.1).measurable.comp hG_meas
  have hZlim_gauss : HasGaussianLaw Zlim P' := by
    have hcomp : Zlim = eI.symm ∘ fun ω' ↦ I.restrict (fun t ↦ G ω' t) := rfl
    rw [hcomp]
    exact (hG_gauss.hasGaussianLaw I).map eI.symm.toContinuousLinearMap
  suffices h_vec : TendstoInDistribution Zn atTop Zlim (fun _ ↦ P) P' by
    have h := h_vec.continuous_comp eI.continuous
    have hL (n : ℕ) : (⇑eI ∘ Zn n) =
        fun ω (t : I) ↦ rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω t.1 := by
      ext ω t a; simp [Zn]
    have hR : (⇑eI ∘ Zlim) = fun ω' (t : I) ↦ G ω' t.1 := by
      ext ω' t a; simp [Zlim]
    simp_rw [hL, hR] at h
    exact h
  rw [MeasureTheory.tendstoInDistribution_iff_forall_inner
    (fun n ↦ (hZn_meas n).aemeasurable) hZlim_meas.aemeasurable]
  intro u
  have hZu_gauss : HasGaussianLaw (fun ω' ↦ ⟪Zlim ω', u⟫) P' :=
    (hZlim_gauss.map (innerSL ℝ u)).congr (.of_forall fun ω' ↦ by
      simp [real_inner_comm])
  have hZu_mean : ∫ ω', ⟪Zlim ω', u⟫ ∂P' = 0 := by
    have h_int (t : I) (a : Fin d) : Integrable (fun ω' ↦ G ω' t.1 a) P' :=
      (EuclideanSpace.proj (𝕜 := ℝ) a).integrable_comp
        ((hG_gauss.hasGaussianLaw_eval t.1).integrable)
    have h_coord (t : I) (a : Fin d) : ∫ ω', G ω' t.1 a ∂P' = 0 := by
      have hcomm := (EuclideanSpace.proj (𝕜 := ℝ) a).integral_comp_comm
        (hG_gauss.hasGaussianLaw_eval t.1).integrable
      change ∫ ω', (EuclideanSpace.proj (𝕜 := ℝ) a) (G ω' t.1) ∂P' = 0
      rw [hcomm, hG_mean t.1, map_zero]
    have hpt (ω' : Ω') : ⟪Zlim ω', u⟫ = ∑ p : I × Fin d, u p * G ω' p.1.1 p.2 := by
      simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial]
      refine Finset.sum_congr rfl fun p _ ↦ ?_
      change u p * ((eI.symm (fun t : I ↦ G ω' t.1)).ofLp p) = _
      have hval : (eI.symm (fun t : I ↦ G ω' t.1)).ofLp p = G ω' p.1.1 p.2 := rfl
      rw [hval, mul_comm]
    simp_rw [hpt]
    rw [integral_finsetSum Finset.univ fun p _ ↦ (h_int p.1 p.2).const_mul (u p)]
    exact Finset.sum_eq_zero fun p _ ↦ by
      rw [integral_const_mul, h_coord p.1 p.2, mul_zero]
  let vu : ℝ≥0 := ⟨Var[fun ω' ↦ ⟪Zlim ω', u⟫; P'], variance_nonneg _ _⟩
  have hZu_law : HasLaw (fun ω' ↦ ⟪Zlim ω', u⟫) (gaussianReal 0 vu) P' := by
    have h := hZu_gauss.map_eq_gaussianReal
    rw [hZu_mean] at h
    have hvu : vu = Var[fun ω' ↦ ⟪Zlim ω', u⟫; P'].toNNReal := by
      apply NNReal.coe_injective
      rw [Real.coe_toNNReal _ (variance_nonneg _ _)]
      rfl
    exact ⟨hZu_gauss.aemeasurable, hvu ▸ h⟩
  rcases eq_or_ne I ∅ with rfl | hI_ne
  · have hZn0 (n : ℕ) (ω : Ω) : ⟪Zn n ω, u⟫ = 0 := by
      simp only [PiLp.inner_apply]
      exact Finset.sum_eq_zero fun p _ ↦ False.elim (Finset.notMem_empty _ p.1.2)
    have hZlim0 (ω' : Ω') : ⟪Zlim ω', u⟫ = 0 := by
      simp only [PiLp.inner_apply]
      exact Finset.sum_eq_zero fun p _ ↦ False.elim (Finset.notMem_empty _ p.1.2)
    simp_rw [hZn0, hZlim0]
    exact ⟨fun _ ↦ aemeasurable_const, aemeasurable_const, by
      simp only [Measure.map_const, measure_univ, one_smul]; exact tendsto_const_nhds⟩
  have hI_nonempty : I.Nonempty := Finset.nonempty_iff_ne_empty.mpr hI_ne
  let m : ℕ := I.card
  have hm_pos : 0 < m := Finset.card_pos.mpr hI_nonempty
  let e : Fin m ≃o I := I.orderIsoOfFin rfl
  let tNode : Fin (m + 1) → ℝ≥0 := Fin.cases 0 (fun ℓ ↦ (e ℓ).1)
  have htNode_mono : Monotone tNode := fun i j ↦
    Fin.cases (fun _ ↦ zero_le) (fun ℓ₁ ↦ Fin.cases
      (fun h ↦ (Fin.not_lt_zero _ (Fin.lt_of_lt_of_le (Fin.succ_pos ℓ₁) h)).elim)
      (fun ℓ₂ h ↦ Subtype.coe_le_coe.mpr (e.monotone (Fin.succ_le_succ_iff.mp h))) j) i
  let u_vec (t : I) : EuclideanSpace ℝ (Fin d) := WithLp.toLp 2 (fun a ↦ u (t, a))
  let w_block (ℓ : Fin m) : EuclideanSpace ℝ (Fin d) :=
    ∑ q ∈ Finset.univ.filter (fun q : Fin m ↦ ℓ ≤ q), u_vec (e q)
  have hV_cov_symm (s : ℝ≥0) (a b : Fin d) : Vlim s a b = Vlim s b a := by
    rw [← hG_cov s s a b le_rfl, ← hG_cov s s b a le_rfl]
    exact integral_congr_ae (.of_forall fun ω' ↦ mul_comm _ _)
  have hV_cov_min (s t : ℝ≥0) (a b : Fin d) :
      ∫ ω', G ω' s a * G ω' t b ∂P' = Vlim (min s t) a b := by
    rcases le_total s t with hst | hts
    · rw [min_eq_left hst]; exact hG_cov s t a b hst
    · rw [min_eq_right hts, hV_cov_symm]
      rw [← hG_cov t s b a hts]
      exact integral_congr_ae (.of_forall fun ω' ↦ mul_comm _ _)
  have hvu_eq : (vu : ℝ) = ∑ ℓ : Fin m, (w_block ℓ).ofLp ⬝ᵥ
      (Vlim (tNode ℓ.succ) - Vlim (tNode ℓ.castSucc)).mulVec (w_block ℓ).ofLp := by
    change Var[fun ω' ↦ ⟪Zlim ω', u⟫; P'] = _
    rw [variance_eq_sub hZu_gauss.memLp_two, hZu_mean]
    simp only [ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow, sub_zero]
    have h_int_prod (p q : I × Fin d) :
        Integrable (fun ω' ↦ (u p * G ω' p.1.1 p.2) * (u q * G ω' q.1.1 q.2)) P' := by
      have hp : MemLp (fun ω' ↦ G ω' p.1.1 p.2) 2 P' :=
        (EuclideanSpace.proj (𝕜 := ℝ) p.2).comp_memLp'
          (hG_gauss.hasGaussianLaw_eval p.1.1).memLp_two
      have hq : MemLp (fun ω' ↦ G ω' q.1.1 q.2) 2 P' :=
        (EuclideanSpace.proj (𝕜 := ℝ) q.2).comp_memLp'
          (hG_gauss.hasGaussianLaw_eval q.1.1).memLp_two
      exact ((hp.const_mul (u p)).integrable_mul (hq.const_mul (u q)))
    have hsq_pt (ω' : Ω') : ((fun ω' ↦ ⟪Zlim ω', u⟫) ^ 2) ω' =
        ∑ p : I × Fin d, ∑ q : I × Fin d, u p * G ω' p.1.1 p.2 * (u q * G ω' q.1.1 q.2) := by
      have h1 : ⟪Zlim ω', u⟫ = ∑ p : I × Fin d, u p * G ω' p.1.1 p.2 := by
        simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial]
        refine Finset.sum_congr rfl fun p _ ↦ ?_
        change u p * ((eI.symm (fun t : I ↦ G ω' t.1)).ofLp p) = _
        have hval : (eI.symm (fun t : I ↦ G ω' t.1)).ofLp p = G ω' p.1.1 p.2 := rfl
        rw [hval, mul_comm]
      change ⟪Zlim ω', u⟫ ^ 2 = _
      rw [sq, h1, Finset.sum_mul_sum]
    simp_rw [hsq_pt]
    have hsum_int :
        (∫ ω', ∑ p : I × Fin d, ∑ q : I × Fin d,
            u p * G ω' p.1.1 p.2 * (u q * G ω' q.1.1 q.2) ∂P') =
          ∑ p : I × Fin d, ∑ q : I × Fin d,
            ∫ ω', u p * G ω' p.1.1 p.2 * (u q * G ω' q.1.1 q.2) ∂P' := by
      rw [integral_finsetSum Finset.univ fun p _ ↦
        integrable_finsetSum Finset.univ fun q _ ↦ h_int_prod p q]
      exact Finset.sum_congr rfl fun p _ ↦
        integral_finsetSum Finset.univ fun q _ ↦ h_int_prod p q
    have hcov_sum :
        (∑ p : I × Fin d, ∑ q : I × Fin d,
          ∫ ω', u p * G ω' p.1.1 p.2 * (u q * G ω' q.1.1 q.2) ∂P') =
          ∑ t₁ : I, ∑ t₂ : I, ∑ a : Fin d, ∑ b : Fin d,
            u (t₁, a) * u (t₂, b) * Vlim (min t₁.1 t₂.1) a b := by
      have h_prod (p : I × Fin d) :
          (∑ q : I × Fin d, ∫ ω', u p * G ω' p.1.1 p.2 * (u q * G ω' q.1.1 q.2) ∂P') =
            ∑ t₂ : I, ∑ b : Fin d,
              ∫ ω', u p * G ω' p.1.1 p.2 * (u (t₂, b) * G ω' t₂.1 b) ∂P' :=
        Fintype.sum_prod_type _
      simp_rw [h_prod, Fintype.sum_prod_type]
      have hswap (t₁ : I) :
          (∑ a : Fin d, ∑ t₂ : I, ∑ b : Fin d,
            ∫ ω', u (t₁, a) * G ω' t₁.1 a * (u (t₂, b) * G ω' t₂.1 b) ∂P') =
          ∑ t₂ : I, ∑ a : Fin d, ∑ b : Fin d,
            ∫ ω', u (t₁, a) * G ω' t₁.1 a * (u (t₂, b) * G ω' t₂.1 b) ∂P' :=
        Finset.sum_comm
      rw [Finset.sum_congr rfl fun t₁ _ ↦ hswap t₁]
      refine Finset.sum_congr rfl fun t₁ _ ↦ Finset.sum_congr rfl fun t₂ _ ↦
        Finset.sum_congr rfl fun a _ ↦ Finset.sum_congr rfl fun b _ ↦ ?_
      have heq : (fun ω' ↦ u (t₁, a) * G ω' t₁.1 a * (u (t₂, b) * G ω' t₂.1 b)) =
          fun ω' ↦ (u (t₁, a) * u (t₂, b)) * (G ω' t₁.1 a * G ω' t₂.1 b) := by
        ext ω'; ring
      rw [heq, integral_const_mul, hV_cov_min]
    rw [hsum_int, hcov_sum]
    have hV0 : Vlim 0 = 0 := by
      ext a b
      refine eq_of_abs_sub_le_all fun ε hε ↦ ?_
      have h0 := hH1 0 a b (ε / 2) (half_pos hε)
      obtain ⟨n, hn⟩ := (h0.eventually (gt_mem_nhds (zero_lt_one : (0 : ℝ) < 1))).exists
      by_contra! hgt
      have hsub : Set.univ ⊆ {ω | ε / 2 ≤ |(V n * predictableQuadVarMatrix M ℱ P
          (τ ((n : ℝ≥0) * 0)) ω * (V n)ᵀ) a b - Vlim 0 a b|} := fun ω _ ↦ by
        simp only [Set.mem_ofPred_eq, mul_zero, hτ0, predictableQuadVarMatrix_zero,
          Matrix.zero_mul, Matrix.zero_mul, Matrix.zero_apply, zero_sub, abs_neg]
        simp only [Matrix.zero_apply, sub_zero] at hgt
        linarith
      have h1 : (1 : ℝ) ≤ P.real {ω | ε / 2 ≤ |(V n * predictableQuadVarMatrix M ℱ P
          (τ ((n : ℝ≥0) * 0)) ω * (V n)ᵀ) a b - Vlim 0 a b|} := by
        calc (1 : ℝ) = P.real Set.univ := probReal_univ.symm
          _ ≤ P.real {ω | ε / 2 ≤ |(V n * predictableQuadVarMatrix M ℱ P
              (τ ((n : ℝ≥0) * 0)) ω * (V n)ᵀ) a b - Vlim 0 a b|} := measureReal_mono hsub
      linarith
    have htele (k : Fin (m + 1)) :
        Vlim (tNode k) = ∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < k),
          (Vlim (tNode ℓ.succ) - Vlim (tNode ℓ.castSucc)) := by
      induction k using Fin.induction with
      | zero => simp [tNode, hV0]
      | succ q ih =>
        have hf : Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < q.succ) =
            insert q (Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < q.castSucc)) := by
          ext ℓ; simp [Fin.castSucc_lt_succ_iff, le_iff_eq_or_lt]
        rw [hf, Finset.sum_insert (by simp), ih, sub_add_cancel]
    have hmin (p q : Fin m) :
        min ((e p : I) : ℝ≥0) ((e q : I) : ℝ≥0) = tNode (min p q).succ := by
      rcases le_total p q with hpq | hqp
      · rw [min_eq_left hpq, min_eq_left (Subtype.coe_le_coe.mpr (e.monotone hpq))]
        rfl
      · rw [min_eq_right hqp, min_eq_right (Subtype.coe_le_coe.mpr (e.monotone hqp))]
        rfl
    have hsum_V (q : Fin m) :
        (∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin m ↦ ℓ ≤ q),
          (Vlim (tNode ℓ.succ) - Vlim (tNode ℓ.castSucc))) = Vlim (tNode q.succ) := by
      rw [show Finset.univ.filter (fun ℓ : Fin m ↦ ℓ ≤ q) =
        Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < q.succ) by
          ext ℓ; simp [Fin.castSucc_lt_succ_iff], ← htele q.succ]
    rw [← e.toEquiv.sum_comp]
    simp_rw [← e.toEquiv.sum_comp, e.coe_toEquiv, hmin]
    have hterm (p q : Fin m) :
        (∑ a : Fin d, ∑ b : Fin d,
          u (e p, a) * u (e q, b) * Vlim (tNode (min p q).succ) a b) =
          ∑ ℓ : Fin m, if ℓ ≤ p ∧ ℓ ≤ q then ∑ a : Fin d, ∑ b : Fin d,
            u (e p, a) * u (e q, b) * (Vlim (tNode ℓ.succ) - Vlim (tNode ℓ.castSucc)) a b
            else 0 := by
      rw [← hsum_V (min p q)]
      simp_rw [Matrix.sum_apply, Finset.mul_sum, Finset.sum_filter, le_min_iff]
      conv_lhs => arg 2; ext a; rw [Finset.sum_comm]
      rw [Finset.sum_comm]
      refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
      split_ifs with hℓ
      · rfl
      · simp
    simp_rw [hterm]
    conv_lhs => arg 2; ext p; rw [Finset.sum_comm]
    rw [Finset.sum_comm]
    refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
    let B : Matrix (Fin d) (Fin d) ℝ := Vlim (tNode ℓ.succ) - Vlim (tNode ℓ.castSucc)
    change _ = (w_block ℓ).ofLp ⬝ᵥ B.mulVec (w_block ℓ).ofLp
    have hw_eval (a : Fin d) : (w_block ℓ).ofLp a =
        ∑ p ∈ Finset.univ.filter (fun p : Fin m ↦ ℓ ≤ p), u (e p, a) := by
      change (WithLp.ofLp (∑ p ∈ Finset.univ.filter (fun p : Fin m ↦ ℓ ≤ p), u_vec (e p))) a = _
      rw [WithLp.ofLp_sum, Finset.sum_apply]
    have h_rhs_ab (a b : Fin d) :
        (w_block ℓ).ofLp a * (B a b * (w_block ℓ).ofLp b) =
          ∑ p : Fin m, ∑ q : Fin m,
            if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0 := by
      rw [hw_eval a, hw_eval b, Finset.sum_filter, Finset.sum_filter, Finset.sum_mul]
      refine Finset.sum_congr rfl fun p _ ↦ ?_
      rw [← mul_assoc, Finset.mul_sum]
      refine Finset.sum_congr rfl fun q _ ↦ ?_
      by_cases hp : ℓ ≤ p <;> by_cases hq : ℓ ≤ q <;> simp [hp, hq]; ring
    have hrhs_eq : (w_block ℓ).ofLp ⬝ᵥ B.mulVec (w_block ℓ).ofLp =
        ∑ p : Fin m, ∑ q : Fin m,
          if ℓ ≤ p ∧ ℓ ≤ q then ∑ a : Fin d, ∑ b : Fin d, u (e p, a) * u (e q, b) * B a b
          else 0 := by
      simp only [dotProduct, Matrix.mulVec, Finset.mul_sum, h_rhs_ab]
      have h1 : (∑ a : Fin d, ∑ b : Fin d, ∑ p : Fin m, ∑ q : Fin m,
          if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0) =
          ∑ p : Fin m, ∑ a : Fin d, ∑ b : Fin d, ∑ q : Fin m,
            if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0 := by
        calc (∑ a : Fin d, ∑ b : Fin d, ∑ p : Fin m, ∑ q : Fin m,
              if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0)
            = ∑ a : Fin d, ∑ p : Fin m, ∑ b : Fin d, ∑ q : Fin m,
                if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0 :=
              Finset.sum_congr rfl fun a _ ↦ Finset.sum_comm
          _ = ∑ p : Fin m, ∑ a : Fin d, ∑ b : Fin d, ∑ q : Fin m,
                if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0 :=
              Finset.sum_comm
      rw [h1]
      refine Finset.sum_congr rfl fun p _ ↦ ?_
      calc (∑ a : Fin d, ∑ b : Fin d, ∑ q : Fin m,
            if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0)
          = ∑ a : Fin d, ∑ q : Fin m, ∑ b : Fin d,
              if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0 :=
            Finset.sum_congr rfl fun a _ ↦ Finset.sum_comm
        _ = ∑ q : Fin m, ∑ a : Fin d, ∑ b : Fin d,
              if ℓ ≤ p ∧ ℓ ≤ q then u (e p, a) * u (e q, b) * B a b else 0 :=
            Finset.sum_comm
        _ = ∑ q : Fin m, if ℓ ≤ p ∧ ℓ ≤ q then
              ∑ a : Fin d, ∑ b : Fin d, u (e p, a) * u (e q, b) * B a b else 0 :=
            Finset.sum_congr rfl fun q _ ↦ by by_cases h : ℓ ≤ p ∧ ℓ ≤ q <;> simp [h]
    exact hrhs_eq.symm
  let maxI : ℝ≥0 := tNode (Fin.last m)
  have htNode_le_max (k : Fin (m + 1)) : tNode k ≤ maxI := htNode_mono (Fin.le_last k)
  let K (n : ℕ) : ℕ := τ ((n : ℝ≥0) * maxI)
  let w_weight (n k : ℕ) : EuclideanSpace ℝ (Fin d) :=
    ∑ q : Fin m, if k < τ ((n : ℝ≥0) * (e q).1) then u_vec (e q) else 0
  let Δ (n k : ℕ) (ω : Ω) : EuclideanSpace ℝ (Fin d) :=
    WithLp.toLp 2 ((V n).mulVec (M (k + 1) ω - M k ω).ofLp)
  let ξ (n k : ℕ) (ω : Ω) : ℝ := ⟪Δ n k ω, w_weight n k⟫
  have hΔ_sm (n k : ℕ) : StronglyMeasurable[ℱ (k + 1)] (Δ n k) := by
    have hdiff : StronglyMeasurable[ℱ (k + 1)] (fun ω ↦ M (k + 1) ω - M k ω) :=
      (hM_mart.stronglyAdapted (k + 1)).sub
        ((hM_mart.stronglyAdapted k).mono (ℱ.mono (Nat.le_succ k)))
    change StronglyMeasurable[ℱ (k + 1)]
      (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ) (V n) ∘ fun ω ↦ M (k + 1) ω - M k ω)
    exact (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ) (V n)).continuous.comp_stronglyMeasurable
      hdiff
  have hΔ_mem (n k : ℕ) : MemLp (Δ n k) 2 P := by
    change MemLp (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ) (V n) ∘
      fun ω ↦ M (k + 1) ω - M k ω) 2 P
    exact (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ) (V n)).comp_memLp' (hM_L2 k)
  have hξ_mda : IsMartingaleDiffArray ξ (fun _ ↦ ℱ) K (fun _ ↦ P) :=
    isMartingaleDiffArray_iff.mpr fun n k _ ↦ by
      have hsm : StronglyMeasurable[ℱ (k + 1)] (ξ n k) := by
        have hcomp : ξ n k = fun ω ↦ (innerSL ℝ (w_weight n k)) (Δ n k ω) := by
          ext ω; simp [ξ, real_inner_comm]
        rw [hcomp]
        exact (innerSL ℝ (w_weight n k)).continuous.comp_stronglyMeasurable (hΔ_sm n k)
      have hmem : MemLp (ξ n k) 2 P := by
        have hcomp : ξ n k = ⇑(innerSL ℝ (w_weight n k)) ∘ Δ n k := by
          ext ω; simp [ξ, real_inner_comm]
        rw [hcomp]
        exact (innerSL ℝ (w_weight n k)).comp_memLp' (hΔ_mem n k)
      exact ⟨hsm, hmem, hmem.integrable one_le_two,
        condExp_inner_mulVec_condExp_zero hM_L2 hM_mart (V n) (w_weight n k) k⟩
  let Cu : ℝ := (∑ q : Fin m, ‖u_vec (e q)‖) + 1
  have hCu_pos : 0 < Cu := by positivity
  have hw_norm_le (n k : ℕ) : ‖w_weight n k‖ ≤ Cu := by
    calc ‖w_weight n k‖ ≤ ∑ q : Fin m, ‖if k < τ ((n : ℝ≥0) * (e q).1) then u_vec (e q) else 0‖ :=
          norm_sum_le _ _
      _ ≤ ∑ q : Fin m, ‖u_vec (e q)‖ := Finset.sum_le_sum fun q _ ↦ by split_ifs <;> simp
      _ ≤ Cu := by dsimp [Cu]; linarith
  have hξ_lind : IsCondLindebergArray ξ (fun _ ↦ ℱ) K (fun _ ↦ P) := by
    rw [isCondLindebergArray_iff]
    intro ε hε δ hδ
    have hdom := hH2 maxI (ε / Cu) (div_pos hε hCu_pos) (δ / Cu ^ 2)
      (div_pos hδ (sq_pos_of_pos hCu_pos))
    refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ ?_) hdom
    refine ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae ?_)
    have hall : ∀ k : Fin (K n), ∀ᵐ ω ∂P,
        (P[fun ω' ↦ ξ n k.1 ω' ^ 2 * Set.indicator {ω'' | ε < |ξ n k.1 ω''|} 1 ω' | ℱ k.1]) ω ≤
          Cu ^ 2 * (P[fun ω' ↦ ‖Δ n k.1 ω'‖ ^ 2 *
            Set.indicator {ω'' | ε / Cu < ‖Δ n k.1 ω''‖} 1 ω' | ℱ k.1]) ω := by
      intro k
      have hlhs_int : Integrable
          (fun ω' ↦ ξ n k.1 ω' ^ 2 * Set.indicator {ω'' | ε < |ξ n k.1 ω''|} 1 ω') P := by
        have hξ_sm := hξ_mda.stronglyMeasurable_ambient n k.2
        have hs : MeasurableSet {ω'' | ε < |ξ n k.1 ω''|} :=
          stronglyMeasurable_const.measurableSet_lt hξ_sm.norm
        refine (hξ_mda.integrable_sq n k.2).mono'
          ((hξ_sm.pow 2).mul (stronglyMeasurable_const.indicator hs)).aestronglyMeasurable
          (.of_forall fun ω' ↦ ?_)
        rw [Real.norm_eq_abs, Set.indicator_apply]
        split_ifs
        · simp
        · simp only [mul_zero, abs_zero]; exact sq_nonneg _
      have hrhs_base_int : Integrable (fun ω' ↦ ‖Δ n k.1 ω'‖ ^ 2 *
          Set.indicator {ω'' | ε / Cu < ‖Δ n k.1 ω''‖} 1 ω') P := by
        have hΔa_sm : StronglyMeasurable (Δ n k.1) := (hΔ_sm n k.1).mono (ℱ.le (k.1 + 1))
        have hs : MeasurableSet {ω'' | ε / Cu < ‖Δ n k.1 ω''‖} :=
          stronglyMeasurable_const.measurableSet_lt hΔa_sm.norm
        have hΔ_sq_int : Integrable (fun ω' ↦ ‖Δ n k.1 ω'‖ ^ 2) P :=
          (memLp_two_iff_integrable_sq_norm hΔa_sm.aestronglyMeasurable).mp (hΔ_mem n k.1)
        refine hΔ_sq_int.mono'
          ((hΔa_sm.norm.pow 2).mul (stronglyMeasurable_const.indicator hs)).aestronglyMeasurable
          (.of_forall fun ω' ↦ ?_)
        rw [Real.norm_eq_abs, Set.indicator_apply]
        split_ifs
        · simp
        · simp only [mul_zero, abs_zero]; exact sq_nonneg _
      have hpt (ω' : Ω) :
          ξ n k.1 ω' ^ 2 * Set.indicator {ω'' | ε < |ξ n k.1 ω''|} 1 ω' ≤
            Cu ^ 2 * (‖Δ n k.1 ω'‖ ^ 2 *
              Set.indicator {ω'' | ε / Cu < ‖Δ n k.1 ω''‖} 1 ω') := by
        have hcs : |ξ n k.1 ω'| ≤ Cu * ‖Δ n k.1 ω'‖ :=
          (abs_real_inner_le_norm _ _).trans
            ((mul_le_mul_of_nonneg_left (hw_norm_le n k.1) (norm_nonneg (Δ n k.1 ω'))).trans_eq
              (mul_comm _ _))
        rw [Set.indicator_apply, Set.indicator_apply]
        split_ifs with h1 h2
        · simp only [Pi.one_apply, mul_one]
          rw [← sq_abs (ξ n k.1 ω')]
          exact (pow_le_pow_left₀ (abs_nonneg _) hcs 2).trans_eq (by ring)
        · exfalso; apply h2
          simp only [Set.mem_ofPred_eq] at h1 ⊢
          rw [div_lt_iff₀' hCu_pos]
          exact h1.trans_le hcs
        · simp only [Pi.one_apply, mul_one, mul_zero]; exact mul_nonneg (sq_nonneg _) (sq_nonneg _)
        · simp only [mul_zero, le_refl]
      have hmono := condExp_mono (m := ℱ k.1) hlhs_int (hrhs_base_int.const_mul (Cu ^ 2))
        (.of_forall hpt)
      filter_upwards [hmono, condExp_smul (E := ℝ) (μ := P) (Cu ^ 2) _ (ℱ k.1)] with ω hm hsm
      simpa only [Pi.smul_apply, smul_eq_mul] using hm.trans_eq hsm
    filter_upwards [eventually_all.mpr hall] with ω hω hδ_le
    change δ ≤ ∑ k ∈ Finset.range (K n),
      (P[fun ω' ↦ ξ n k ω' ^ 2 * Set.indicator {ω'' | ε < |ξ n k ω''|} 1 ω' | ℱ k]) ω at hδ_le
    rw [div_le_iff₀' (sq_pos_of_pos hCu_pos)]
    refine hδ_le.trans ?_
    calc ∑ k ∈ Finset.range (K n),
            (P[fun ω' ↦ ξ n k ω' ^ 2 * Set.indicator {ω'' | ε < |ξ n k ω''|} 1 ω' | ℱ k]) ω
        ≤ ∑ k ∈ Finset.range (K n), Cu ^ 2 *
            (P[fun ω' ↦ ‖Δ n k ω'‖ ^ 2 *
              Set.indicator {ω'' | ε / Cu < ‖Δ n k ω''‖} 1 ω' | ℱ k]) ω :=
          Finset.sum_le_sum fun k hk ↦ hω ⟨k, Finset.mem_range.mp hk⟩
      _ = Cu ^ 2 * condLindebergSum M ℱ P (V n) (K n) (ε / Cu) ω := by
          rw [← Finset.mul_sum]; rfl
  have hξ_V_ae (n : ℕ) :
      rowPredictableQuadVar ξ (fun _ ↦ ℱ) K (fun _ ↦ P) n =ᵐ[P]
        fun ω ↦ ∑ ℓ : Fin m, (w_block ℓ).ofLp ⬝ᵥ
          (V n * (predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * tNode ℓ.succ)) ω -
            predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * tNode ℓ.castSucc)) ω) *
            (V n)ᵀ).mulVec (w_block ℓ).ofLp := by
    let idx (i : Fin (m + 1)) : ℕ := τ ((n : ℝ≥0) * tNode i)
    have hidx_mono : Monotone idx := fun i j hij ↦
      hτ_mono (mul_le_mul_of_nonneg_left (htNode_mono hij) (zero_le : (0 : ℝ≥0) ≤ n))
    have hidx0 : idx 0 = 0 := by
      change τ ((n : ℝ≥0) * tNode 0) = 0; simp [tNode, mul_zero, hτ0]
    have hidx_last : idx (Fin.last m) = K n := rfl
    have hdisj : (↑(Finset.univ : Finset (Fin m)) : Set (Fin m)).PairwiseDisjoint
        (fun ℓ ↦ Finset.Ico (idx ℓ.castSucc) (idx ℓ.succ)) := by
      intro ℓ₁ _ ℓ₂ _ hne; rw [Function.onFun, Finset.disjoint_left]; intro k hk₁ hk₂
      rcases lt_or_gt_of_ne hne with h | h
      · exact ((Finset.mem_Ico.mp hk₁).2.trans_le
          (hidx_mono (Fin.succ_le_castSucc_iff.mpr h))).not_ge (Finset.mem_Ico.mp hk₂).1
      · exact ((Finset.mem_Ico.mp hk₂).2.trans_le
          (hidx_mono (Fin.succ_le_castSucc_iff.mpr h))).not_ge (Finset.mem_Ico.mp hk₁).1
    have hbiUnion : (Finset.univ : Finset (Fin m)).biUnion
        (fun ℓ ↦ Finset.Ico (idx ℓ.castSucc) (idx ℓ.succ)) = Finset.range (K n) := by
      have hind : ∀ i : Fin (m + 1),
          (Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < i)).biUnion
            (fun ℓ ↦ Finset.Ico (idx ℓ.castSucc) (idx ℓ.succ)) = Finset.range (idx i) :=
        Fin.induction (by simp [hidx0]) fun q ih ↦ by
          have hf : Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < q.succ) =
              insert q (Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < q.castSucc)) := by
            ext ℓ; simp [Fin.castSucc_lt_succ_iff, le_iff_eq_or_lt]
          have hunion : Finset.Ico (idx q.castSucc) (idx q.succ) ∪ Finset.range (idx q.castSucc) =
              Finset.range (idx q.succ) := by
            ext r; simp only [Finset.mem_union, Finset.mem_Ico, Finset.mem_range]
            have hle : idx q.castSucc ≤ idx q.succ := hidx_mono q.castSucc_le_succ
            omega
          rw [hf, Finset.biUnion_insert, ih, hunion]
      have heq := hind (Fin.last m)
      have hall : Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < Fin.last m) = Finset.univ := by
        ext ℓ; simp [Fin.castSucc_lt_last]
      rw [hall, hidx_last] at heq; exact heq
    have hw_on_Ico (ℓ : Fin m) {k : ℕ} (hk : k ∈ Finset.Ico (idx ℓ.castSucc) (idx ℓ.succ)) :
        w_weight n k = w_block ℓ := by
      dsimp only [w_weight, w_block]
      rw [Finset.sum_filter]
      refine Finset.sum_congr rfl fun q _ ↦ ?_
      change (if k < idx q.succ then u_vec (e q) else 0) = if ℓ ≤ q then u_vec (e q) else 0
      by_cases hℓq : ℓ ≤ q
      · have hlt : k < idx q.succ := (Finset.mem_Ico.mp hk).2.trans_le
          (hidx_mono (Fin.succ_le_succ_iff.mpr hℓq))
        simp [hlt, hℓq]
      · have hqℓ : q.succ ≤ ℓ.castSucc := Fin.succ_le_castSucc_iff.mpr (lt_of_not_ge hℓq)
        have hle : idx q.succ ≤ k := (hidx_mono hqℓ).trans (Finset.mem_Ico.mp hk).1
        simp [not_lt.mpr hle, hℓq]
    have hblock_ae (ℓ : Fin m) :
        ∀ᵐ ω ∂P, ∑ k ∈ Finset.Ico (idx ℓ.castSucc) (idx ℓ.succ),
            (P[fun ω' ↦ ξ n k ω' ^ 2 | ℱ k]) ω =
          (w_block ℓ).ofLp ⬝ᵥ
            (V n * (predictableQuadVarMatrix M ℱ P (idx ℓ.succ) ω -
              predictableQuadVarMatrix M ℱ P (idx ℓ.castSucc) ω) *
              (V n)ᵀ).mulVec (w_block ℓ).ofLp := by
      have hall : ∀ k : Finset.Ico (idx ℓ.castSucc) (idx ℓ.succ),
          P[fun ω' ↦ ξ n k.1 ω' ^ 2 | ℱ k.1] =ᵐ[P]
            P[fun ω' ↦ ⟪Δ n k.1 ω', w_block ℓ⟫ ^ 2 | ℱ k.1] := fun k ↦ by
        simp only [ξ, hw_on_Ico ℓ k.2]; rfl
      filter_upwards [eventually_all.mpr hall,
        condExp_inner_mulVec_sq_eq hM_L2 (V n) (w_block ℓ) (idx ℓ.castSucc) (idx ℓ.succ)
          (hidx_mono ℓ.castSucc_le_succ)] with ω hk hce
      have hsum_ω : ∑ k ∈ Finset.Ico (idx ℓ.castSucc) (idx ℓ.succ),
            (P[fun ω' ↦ ξ n k ω' ^ 2 | ℱ k]) ω =
          ∑ k ∈ Finset.Ico (idx ℓ.castSucc) (idx ℓ.succ),
            (P[fun ω' ↦ ⟪Δ n k ω', w_block ℓ⟫ ^ 2 | ℱ k]) ω :=
        Finset.sum_congr rfl fun k hk' ↦ hk ⟨k, hk'⟩
      rw [hsum_ω, hce]
    filter_upwards [eventually_all.mpr hblock_ae] with ω hω
    rw [rowPredictableQuadVar_def, ← hbiUnion, Finset.sum_biUnion hdisj]
    exact Finset.sum_congr rfl fun ℓ _ ↦ hω ℓ
  have hξ_V_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ P.real {ω | ε ≤
        |rowPredictableQuadVar ξ (fun _ ↦ ℱ) K (fun _ ↦ P) n ω - (vu : ℝ)|}) atTop (𝓝 0) := by
    intro ε hε
    have hsum := tendsto_measureReal_abs_sub_ge_finsetSum (s := Finset.univ)
      (X := fun ℓ n ω ↦ (w_block ℓ).ofLp ⬝ᵥ
        (V n * (predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * tNode ℓ.succ)) ω -
          predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * tNode ℓ.castSucc)) ω) *
          (V n)ᵀ).mulVec (w_block ℓ).ofLp)
      (c := fun ℓ ↦ (w_block ℓ).ofLp ⬝ᵥ
        (Vlim (tNode ℓ.succ) - Vlim (tNode ℓ.castSucc)).mulVec (w_block ℓ).ofLp)
      (fun ℓ _ ↦ tendsto_measureReal_diffQ_sub_diffV hH1 (tNode ℓ.castSucc) (tNode ℓ.succ)
        (w_block ℓ)) ε hε
    refine hsum.congr fun n ↦ measureReal_congr ?_
    filter_upwards [hξ_V_ae n] with ω hω
    rw [← hvu_eq, ← hω]
  have hsum_eq : (fun n ω ↦ ∑ k ∈ Finset.range (K n), ξ n k ω) = fun n ω ↦ ⟪Zn n ω, u⟫ := by
    ext n ω
    dsimp only [ξ, w_weight]
    simp_rw [inner_sum]
    rw [Finset.sum_comm]
    have hterm (q : Fin m) :
        (∑ k ∈ Finset.range (K n),
          ⟪Δ n k ω, if k < τ ((n : ℝ≥0) * (e q).1) then u_vec (e q) else 0⟫) =
          ⟪rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω (e q).1, u_vec (e q)⟫ := by
      have hle : τ ((n : ℝ≥0) * (e q).1) ≤ K n :=
        hτ_mono (mul_le_mul_of_nonneg_left (htNode_le_max q.succ) (zero_le : (0 : ℝ≥0) ≤ n))
      rw [← Finset.sum_range_add_sum_Ico _ hle]
      have h1 : (∑ k ∈ Finset.range (τ ((n : ℝ≥0) * (e q).1)),
          ⟪Δ n k ω, if k < τ ((n : ℝ≥0) * (e q).1) then u_vec (e q) else 0⟫) =
          ⟪rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω (e q).1, u_vec (e q)⟫ := by
        have htele : rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω (e q).1 =
            ∑ k ∈ Finset.range (τ ((n : ℝ≥0) * (e q).1)), Δ n k ω := by
          refine PiLp.ext fun a ↦ ?_
          have hvec : (M (τ ((n : ℝ≥0) * (e q).1)) ω).ofLp =
              ∑ k ∈ Finset.range (τ ((n : ℝ≥0) * (e q).1)), (M (k + 1) ω - M k ω).ofLp := by
            ext i; simp only [Finset.sum_apply, PiLp.sub_apply]
            have hs := Finset.sum_range_sub (fun k ↦ M k ω i) (τ ((n : ℝ≥0) * (e q).1))
            simpa [hM0] using hs.symm
          simp only [rescaledMartingalePath_apply, Δ, hvec, Matrix.mulVec_sum, Finset.sum_apply]
          have h_rhs : (∑ k ∈ Finset.range (τ ((n : ℝ≥0) * (e q).1)), Δ n k ω) a =
              ∑ k ∈ Finset.range (τ ((n : ℝ≥0) * (e q).1)), (Δ n k ω) a := by
            change (WithLp.ofLp (∑ k ∈ Finset.range (τ ((n : ℝ≥0) * (e q).1)), Δ n k ω)) a = _
            rw [WithLp.ofLp_sum, Finset.sum_apply]
          rw [h_rhs]
        rw [htele, sum_inner]
        exact Finset.sum_congr rfl fun k hk ↦ by simp [Finset.mem_range.mp hk]
      have h2 : (∑ k ∈ Finset.Ico (τ ((n : ℝ≥0) * (e q).1)) (K n),
          ⟪Δ n k ω, if k < τ ((n : ℝ≥0) * (e q).1) then u_vec (e q) else 0⟫) = 0 :=
        Finset.sum_eq_zero fun k hk ↦ by simp [not_lt.mpr (Finset.mem_Ico.mp hk).1]
      rw [h1, h2, add_zero]
    rw [Finset.sum_congr rfl fun q _ ↦ hterm q]
    have hcomp_sum : ∑ q : Fin m,
        ⟪rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω (e q).1, u_vec (e q)⟫ =
        ∑ t : I, ⟪rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω t.1, u_vec t⟫ :=
      Fintype.sum_equiv e.toEquiv _ _ fun q ↦ rfl
    rw [hcomp_sum]
    simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, Fintype.sum_prod_type, u_vec]
    refine Finset.sum_congr rfl fun t _ ↦ Finset.sum_congr rfl fun a _ ↦ ?_
    change (u (t, a) * rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω t.1 a) =
      (u (t, a) * (eI.symm fun t' ↦ rescaledMartingalePath (V n) M τ hτ_mono hτ_rc n ω t'.1)
        (t, a))
    rfl
  exact hsum_eq ▸ hξ_mda.tendstoInDistribution_sum_of_condLindeberg hξ_V_prob hξ_lind hZu_law

end FDDConvergence

end PaperLib.ProbabilityTheory
