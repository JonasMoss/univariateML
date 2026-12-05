module

public import PaperLib.Probability.CentralLimitTheorem.MartingaleDifference
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.Probability.Distributions.Gaussian.Multivariate

import PaperLib.Probability.CentralLimitTheorem.MultivariateDelta
import Mathlib.MeasureTheory.Measure.LevyConvergence
import TauCeti.Analysis.Normed.Ring.ProdSubProd

/-!
# McLeish's Trigonometric Product and Martingale Difference Array Central Limit Theorems

Telescoping the McLeish–Brown compensated exponential process `ProbabilityTheory.mcleishCompExp`
against predictable conditional variances `(P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]` after predictable
stopping truncation yields the martingale difference array central limit theorem in one and many
dimensions without imposing uniform almost-sure bounds on the total predictable quadratic
variation.

## Main declarations

* `ProbabilityTheory.mcleishProd`, `ProbabilityTheory.mcleishCompExp`,
  `ProbabilityTheory.mcleishCondFactor`,
  `ProbabilityTheory.norm_one_add_I_mul_mul_exp_neg_sq_div_two_le`,
  `ProbabilityTheory.norm_exp_I_mul_sub_one_add_I_mul_mul_exp_neg_sq_div_two_le`,
  `ProbabilityTheory.norm_exp_sum_sub_mcleishProd_mul_exp_le`,
  `ProbabilityTheory.IsMartingaleDiffArray.norm_integral_mcleishCompExp_sub_one_le`: McLeish's
  trigonometric product, factor-wise contraction and cubic remainder bounds, pathwise product
  approximation, and compensated exponential telescoping bound.
* `ProbabilityTheory.IsMartingaleDiffArray.tendsto_integral_exp_I_mul_sum`,
  `ProbabilityTheory.IsMartingaleDiffArray.tendsto_charFun_sum_exp`,
  `ProbabilityTheory.IsMartingaleDiffArray.tendstoInDistribution_sum`,
  `ProbabilityTheory.IsMartingaleDiffArray.tendstoInDistribution_sum_of_ae_tendsto`,
  `ProbabilityTheory.IsMartingaleDiffArray.tendstoInDistribution_sum_of_tendsto_l1`,
  `ProbabilityTheory.IsMartingaleDiffArray.tendstoInDistribution_sum_multivariate`,
  `ProbabilityTheory.IsMartingaleDiffArray.tendsto_probabilityMeasure_map_sum_multivariate`:
  univariate and multivariate martingale difference array central limit theorems.
-/

public section

open Filter Matrix MeasureTheory Set
open scoped ENNReal NNReal RealInnerProductSpace Topology

namespace ProbabilityTheory

section Helpers
private lemma norm_exp_I_mul_sub_quadratic_le_cube (u : ℝ) :
    ‖Complex.exp (Complex.I * u) - (1 + Complex.I * u - (u : ℂ) ^ 2 / 2)‖ ≤ |u| ^ 3 / 6 := by
  simpa only [mul_comm Complex.I] using norm_exp_mul_I_sub_quadratic_le_cube u
private lemma stronglyMeasurable_exp_I_mul_add {Ω₀ : Type*} {m : MeasurableSpace Ω₀}
    {f g : Ω₀ → ℝ} (hf : StronglyMeasurable[m] f) (hg : StronglyMeasurable[m] g) (t : ℝ) :
    StronglyMeasurable[m]
      (fun ω ↦ Complex.exp (Complex.I * t * (f ω : ℂ) + (t : ℂ) ^ 2 / 2 * (g ω : ℂ))) :=
  Complex.continuous_exp.comp_stronglyMeasurable
    (((Complex.continuous_ofReal.comp_stronglyMeasurable hf).const_mul (Complex.I * t)).add
      ((Complex.continuous_ofReal.comp_stronglyMeasurable hg).const_mul ((t : ℂ) ^ 2 / 2)))
private lemma integrable_exp_I_mul {Ω₀ : Type*} {m₀ : MeasurableSpace Ω₀} {μ : Measure Ω₀}
    [IsProbabilityMeasure μ] {f : Ω₀ → ℝ} (hf : StronglyMeasurable f) (t : ℝ) :
    Integrable (fun ω ↦ Complex.exp (Complex.I * t * (f ω : ℂ))) μ :=
  Integrable.mono' (integrable_const (1 : ℝ))
    (Complex.continuous_exp.comp_stronglyMeasurable
      ((Complex.continuous_ofReal.comp_stronglyMeasurable hf).const_mul
        (Complex.I * t))).aestronglyMeasurable
    (.of_forall fun ω ↦ by
      rw [show Complex.I * t * (f ω : ℂ) = (t * f ω : ℝ) * Complex.I by push_cast; ring]
      exact (Complex.norm_exp_ofReal_mul_I _).le)
private lemma sum_indicator_prefix_le {v : ℕ → ℝ} {m : ℕ} {K : ℝ} (hK : 0 ≤ K)
    (hv : ∀ j < m, 0 ≤ v j) :
    ∑ j ∈ Finset.range m,
      (if ∑ r ∈ Finset.range (j + 1), v r ≤ K then (1 : ℝ) else 0) * v j ≤ K := by
  induction m with
  | zero => simp [hK]
  | succ m ih =>
    by_cases hlast : ∑ r ∈ Finset.range (m + 1), v r ≤ K
    · refine (Finset.sum_le_sum fun j hj ↦ ?_).trans hlast
      have hsub : ∑ r ∈ Finset.range (j + 1), v r ≤ K :=
        (Finset.sum_le_sum_of_subset_of_nonneg
          (Finset.range_mono (Nat.succ_le_of_lt (Finset.mem_range.mp hj)))
          fun r hr _ ↦ hv r (Finset.mem_range.mp hr)).trans hlast
      rw [ite_eq_left hsub, one_mul]
    · rw [Finset.sum_range_succ, ite_eq_right hlast, zero_mul, add_zero]
      exact ih fun j hj ↦ hv j (Nat.lt_succ_of_lt hj)
private lemma tendsto_integral_norm_of_bdd_of_tendsto_measure {Ω : ℕ → Type*}
    {mΩ : ∀ n, MeasurableSpace (Ω n)} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {G : (n : ℕ) → Ω n → ℂ} {B : ℝ}
    (hG_meas : ∀ n, AEStronglyMeasurable (G n) (P n)) (hG_bdd : ∀ n ω, ‖G n ω‖ ≤ B)
    (hG_prob : ∀ η : ℝ, 0 < η → Tendsto (fun n ↦ (P n).real {ω | η ≤ ‖G n ω‖}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ ∫ ω, ‖G n ω‖ ∂P n) atTop (𝓝 0) := by
  rw [Metric.tendsto_nhds]; intro ε hε
  have hη : 0 < ε / 2 := half_pos hε
  have hBprob : Tendsto (fun n ↦ B * (P n).real {ω | ε / 2 ≤ ‖G n ω‖}) atTop (𝓝 0) := by
    simpa using (hG_prob (ε / 2) hη).const_mul B
  filter_upwards [(tendsto_order.mp hBprob).2 (ε / 2) hη] with n hn
  rw [Real.dist_eq, sub_zero, abs_of_nonneg (integral_nonneg fun _ ↦ norm_nonneg _)]
  let A : Set (Ω n) := {ω | ε / 2 ≤ ‖G n ω‖}
  have hAm : NullMeasurableSet A (P n) :=
    (hG_meas n).norm.aemeasurable.nullMeasurable measurableSet_Ici
  have hG_int : Integrable (fun ω ↦ ‖G n ω‖) (P n) :=
    Integrable.mono' (integrable_const B) (hG_meas n).norm
      (.of_forall fun ω ↦ by rw [Real.norm_of_nonneg (norm_nonneg _)]; exact hG_bdd n ω)
  let dom : Ω n → ℝ := fun ω ↦ ε / 2 + A.indicator (fun _ ↦ B) ω
  have hdom_int : Integrable dom (P n) :=
    (integrable_const (ε / 2)).add ((integrable_const B).integrableOn.integrable_indicator₀ hAm)
  have hle : ∫ ω, ‖G n ω‖ ∂P n ≤ ∫ ω, dom ω ∂P n := by
    refine integral_mono hG_int hdom_int fun ω ↦ ?_; dsimp only [dom]
    by_cases hω : ω ∈ A
    · rw [Set.indicator_of_mem hω]; linarith [hG_bdd n ω]
    · rw [Set.indicator_of_notMem hω, add_zero]; exact le_of_not_ge hω
  have hdom_eq : ∫ ω, dom ω ∂P n = ε / 2 + B * (P n).real A := by
    dsimp only [dom]
    rw [integral_add (integrable_const (ε / 2))
      ((integrable_const B).integrableOn.integrable_indicator₀ hAm),
      integral_const, integral_indicator₀ hAm, setIntegral_const, smul_eq_mul, smul_eq_mul,
      probReal_univ, one_mul, mul_comm]
  linarith
private lemma tendsto_measureReal_abs_sub_ge_congr {Ω : ℕ → Type*}
    {mΩ : ∀ n, MeasurableSpace (Ω n)} {P : (n : ℕ) → Measure (Ω n)}
    {X Y : (n : ℕ) → Ω n → ℝ} {c : ℝ}
    (hXY : ∀ n, X n =ᵐ[P n] Y n)
    (hX : ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ (P n).real {ω | ε ≤ |X n ω - c|}) atTop (𝓝 0)) :
    ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ (P n).real {ω | ε ≤ |Y n ω - c|}) atTop (𝓝 0) :=
  fun ε hε ↦ (hX ε hε).congr fun n ↦
    measureReal_congr ((hXY n).mono fun _ hω ↦ by simp [hω])
private lemma tendsto_measureReal_finsetSum_abs_sub_ge {ι : Type*} {s : Finset ι}
    {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {X : ι → (n : ℕ) → Ω n → ℝ} {c : ι → ℝ}
    (hX : ∀ i ∈ s, ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |X i n ω - c i|}) atTop (𝓝 0)) :
    ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |(∑ i ∈ s, X i n ω) - ∑ i ∈ s, c i|}) atTop (𝓝 0) := by
  classical
  induction s using Finset.induction with
  | empty =>
    intro ε hε; refine tendsto_const_nhds.congr fun n ↦ ?_
    rw [show {ω : Ω n | ε ≤ |(∑ i ∈ (∅ : Finset ι), X i n ω) - ∑ i ∈ (∅ : Finset ι), c i|} = ∅ by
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
private lemma tendsto_measureReal_const_mul_abs_sub_ge {Ω : ℕ → Type*}
    {mΩ : ∀ n, MeasurableSpace (Ω n)} {P : (n : ℕ) → Measure (Ω n)}
    {X : (n : ℕ) → Ω n → ℝ} {c α : ℝ}
    (hX : ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ (P n).real {ω | ε ≤ |X n ω - c|}) atTop (𝓝 0)) :
    ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |α * X n ω - α * c|}) atTop (𝓝 0) := by
  intro ε hε
  by_cases hα : α = 0
  · subst hα; refine tendsto_const_nhds.congr fun n ↦ ?_
    rw [show {ω : Ω n | ε ≤ |(0 : ℝ) * X n ω - 0 * c|} = ∅ by ext ω; simp [not_le_of_gt hε],
      measureReal_empty]
  · have hα_pos : 0 < |α| := abs_pos.mpr hα
    refine (hX (ε / |α|) (div_pos hε hα_pos)).congr fun n ↦ ?_
    congr 1; ext ω; simp [← mul_sub, abs_mul, div_le_iff₀' hα_pos]
end Helpers

/-! ### McLeish's Trigonometric Product and Exponential-Quadratic Telescoping Bound -/

section McLeishApproximation

/-- **McLeish's trigonometric product** `T_m(x, t) = ∏ j ∈ Finset.range m, (1 + I * t * x j)`. -/
def mcleishProd (x : ℕ → ℝ) (m : ℕ) (t : ℝ) : ℂ :=
  ∏ j ∈ Finset.range m, (1 + Complex.I * t * x j)

/-- Definitional unfolding of `ProbabilityTheory.mcleishProd`. -/
theorem mcleishProd_def (x : ℕ → ℝ) (m : ℕ) (t : ℝ) :
    mcleishProd x m t = ∏ j ∈ Finset.range m, (1 + Complex.I * t * x j) := by rfl

/-- At horizon `m = 0`, McLeish's empty trigonometric product `mcleishProd x 0 t` equals `1`. -/
@[simp, grind =]
theorem mcleishProd_zero_horizon (x : ℕ → ℝ) (t : ℝ) : mcleishProd x 0 t = 1 := by
  simp [mcleishProd_def]

/-- Horizon recurrence for `ProbabilityTheory.mcleishProd` from `m` to `m + 1`. -/
@[simp, grind =]
theorem mcleishProd_succ (x : ℕ → ℝ) (m : ℕ) (t : ℝ) :
    mcleishProd x (m + 1) t = mcleishProd x m t * (1 + Complex.I * t * x m) := by
  rw [mcleishProd_def, Finset.prod_range_succ, ← mcleishProd_def]

/-- At frequency `t = 0`, `mcleishProd x m 0` equals `1`. -/
@[simp, grind =]
theorem mcleishProd_zero_freq (x : ℕ → ℝ) (m : ℕ) : mcleishProd x m 0 = 1 := by
  simp [mcleishProd_def]

section CompExpDefs

variable {Ω : ℕ → Type*}

/-- The **McLeish–Brown compensated exponential process**
`Z_{n,p}(t, ω) = exp (I * t * ∑_{j < p} ξ n j ω + (t^2 / 2) * ∑_{j < p} v n j ω)`. -/
noncomputable def mcleishCompExp (ξ v : (n : ℕ) → ℕ → Ω n → ℝ) (n p : ℕ) (t : ℝ)
    (ω : Ω n) : ℂ :=
  Complex.exp (Complex.I * t * (∑ j ∈ Finset.range p, ξ n j ω) +
    (t : ℂ) ^ 2 / 2 * (∑ j ∈ Finset.range p, v n j ω))

/-- Definitional unfolding of `ProbabilityTheory.mcleishCompExp`. -/
theorem mcleishCompExp_def (ξ v : (n : ℕ) → ℕ → Ω n → ℝ) (n p : ℕ) (t : ℝ) (ω : Ω n) :
    mcleishCompExp ξ v n p t ω =
      Complex.exp (Complex.I * t * (∑ j ∈ Finset.range p, ξ n j ω) +
        (t : ℂ) ^ 2 / 2 * (∑ j ∈ Finset.range p, v n j ω)) := by rfl

/-- At step `p = 0`, the compensated exponential `mcleishCompExp ξ v n 0 t ω` equals `1`. -/
@[simp, grind =]
theorem mcleishCompExp_zero_step (ξ v : (n : ℕ) → ℕ → Ω n → ℝ) (n : ℕ) (t : ℝ) (ω : Ω n) :
    mcleishCompExp ξ v n 0 t ω = 1 := by simp [mcleishCompExp_def]

/-- At frequency `t = 0`, `mcleishCompExp ξ v n p 0 ω` equals `1`. -/
@[simp, grind =]
theorem mcleishCompExp_zero_freq (ξ v : (n : ℕ) → ℕ → Ω n → ℝ) (n p : ℕ) (ω : Ω n) :
    mcleishCompExp ξ v n p 0 ω = 1 := by simp [mcleishCompExp_def]

/-- The **McLeish–Brown predictable conditioning factor**
`F_{n,p}(t, ω) = exp (I * t * ∑_{j < p} ξ n j ω + (t^2 / 2) * ∑_{j < p + 1} v n j ω)`. -/
noncomputable def mcleishCondFactor (ξ v : (n : ℕ) → ℕ → Ω n → ℝ) (n p : ℕ) (t : ℝ)
    (ω : Ω n) : ℂ :=
  Complex.exp (Complex.I * t * (∑ j ∈ Finset.range p, ξ n j ω) +
    (t : ℂ) ^ 2 / 2 * (∑ j ∈ Finset.range (p + 1), v n j ω))

/-- Definitional unfolding of `ProbabilityTheory.mcleishCondFactor`. -/
theorem mcleishCondFactor_def (ξ v : (n : ℕ) → ℕ → Ω n → ℝ) (n p : ℕ) (t : ℝ) (ω : Ω n) :
    mcleishCondFactor ξ v n p t ω =
      Complex.exp (Complex.I * t * (∑ j ∈ Finset.range p, ξ n j ω) +
        (t : ℂ) ^ 2 / 2 * (∑ j ∈ Finset.range (p + 1), v n j ω)) := by rfl

/-- At step `p = 0`, `mcleishCondFactor ξ v n 0 t ω` reduces to
`Complex.exp ((t : ℂ) ^ 2 / 2 * v n 0 ω)`. -/
@[simp, grind =]
theorem mcleishCondFactor_zero_step (ξ v : (n : ℕ) → ℕ → Ω n → ℝ) (n : ℕ) (t : ℝ) (ω : Ω n) :
    mcleishCondFactor ξ v n 0 t ω = Complex.exp ((t : ℂ) ^ 2 / 2 * v n 0 ω) := by
  simp [mcleishCondFactor_def]

/-- At frequency `t = 0`, `mcleishCondFactor ξ v n p 0 ω` equals `1`. -/
@[simp, grind =]
theorem mcleishCondFactor_zero_freq (ξ v : (n : ℕ) → ℕ → Ω n → ℝ) (n p : ℕ) (ω : Ω n) :
    mcleishCondFactor ξ v n p 0 ω = 1 := by simp [mcleishCondFactor_def]

end CompExpDefs

/-- **McLeish factor-wise contraction**: `‖(1 + I * u) * exp (-u^2 / 2)‖ ≤ 1` for all `u : ℝ`. -/
theorem norm_one_add_I_mul_mul_exp_neg_sq_div_two_le (u : ℝ) :
    ‖(1 + Complex.I * u) * Complex.exp (-(u : ℂ) ^ 2 / 2)‖ ≤ 1 := by
  have hexp : Complex.exp (-(u : ℂ) ^ 2 / 2) = ((Real.exp (-u ^ 2 / 2) : ℝ) : ℂ) := by
    rw [Complex.ofReal_exp]; push_cast; ring_nf
  rw [norm_mul, hexp, Complex.norm_real, Real.norm_of_nonneg (Real.exp_pos _).le]
  have hnorm_sq : ‖(1 : ℂ) + Complex.I * u‖ ^ 2 ≤ (Real.exp (u ^ 2 / 2)) ^ 2 := by
    have h1 : ‖(1 : ℂ) + Complex.I * u‖ ^ 2 = 1 + u ^ 2 := by
      rw [← Complex.normSq_eq_norm_sq, show (1 : ℂ) + Complex.I * u = ⟨1, u⟩ by
        apply Complex.ext <;> simp, Complex.normSq_mk]; ring
    have h2 : (Real.exp (u ^ 2 / 2)) ^ 2 = Real.exp (u ^ 2) := by
      rw [← Real.exp_nat_mul]; congr 1; ring
    rw [h1, h2]; linarith [Real.add_one_le_exp (u ^ 2)]
  calc ‖(1 : ℂ) + Complex.I * u‖ * Real.exp (-u ^ 2 / 2)
      ≤ Real.exp (u ^ 2 / 2) * Real.exp (-u ^ 2 / 2) :=
        mul_le_mul_of_nonneg_right (le_of_sq_le_sq hnorm_sq (Real.exp_pos _).le) (Real.exp_pos _).le
    _ = 1 := by rw [← Real.exp_add, show u ^ 2 / 2 + -u ^ 2 / 2 = 0 by ring, Real.exp_zero]

/-- **McLeish factor-wise cubic remainder bound**:
`‖exp (I * u) - (1 + I * u) * exp (-u^2 / 2)‖ ≤ 2 * |u| ^ 3` for all `u : ℝ`. -/
theorem norm_exp_I_mul_sub_one_add_I_mul_mul_exp_neg_sq_div_two_le (u : ℝ) :
    ‖Complex.exp (Complex.I * u) - (1 + Complex.I * u) * Complex.exp (-(u : ℂ) ^ 2 / 2)‖ ≤
      2 * |u| ^ 3 := by
  have hexp_norm : ‖Complex.exp (Complex.I * u)‖ = 1 := by
    rw [mul_comm]; exact Complex.norm_exp_ofReal_mul_I u
  rcases lt_or_ge 1 |u| with hu | hu
  · have hcube : 1 ≤ |u| ^ 3 := by
      calc (1 : ℝ) = 1 ^ 3 := by norm_num
        _ ≤ |u| ^ 3 := pow_le_pow_left₀ zero_le_one hu.le 3
    calc ‖Complex.exp (Complex.I * u) - (1 + Complex.I * u) * Complex.exp (-(u : ℂ) ^ 2 / 2)‖
        ≤ ‖Complex.exp (Complex.I * u)‖ +
            ‖(1 + Complex.I * u) * Complex.exp (-(u : ℂ) ^ 2 / 2)‖ := norm_sub_le _ _
      _ ≤ 1 + 1 := add_le_add hexp_norm.le (norm_one_add_I_mul_mul_exp_neg_sq_div_two_le u)
      _ ≤ 2 * |u| ^ 3 := by linarith
  · have hdecomp : Complex.exp (Complex.I * u) -
        (1 + Complex.I * u) * Complex.exp (-(u : ℂ) ^ 2 / 2) =
        (Complex.exp (Complex.I * u) - (1 + Complex.I * u - (u : ℂ) ^ 2 / 2)) +
          (((1 - u ^ 2 / 2) - Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ) +
          Complex.I * (u : ℂ) * ((1 - Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ) := by
      have hexp : Complex.exp (-(u : ℂ) ^ 2 / 2) = ((Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ) := by
        rw [Complex.ofReal_exp]; push_cast; ring_nf
      rw [hexp]; push_cast; ring
    have h1 := norm_exp_I_mul_sub_quadratic_le_cube u
    have h2 : ‖(((1 - u ^ 2 / 2) - Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ)‖ ≤ u ^ 4 / 8 := by
      rw [Complex.norm_real, Real.norm_eq_abs]
      exact (abs_one_sub_sub_exp_neg_le (by positivity)).trans_eq (by ring)
    have h3 : ‖Complex.I * (u : ℂ) * ((1 - Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ)‖ ≤ |u| ^ 3 / 2 := by
      rw [norm_mul, norm_mul, Complex.norm_I, one_mul, Complex.norm_real, Complex.norm_real,
        Real.norm_eq_abs, Real.norm_eq_abs]
      have hexp_le : Real.exp (-(u ^ 2 / 2)) ≤ 1 :=
        Real.exp_le_one_iff.mpr (by nlinarith [sq_nonneg u])
      have h1exp : |1 - Real.exp (-(u ^ 2 / 2))| ≤ u ^ 2 / 2 := by
        rw [abs_of_nonneg (by linarith)]; linarith [Real.add_one_le_exp (-(u ^ 2 / 2))]
      calc |u| * |1 - Real.exp (-(u ^ 2 / 2))|
          ≤ |u| * (u ^ 2 / 2) := mul_le_mul_of_nonneg_left h1exp (abs_nonneg u)
        _ = |u| ^ 3 / 2 := by rw [← sq_abs u]; ring
    have hu4 : u ^ 4 ≤ |u| ^ 3 := by
      have hsq4 : u ^ 4 = |u| * |u| ^ 3 := by
        calc u ^ 4 = (u ^ 2) ^ 2 := by ring
          _ = (|u| ^ 2) ^ 2 := by rw [sq_abs]
          _ = |u| * |u| ^ 3 := by ring
      rw [hsq4]; exact mul_le_of_le_one_left (by positivity) hu
    rw [hdecomp]
    calc ‖(Complex.exp (Complex.I * u) - (1 + Complex.I * u - (u : ℂ) ^ 2 / 2)) +
            (((1 - u ^ 2 / 2) - Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ) +
            Complex.I * (u : ℂ) * ((1 - Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ)‖
        ≤ ‖Complex.exp (Complex.I * u) - (1 + Complex.I * u - (u : ℂ) ^ 2 / 2)‖ +
            ‖(((1 - u ^ 2 / 2) - Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ)‖ +
            ‖Complex.I * (u : ℂ) * ((1 - Real.exp (-(u ^ 2 / 2)) : ℝ) : ℂ)‖ := by
          refine (norm_add_le _ _).trans ?_; gcongr; exact norm_add_le _ _
      _ ≤ |u| ^ 3 / 6 + u ^ 4 / 8 + |u| ^ 3 / 2 := add_le_add (add_le_add h1 h2) h3
      _ ≤ 2 * |u| ^ 3 := by linarith [pow_nonneg (abs_nonneg u) 3]

/-- **McLeish pathwise product approximation**: if `|x j| ≤ ε` for all `j < m`, then for any
`t : ℝ`,
`‖exp (I * t * ∑_{j < m} x j) - mcleishProd x m t * exp (-(t^2 / 2) * ∑_{j < m} x j ^ 2)‖ ≤
2 * |t| ^ 3 * ε * ∑_{j < m} x j ^ 2`. -/
theorem norm_exp_sum_sub_mcleishProd_mul_exp_le (x : ℕ → ℝ) (m : ℕ) {ε : ℝ}
    (hx : ∀ j < m, |x j| ≤ ε) (t : ℝ) :
    ‖Complex.exp (Complex.I * t * ∑ j ∈ Finset.range m, x j) -
        mcleishProd x m t * Complex.exp (-((t : ℂ) ^ 2 / 2) * ∑ j ∈ Finset.range m, x j ^ 2)‖ ≤
      2 * |t| ^ 3 * ε * ∑ j ∈ Finset.range m, x j ^ 2 := by
  have h1 : Complex.exp (Complex.I * t * ∑ j ∈ Finset.range m, x j) =
      ∏ j ∈ Finset.range m, Complex.exp (Complex.I * (t * x j : ℝ)) := by
    rw [← Complex.exp_sum]; congr 1; push_cast; rw [Finset.mul_sum]
    exact Finset.sum_congr rfl fun _ _ ↦ by ring
  have h2 : mcleishProd x m t * Complex.exp (-((t : ℂ) ^ 2 / 2) * ∑ j ∈ Finset.range m, x j ^ 2) =
      ∏ j ∈ Finset.range m,
        ((1 + Complex.I * (t * x j : ℝ)) * Complex.exp (-((t * x j : ℝ) : ℂ) ^ 2 / 2)) := by
    rw [Finset.prod_mul_distrib, mcleishProd_def, ← Complex.exp_sum]; congr 1
    · exact Finset.prod_congr rfl fun _ _ ↦ by push_cast; ring
    · congr 1; push_cast; rw [Finset.mul_sum]; exact Finset.sum_congr rfl fun _ _ ↦ by ring
  rw [h1, h2]
  refine (TauCeti.norm_prod_sub_prod_le_sum_norm_sub (Finset.range m)
    (fun _ _ ↦ by rw [mul_comm]; exact (Complex.norm_exp_ofReal_mul_I _).le)
    (fun j _ ↦ norm_one_add_I_mul_mul_exp_neg_sq_div_two_le (t * x j))).trans ?_
  rw [Finset.mul_sum]; refine Finset.sum_le_sum fun j hj ↦ ?_
  refine (norm_exp_I_mul_sub_one_add_I_mul_mul_exp_neg_sq_div_two_le (t * x j)).trans ?_
  rw [abs_mul, mul_pow, show 2 * (|t| ^ 3 * |x j| ^ 3) = (2 * |t| ^ 3 * |x j|) * |x j| ^ 2 by ring,
    sq_abs]
  exact mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (hx j (Finset.mem_range.mp hj)) (by positivity)) (sq_nonneg _)

section Telescoping

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

private lemma mcleish_step_bound {Ω₀ : Type*} {m m₀ : MeasurableSpace Ω₀} {μ : Measure Ω₀}
    [IsProbabilityMeasure μ] (hm : m ≤ m₀) {ξ₀ v₀ S_ξ S_v : Ω₀ → ℝ} {M K t : ℝ}
    (hM : 0 ≤ M) (htM : |t| * M ≤ 1)
    (hξ_mem : MemLp ξ₀ 2 μ) (hξ_int : Integrable ξ₀ μ) (hξ_cond : μ[ξ₀ | m] =ᵐ[μ] 0)
    (hv_sm : StronglyMeasurable[m] v₀) (hv_ae : v₀ =ᵐ[μ] μ[fun ω ↦ ξ₀ ω ^ 2 | m])
    (hSξ_sm : StronglyMeasurable[m] S_ξ) (hSv_sm : StronglyMeasurable[m] S_v)
    (hbdd : ∀ᵐ ω ∂μ, |ξ₀ ω| ≤ M) (hSv_le : ∀ᵐ ω ∂μ, S_v ω + v₀ ω ≤ K) {Z₁ Z₀ : Ω₀ → ℂ}
    (hZ1_def : ∀ ω, Z₁ ω = Complex.exp (Complex.I * t * ((S_ξ ω + ξ₀ ω : ℝ) : ℂ) +
      (t : ℂ) ^ 2 / 2 * ((S_v ω + v₀ ω : ℝ) : ℂ)))
    (hZ0_def : ∀ ω, Z₀ ω = Complex.exp (Complex.I * t * (S_ξ ω : ℂ) +
      (t : ℂ) ^ 2 / 2 * (S_v ω : ℂ)))
    (hZ1_int : Integrable Z₁ μ) (hZ0_int : Integrable Z₀ μ) :
    ‖∫ ω, (Z₁ ω - Z₀ ω) ∂μ‖ ≤
      2 * Real.exp (t ^ 2 * K / 2) * |t| ^ 3 * M * ∫ ω, v₀ ω ∂μ := by
  have hsq_int : Integrable (fun ω ↦ ξ₀ ω ^ 2) μ := hξ_mem.integrable_sq
  have hv_int : Integrable v₀ μ := integrable_condExp.congr hv_ae.symm
  have hv_bounds : ∀ᵐ ω ∂μ, 0 ≤ v₀ ω ∧ v₀ ω ≤ M ^ 2 := by
    have h0 : (0 : Ω₀ → ℝ) ≤ᵐ[μ] μ[fun ω ↦ ξ₀ ω ^ 2 | m] :=
      condExp_nonneg (.of_forall fun _ ↦ sq_nonneg _)
    have hle : μ[fun ω ↦ ξ₀ ω ^ 2 | m] ≤ᵐ[μ] fun _ ↦ M ^ 2 := by
      refine (condExp_mono hsq_int (integrable_const (M ^ 2)) ?_).trans ?_
      · filter_upwards [hbdd] with ω hω
        rw [← sq_abs]; exact pow_le_pow_left₀ (abs_nonneg _) hω 2
      · rw [condExp_const hm (M ^ 2)]
    filter_upwards [hv_ae, h0, hle] with ω h1 h2 h3
    exact ⟨h1.symm ▸ h2, h1.symm ▸ h3⟩
  let F₀ : Ω₀ → ℂ := fun ω ↦ Complex.exp (Complex.I * t * (S_ξ ω : ℂ) +
    (t : ℂ) ^ 2 / 2 * ((S_v ω + v₀ ω : ℝ) : ℂ))
  have hF_sm : StronglyMeasurable[m] F₀ :=
    stronglyMeasurable_exp_I_mul_add hSξ_sm (hSv_sm.add hv_sm) t
  let C : ℝ := Real.exp (t ^ 2 * K / 2)
  have hC_pos : 0 ≤ C := (Real.exp_pos _).le
  let E_set : Set Ω₀ := {ω | ‖F₀ ω‖ ≤ C}
  have hEm : MeasurableSet[m] E_set :=
    (continuous_norm.comp_stronglyMeasurable hF_sm).measurable measurableSet_Iic
  let F_trunc : Ω₀ → ℂ := E_set.indicator F₀
  have hFt_sm : StronglyMeasurable[m] F_trunc := hF_sm.indicator hEm
  have hFt_bdd : ∀ ω, ‖F_trunc ω‖ ≤ C := fun ω ↦ by
    dsimp only [F_trunc]
    by_cases hω : ω ∈ E_set
    · rw [Set.indicator_of_mem hω]; exact hω
    · simp [hω, hC_pos]
  have hFt_ae : F_trunc =ᵐ[μ] F₀ := by
    filter_upwards [hSv_le] with ω hω
    refine Set.indicator_of_mem (show ‖F₀ ω‖ ≤ C from ?_) _
    have heq : F₀ ω = Complex.exp (Complex.I * ((t * S_ξ ω : ℝ) : ℂ) +
        ((t ^ 2 / 2 * (S_v ω + v₀ ω) : ℝ) : ℂ)) := by
      dsimp only [F₀]; congr 1; push_cast; ring
    rw [heq, Complex.norm_exp]
    simp only [Complex.add_re, Complex.I_mul_re, Complex.ofReal_im, neg_zero, zero_add,
      Complex.ofReal_re, C, Real.exp_le_exp]
    nlinarith [sq_nonneg t, hω]
  let R₁ : Ω₀ → ℂ := fun ω ↦ Complex.exp (Complex.I * (t * ξ₀ ω : ℝ)) -
    (1 + Complex.I * (t * ξ₀ ω : ℝ) - ((t * ξ₀ ω : ℝ) : ℂ) ^ 2 / 2)
  let R₂ : Ω₀ → ℂ := fun ω ↦ Complex.I * t * (ξ₀ ω : ℂ) -
    (t : ℂ) ^ 2 / 2 * ((ξ₀ ω ^ 2 - v₀ ω : ℝ) : ℂ)
  let R₃ : Ω₀ → ℂ := fun ω ↦
    (((1 - t ^ 2 * v₀ ω / 2) - Real.exp (-(t ^ 2 * v₀ ω / 2)) : ℝ) : ℂ)
  have hae_eq : (fun ω ↦ Z₁ ω - Z₀ ω) =ᵐ[μ]
      fun ω ↦ F_trunc ω * (R₁ ω + R₃ ω) + F_trunc ω * R₂ ω := by
    filter_upwards [hFt_ae] with ω hω
    have hZ1 : Z₁ ω = F₀ ω * Complex.exp (Complex.I * (t * ξ₀ ω : ℝ)) := by
      rw [hZ1_def ω]; dsimp only [F₀]; rw [← Complex.exp_add]; congr 1; push_cast; ring
    have hZ0 : Z₀ ω = F₀ ω * ((Real.exp (-(t ^ 2 * v₀ ω / 2)) : ℝ) : ℂ) := by
      rw [hZ0_def ω]; dsimp only [F₀]; rw [Complex.ofReal_exp, ← Complex.exp_add]
      congr 1; push_cast; ring
    rw [hZ1, hZ0, ← hω]; dsimp only [R₁, R₂, R₃]; push_cast; ring
  have hdiff_int : Integrable (fun ω ↦ ξ₀ ω ^ 2 - v₀ ω) μ := hsq_int.sub hv_int
  have hdiff_cond : μ[fun ω ↦ ξ₀ ω ^ 2 - v₀ ω | m] =ᵐ[μ] 0 := by
    refine (condExp_sub hsq_int hv_int m).trans ?_
    have hv_cond : μ[v₀ | m] = v₀ := condExp_of_stronglyMeasurable hm hv_sm hv_int
    filter_upwards [hv_ae] with ω hω; simp [Pi.sub_apply, hv_cond, hω]
  have hR2_int1 : Integrable (fun ω ↦ Complex.I * t * (F_trunc ω * (ξ₀ ω : ℂ))) μ :=
    (Integrable.bdd_mul (Complex.ofRealCLM.integrable_comp hξ_int)
      (hFt_sm.mono hm).aestronglyMeasurable (.of_forall hFt_bdd)).const_mul (Complex.I * t)
  have hR2_int2 : Integrable (fun ω ↦
      (t : ℂ) ^ 2 / 2 * (F_trunc ω * ((ξ₀ ω ^ 2 - v₀ ω : ℝ) : ℂ))) μ :=
    (Integrable.bdd_mul (Complex.ofRealCLM.integrable_comp hdiff_int)
      (hFt_sm.mono hm).aestronglyMeasurable (.of_forall hFt_bdd)).const_mul ((t : ℂ) ^ 2 / 2)
  have hR2_int : Integrable (fun ω ↦ F_trunc ω * R₂ ω) μ :=
    (hR2_int1.sub hR2_int2).congr (.of_forall fun ω ↦ by simp only [Pi.sub_apply, R₂]; ring)
  have hR2_zero : ∫ ω, F_trunc ω * R₂ ω ∂μ = 0 := by
    rw [show (fun ω ↦ F_trunc ω * R₂ ω) =
        fun ω ↦ Complex.I * t * (F_trunc ω * (ξ₀ ω : ℂ)) -
          (t : ℂ) ^ 2 / 2 * (F_trunc ω * ((ξ₀ ω ^ 2 - v₀ ω : ℝ) : ℂ)) by ext ω; dsimp [R₂]; ring,
      integral_sub hR2_int1 hR2_int2, integral_const_mul, integral_const_mul,
      integral_mul_of_condExp_ae_eq_zero hm hFt_sm hFt_bdd hξ_int hξ_cond,
      integral_mul_of_condExp_ae_eq_zero hm hFt_sm hFt_bdd hdiff_int hdiff_cond]; simp
  have htot_int : Integrable (fun ω ↦ F_trunc ω * (R₁ ω + R₃ ω) + F_trunc ω * R₂ ω) μ :=
    (hZ1_int.sub hZ0_int).congr hae_eq
  have hR13_int : Integrable (fun ω ↦ F_trunc ω * (R₁ ω + R₃ ω)) μ :=
    (htot_int.sub hR2_int).congr (.of_forall fun _ ↦ by simp only [Pi.sub_apply]; ring)
  rw [integral_congr_ae hae_eq, integral_add hR13_int hR2_int, hR2_zero, add_zero]
  let dom : Ω₀ → ℝ := fun ω ↦ C * |t| ^ 3 * M * (ξ₀ ω ^ 2 + v₀ ω)
  have hdom_int : Integrable dom μ := (hsq_int.add hv_int).const_mul (C * |t| ^ 3 * M)
  refine (norm_integral_le_integral_norm _).trans
    ((integral_mono_ae hR13_int.norm hdom_int ?_).trans_eq ?_)
  · filter_upwards [hbdd, hv_bounds] with ω hξ_le hv_le
    have hv_nn : 0 ≤ v₀ ω := hv_le.1
    have hb1 : ‖R₁ ω‖ ≤ |t| ^ 3 * M * ξ₀ ω ^ 2 := by
      refine (norm_exp_I_mul_sub_quadratic_le_cube (t * ξ₀ ω)).trans ?_
      rw [abs_mul, mul_pow, show |t| ^ 3 * |ξ₀ ω| ^ 3 / 6 =
        (|t| ^ 3 * |ξ₀ ω| / 6) * |ξ₀ ω| ^ 2 by ring, sq_abs]
      have hle : |t| ^ 3 * |ξ₀ ω| / 6 ≤ |t| ^ 3 * M := by
        have := mul_le_mul_of_nonneg_left hξ_le (show 0 ≤ |t| ^ 3 by positivity)
        linarith [show 0 ≤ |t| ^ 3 * M by positivity]
      exact mul_le_mul_of_nonneg_right hle (sq_nonneg _)
    have hb3 : ‖R₃ ω‖ ≤ |t| ^ 3 * M * v₀ ω := by
      dsimp only [R₃]; rw [Complex.norm_real, Real.norm_eq_abs]
      refine (abs_one_sub_sub_exp_neg_le (by positivity)).trans ?_
      have ht4 : t ^ 4 = |t| ^ 4 := by
        calc t ^ 4 = (t ^ 2) ^ 2 := by ring
          _ = (|t| ^ 2) ^ 2 := by rw [sq_abs]
          _ = |t| ^ 4 := by ring
      rw [show (t ^ 2 * v₀ ω / 2) ^ 2 / 2 = t ^ 4 * v₀ ω * v₀ ω / 8 by ring, ht4]
      have htv : |t| * v₀ ω ≤ M := by
        calc |t| * v₀ ω ≤ |t| * M ^ 2 := mul_le_mul_of_nonneg_left hv_le.2 (abs_nonneg t)
          _ = (|t| * M) * M := by ring
          _ ≤ 1 * M := mul_le_mul_of_nonneg_right htM hM
          _ = M := one_mul M
      have hle4 : |t| ^ 4 * v₀ ω ≤ |t| ^ 3 * M := by
        calc |t| ^ 4 * v₀ ω = |t| ^ 3 * (|t| * v₀ ω) := by ring
          _ ≤ |t| ^ 3 * M := mul_le_mul_of_nonneg_left htv (by positivity)
      have := mul_le_mul_of_nonneg_right hle4 hv_nn
      nlinarith [show 0 ≤ |t| ^ 3 * M * v₀ ω by positivity]
    calc ‖F_trunc ω * (R₁ ω + R₃ ω)‖
        = ‖F_trunc ω‖ * ‖R₁ ω + R₃ ω‖ := norm_mul _ _
      _ ≤ C * (‖R₁ ω‖ + ‖R₃ ω‖) :=
          mul_le_mul (hFt_bdd ω) (norm_add_le _ _) (norm_nonneg _) hC_pos
      _ ≤ C * (|t| ^ 3 * M * ξ₀ ω ^ 2 + |t| ^ 3 * M * v₀ ω) :=
          mul_le_mul_of_nonneg_left (add_le_add hb1 hb3) hC_pos
      _ = dom ω := by dsimp only [dom]; ring
  · dsimp only [dom]; rw [integral_const_mul, integral_add hsq_int hv_int]
    have hsq_eq_v : ∫ ω, ξ₀ ω ^ 2 ∂μ = ∫ ω, v₀ ω ∂μ := by
      rw [← integral_condExp hm, integral_congr_ae hv_ae.symm]
    rw [hsq_eq_v]; dsimp only [C]; ring

/-- **McLeish–Brown compensated exponential telescoping bound** (for any strongly `ℱ n j`-measurable
version `v n j` a.e.-equal to `(P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]`): if `0 ≤ M`, `|t| * M ≤ 1`,
`|ξ n j| ≤ M` a.e. for all `j < k n`, and `∑_{j < k n} v n j ≤ K` a.e., then
`‖(∫ ω, mcleishCompExp ξ v n (k n) t ω ∂P n) - 1‖ ≤ 2 * exp (t^2 * K / 2) * K * |t|^3 * M`. -/
theorem IsMartingaleDiffArray.norm_integral_mcleishCompExp_sub_one_le_of_ae_eq
    {ξ v : (n : ℕ) → ℕ → Ω n → ℝ} {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (hξ : IsMartingaleDiffArray ξ ℱ k P) {n : ℕ}
    (hv_sm : ∀ j < k n, StronglyMeasurable[ℱ n j] (v n j))
    (hv_ae : ∀ j < k n, v n j =ᵐ[P n] (P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j])
    {M K t : ℝ} (hM : 0 ≤ M) (htM : |t| * M ≤ 1)
    (hbdd : ∀ j < k n, ∀ᵐ ω ∂P n, |ξ n j ω| ≤ M)
    (hsum_le : ∀ᵐ ω ∂P n, ∑ j ∈ Finset.range (k n), v n j ω ≤ K) :
    ‖(∫ ω, mcleishCompExp ξ v n (k n) t ω ∂P n) - 1‖ ≤
      2 * Real.exp (t ^ 2 * K / 2) * K * |t| ^ 3 * M := by
  have hv_nn (j : ℕ) (hj : j < k n) : ∀ᵐ ω ∂P n, 0 ≤ v n j ω := by
    filter_upwards [hv_ae j hj, condExp_nonneg (μ := P n) (m := ℱ n j)
      (.of_forall fun ω ↦ sq_nonneg (ξ n j ω))] with ω h1 h2
    exact h1.symm ▸ h2
  have hv_int (j : ℕ) (hj : j < k n) : Integrable (v n j) (P n) :=
    integrable_condExp.congr (hv_ae j hj).symm
  have hall_nn : ∀ᵐ ω ∂P n, ∀ j < k n, 0 ≤ v n j ω := by
    have hfin : ∀ j : Fin (k n), ∀ᵐ ω ∂P n, 0 ≤ v n j.1 ω := fun j ↦ hv_nn j.1 j.2
    filter_upwards [eventually_all.mpr hfin] with ω hω j hj; exact hω ⟨j, hj⟩
  have hpref_le (p : ℕ) (hp : p ≤ k n) : ∀ᵐ ω ∂P n, ∑ j ∈ Finset.range p, v n j ω ≤ K := by
    filter_upwards [hall_nn, hsum_le] with ω hnn htot
    exact (Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_mono hp) fun j hj _ ↦
      hnn j (Finset.mem_range.mp hj)).trans htot
  have hZ_sm (p : ℕ) (hp : p ≤ k n) : StronglyMeasurable[ℱ n p] (mcleishCompExp ξ v n p t) :=
    stronglyMeasurable_exp_I_mul_add
      (Finset.stronglyMeasurable_fun_sum _ fun j hj ↦
        (hξ.stronglyMeasurable n ((Finset.mem_range.mp hj).trans_le hp)).mono
          ((ℱ n).mono (Nat.succ_le_of_lt (Finset.mem_range.mp hj))))
      (Finset.stronglyMeasurable_fun_sum _ fun j hj ↦
        (hv_sm j ((Finset.mem_range.mp hj).trans_le hp)).mono
          ((ℱ n).mono (Finset.mem_range.mp hj).le)) t
  have hZ_int (p : ℕ) (hp : p ≤ k n) : Integrable (mcleishCompExp ξ v n p t) (P n) := by
    refine Integrable.mono' (integrable_const (Real.exp (t ^ 2 * K / 2)))
      ((hZ_sm p hp).mono ((ℱ n).le p)).aestronglyMeasurable ?_
    filter_upwards [hpref_le p hp] with ω hω
    have heq : mcleishCompExp ξ v n p t ω =
        Complex.exp (Complex.I * ((t * ∑ j ∈ Finset.range p, ξ n j ω : ℝ) : ℂ) +
          ((t ^ 2 / 2 * ∑ j ∈ Finset.range p, v n j ω : ℝ) : ℂ)) := by
      rw [mcleishCompExp_def]; congr 1; push_cast; ring
    rw [heq, Complex.norm_exp]
    simp only [Complex.add_re, Complex.I_mul_re, Complex.ofReal_im, neg_zero, zero_add,
      Complex.ofReal_re, Real.exp_le_exp]
    nlinarith [sq_nonneg t, hω]
  have hstep (p : ℕ) (hp : p < k n) :
      ‖∫ ω, (mcleishCompExp ξ v n (p + 1) t ω - mcleishCompExp ξ v n p t ω) ∂P n‖ ≤
        2 * Real.exp (t ^ 2 * K / 2) * |t| ^ 3 * M * ∫ ω, v n p ω ∂P n := by
    refine mcleish_step_bound ((ℱ n).le p) hM htM (hξ.memLp n hp) (hξ.integrable n hp)
      (hξ.condExp_ae_eq_zero n hp) (hv_sm p hp) (hv_ae p hp)
      (Finset.stronglyMeasurable_fun_sum _ fun j hj ↦
        (hξ.stronglyMeasurable n ((Finset.mem_range.mp hj).trans hp)).mono
          ((ℱ n).mono (Nat.succ_le_of_lt (Finset.mem_range.mp hj))))
      (Finset.stronglyMeasurable_fun_sum _ fun j hj ↦
        (hv_sm j ((Finset.mem_range.mp hj).trans hp)).mono
          ((ℱ n).mono (Finset.mem_range.mp hj).le)) (hbdd p hp) ?_
      (fun ω ↦ by rw [mcleishCompExp_def, Finset.sum_range_succ, Finset.sum_range_succ])
      (fun ω ↦ mcleishCompExp_def ξ v n p t ω)
      (hZ_int (p + 1) (Nat.succ_le_of_lt hp)) (hZ_int p hp.le)
    filter_upwards [hpref_le (p + 1) (Nat.succ_le_of_lt hp)] with ω hω
    simpa [Finset.sum_range_succ] using hω
  have htele : (∫ ω, mcleishCompExp ξ v n (k n) t ω ∂P n) - 1 =
      ∑ p ∈ Finset.range (k n),
        ∫ ω, (mcleishCompExp ξ v n (p + 1) t ω - mcleishCompExp ξ v n p t ω) ∂P n := by
    rw [← integral_finsetSum (Finset.range (k n))
      (f := fun p ω ↦ mcleishCompExp ξ v n (p + 1) t ω - mcleishCompExp ξ v n p t ω)
      fun p hp ↦ (hZ_int (p + 1) (Nat.succ_le_of_lt (Finset.mem_range.mp hp))).sub
        (hZ_int p (Finset.mem_range.mp hp).le)]
    have hpt (ω : Ω n) : ∑ p ∈ Finset.range (k n),
        (mcleishCompExp ξ v n (p + 1) t ω - mcleishCompExp ξ v n p t ω) =
        mcleishCompExp ξ v n (k n) t ω - 1 := by
      rw [Finset.sum_range_sub (fun p ↦ mcleishCompExp ξ v n p t ω), mcleishCompExp_zero_step]
    simp_rw [hpt]
    rw [integral_sub (hZ_int (k n) le_rfl) (integrable_const (1 : ℂ)), integral_const]; simp
  rw [htele]
  calc ‖∑ p ∈ Finset.range (k n),
          ∫ ω, (mcleishCompExp ξ v n (p + 1) t ω - mcleishCompExp ξ v n p t ω) ∂P n‖
      ≤ ∑ p ∈ Finset.range (k n),
          ‖∫ ω, (mcleishCompExp ξ v n (p + 1) t ω - mcleishCompExp ξ v n p t ω) ∂P n‖ :=
        norm_sum_le _ _
    _ ≤ ∑ p ∈ Finset.range (k n),
          2 * Real.exp (t ^ 2 * K / 2) * |t| ^ 3 * M * ∫ ω, v n p ω ∂P n :=
        Finset.sum_le_sum fun p hp ↦ hstep p (Finset.mem_range.mp hp)
    _ = 2 * Real.exp (t ^ 2 * K / 2) * |t| ^ 3 * M *
          ∫ ω, (∑ p ∈ Finset.range (k n), v n p ω) ∂P n := by
        rw [← Finset.mul_sum, ← integral_finsetSum _ fun p hp ↦ hv_int p (Finset.mem_range.mp hp)]
    _ ≤ 2 * Real.exp (t ^ 2 * K / 2) * |t| ^ 3 * M * K := by
        refine mul_le_mul_of_nonneg_left ?_ (by positivity)
        refine (integral_mono_ae (integrable_finsetSum _ fun p hp ↦
          hv_int p (Finset.mem_range.mp hp)) (integrable_const K) hsum_le).trans_eq ?_
        simp
    _ = 2 * Real.exp (t ^ 2 * K / 2) * K * |t| ^ 3 * M := by ring

/-- **McLeish–Brown compensated exponential telescoping bound** for the canonical conditional
variance array `v_{n,j} = (P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]`: if `0 ≤ M`, `|t| * M ≤ 1`,
`|ξ n j| ≤ M` a.e. for all `j < k n`, and `rowPredictableQuadVar ξ ℱ k P n ≤ K` a.e., then
`‖(∫ ω, mcleishCompExp ξ (fun n j ↦ (P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) n (k n) t ω ∂P n) - 1‖
≤ 2 * exp (t^2 * K / 2) * K * |t|^3 * M`. -/
theorem IsMartingaleDiffArray.norm_integral_mcleishCompExp_sub_one_le
    {ξ : (n : ℕ) → ℕ → Ω n → ℝ} {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (hξ : IsMartingaleDiffArray ξ ℱ k P) {n : ℕ} {M K t : ℝ} (hM : 0 ≤ M)
    (htM : |t| * M ≤ 1) (hbdd : ∀ j < k n, ∀ᵐ ω ∂P n, |ξ n j ω| ≤ M)
    (hsum_le : ∀ᵐ ω ∂P n, rowPredictableQuadVar ξ ℱ k P n ω ≤ K) :
    ‖(∫ ω, mcleishCompExp ξ (fun n' j ↦ (P n')[fun ω' ↦ ξ n' j ω' ^ 2 | ℱ n' j])
          n (k n) t ω ∂P n) - 1‖ ≤
      2 * Real.exp (t ^ 2 * K / 2) * K * |t| ^ 3 * M :=
  hξ.norm_integral_mcleishCompExp_sub_one_le_of_ae_eq
    (fun _ _ ↦ stronglyMeasurable_condExp) (fun _ _ ↦ EventuallyEq.rfl) hM htM hbdd
    (hsum_le.mono fun ω hω ↦ by rwa [rowPredictableQuadVar_def] at hω)

end Telescoping

end McLeishApproximation

/-! ### Univariate and Multivariate Martingale Difference Array Central Limit Theorems -/

section MartingaleArrayCLT

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

private lemma tendsto_integral_exp_of_bounded_quadVar {ξ_t v_t : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {M' : ℕ → ℝ} {v : ℝ≥0} {K : ℝ}
    (hξt_mda : IsMartingaleDiffArray ξ_t ℱ k P)
    (hvt_sm : ∀ n j, StronglyMeasurable[ℱ n j] (v_t n j))
    (hvt_ae : ∀ n, ∀ j < k n, v_t n j =ᵐ[P n] (P n)[fun ω' ↦ ξ_t n j ω' ^ 2 | ℱ n j])
    (hVt_le_K : ∀ n ω, ∑ j ∈ Finset.range (k n), v_t n j ω ≤ K)
    (hVt_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |(∑ j ∈ Finset.range (k n), v_t n j ω) - (v : ℝ)|})
        atTop (𝓝 0))
    (hM'_nn : ∀ n, 0 ≤ M' n) (hM'_tendsto : Tendsto M' atTop (𝓝 0))
    (hξt_bdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, |ξ_t n j ω| ≤ M' n) (t : ℝ) :
    Tendsto (fun n ↦ ∫ ω, Complex.exp (Complex.I * t * ∑ j ∈ Finset.range (k n), ξ_t n j ω) ∂P n)
      atTop (𝓝 (Complex.exp (-(v : ℝ) * t ^ 2 / 2))) := by
  let S_tilde : (n : ℕ) → Ω n → ℝ := fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ_t n j ω
  let V_tilde : (n : ℕ) → Ω n → ℝ := fun n ω ↦ ∑ j ∈ Finset.range (k n), v_t n j ω
  have hZ_tendsto : Tendsto
      (fun n ↦ ∫ ω, mcleishCompExp ξ_t v_t n (k n) t ω ∂P n) atTop (𝓝 1) := by
    rw [tendsto_iff_norm_sub_tendsto_zero]
    have hub : Tendsto
        (fun n ↦ 2 * Real.exp (t ^ 2 * K / 2) * K * |t| ^ 3 * M' n) atTop (𝓝 0) := by
      simpa using hM'_tendsto.const_mul (2 * Real.exp (t ^ 2 * K / 2) * K * |t| ^ 3)
    have hev_tM : ∀ᶠ n in atTop, |t| * M' n ≤ 1 := by
      have ht0 : Tendsto (fun n ↦ |t| * M' n) atTop (𝓝 0) := by
        simpa using hM'_tendsto.const_mul |t|
      exact (tendsto_order.mp ht0).2 1 zero_lt_one |>.mono fun _ h ↦ h.le
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
      (.of_forall fun _ ↦ norm_nonneg _) ?_
    filter_upwards [hev_tM] with n hn
    exact hξt_mda.norm_integral_mcleishCompExp_sub_one_le_of_ae_eq
      (fun j _ ↦ hvt_sm n j) (hvt_ae n) (hM'_nn n) hn (hξt_bdd n) (.of_forall (hVt_le_K n))
  let g_exp : ℂ := Complex.exp (-(v : ℝ) * t ^ 2 / 2)
  have hSt_sm (n : ℕ) : StronglyMeasurable (S_tilde n) :=
    Finset.stronglyMeasurable_fun_sum _ fun j hj ↦
      hξt_mda.stronglyMeasurable_ambient n (Finset.mem_range.mp hj)
  have hVt_sm (n : ℕ) : StronglyMeasurable (V_tilde n) :=
    Finset.stronglyMeasurable_fun_sum _ fun j _ ↦ (hvt_sm n j).mono ((ℱ n).le j)
  let G₂ : (n : ℕ) → Ω n → ℂ := fun n ω ↦
    Complex.exp (Complex.I * t * (S_tilde n ω : ℂ)) -
      mcleishCompExp ξ_t v_t n (k n) t ω * g_exp
  have hG₂_norm (n : ℕ) (ω : Ω n) :
      ‖G₂ n ω‖ = |1 - Real.exp (t ^ 2 * (V_tilde n ω - (v : ℝ)) / 2)| := by
    have hfac : G₂ n ω = Complex.exp (Complex.I * ((t * S_tilde n ω : ℝ) : ℂ)) *
        (((1 - Real.exp (t ^ 2 * (V_tilde n ω - (v : ℝ)) / 2) : ℝ) : ℂ)) := by
      dsimp only [G₂, g_exp, S_tilde, V_tilde]
      rw [mcleishCompExp_def, Complex.ofReal_sub, Complex.ofReal_one, Complex.ofReal_exp, mul_sub,
        mul_one, ← Complex.exp_add, ← Complex.exp_add]; congr 1
      · congr 1; push_cast; ring
      · congr 1; push_cast; ring
    rw [hfac, norm_mul, mul_comm Complex.I, Complex.norm_exp_ofReal_mul_I, one_mul,
      Complex.norm_real, Real.norm_eq_abs]
  have hG₂_bdd (n : ℕ) (ω : Ω n) : ‖G₂ n ω‖ ≤ 1 + Real.exp (t ^ 2 * K / 2) := by
    rw [hG₂_norm]; refine (abs_sub _ _).trans ?_
    rw [abs_one, abs_of_pos (Real.exp_pos _)]; gcongr
    nlinarith [sq_nonneg t, hVt_le_K n ω, v.coe_nonneg]
  have hG₂_meas (n : ℕ) : AEStronglyMeasurable (G₂ n) (P n) :=
    ((Complex.continuous_exp.comp_stronglyMeasurable
      ((Complex.continuous_ofReal.comp_stronglyMeasurable (hSt_sm n)).const_mul
        (Complex.I * t))).sub
        ((stronglyMeasurable_exp_I_mul_add (hSt_sm n) (hVt_sm n) t).mul_const
          g_exp)).aestronglyMeasurable
  have hG₂_prob : ∀ η : ℝ, 0 < η → Tendsto (fun n ↦ (P n).real {ω | η ≤ ‖G₂ n ω‖}) atTop (𝓝 0) := by
    intro η hη
    have hcont : ContinuousAt (fun x : ℝ ↦ |1 - Real.exp (t ^ 2 * (x - (v : ℝ)) / 2)|) (v : ℝ) :=
      by fun_prop
    obtain ⟨δ, hδ_pos, hδ⟩ := Metric.continuousAt_iff.mp hcont η hη
    refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ measureReal_mono fun ω hω ↦ ?_)
      (hVt_prob δ hδ_pos)
    simp only [Set.mem_ofPred_eq, hG₂_norm] at hω ⊢
    by_contra hlt; push Not at hlt
    have hlt' := hδ (by simpa [Real.dist_eq] using hlt)
    rw [show |1 - Real.exp (t ^ 2 * ((v : ℝ) - (v : ℝ)) / 2)| = 0 by simp,
      Real.dist_eq, sub_zero, abs_abs] at hlt'
    linarith
  have hdiff : Tendsto (fun n ↦
      (∫ ω, Complex.exp (Complex.I * t * (S_tilde n ω : ℂ)) ∂P n) -
        (∫ ω, mcleishCompExp ξ_t v_t n (k n) t ω ∂P n) * g_exp) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero]
    refine squeeze_zero (fun _ ↦ norm_nonneg _) (fun n ↦ ?_)
      (tendsto_integral_norm_of_bdd_of_tendsto_measure hG₂_meas hG₂_bdd hG₂_prob)
    have hint2 : Integrable (mcleishCompExp ξ_t v_t n (k n) t) (P n) :=
      Integrable.mono' (integrable_const (Real.exp (t ^ 2 * K / 2)))
        (stronglyMeasurable_exp_I_mul_add (hSt_sm n) (hVt_sm n) t).aestronglyMeasurable
        (.of_forall fun ω ↦ by
          have heq : mcleishCompExp ξ_t v_t n (k n) t ω =
              Complex.exp (Complex.I * ((t * S_tilde n ω : ℝ) : ℂ) +
                ((t ^ 2 / 2 * V_tilde n ω : ℝ) : ℂ)) := by
            rw [mcleishCompExp_def]; dsimp only [S_tilde, V_tilde]; congr 1; push_cast; ring
          rw [heq, Complex.norm_exp]
          simp only [Complex.add_re, Complex.I_mul_re, Complex.ofReal_im, neg_zero, zero_add,
            Complex.ofReal_re, Real.exp_le_exp]
          nlinarith [sq_nonneg t, hVt_le_K n ω])
    rw [← integral_mul_const, ← integral_sub (integrable_exp_I_mul (hSt_sm n) t)
      (hint2.mul_const g_exp)]
    exact norm_integral_le_integral_norm (G₂ n)
  have hprod : Tendsto
      (fun n ↦ (∫ ω, mcleishCompExp ξ_t v_t n (k n) t ω ∂P n) * g_exp) atTop
      (𝓝 g_exp) := by simpa using hZ_tendsto.mul_const g_exp
  simpa [S_tilde, g_exp] using hdiff.add hprod

/-- **Univariate martingale difference array central limit theorem (integral characteristic
function form)**: let `ξ` be a real square-integrable martingale difference array on probability
spaces `(P n)`. If `M n → 0` bounds `|ξ n j| ≤ M n` `P n`-a.e. for all `n` and `j < k n`, and
`rowPredictableQuadVar ξ ℱ k P n` converges in `P n`-probability to `v : ℝ≥0`, then
`∫ ω, exp (I * t * ∑_{j < k n} ξ n j ω) ∂P n → exp (-v * t^2 / 2)` for every `t : ℝ`. -/
theorem IsMartingaleDiffArray.tendsto_integral_exp_I_mul_sum {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {M : ℕ → ℝ} {v : ℝ≥0}
    (hξ : IsMartingaleDiffArray ξ ℱ k P) (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, |ξ n j ω| ≤ M n)
    (hV_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|})
        atTop (𝓝 0))
    (t : ℝ) :
    Tendsto (fun n ↦ ∫ ω, Complex.exp (Complex.I * t * ∑ j ∈ Finset.range (k n), ξ n j ω) ∂P n)
      atTop (𝓝 (Complex.exp (-(v : ℝ) * t ^ 2 / 2))) := by
  let v₀ : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦
    max 0 (((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω)
  have hv₀_sm (n j : ℕ) : StronglyMeasurable[ℱ n j] (v₀ n j) :=
    (continuous_const.max continuous_id).comp_stronglyMeasurable stronglyMeasurable_condExp
  have hv₀_nn (n j : ℕ) (ω : Ω n) : 0 ≤ v₀ n j ω := le_max_left _ _
  have hv₀_ae (n j : ℕ) : v₀ n j =ᵐ[P n] (P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j] := by
    filter_upwards [condExp_nonneg (μ := P n) (m := ℱ n j)
      (.of_forall fun ω ↦ sq_nonneg (ξ n j ω))] with ω hω
    exact max_eq_right hω
  let V₀ : (n : ℕ) → Ω n → ℝ := fun n ω ↦ ∑ j ∈ Finset.range (k n), v₀ n j ω
  have hV₀_ae (n : ℕ) : rowPredictableQuadVar ξ ℱ k P n =ᵐ[P n] V₀ n := by
    have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P n,
        ((P n)[fun ω' ↦ ξ n j.1 ω' ^ 2 | ℱ n j.1]) ω = v₀ n j.1 ω :=
      fun j ↦ (hv₀_ae n j.1).symm
    filter_upwards [eventually_all.mpr hall] with ω hω
    rw [rowPredictableQuadVar_def]
    exact Finset.sum_congr rfl fun j hj ↦ hω ⟨j, Finset.mem_range.mp hj⟩
  have hV₀_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |V₀ n ω - (v : ℝ)|}) atTop (𝓝 0) :=
    tendsto_measureReal_abs_sub_ge_congr hV₀_ae hV_prob
  let K : ℝ := (v : ℝ) + 1
  have hK_pos : 0 < K := by positivity
  let H : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦
    if ∑ r ∈ Finset.range (j + 1), v₀ n r ω ≤ K then 1 else 0
  have hH_sm (n j : ℕ) : StronglyMeasurable[ℱ n j] (H n j) := by
    have hsum : StronglyMeasurable[ℱ n j] (fun ω ↦ ∑ r ∈ Finset.range (j + 1), v₀ n r ω) :=
      Finset.stronglyMeasurable_fun_sum _ fun r hr ↦
        (hv₀_sm n r).mono ((ℱ n).mono (Nat.lt_succ_iff.mp (Finset.mem_range.mp hr)))
    have hs : MeasurableSet[ℱ n j] {ω | ∑ r ∈ Finset.range (j + 1), v₀ n r ω ≤ K} :=
      hsum.measurable measurableSet_Iic
    have heq : H n j = {ω | ∑ r ∈ Finset.range (j + 1), v₀ n r ω ≤ K}.indicator (fun _ ↦ 1) := by
      ext ω; by_cases hω : ∑ r ∈ Finset.range (j + 1), v₀ n r ω ≤ K <;> simp [H, hω]
    rw [heq]; exact (@stronglyMeasurable_const _ _ (ℱ n j) _ _).indicator hs
  have hH_sq (n j : ℕ) (ω : Ω n) : H n j ω ^ 2 = H n j ω := by
    by_cases hω : ∑ r ∈ Finset.range (j + 1), v₀ n r ω ≤ K <;> simp [H, hω]
  have hH_abs (n j : ℕ) (ω : Ω n) : |H n j ω| ≤ 1 := by
    by_cases hω : ∑ r ∈ Finset.range (j + 1), v₀ n r ω ≤ K <;> simp [H, hω]
  let ξ_tilde : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦ H n j ω * ξ n j ω
  let v_tilde : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦ H n j ω * v₀ n j ω
  have hξt_mda : IsMartingaleDiffArray ξ_tilde ℱ k P :=
    hξ.bdd_mul (fun n j _ ↦ hH_sm n j) (fun n j _ ↦ ⟨1, hH_abs n j⟩)
  have hvt_sm (n j : ℕ) : StronglyMeasurable[ℱ n j] (v_tilde n j) := (hH_sm n j).mul (hv₀_sm n j)
  have hvt_ae (n : ℕ) (j : ℕ) (hj : j < k n) :
      v_tilde n j =ᵐ[P n] (P n)[fun ω' ↦ ξ_tilde n j ω' ^ 2 | ℱ n j] := by
    filter_upwards [hξ.condExp_bdd_mul_sq_ae_eq hj (hH_sm n j) (hH_abs n j), hv₀_ae n j]
      with ω hω1 hω2
    dsimp only [v_tilde, ξ_tilde] at hω1 ⊢; rw [hω1, hH_sq n j ω, hω2]
  let V_tilde : (n : ℕ) → Ω n → ℝ := fun n ω ↦ ∑ j ∈ Finset.range (k n), v_tilde n j ω
  have hVt_le_K (n : ℕ) (ω : Ω n) : V_tilde n ω ≤ K :=
    sum_indicator_prefix_le hK_pos.le fun j _ ↦ hv₀_nn n j ω
  let A : (n : ℕ) → Set (Ω n) := fun n ↦ {ω | V₀ n ω ≤ K}
  have hA_compl_prob : Tendsto (fun n ↦ (P n).real (A n)ᶜ) atTop (𝓝 0) := by
    refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ measureReal_mono fun ω hω ↦ ?_)
      (hV₀_prob 1 zero_lt_one)
    simp only [Set.mem_compl_iff, Set.mem_ofPred_eq, not_le, A, K] at hω
    change 1 ≤ |V₀ n ω - (v : ℝ)|
    exact le_abs.mpr (Or.inl (by linarith))
  have hH_eq_one_on_A (n : ℕ) {ω : Ω n} (hω : ω ∈ A n) {j : ℕ} (hj : j < k n) :
      H n j ω = 1 :=
    ite_eq_left ((Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_mono (Nat.succ_le_of_lt hj))
      fun r _ _ ↦ hv₀_nn n r ω).trans hω)
  let S_row : (n : ℕ) → Ω n → ℝ := fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω
  let S_tilde : (n : ℕ) → Ω n → ℝ := fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ_tilde n j ω
  have hSt_eq_on_A (n : ℕ) {ω : Ω n} (hω : ω ∈ A n) : S_tilde n ω = S_row n ω :=
    Finset.sum_congr rfl fun j hj ↦ by
      simp [ξ_tilde, hH_eq_one_on_A n hω (Finset.mem_range.mp hj)]
  have hVt_eq_on_A (n : ℕ) {ω : Ω n} (hω : ω ∈ A n) : V_tilde n ω = V₀ n ω :=
    Finset.sum_congr rfl fun j hj ↦ by
      simp [v_tilde, hH_eq_one_on_A n hω (Finset.mem_range.mp hj)]
  have hVt_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |V_tilde n ω - (v : ℝ)|}) atTop (𝓝 0) := fun ε hε ↦ by
    refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ ?_)
      (by simpa using (hV₀_prob ε hε).add hA_compl_prob)
    refine (measureReal_mono fun ω hω ↦ ?_).trans (measureReal_union_le _ _)
    by_cases hA : ω ∈ A n
    · left; simpa [hVt_eq_on_A n hA] using hω
    · exact Or.inr hA
  let M' : ℕ → ℝ := fun n ↦ max (0 : ℝ) (M n)
  have hM'_tendsto : Tendsto M' atTop (𝓝 0) := by
    simpa [M'] using (tendsto_const_nhds (x := (0 : ℝ))).max hM_tendsto
  have hξt_bdd (n : ℕ) (j : ℕ) (hj : j < k n) : ∀ᵐ ω ∂P n, |ξ_tilde n j ω| ≤ M' n := by
    filter_upwards [hbdd n j hj] with ω hω
    calc |H n j ω * ξ n j ω| = |H n j ω| * |ξ n j ω| := abs_mul _ _
      _ ≤ 1 * M' n := mul_le_mul (hH_abs n j ω) (hω.trans (le_max_right _ _)) (abs_nonneg _)
          zero_le_one
      _ = M' n := one_mul _
  have hSt_int_tendsto := tendsto_integral_exp_of_bounded_quadVar hξt_mda hvt_sm hvt_ae hVt_le_K
    hVt_prob (fun _ ↦ le_max_left _ _) hM'_tendsto hξt_bdd t
  have hS_sm (n : ℕ) : StronglyMeasurable (S_row n) :=
    Finset.stronglyMeasurable_fun_sum _ fun j hj ↦
      hξ.stronglyMeasurable_ambient n (Finset.mem_range.mp hj)
  have hSt_sm (n : ℕ) : StronglyMeasurable (S_tilde n) :=
    Finset.stronglyMeasurable_fun_sum _ fun j hj ↦
      hξt_mda.stronglyMeasurable_ambient n (Finset.mem_range.mp hj)
  have hAm (n : ℕ) : MeasurableSet (A n) :=
    (Finset.stronglyMeasurable_fun_sum _ fun j _ ↦
      (hv₀_sm n j).mono ((ℱ n).le j)).measurable measurableSet_Iic
  have hdiff_S : Tendsto (fun n ↦
      (∫ ω, Complex.exp (Complex.I * t * (S_row n ω : ℂ)) ∂P n) -
        ∫ ω, Complex.exp (Complex.I * t * (S_tilde n ω : ℂ)) ∂P n) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero]
    refine squeeze_zero (fun _ ↦ norm_nonneg _) (fun n ↦ ?_)
      (by simpa using hA_compl_prob.const_mul (2 : ℝ))
    have hintS := integrable_exp_I_mul (μ := P n) (hS_sm n) t
    have hintSt := integrable_exp_I_mul (μ := P n) (hSt_sm n) t
    rw [← integral_sub hintS hintSt]
    refine (norm_integral_le_integral_norm _).trans ?_
    let dom : Ω n → ℝ := (A n)ᶜ.indicator (fun _ ↦ 2)
    have hdom_int : Integrable dom (P n) :=
      (integrable_const (2 : ℝ)).integrableOn.integrable_indicator (hAm n).compl
    refine (integral_mono (hintS.sub hintSt).norm hdom_int fun ω ↦ ?_).trans_eq ?_
    · dsimp only [dom, Pi.sub_apply]
      by_cases hω : ω ∈ A n
      · simp [not_not_intro hω, hSt_eq_on_A n hω]
      · have hc : ω ∈ (A n)ᶜ := hω
        rw [Set.indicator_of_mem hc]
        have hn1 : ‖Complex.exp (Complex.I * t * (S_row n ω : ℂ))‖ = 1 := by
          rw [show Complex.I * t * (S_row n ω : ℂ) = (t * S_row n ω : ℝ) * Complex.I by
            push_cast; ring]; exact Complex.norm_exp_ofReal_mul_I _
        have hn2 : ‖Complex.exp (Complex.I * t * (S_tilde n ω : ℂ))‖ = 1 := by
          rw [show Complex.I * t * (S_tilde n ω : ℂ) = (t * S_tilde n ω : ℝ) * Complex.I by
            push_cast; ring]; exact Complex.norm_exp_ofReal_mul_I _
        exact (norm_sub_le _ _).trans (by linarith)
    · rw [integral_indicator (hAm n).compl, setIntegral_const, smul_eq_mul, mul_comm]
  simpa [S_row, S_tilde] using hdiff_S.add hSt_int_tendsto

/-- **Univariate martingale difference array CLT (`charFun` exponential form)**: under the
hypotheses of `ProbabilityTheory.IsMartingaleDiffArray.tendsto_integral_exp_I_mul_sum`, the
characteristic functions of the row sums converge pointwise to `t ↦ exp (-v * t^2 / 2)`. -/
theorem IsMartingaleDiffArray.tendsto_charFun_sum_exp {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {M : ℕ → ℝ} {v : ℝ≥0}
    (hξ : IsMartingaleDiffArray ξ ℱ k P) (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, |ξ n j ω| ≤ M n)
    (hV_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|})
        atTop (𝓝 0))
    (t : ℝ) :
    Tendsto (fun n ↦ charFun ((P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω)) t)
      atTop (𝓝 (Complex.exp (-(v : ℝ) * t ^ 2 / 2))) := by
  refine (hξ.tendsto_integral_exp_I_mul_sum hM_tendsto hbdd hV_prob t).congr fun n ↦ ?_
  have hmeas : AEMeasurable (fun ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω) (P n) :=
    Finset.aemeasurable_fun_sum _ fun j hj ↦ (hξ.memLp n (Finset.mem_range.mp hj)).aemeasurable
  rw [charFun_apply_real, integral_map hmeas (by fun_prop)]
  exact integral_congr_ae (.of_forall fun _ ↦ by ring_nf)

/-- **Univariate martingale difference array CLT (`charFun (gaussianReal 0 v)` form)**. -/
theorem IsMartingaleDiffArray.tendsto_charFun_sum {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {M : ℕ → ℝ} {v : ℝ≥0}
    (hξ : IsMartingaleDiffArray ξ ℱ k P) (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, |ξ n j ω| ≤ M n)
    (hV_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|})
        atTop (𝓝 0))
    (t : ℝ) :
    Tendsto (fun n ↦ charFun ((P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω)) t)
      atTop (𝓝 (charFun (gaussianReal 0 v) t)) := by
  have hgauss : charFun (gaussianReal 0 v) t = Complex.exp (-(v : ℝ) * t ^ 2 / 2) := by
    rw [charFun_gaussianReal]; simp [neg_div]
  rw [hgauss]; exact hξ.tendsto_charFun_sum_exp hM_tendsto hbdd hV_prob t

/-- **Univariate martingale difference array CLT (`ProbabilityMeasure` weak-convergence form)**. -/
theorem IsMartingaleDiffArray.tendsto_probabilityMeasure_map_sum {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {M : ℕ → ℝ} {v : ℝ≥0}
    (hξ : IsMartingaleDiffArray ξ ℱ k P) (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, |ξ n j ω| ≤ M n)
    (hV_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|})
        atTop (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n ↦ ⟨(P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω), inferInstance⟩)
      atTop (𝓝 ⟨gaussianReal 0 v, inferInstance⟩) :=
  ProbabilityMeasure.tendsto_of_tendsto_charFun fun t ↦
    hξ.tendsto_charFun_sum hM_tendsto hbdd hV_prob t

/-- **Univariate martingale difference array CLT (`TendstoInDistribution` form)**: if `ξ` is a real
square-integrable martingale difference array with asymptotic almost-sure bound `M n → 0` and row
predictable quadratic variation converging in `P n`-probability to `v : ℝ≥0`, then the row sums
converge in distribution to any random variable `Z` with law `gaussianReal 0 v`. -/
theorem IsMartingaleDiffArray.tendstoInDistribution_sum {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*} {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'}
    [IsProbabilityMeasure P'] {Z : Ω' → ℝ} {M : ℕ → ℝ} {v : ℝ≥0}
    (hξ : IsMartingaleDiffArray ξ ℱ k P) (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, |ξ n j ω| ≤ M n)
    (hV_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|})
        atTop (𝓝 0))
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω) atTop Z P P' := by
  refine TendstoInDistribution.of_tendsto_charFun
    (fun n ↦ Finset.aemeasurable_fun_sum _ fun j hj ↦
      (hξ.memLp n (Finset.mem_range.mp hj)).aemeasurable) hZ.aemeasurable fun t ↦ ?_
  rw [hZ.map_eq]; exact hξ.tendsto_charFun_sum hM_tendsto hbdd hV_prob t

/-- **Univariate martingale difference array CLT under almost-everywhere quadratic-variation
convergence** on a common probability space `(Ω₀, P₀)`. -/
theorem IsMartingaleDiffArray.tendstoInDistribution_sum_of_ae_tendsto {Ω₀ : Type*}
    {mΩ₀ : MeasurableSpace Ω₀} {P₀ : Measure Ω₀} [IsProbabilityMeasure P₀]
    {ξ : ℕ → ℕ → Ω₀ → ℝ} {ℱ : ℕ → Filtration ℕ mΩ₀} {k : ℕ → ℕ}
    {Ω' : Type*} {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P']
    {Z : Ω' → ℝ} {M : ℕ → ℝ} {v : ℝ≥0}
    (hξ : IsMartingaleDiffArray ξ ℱ k (fun _ ↦ P₀)) (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P₀, |ξ n j ω| ≤ M n)
    (hV_ae : ∀ᵐ ω ∂P₀, Tendsto (fun n ↦ rowPredictableQuadVar ξ ℱ k (fun _ ↦ P₀) n ω)
      atTop (𝓝 (v : ℝ)))
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω)
      atTop Z (fun _ ↦ P₀) P' := by
  refine hξ.tendstoInDistribution_sum hM_tendsto hbdd (fun ε hε ↦ ?_) hZ
  have htend := tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (integrable_rowPredictableQuadVar ξ ℱ k (fun _ ↦ P₀) n).aestronglyMeasurable) hV_ae
  simpa [Real.norm_eq_abs] using (tendstoInMeasure_iff_measureReal_norm.mp htend) ε hε

/-- **Univariate martingale difference array CLT under `L¹` quadratic-variation convergence**: if
`∫ ω, |rowPredictableQuadVar ξ ℱ k P n ω - v| ∂P n → 0`, then the row sums converge in distribution
to `gaussianReal 0 v`. -/
theorem IsMartingaleDiffArray.tendstoInDistribution_sum_of_tendsto_l1 {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*} {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'}
    [IsProbabilityMeasure P'] {Z : Ω' → ℝ} {M : ℕ → ℝ} {v : ℝ≥0}
    (hξ : IsMartingaleDiffArray ξ ℱ k P) (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, |ξ n j ω| ≤ M n)
    (hV_l1 : Tendsto (fun n ↦ ∫ ω, |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)| ∂P n)
      atTop (𝓝 0))
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω) atTop Z P P' := by
  refine hξ.tendstoInDistribution_sum hM_tendsto hbdd (fun ε hε ↦ ?_) hZ
  refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ ?_)
    (by simpa using hV_l1.const_mul ε⁻¹)
  have hdiff_int : Integrable (fun ω ↦ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|) (P n) :=
    ((integrable_rowPredictableQuadVar ξ ℱ k P n).sub (integrable_const (v : ℝ))).abs
  let E_ev : Set (Ω n) := {ω | ε ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|}
  have hEm : NullMeasurableSet E_ev (P n) :=
    hdiff_int.aemeasurable.nullMeasurable measurableSet_Ici
  refine (le_inv_mul_iff₀ hε).mpr ?_
  calc ε * (P n).real E_ev
      = ∫ _ in E_ev, ε ∂P n := by rw [setIntegral_const, smul_eq_mul, mul_comm]
    _ ≤ ∫ ω in E_ev, |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)| ∂P n :=
        setIntegral_mono_on₀ (integrable_const ε) hdiff_int.integrableOn hEm fun _ hω ↦ hω
    _ ≤ ∫ ω, |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)| ∂P n :=
        setIntegral_le_integral hdiff_int (.of_forall fun _ ↦ abs_nonneg _)

/-- **Multivariate martingale difference array central limit theorem (`TendstoInDistribution`
form)**: let `Ξ : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι` be a square-integrable multivariate
martingale difference array on probability spaces `(P n)` and let `S : Matrix ι ι ℝ` be positive
semidefinite. If `M n → 0` bounds `‖Ξ n j‖ ≤ M n` `P n`-a.e. for all `n` and `j < k n`, and for
every pair of coordinates `a, b : ι` the predictable conditional covariances converge in
`P n`-probability to `S a b`, then `∑_{j < k n} Ξ n j` converges in distribution to any `Z` with
law `multivariateGaussian 0 S`. -/
theorem IsMartingaleDiffArray.tendstoInDistribution_sum_multivariate {ι : Type*} [Fintype ι]
    [DecidableEq ι] {Ξ : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*} {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'}
    [IsProbabilityMeasure P'] {Z : Ω' → EuclideanSpace ℝ ι} {M : ℕ → ℝ} {S : Matrix ι ι ℝ}
    (hS : S.PosSemidef) (hΞ : IsMartingaleDiffArray Ξ ℱ k P)
    (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, ‖Ξ n j ω‖ ≤ M n)
    (hcov_prob : ∀ (a b : ι) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ (P n).real
        {ω | ε ≤ |(∑ j ∈ Finset.range (k n),
          ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω) - S a b|})
        atTop (𝓝 0))
    (hZ : HasLaw Z (multivariateGaussian 0 S) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), Ξ n j ω) atTop Z P P' := by
  refine (MeasureTheory.tendstoInDistribution_iff_forall_inner
    (fun n ↦ Finset.aemeasurable_fun_sum _ fun j hj ↦
      (hΞ.memLp n (Finset.mem_range.mp hj)).aemeasurable) hZ.aemeasurable).mpr fun u ↦ ?_
  simp_rw [show ∀ (n : ℕ) (ω : Ω n),
    ⟪∑ j ∈ Finset.range (k n), Ξ n j ω, u⟫ = ∑ j ∈ Finset.range (k n), ⟪Ξ n j ω, u⟫ from
    fun _ _ ↦ sum_inner _ _ _]
  let vu : ℝ≥0 := ⟨u.ofLp ⬝ᵥ S.mulVec u.ofLp, hS.dotProduct_mulVec_nonneg u.ofLp⟩
  have hvu_coe : (vu : ℝ) = ∑ a : ι, ∑ b : ι, u a * u b * S a b := by
    change u.ofLp ⬝ᵥ S.mulVec u.ofLp = ∑ a : ι, ∑ b : ι, u a * u b * S a b
    simp only [dotProduct, Matrix.mulVec, Finset.mul_sum]
    exact Finset.sum_congr rfl fun _ _ ↦ Finset.sum_congr rfl fun _ _ ↦ by ring
  have hMu_tendsto : Tendsto (fun n ↦ ‖u‖ * M n) atTop (𝓝 0) := by
    simpa using hM_tendsto.const_mul ‖u‖
  have hMu_bdd (n : ℕ) (j : ℕ) (hj : j < k n) : ∀ᵐ ω ∂P n, |⟪Ξ n j ω, u⟫| ≤ ‖u‖ * M n := by
    filter_upwards [hbdd n j hj] with ω hω
    calc |⟪Ξ n j ω, u⟫| ≤ ‖Ξ n j ω‖ * ‖u‖ := abs_real_inner_le_norm _ _
      _ ≤ M n * ‖u‖ := mul_le_mul_of_nonneg_right hω (norm_nonneg u)
      _ = ‖u‖ * M n := mul_comm _ _
  have hVu_ae (n : ℕ) :
      (fun ω ↦ ∑ a : ι, ∑ b : ι, u a * u b *
          ∑ j ∈ Finset.range (k n), ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω) =ᵐ[P n]
        rowPredictableQuadVar (fun n' j ω ↦ ⟪Ξ n' j ω, u⟫) ℱ k P n := by
    have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P n,
        ((P n)[fun ω' ↦ ⟪Ξ n j.1 ω', u⟫ ^ 2 | ℱ n j.1]) ω =
          ∑ a : ι, ∑ b : ι, u a * u b *
            ((P n)[fun ω' ↦ Ξ n j.1 ω' a * Ξ n j.1 ω' b | ℱ n j.1]) ω :=
      fun j ↦ hΞ.condExp_inner_sq_ae_eq u n j.2
    filter_upwards [eventually_all.mpr hall] with ω hω
    rw [rowPredictableQuadVar_def]
    calc ∑ a : ι, ∑ b : ι, u a * u b *
            ∑ j ∈ Finset.range (k n), ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω
        = ∑ a : ι, ∑ j ∈ Finset.range (k n), ∑ b : ι, u a * u b *
            ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω := by
          refine Finset.sum_congr rfl fun _ _ ↦ ?_; simp_rw [Finset.mul_sum]; rw [Finset.sum_comm]
      _ = ∑ j ∈ Finset.range (k n), ∑ a : ι, ∑ b : ι, u a * u b *
            ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω := Finset.sum_comm
      _ = ∑ j ∈ Finset.range (k n), ((P n)[fun ω' ↦ ⟪Ξ n j ω', u⟫ ^ 2 | ℱ n j]) ω :=
          Finset.sum_congr rfl fun j hj ↦ (hω ⟨j, Finset.mem_range.mp hj⟩).symm
  have hVu_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real
        {ω | ε ≤ |rowPredictableQuadVar (fun n' j ω ↦ ⟪Ξ n' j ω, u⟫) ℱ k P n ω - (vu : ℝ)|})
        atTop (𝓝 0) := by
    refine tendsto_measureReal_abs_sub_ge_congr hVu_ae ?_; rw [hvu_coe]
    exact tendsto_measureReal_finsetSum_abs_sub_ge fun a _ ↦
      tendsto_measureReal_finsetSum_abs_sub_ge fun b _ ↦
        tendsto_measureReal_const_mul_abs_sub_ge (hcov_prob a b)
  have hZu : HasLaw (fun ω' ↦ ⟪Z ω', u⟫) (gaussianReal 0 vu) P' := by
    have h := hasLaw_inner_right_multivariateGaussian hS hZ u
    rwa [inner_zero_left] at h
  exact (hΞ.inner_right u).tendstoInDistribution_sum hMu_tendsto hMu_bdd hVu_prob hZu

/-- **Multivariate martingale difference array CLT (`ProbabilityMeasure` weak-convergence
form)**. -/
theorem IsMartingaleDiffArray.tendsto_probabilityMeasure_map_sum_multivariate {ι : Type*}
    [Fintype ι] [DecidableEq ι] {Ξ : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {M : ℕ → ℝ} {S : Matrix ι ι ℝ}
    (hS : S.PosSemidef) (hΞ : IsMartingaleDiffArray Ξ ℱ k P)
    (hM_tendsto : Tendsto M atTop (𝓝 0))
    (hbdd : ∀ n, ∀ j < k n, ∀ᵐ ω ∂P n, ‖Ξ n j ω‖ ≤ M n)
    (hcov_prob : ∀ (a b : ι) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ (P n).real
        {ω | ε ≤ |(∑ j ∈ Finset.range (k n),
          ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω) - S a b|})
        atTop (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure (EuclideanSpace ℝ ι))
      (fun n ↦ ⟨(P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), Ξ n j ω), inferInstance⟩)
      atTop (𝓝 ⟨multivariateGaussian 0 S, inferInstance⟩) := by
  have hId : HasLaw (id : EuclideanSpace ℝ ι → EuclideanSpace ℝ ι)
      (multivariateGaussian 0 S) (multivariateGaussian 0 S) := ⟨aemeasurable_id, Measure.map_id⟩
  simpa only [Measure.map_id] using
    (hΞ.tendstoInDistribution_sum_multivariate hS hM_tendsto hbdd hcov_prob hId).tendsto

end MartingaleArrayCLT

end ProbabilityTheory
