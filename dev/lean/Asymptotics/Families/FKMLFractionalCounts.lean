module

public import Asymptotics.Families.FKMLFractionalTail
import Asymptotics.Edge.General
public import Mathlib.Probability.Independence.Integration
public import Mathlib.Probability.Distributions.Poisson.Basic
public import Mathlib.MeasureTheory.Measure.LevyConvergence
public import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
# Rare counts at two fractional FKML endpoints

The complex probability generating functions of counts on any finite number
of disjoint rare sets converge to the product of the Poisson functions.
Lévy’s theorem gives joint weak convergence. For FKML the two physical
windows may have unequal power laws. Their limiting means are x^(1/t)
where x is the cutoff and t the shape on that side.

## Deviations
Count convergence does not imply convergence of the compensated
likelihood process or its maximum. Marginal interval probabilities specify the
uniform input law directly.
-/

@[expose] public section
noncomputable section

open scoped Function
open MeasureTheory ProbabilityTheory Set Filter Topology

namespace Asymptotics.FKMLFractionalCounts

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {U : ℕ → Ω → ℝ} {ι : Type*} [Fintype ι]

/-- Number of the first n observations in a set. -/
def hits (U : ℕ → Ω → ℝ) (n : ℕ) (s : Set ℝ) (ω : Ω) : ℕ :=
  ∑ i : Fin n, s.indicator (fun _ ↦ 1) (U i ω)

private def mark (s : ι → Set ℝ) (z : ι → ℂ) (x : ℝ) : ℂ :=
  1 + ∑ j, (s j).indicator (fun _ ↦ z j - 1) x

private theorem mark_eq {s : ι → Set ℝ} (hd : Pairwise (Disjoint on s))
    (z : ι → ℂ) (x : ℝ) :
    mark s z x = ∏ j, z j ^ (s j).indicator (fun _ ↦ (1 : ℕ)) x := by
  classical
  unfold mark
  by_cases h : ∃ j, x ∈ s j
  · obtain ⟨j, hj⟩ := h
    have hnot (k : ι) (_ : k ∈ Finset.univ) (hne : k ≠ j) : x ∉ s k :=
      fun hk ↦ Set.disjoint_left.mp (hd hne) hk hj
    rw [Finset.sum_eq_single_of_mem j (Finset.mem_univ _)
          (fun k hk hne ↦ indicator_of_notMem (hnot k hk hne) _),
        Finset.prod_eq_single_of_mem j (Finset.mem_univ _) (by
          intro k hk hne
          rw [indicator_of_notMem (hnot k hk hne), pow_zero])]
    simp [hj]
  · push Not at h
    simp [h]

/-- Exact finite-sample joint generating function. -/
theorem pgf (hi : iIndepFun U P) (hm : ∀ i, Measurable (U i))
    {s : ι → Set ℝ} (hs : ∀ j, MeasurableSet (s j)) (hd : Pairwise (Disjoint on s))
    {p : ι → ℝ} (hp : ∀ i j, P.real (U i ⁻¹' s j) = p j)
    (z : ι → ℂ) (n : ℕ) :
    (∫ ω, ∏ j, z j ^ hits U n (s j) ω ∂P) =
      (1 + ∑ j, (p j : ℂ) * (z j - 1)) ^ n := by
  have hmark : Measurable (mark s z) := by
    exact measurable_const.add (Finset.measurable_fun_sum _ fun j _ ↦
      measurable_const.indicator (hs j))
  have hrow (i : Fin n) :
      (∫ ω, mark s z (U i ω) ∂P) = 1 + ∑ j, (p j : ℂ) * (z j - 1) := by
    let f (j : ι) := (U i ⁻¹' s j).indicator (fun _ ↦ z j - 1)
    have hf (j : ι) (_ : j ∈ Finset.univ) : Integrable (f j) P :=
      (integrable_const _).indicator ((hs j).preimage (hm i))
    change (∫ ω, (1 : ℂ) + ∑ j, f j ω ∂P) = _
    rw [integral_add (integrable_const _) (integrable_finsetSum _ hf), integral_finsetSum _ hf]
    simp only [integral_const, probReal_univ, one_smul, add_right_inj]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    rw [show f j = _ from rfl, integral_indicator_const _ ((hs j).preimage (hm i)), hp,
      Complex.real_smul]
  have he (ω : Ω) :
      (∏ j, z j ^ hits U n (s j) ω) = ∏ i : Fin n, mark s z (U i ω) := by
    simp_rw [mark_eq hd, hits, ← Finset.prod_pow_eq_pow_sum]
    exact Finset.prod_comm
  simp_rw [he]
  rw [(hi.precomp Fin.val_injective).integral_fun_prod_comp
      (fun i : Fin n ↦ (hm i).aemeasurable) (f := fun _ ↦ mark s z)
      (fun _ ↦ hmark.aestronglyMeasurable)]
  simp [hrow]

/-- Joint Poisson transform limit, allowing n-dependent bin probabilities. -/
theorem poisson_pgf (hi : iIndepFun U P) (hm : ∀ i, Measurable (U i))
    {s : ℕ → ι → Set ℝ} {p : ℕ → ι → ℝ} {rate : ι → ℝ}
    (hs : ∀ᶠ n in atTop, (∀ j, MeasurableSet (s n j)) ∧ Pairwise (Disjoint on s n) ∧
      ∀ i j, P.real (U i ⁻¹' s n j) = p n j)
    (hp : ∀ j, Tendsto (fun n : ℕ ↦ (n : ℝ) * p n j) atTop (𝓝 (rate j)))
    (z : ι → ℂ) :
    Tendsto (fun n ↦ ∫ ω, ∏ j, z j ^ hits U n (s n j) ω ∂P) atTop
      (𝓝 (∏ j, Complex.exp ((rate j : ℂ) * (z j - 1)))) := by
  rw [← Complex.exp_sum]
  have hlim : Tendsto (fun n : ℕ ↦ (n : ℂ) * ∑ j, (p n j : ℂ) * (z j - 1)) atTop
      (𝓝 (∑ j, (rate j : ℂ) * (z j - 1))) := by
    simp_rw [Finset.mul_sum]
    refine tendsto_finsetSum _ fun j _ ↦ ?_
    simpa only [Complex.ofReal_mul, Complex.ofReal_natCast, mul_assoc] using
      ((hp j).ofReal.mul_const (z j - 1))
  refine (Complex.tendsto_one_add_pow_exp_of_tendsto hlim).congr' ?_
  filter_upwards [hs] with n hn
  exact (pgf hi hm hn.1 hn.2.1 hn.2.2 z n).symm

open WithLp
open scoped NNReal

/-- The vector of counts in disjoint rare windows, embedded in Euclidean space. -/
def counts (U : ℕ → Ω → ℝ) (s : ℕ → ι → Set ℝ) (n : ℕ) (ω : Ω) :
    EuclideanSpace ℝ ι :=
  toLp 2 (fun j ↦ (hits U n (s n j) ω : ℝ))

/-- The independent Poisson law, one coordinate for each disjoint window. -/
def limitLaw (rate : ι → ℝ≥0) : Measure (ι → ℝ) :=
  Measure.pi (fun j ↦ Po(ℝ, rate j))

instance (rate : ι → ℝ≥0) : IsProbabilityMeasure (limitLaw rate) := by
  unfold limitLaw
  infer_instance

/-- Joint weak convergence of the counts to independent Poissons via Lévy's theorem. -/
theorem poisson_counts (hi : iIndepFun U P) (hm : ∀ i, Measurable (U i))
    {s : ℕ → ι → Set ℝ} {p : ℕ → ι → ℝ} {rate : ι → ℝ≥0}
    (hmS : ∀ n j, MeasurableSet (s n j))
    (hs : ∀ᶠ n in atTop, Pairwise (Disjoint on s n) ∧
      ∀ i j, P.real (U i ⁻¹' s n j) = p n j)
    (hp : ∀ j, Tendsto (fun n : ℕ ↦ (n : ℝ) * p n j) atTop (𝓝 (rate j : ℝ))) :
    TendstoInDistribution (counts U s) atTop (toLp 2)
      (fun _ ↦ P) (limitLaw rate) := by
  have hmeas (n : ℕ) : Measurable (counts U s n) := by
    refine (measurable_toLp 2 _).comp (Measurable.of_eval fun j ↦ ?_)
    have mh : Measurable (hits U n (s n j)) :=
      Finset.measurable_fun_sum _ fun i _ ↦
        (measurable_const.indicator (hmS n j)).comp (hm i)
    exact (measurable_of_countable (Nat.cast : ℕ → ℝ)).comp mh
  refine TendstoInDistribution.of_tendsto_charFun (fun n ↦ (hmeas n).aemeasurable)
    (measurable_toLp 2 _).aemeasurable (fun t ↦ ?_)
  unfold limitLaw
  rw [charFun_pi]
  simp_rw [charFun_map_cast_poissonMeasure]
  have hlim := poisson_pgf hi hm (s := s) (hs.mono (fun n hn ↦ ⟨hmS n, hn⟩)) hp
    (fun j ↦ Complex.exp ((t j : ℂ) * Complex.I))
  refine hlim.congr (fun n ↦ ?_)
  rw [charFun_apply, integral_map (hmeas n).aemeasurable (by fun_prop)]
  refine integral_congr_ae (ae_of_all _ fun ω ↦ ?_)
  simp only [PiLp.inner_apply, counts, Real.inner_apply,
    Complex.ofReal_sum, Finset.sum_mul, Complex.exp_sum, Complex.ofReal_mul,
    Complex.ofReal_natCast, mul_assoc, Complex.exp_nat_mul]

/-- Probability-coordinate windows. False denotes the left tail and true the right. -/
def tails (u : ℕ → Bool → ℝ) (n : ℕ) (j : Bool) : Set ℝ :=
  if j then Ioo (1 - u n j) 1 else Ioo 0 (u n j)

omit [IsProbabilityMeasure P] in
private theorem disjoint_prob
    (hu : ∀ i (a b : ℝ), 0 ≤ a → a ≤ b → b ≤ 1 → P.real (U i ⁻¹' Ioo a b) = b - a)
    {u : ℕ → Bool → ℝ} {rate : Bool → ℝ}
    (h0 : ∀ᶠ n in atTop, ∀ j, 0 ≤ u n j)
    (hl : ∀ j, Tendsto (fun n : ℕ ↦ (n : ℝ) * u n j) atTop (𝓝 (rate j))) :
    ∀ᶠ n in atTop, Pairwise (Disjoint on tails u n) ∧
      ∀ i j, P.real (U i ⁻¹' tails u n j) = u n j := by
  have hz (j : Bool) : Tendsto (fun n ↦ u n j) atTop (𝓝 0) := by
    refine ((hl j).div_atTop (tendsto_natCast_atTop_atTop (R := ℝ))).congr' ?_
    filter_upwards [eventually_gt_atTop 0] with n hn
    have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    simp [hn', mul_comm]
  filter_upwards [h0, ((hz false).add (hz true)).eventually
      (gt_mem_nhds (by norm_num : (0 : ℝ) + 0 < 1))] with n hpos hsum
  change u n false + u n true < 1 at hsum
  have hd : Disjoint (tails u n false) (tails u n true) := by
    refine Set.disjoint_left.mpr fun x hx hy ↦ ?_
    have h₁ : x < u n false := hx.2
    have h₂ : 1 - u n true < x := hy.1
    linarith
  constructor
  · intro i j hne
    cases i <;> cases j
    · exact False.elim (hne rfl)
    · exact hd
    · exact hd.symm
    · exact False.elim (hne rfl)
  · intro i j
    cases j
    · simpa [tails] using hu i 0 (u n false) le_rfl (hpos false) (by linarith [hpos true])
    · simpa [tails] using hu i (1-u n true) 1 (by linarith [hpos false])
        (by linarith [hpos true]) le_rfl

open Asymptotics.FKMLFractional

/-- Observations strictly within x/n^t of the true support endpoint, in σ/t units. -/
def physical (t : Bool → ℝ) (x : Bool → ℝ≥0) (n : ℕ) (j : Bool) : Set ℝ :=
  {p ∈ Ioo (0 : ℝ) 1 | gap (t j) (t (!j)) (if j then 1-p else p) <
      (x j : ℝ) / (n : ℝ) ^ (t j)}

private def mass (t : Bool → ℝ) (x : Bool → ℝ≥0) (n : ℕ) (j : Bool) : ℝ :=
  (gapLaw (t j) (t (!j))).real (Iic ((x j : ℝ) / (n : ℝ) ^ (t j)))

private theorem physical_eq {t : Bool → ℝ} (ht : ∀ j, t j ∈ Ioo 0 1)
    (x : Bool → ℝ≥0) (n : ℕ) : physical t x n = tails (mass t x) n := by
  funext j
  ext p
  have hb : mass t x n j ≤ 1 := measureReal_le_one
  constructor
  · rintro ⟨hp, hg⟩
    have hp' : (if j then 1-p else p) ∈ Ioo (0 : ℝ) 1 := by
      split
      · exact ⟨by linarith [hp.2], by linarith [hp.1]⟩
      · exact hp
    have hm : (if j then 1-p else p) < mass t x n j :=
      (gap_lt_iff (ht j).1 (t (!j)) hp' _).mp hg
    cases j
    · exact ⟨hp.1, hm⟩
    · simp only [ite_true] at hm
      change 1 - mass t x n true < p ∧ p < 1
      exact ⟨by linarith, hp.2⟩
  · intro hm
    cases j
    · change 0 < p ∧ p < mass t x n false at hm
      have hp : p ∈ Ioo (0:ℝ) 1 := ⟨hm.1, hm.2.trans_le hb⟩
      exact ⟨hp, (gap_lt_iff (ht false).1 (t true) hp _).mpr hm.2⟩
    · change 1 - mass t x n true < p ∧ p < 1 at hm
      have hp : p ∈ Ioo (0:ℝ) 1 := ⟨by linarith [hm.1], hm.2⟩
      have hp' : 1-p ∈ Ioo (0:ℝ) 1 := ⟨by linarith [hp.2], by linarith [hp.1]⟩
      have hm' : 1-p < mass t x n true := by linarith [hm.1]
      exact ⟨hp, (gap_lt_iff (ht true).1 (t false) hp' _).mpr hm'⟩

/-- Independent Poisson counts in the two physical windows for possibly unequal
shapes. This includes both fractional tails and extends to any 0 < t < 1. -/
theorem fractional_counts (hi : iIndepFun U P) (hm : ∀ i, Measurable (U i))
    (hu : ∀ i (a b : ℝ), 0 ≤ a → a ≤ b → b ≤ 1 → P.real (U i ⁻¹' Ioo a b) = b - a)
    {t : Bool → ℝ} (ht : ∀ j, t j ∈ Ioo 0 1) (x : Bool → ℝ≥0) :
    TendstoInDistribution (counts U (physical t x)) atTop (toLp 2)
      (fun _ ↦ P) (limitLaw (fun j ↦ x j ^ (1 / t j))) := by
  have hl (j : Bool) : Tendsto (fun n : ℕ ↦ (n : ℝ) * mass t x n j)
      atTop (𝓝 ((x j ^ (1 / t j) : ℝ≥0) : ℝ)) := by
    have hr : t (!j) ∈ Icc (-1) 1 := ⟨by linarith [(ht (!j)).1], (ht (!j)).2.le⟩
    have he : Edge.EdgeLaw (gapLaw (t j) (t (!j))) 1 (1 / t j) :=
      ⟨one_div_pos.mpr (ht j).1, one_pos, gap_pos_ae (ht j).1 hr, gap_tail (ht j) hr⟩
    simpa [mass, Edge.scale, NNReal.coe_rpow] using
      Edge.scaled_tail_nonneg he (x j) (x j).coe_nonneg
  rw [funext (physical_eq ht x)]
  exact poisson_counts hi hm (by intro n j; cases j <;> exact measurableSet_Ioo)
    (disjoint_prob hu (Eventually.of_forall fun _ _ ↦ measureReal_nonneg) hl) hl

end Asymptotics.FKMLFractionalCounts
