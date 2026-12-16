module

public import Mathlib.Analysis.Calculus.FDeriv.Basic
public import Mathlib.MeasureTheory.Integral.Bochner.Basic
import Mathlib.Analysis.Normed.Module.FiniteDimension
import Mathlib.Analysis.SpecificLimits.Basic
import Mathlib.MeasureTheory.Function.ConvergenceInMeasure

set_option linter.style.header false

/-!
# Quadratic separation from pointwise derivatives

If every nonzero direction has a nonzero derivative on a set of positive
measure, the squared distance between functions grows at least quadratically. A
subsequence of any counterexample would have a limiting unit direction. Its normalized
squared increments converge to zero in measure, yet converge pointwise almost
everywhere to the squared derivative in that direction.

## Deviations

The parameter space is finite dimensional. Only squared increments must be
integrable. The proof needs no dominating function for the derivatives and
gives a lower bound without an upper bound or a quadratic expansion.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
  {X : Type*} [MeasurableSpace X] {ν : Measure X} {S : Set E} {p : E}

private theorem normalized_increment_limit {f : E → ℝ} {d : E →L[ℝ] ℝ}
    {q : ℕ → E} {v : E} (hd : HasFDerivWithinAt f d S p)
    (hq : Tendsto q atTop (𝓝[S] p))
    (hv : Tendsto (fun n ↦ ‖q n - p‖⁻¹ • (q n - p)) atTop (𝓝 v)) :
    Tendsto (fun n ↦ (f (q n) - f p) / ‖q n - p‖) atTop (𝓝 (d v)) := by
  have he : Tendsto (fun n ↦ ‖q n - p‖⁻¹ * (f (q n) - f p - d (q n - p)))
      atTop (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero]
    simpa only [Function.comp_def, norm_mul, norm_inv, norm_norm] using
      (hasFDerivWithinAt_iff_tendsto.mp hd).comp hq
  have h := he.add (d.continuous.continuousAt.tendsto.comp hv)
  rw [zero_add] at h
  refine h.congr' (Eventually.of_forall fun n ↦ ?_)
  simp only [Function.comp_apply, map_smul, smul_eq_mul]
  ring

private theorem zero_integral_limit_subseq (f : ℕ → X → ℝ)
    (hn : ∀ n x, 0 ≤ f n x) (hi : ∀ n, Integrable (f n) ν)
    (ht : Tendsto (fun n ↦ ∫ x, f n x ∂ν) atTop (𝓝 0)) :
    ∃ k : ℕ → ℕ, StrictMono k ∧
      ∀ᵐ x ∂ν, Tendsto (fun n ↦ f (k n) x) atTop (𝓝 0) := by
  have hm : TendstoInMeasure ν f atTop 0 := by
    apply tendstoInMeasure_of_tendsto_eLpNorm (p := 1) one_ne_zero
    have h := ENNReal.tendsto_ofReal ht
    rw [ENNReal.ofReal_zero] at h
    refine h.congr' (Eventually.of_forall fun n ↦ ?_)
    dsimp only
    rw [sub_zero, eLpNorm_one_eq_lintegral_eNorm (hi n).aestronglyMeasurable,
      ← ofReal_integral_norm_eq_lintegral_eNorm (hi n)]
    simp only [Real.norm_of_nonneg (hn _ _)]
  exact hm.exists_seq_tendsto_ae

variable [FiniteDimensional ℝ E]

/-- Quadratic separation on the set along which the derivatives exist. -/
theorem quadratic_separation_within (F : X → E → ℝ) (D : X → E →L[ℝ] ℝ)
    (hd : ∀ᵐ x ∂ν, HasFDerivWithinAt (F x) (D x) S p)
    (hr : ∀ v, (∀ᵐ x ∂ν, D x v = 0) → v = 0)
    (hi : ∀ q ∈ S, Integrable (fun x ↦ (F x q - F x p) ^ 2) ν) :
    ∃ c > 0, ∀ᶠ q in 𝓝[S] p, c * ‖q - p‖ ^ 2 ≤ ∫ x, (F x q - F x p) ^ 2 ∂ν := by
  by_contra h
  simp only [not_exists, not_and, not_eventually, not_le] at h
  let a (n : ℕ) : ℝ := 1 / ((n : ℝ) + 1)
  have ha (n : ℕ) : 0 < a n := by unfold a; positivity
  have halim : Tendsto a atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  have hex (n : ℕ) : ∃ q ∈ S, dist q p < a n ∧
      (∫ x, (F x q - F x p) ^ 2 ∂ν) < a n * ‖q - p‖ ^ 2 := by
    have hs : ∀ᶠ q in 𝓝[S] p, q ∈ S := self_mem_nhdsWithin
    have hb : ∀ᶠ q in 𝓝[S] p, q ∈ Metric.ball p (a n) :=
      mem_nhdsWithin_of_mem_nhds (Metric.ball_mem_nhds p (ha n))
    obtain ⟨q, hq, hqS, hqd⟩ := ((h (a n) (ha n)).and_eventually (hs.and hb)).exists
    exact ⟨q, hqS, hqd, hq⟩
  choose q hqS hqd hq using hex
  have ht : Tendsto q atTop (𝓝[S] p) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, Eventually.of_forall hqS⟩
    rw [tendsto_iff_dist_tendsto_zero]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds halim
      (fun _ ↦ dist_nonneg) (fun n ↦ (hqd n).le)
  have hne (n : ℕ) : ‖q n - p‖ ≠ 0 := by
    intro hz
    have hh := hq n
    rw [hz, zero_pow (by decide : 2 ≠ 0), mul_zero] at hh
    exact hh.not_ge (integral_nonneg (fun _ ↦ sq_nonneg _))
  let u (n : ℕ) := ‖q n - p‖⁻¹ • (q n - p)
  have hu (n : ℕ) : u n ∈ Metric.sphere (0 : E) 1 := by
    rw [Metric.mem_sphere, dist_zero_right]
    simp only [u, norm_smul, norm_inv, norm_norm, inv_mul_cancel₀ (hne n)]
  let : ProperSpace E := FiniteDimensional.proper ℝ E
  obtain ⟨v, hv, k, hk, hvk⟩ := (isCompact_sphere (0 : E) 1).tendsto_subseq hu
  let B (n : ℕ) (x : X) := ((F x (q n) - F x p) / ‖q n - p‖) ^ 2
  have hiB (n : ℕ) : Integrable (B n) ν := by
    simpa only [B, div_pow] using (hi _ (hqS n)).div_const (‖q n - p‖ ^ 2)
  have hB : Tendsto (fun n ↦ ∫ x, B n x ∂ν) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds halim
      (fun _ ↦ integral_nonneg (fun _ ↦ sq_nonneg _)) ?_
    intro n
    simp only [B, div_pow, integral_div]
    exact (div_lt_iff₀ (sq_pos_of_ne_zero (hne n))).mpr (hq n) |>.le
  obtain ⟨j, hj, he⟩ := zero_integral_limit_subseq (B ∘ k) (fun _ _ ↦ sq_nonneg _)
    (fun n ↦ hiB (k n)) (hB.comp hk.tendsto_atTop)
  have hz : v = 0 := by
    apply hr
    filter_upwards [hd, he] with x hx hx'
    have hh := normalized_increment_limit hx (ht.comp hk.tendsto_atTop) hvk
    exact sq_eq_zero_iff.mp (tendsto_nhds_unique
      ((hh.pow 2).comp hj.tendsto_atTop) hx')
  simp [hz] at hv

/-- Pointwise differentiability and full rank imply local quadratic separation. -/
theorem quadratic_separation (F : X → E → ℝ) (D : X → E →L[ℝ] ℝ)
    (hd : ∀ᵐ x ∂ν, HasFDerivAt (F x) (D x) p)
    (hr : ∀ v, (∀ᵐ x ∂ν, D x v = 0) → v = 0)
    (hi : ∀ q ∈ S, Integrable (fun x ↦ (F x q - F x p) ^ 2) ν) :
    ∃ c > 0, ∀ᶠ q in 𝓝[S] p, c * ‖q - p‖ ^ 2 ≤ ∫ x, (F x q - F x p) ^ 2 ∂ν :=
  quadratic_separation_within F D
    (hd.mono fun _ hx ↦ hx.hasFDerivWithinAt) hr hi

end Asymptotics

end
