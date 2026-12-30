module

public import Asymptotics.Families.ZipfMandelbrotExponent
public import Asymptotics.Basic.FiniteMass

set_option linter.style.header false

/-!
# Consistency of all fitted Zipf–Mandelbrot probabilities

The same event works for arbitrary free or held shapes and for fixed or
estimated endpoint. The likelihood only needs to match or beat the truth
eventually. The support endpoint under global maximization is recovered by
the sample maximum.

## Deviations

This is strong consistency of the fitted mass vector, conditional on eventual
attainment for the maximizing-set statement. It does not imply consistency
of nonidentifiable shapes.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real UnivariateML.ZipfMandelbrot
open Asymptotics.FiniteMass

namespace Asymptotics.ZipfMandelbrot.Exponent

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 1)
variable {r : ℕ}

def prob (r : ℕ) (s v : ℝ) (i : Fin (r + 1)) := mass s v (r + 1) (i.val + 1)

theorem prob_sum (r : ℕ) (s v : ℝ) : ∑ i, prob r s v i = 1 := by
  unfold prob
  rw [Fin.sum_univ_eq_sum_range (fun k ↦ mass s v (r + 1) (k + 1)) (r + 1)]
  exact normalized _ _ (Nat.succ_pos _)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {v : ℝ} {s : V}
  (sample : IIDSample P ((model r v).law s))

def observations (n : ℕ) (ω : Ω) := ranks (fun i : Fin n ↦ sample.obs i ω)

theorem cross_log (u w : ℝ) (n : ℕ) (ω : Ω) :
    cross (freq sample n ω) (prob r u w) =
      (n : ℝ)⁻¹ * log (likelihood u w (observations sample n ω) (r + 1)) := by
  rw [cross_eq, likelihood, Real.log_prod]
  · rfl
  · intro i _
    exact (mass_pos u w (sample.obs i ω)).ne'

variable [IsProbabilityMeasure P]

theorem probabilities_tendsto :
    ∀ᵐ ω ∂P, ∀ i, Tendsto (fun n ↦ freq sample n ω i) atTop (𝓝 (prob r (s 0) v i)) := by
  let _ := (model r v).isProbabilityMeasure_law (mem_univ s)
  filter_upwards [freq_tendsto sample] with ω h
  intro i
  simpa only [measureReal_def, singleton_mass, ENNReal.toReal_ofReal (mass_pos _ _ i).le, prob]
    using h i

theorem eventual_peak :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, peak (observations sample n ω) = r + 1 := by
  filter_upwards [probabilities_tendsto sample] with ω h
  have hpos : 0 < prob r (s 0) v (Fin.last r) := mass_pos _ _ _
  filter_upwards [(h (Fin.last r)).eventually (lt_mem_nhds hpos)] with n hn
  apply le_antisymm (peak_le.mpr fun i ↦ (sample.obs i ω).isLt)
  by_contra hbad
  have hnone (i : ℕ) (hi : i ∈ Finset.range n) : sample.obs i ω ≠ Fin.last r := by
    intro he
    have hl := le_peak (observations sample n ω) ⟨i, Finset.mem_range.mp hi⟩
    apply hbad
    change (sample.obs i ω).val + 1 ≤ _ at hl
    rw [he] at hl
    exact hl
  have hz : freq sample n ω (Fin.last r) = 0 := by
    unfold freq empiricalMean
    rw [Finset.sum_eq_zero (fun i hi ↦ ite_eq_right (hnone i hi)), smul_zero]
  exact hn.ne' hz

theorem strong_mass_consistency :
    ∀ᵐ ω ∂P, ∀ a b : ℕ → ℝ,
      (∀ᶠ n in atTop, likelihood (s 0) v (observations sample n ω) (r + 1) ≤
        likelihood (a n) (b n) (observations sample n ω) (r + 1)) →
      ∀ i, Tendsto (fun n ↦ prob r (a n) (b n) i) atTop (𝓝 (prob r (s 0) v i)) := by
  filter_upwards [probabilities_tendsto sample] with ω h
  intro a b hfit i
  refine recover (p := prob r (s 0) v) (fun k ↦ mass_pos _ _ k) h ?_ i
  filter_upwards [eventually_gt_atTop 0, hfit] with n hn hle
  refine ⟨freq_sum sample n hn ω, fun k ↦ mass_pos _ _ k, prob_sum _ _ _, ?_⟩
  rw [cross_log, cross_log]
  exact mul_le_mul_of_nonneg_left (Real.log_le_log
    (Finset.prod_pos fun j _ ↦ mass_pos _ _ (sample.obs j ω)) hle) (by positivity)

/-- Endpoint and fitted law for any sequence of full MLEs. Allowing an
arbitrary shape set D also covers single-shape and double holds. -/
theorem global_consistency :
    ∀ᵐ ω ∂P, ∀ (D : Set (ℝ × ℝ)) (_ : (s 0, v) ∈ D)
      (m : ℕ → ℕ) (a b : ℕ → ℝ),
      (∀ᶠ n in atTop, GlobalFit D (observations sample n ω) (m n) (a n, b n)) →
      (∀ᶠ n in atTop, m n = r + 1) ∧
      ∀ i : Fin (r + 1), Tendsto (fun n ↦ mass (a n) (b n) (m n) (i.val + 1))
        atTop (𝓝 (prob r (s 0) v i)) := by
  filter_upwards [strong_mass_consistency sample, eventual_peak sample] with ω h he
  intro D hD m a b hfit
  have hm : ∀ᶠ n in atTop, m n = r + 1 := by
    filter_upwards [eventually_gt_atTop 0, hfit, he] with n hn hmax hpeak
    have hx : ∀ i, 0 < observations sample n ω i := fun _ ↦ Nat.succ_pos _
    exact ((profile_iff hn D _ hx _ _).mp hmax).1.trans hpeak
  refine ⟨hm, fun i ↦ ?_⟩
  have hle : ∀ᶠ n in atTop, likelihood (s 0) v (observations sample n ω) (r + 1) ≤
      likelihood (a n) (b n) (observations sample n ω) (r + 1) := by
    filter_upwards [hfit, hm] with n hf hn
    rw [hn] at hf
    exact hf.2.2 _ (Nat.succ_pos r) (s 0, v) hD
  apply (h a b hle i).congr'
  filter_upwards [hm] with n hn
  rw [hn]
  rfl

end

end Asymptotics.ZipfMandelbrot.Exponent
