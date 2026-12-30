module

public import Asymptotics.Families.FKMLSlowCore
public import Asymptotics.Families.FKMLSlowUpper
import all Asymptotics.Families.FKMLRegularTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Sample quadratic expansion in the slow shape direction

## Deviations
Issue #114. The other three parameters are held at truth. Competitors
need positive likelihood. Only the lower comparison uses a root-n window.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart}

private theorem sum_control {n : ℕ} {x ε : ℝ} {f b : ℕ → ℝ}
    (hb : ∑ i ∈ Finset.range n, b i ≤ n * ε)
    (h : ∀ i < n, f i ≤ x ^ 2 * b i) :
    ∑ i ∈ Finset.range n, f i ≤ n * ε * x ^ 2 := by
  calc
    _ ≤ ∑ i ∈ Finset.range n, x ^ 2 * b i :=
      Finset.sum_le_sum fun i hi ↦ h i (Finset.mem_range.mp hi)
    _ ≤ _ := by
      rw [← Finset.mul_sum, mul_comm (n * ε)]
      exact mul_le_mul_of_nonneg_left hb (sq_nonneg _)

/-- A uniform upper quadratic estimate on a fixed neighborhood and
a matching lower estimate on every bounded root-n window. -/
theorem slow_expansion_square (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (ha : q.2.1 ∈ Icc (-1 : ℝ) 1) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∃ r > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ x : ℝ, |x| ≤ r →
      let E := (∑ i ∈ Finset.range n, residual q (x • slowAxis) (s.obs i ω)) +
        n * (∫ p, rightScore q.2.1 q.2.2 p ^ 2 ∂unitLaw) * x ^ 2 / 2
      (move q (x • slowAxis) ∈ domain →
        (∀ i < n, 0 < density (physical q (s.obs i ω)) (move q (x • slowAxis))) →
        E ≤ ε * (n * x ^ 2)) ∧
      (|x| ≤ R / √(n : ℝ) → -E ≤ ε * (n * x ^ 2)) := by
  have he' : 0 < ε / 4 := by positivity
  obtain ⟨W, B, hw, hw', hm, hi, hn, δ, hδ, H⟩ := slow_bounds hs ha hb
  obtain ⟨d, hd, _, htail⟩ := tail_mean s hm hi hn he'
  obtain ⟨t, hp, ht, hj⟩ := slow_choose_core_closed hs ha hb (lt_min hd hδ) he'
  have hsub : core t ⊆ Ioo (0 : ℝ) 1 :=
    fun _ h ↦ ⟨hp.trans_le h.1, h.2.trans_lt (sub_lt_self _ hp)⟩
  obtain ⟨r, hr, hc⟩ := central_uniform s hs isCompact_Icc hsub he'
  refine ⟨min r 1, lt_min hr zero_lt_one, ?_⟩
  filter_upwards [htail, sample_interior s, maximum_small s hw hw' (inv_pos.mpr hR), hc]
    with ω hω hu hmax hcentral
  filter_upwards [hω, hmax, hcentral, eventually_gt_atTop (0 : ℕ)]
    with n hB hm' hC hn' x hx
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  have hbs := hB t (le_min_iff.mp ht).1
  rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn0] at hbs
  have hnorm : ‖x • slowAxis‖ = |x| := by rw [norm_smul, norm_slowAxis, mul_one, norm_eq_abs]
  have h₁ := hC (x • slowAxis) (hnorm.le.trans (le_min_iff.mp hx).1)
  rw [hnorm, sq_abs, abs_le] at h₁
  have h₂ := mul_le_mul_of_nonneg_right (abs_lt.mp hj).2.le (sq_nonneg x)
  have h₃ := mul_le_mul_of_nonneg_right (abs_lt.mp hj).1.le (sq_nonneg x)
  have hnot (i : ℕ) (h : s.obs i ω ∉ core t) : s.obs i ω ∉ core δ := by
    have htd := (le_min_iff.mp ht).2
    exact fun hz ↦ h (Icc_subset_Icc htd (sub_le_sub_left htd 1) hz)
  dsimp only
  rw [split_sum s hn' ω _ t, map_smul, real_inner_smul_left, real_inner_smul_right]
  unfold core at h₂ h₃ ⊢
  have hε : 0 ≤ ε * (n * x ^ 2) := by positivity
  constructor
  · intro hq hf
    have h₄ := sum_control (x := x)
      (f := fun i ↦ outside t (residual q (x • slowAxis)) (s.obs i ω)) hbs.le (by
        intro i hil
        by_cases hi' : s.obs i ω ∈ core t
        · simp [outside, hi']
        simp only [outside, indicator_of_mem (mem_compl hi')]
        exact (H _ (hu i) (hnot i hi') x).2 (le_min_iff.mp hx).2 hq (hf i hil))
    linarith only [h₄, hε, mul_le_mul_of_nonneg_left h₁.2 hn0.le,
      mul_le_mul_of_nonneg_left h₂ hn0.le]
  intro hx'
  have h₄ := sum_control (x := x)
    (f := fun i ↦ -outside t (residual q (x • slowAxis)) (s.obs i ω)) hbs.le (by
      intro i hil
      by_cases hi' : s.obs i ω ∈ core t
      · simp [outside, hi']
      simp only [outside, indicator_of_mem (mem_compl hi')]
      have hw₁ : ‖x • slowAxis‖ * |W (s.obs i ω)| < 1 :=
        product_small hR hn' (hnorm.le.trans hx') (by rw [abs_abs]; exact hm' i hil)
      rw [hnorm] at hw₁
      exact (neg_le_abs _).trans ((H _ (hu i) (hnot i hi') x).1 hw₁))
  rw [Finset.sum_neg_distrib] at h₄
  linarith only [h₄, hε, mul_le_mul_of_nonneg_left h₁.1 hn0.le,
    mul_le_mul_of_nonneg_left h₃ hn0.le]

theorem slow_expansion_closed (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (ha : q.2.1 ∈ Ioc (1 / 2 : ℝ) 1) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∃ r > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ x : ℝ, |x| ≤ r →
      let E := (∑ i ∈ Finset.range n, residual q (x • slowAxis) (s.obs i ω)) +
        n * (∫ p, rightScore q.2.1 q.2.2 p ^ 2 ∂unitLaw) * x ^ 2 / 2
      (move q (x • slowAxis) ∈ domain →
        (∀ i < n, 0 < density (physical q (s.obs i ω)) (move q (x • slowAxis))) →
        E ≤ ε * (n * x ^ 2)) ∧
      (|x| ≤ R / √(n : ℝ) → -E ≤ ε * (n * x ^ 2)) :=
  slow_expansion_square s hs ⟨by linarith [ha.1], ha.2⟩ hb hR he

theorem slow_expansion (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (ha : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∃ r > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ x : ℝ, |x| ≤ r →
      let E := (∑ i ∈ Finset.range n, residual q (x • slowAxis) (s.obs i ω)) +
        n * (∫ p, rightScore q.2.1 q.2.2 p ^ 2 ∂unitLaw) * x ^ 2 / 2
      (move q (x • slowAxis) ∈ domain →
        (∀ i < n, 0 < density (physical q (s.obs i ω)) (move q (x • slowAxis))) →
        E ≤ ε * (n * x ^ 2)) ∧
      (|x| ≤ R / √(n : ℝ) → -E ≤ ε * (n * x ^ 2)) :=
  slow_expansion_closed s hs ⟨ha.1,ha.2.le⟩ hb hR he

end Asymptotics.FKMLRegular
