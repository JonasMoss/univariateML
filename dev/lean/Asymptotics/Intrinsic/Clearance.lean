module

public import Asymptotics.Intrinsic.Variation
import all Asymptotics.Intrinsic.Envelope
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

/-!
# Uniformly small observed root increments

## Deviations

This step only needs a square-integrable score envelope and a bound on
the length of the tangent coordinates. The latter follows from orthogonal
projection in the application. No fourth moment or common support is used.
-/

@[expose] public section
open MeasureTheory RealInnerProductSpace Filter Topology

namespace Asymptotics.Intrinsic

variable {X Ω E : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} {ν μ : Measure X}
    [NormedAddCommGroup E] [InnerProductSpace ℝ E]

omit [InnerProductSpace ℝ E] in
/-- Root scale maximal negligibility from a second moment alone. -/
theorem score_max [IsProbabilityMeasure P] [MeasurableSpace E] [BorelSpace E]
    (S : IIDSample P ν) {s : X → E} (hs : Measurable s) (hs2 : MemLp s 2 ν)
    {r : ℕ → ℝ} {K : ℝ} (hk : 0 < K) (hr : Tendsto r atTop (𝓝 0))
    (hw : ∀ᶠ n : ℕ in atTop, 0 < r n ∧ n * r n ^ 2 ≤ K)
    {ε η : ℝ} (he : 0 < ε) (hη : 0 < η) :
    ∀ᶠ n : ℕ in atTop, P.real {ω | ∃ i ∈ Finset.range n,
      ε ≤ r n * ‖s (S.obs i ω)‖} ≤ η := by
  let A (n : ℕ) := {x | ε ≤ r n * ‖s x‖}
  have hm (n : ℕ) : MeasurableSet (A n) :=
    measurableSet_le measurable_const (measurable_const.mul hs.norm)
  let B (n : ℕ) := (A n).indicator (fun x ↦ ‖s x‖)
  have hi := (memLp_two_iff_integrable_sq_norm hs2.aestronglyMeasurable).mp hs2
  have hB (n : ℕ) : Integrable (fun x ↦ B n x ^ 2) ν := by
    apply (hi.indicator (hm n)).congr
    filter_upwards [] with x
    by_cases hx : x ∈ A n <;> simp [B, hx]
  have ht : Tendsto (fun n ↦ ∫ x, B n x ^ 2 ∂ν) atTop (𝓝 0) := by
    rw [← integral_zero X ℝ]
    apply tendsto_integral_of_dominated_convergence (fun x ↦ ‖s x‖ ^ 2)
      (fun n ↦ (hB n).aestronglyMeasurable) hi
    · intro n
      filter_upwards [] with x
      rw [Real.norm_of_nonneg (sq_nonneg _)]
      by_cases hx : x ∈ A n <;> simp [B, hx]
    · filter_upwards [] with x
      have hlim := hr.mul_const ‖s x‖
      rw [zero_mul] at hlim
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [hlim.eventually (gt_mem_nhds he)] with n hn
      simp [B, show x ∉ A n from not_le.mpr hn]
  filter_upwards [hw, ht.eventually (gt_mem_nhds
    (show 0 < ε ^ 2 * η / K by positivity))] with n hw' hn
  have hsc : Integrable (fun x ↦ (r n * B n x) ^ 2) ν := by
    simp_rw [mul_pow]
    exact (hB n).const_mul _
  refine envelope_tail S hsc (n := n) (sq_pos_of_pos he) ?_ ?_
  · simp_rw [mul_pow, integral_const_mul]
    rw [← mul_assoc]
    exact (mul_le_mul_of_nonneg_right hw'.2 (integral_nonneg fun _ ↦ sq_nonneg _)).trans
      ((mul_comm _ _).le.trans ((le_div_iff₀ hk).mp hn.le))
  · filter_upwards [] with ω
    rintro ⟨i, hi', hhit⟩
    refine le_trans ?_ (Finset.single_le_sum
      (f := fun j ↦ (r n * B n (S.obs j ω)) ^ 2) (fun _ _ ↦ sq_nonneg _) hi')
    unfold B
    rw [Set.indicator_of_mem (show S.obs i ω ∈ A n from hhit)]
    exact pow_le_pow_left₀ he.le hhit 2

/-- Simultaneous control of the largest observed increment, also when the
trial is chosen using the whole sample. -/
theorem UniformFlat.max_increment [IsProbabilityMeasure P] [MeasurableSpace E] [BorelSpace E]
    (S : IIDSample P ν) {p : X → ℝ} {Q : Set (X → ℝ)}
    {s : X → E} {a : (X → ℝ) → E}
    (hp : Measurable p) (hn : ∀ x, 0 ≤ p x)
    (hν : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, ∀ x, 0 ≤ q x)
    (hs : Measurable s) (hs2 : MemLp s 2 ν)
    (ha : ∀ q ∈ Q, ‖a q‖ ^ 2 ≤ 4 * hellingerSq μ p q)
    (h : UniformFlat μ p Q (tangentValue p s a))
    {r : ℕ → ℝ} {K : ℝ} (hk : 0 < K) (hr : Tendsto r atTop (𝓝 0))
    (hw : ∀ᶠ n : ℕ in atTop, 0 < r n ∧ n * r n ^ 2 ≤ K)
    {ε η : ℝ} (he : 0 < ε) (hη : 0 < η) :
    ∀ᶠ n : ℕ in atTop, P.real {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
      ∃ i ∈ Finset.range n, ε ≤ |increment p q (S.obs i ω)|} ≤ η := by
  let e := (ε / 2) ^ 2 * (η / 2) / K
  have he' : 0 < e := by unfold e; positivity
  obtain ⟨ρ, hρ, hb⟩ := h e he'
  filter_upwards [hw, hr.eventually (gt_mem_nhds hρ),
    score_max S hs hs2 hk hr hw (show 0 < ε / 4 by positivity) (half_pos hη)]
    with n hw' hrρ hmax
  obtain ⟨B, hi, hsmall, hall⟩ := hb (r n) hw'.1 hrρ.le
  let F := fun x ↦ B x / Real.sqrt (p x)
  have hF : Integrable (fun x ↦ F x ^ 2) ν ∧ (∫ x, F x ^ 2 ∂ν) ≤ e * r n ^ 2 := by
    rw [hν]
    obtain ⟨h1, h2⟩ := observed_envelope hp hn hi
    exact ⟨h1, h2.trans hsmall⟩
  let G := {ω | ∃ i ∈ Finset.range n, ε / 4 ≤ r n * ‖s (S.obs i ω)‖}
  let A := {ω | ω ∉ G ∧ ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
    ∃ i ∈ Finset.range n, ε ≤ |increment p q (S.obs i ω)|}
  have hA : P.real A ≤ η / 2 := by
    refine envelope_tail S hF.1 (n := n) (sq_pos_of_pos (half_pos he)) ?_ ?_
    · refine (mul_le_mul_of_nonneg_left hF.2 (Nat.cast_nonneg n)).trans ?_
      have heK : e * K = (ε / 2) ^ 2 * (η / 2) := div_mul_cancel₀ _ hk.ne'
      linarith only [heK, mul_le_mul_of_nonneg_left hw'.2 he'.le]
    have hobs := sample_envelope S hp hν hall
    filter_upwards [hobs] with ω hω
    rintro ⟨hG, q, hmem, hd, i, hi', hhit⟩
    refine le_trans ?_ (Finset.single_le_sum
      (f := fun j ↦ F (S.obs j ω) ^ 2) (fun _ _ ↦ sq_nonneg _) hi')
    apply pow_le_pow_left₀ (half_pos he).le
    have hl : ‖a q‖ ≤ 2 * r n := by nlinarith [ha q hmem, hw'.1]
    have hu : r n * ‖s (S.obs i ω)‖ < ε / 4 :=
      lt_of_not_ge fun hge ↦ hG ⟨i, hi', hge⟩
    have hv := (abs_real_inner_le_norm (s (S.obs i ω)) (a q)).trans
      (mul_le_mul_of_nonneg_left hl (norm_nonneg _))
    have hres : |increment p q (S.obs i ω) - ⟪s (S.obs i ω), a q⟫| ≤ F (S.obs i ω) := by
      rw [observed_residual p q s a (hω i).1 (hq q hmem _), abs_div,
        abs_of_nonneg (Real.sqrt_nonneg _)]
      exact div_le_div_of_nonneg_right ((hω i).2 q hmem hd) (Real.sqrt_nonneg _)
    linarith only [hhit, hu, hv, hres, abs_sub_abs_le_abs_sub (increment p q (S.obs i ω))
      ⟪s (S.obs i ω), a q⟫]
  refine le_trans (measureReal_mono ?_) ((measureReal_union_le G A).trans ?_)
  · intro ω hω
    exact or_iff_not_imp_left.mpr fun hG ↦ ⟨hG, hω⟩
  · change P.real G ≤ η / 2 at hmax
    linarith only [hA, hmax]

end Asymptotics.Intrinsic
end
