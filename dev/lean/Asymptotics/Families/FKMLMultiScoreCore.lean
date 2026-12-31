module

public import Asymptotics.Families.FKMLMultiScoreInfo
import all Asymptotics.Families.FKMLShiftCore
import all Asymptotics.Families.FKMLRegularTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform FKML core likelihood remainder for mixed fits

## Deviations
Issue #114. The expansion concerns a common compact interval of
probabilities. A quadratic penalty absorbs departure from the tangent.
Tail observations require separate bounds.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem quadratic_perturbation (H : Curvature) (A : V →L[ℝ] ScoreSpace)
    {ε : ℝ} (he : 0 < ε) :
    ∃ K > (0 : ℝ), ∀ (v : V) (h : ScoreSpace),
      |⟪H h, h⟫ - ⟪H (A v), A v⟫| ≤ K * ‖h - A v‖ ^ 2 + ε * ‖v‖ ^ 2 := by
  let M := 2 * ‖H‖ * ‖A‖
  refine ⟨‖H‖ + M ^ 2 / ε + 1, by positivity, fun v h ↦ ?_⟩
  let e := h - A v
  have hb (x y : ScoreSpace) : |⟪H x, y⟫| ≤ ‖H‖ * ‖x‖ * ‖y‖ :=
    (abs_real_inner_le_norm _ _).trans
      (mul_le_mul_of_nonneg_right (H.le_opNorm _) (norm_nonneg _))
  have heq : ⟪H h, h⟫ - ⟪H (A v), A v⟫ =
      ⟪H e, e⟫ + ⟪H e, A v⟫ + ⟪H (A v), e⟫ := by
    simp only [e, map_sub, inner_sub_left, inner_sub_right]
    ring
  have h₁ := (hb e (A v)).trans
    (mul_le_mul_of_nonneg_left (A.le_opNorm v) (by positivity))
  have h₂ := (hb (A v) e).trans
    (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left (A.le_opNorm v) (norm_nonneg _)) (norm_nonneg _))
  have h₃ := (le_abs_self _).trans (mixed_term he M ‖e‖ ‖v‖)
  rw [heq]
  refine (abs_add_le _ _).trans ((add_le_add ((abs_add_le _ _).trans (add_le_add (hb e e) h₁)) h₂).trans ?_)
  change _ ≤ (‖H‖ + M ^ 2 / ε + 1) * ‖e‖ ^ 2 + ε * ‖v‖ ^ 2
  unfold M at *
  linarith only [h₃, sq_nonneg ‖e‖]

private theorem error_cost (A : V →L[ℝ] ScoreSpace) {ε : ℝ} (he : 0 < ε)
    (v : V) (h : ScoreSpace) :
    let η := ε / (4 * (1 + ‖A‖ ^ 2))
    η * ‖h‖ ^ 2 ≤ 2 * η * ‖h - A v‖ ^ 2 + ε / 2 * ‖v‖ ^ 2 := by
  intro η
  have h₁ := (norm_le_norm_sub_add h (A v)).trans (add_le_add le_rfl (A.le_opNorm v))
  have h₂ : ‖h‖ ^ 2 ≤ 2 * ‖h - A v‖ ^ 2 + 2 * ‖A‖ ^ 2 * ‖v‖ ^ 2 := by
    linarith only [pow_le_pow_left₀ (norm_nonneg _) h₁ 2, sq_nonneg (‖h - A v‖ - ‖A‖ * ‖v‖)]
  have hη : 0 < η := by unfold η; positivity
  have h₃ : 2 * η * ‖A‖ ^ 2 ≤ ε / 2 := by
    unfold η
    field_simp
    nlinarith
  linarith only [mul_le_mul_of_nonneg_left h₂ hη.le,
    mul_le_mul_of_nonneg_right h₃ (sq_nonneg ‖v‖)]

theorem multi_core_closed (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ (v : V) (h : ScoreSpace), ‖h‖ ≤ r →
        |(∑ i ∈ Finset.range n, (core t).indicator (FKMLRegular.residual q h) (s.obs i w)) +
          n * multiInfo q.2.1 q.2.2 v / 2| ≤
          n * (K * ‖h - multiAxis q.2.1 v‖ ^ 2 + ε * ‖v‖ ^ 2) := by
  let A := (axisMap q.2.1).toContinuousLinearMap
  let η := ε / (4 * (1 + ‖A‖ ^ 2))
  have hη : 0 < η := by unfold η; positivity
  obtain ⟨t, hp, htd, hj⟩ := multi_choose_core_closed hq.1 ht hr hd (half_pos he)
  let H := centerMean q (core t)
  obtain ⟨K, hK, hqf⟩ := quadratic_perturbation H A (half_pos he)
  have hsub : core t ⊆ Ioo (0 : ℝ) 1 :=
    fun _ h ↦ ⟨hp.trans_le h.1, h.2.trans_lt (sub_lt_self _ hp)⟩
  obtain ⟨r, hpos, hc⟩ := central_uniform s hq.1 isCompact_Icc hsub hη
  refine ⟨t, hp, htd, r, hpos, 2 * η + K / 2, by positivity, ?_⟩
  filter_upwards [hc] with w hw
  filter_upwards [hw, eventually_gt_atTop (0 : ℕ)] with n hn hn0 v h hh
  have h₂ := abs_le.mp ((hn h hh).trans (error_cost A he v h))
  have h₃ := abs_le.mp (hqf v h)
  have h₄ := abs_le.mp (hj v)
  have ha : multiAxis q.2.1 v = A v := rfl
  rw [ha] at h₄
  have heq : (∑ i ∈ Finset.range n,
      (core t).indicator (FKMLRegular.residual q h) (s.obs i w)) =
      n * (centralError s q (core t) n w h + ⟪centerMean q (core t) h, h⟫ / 2) := by
    rw [eq_sub_iff_add_eq'.mpr (split_sum (q := q) s hn0 w h t).symm,
      ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : s.obs i w ∈ core t <;> simp [outside, hi]
  rw [heq, abs_le, ha]
  have hn' := Nat.cast_nonneg (α := ℝ) n
  unfold H at h₃
  unfold η
  unfold core at h₃ h₄ ⊢
  constructor <;> linarith only [mul_le_mul_of_nonneg_left h₂.1 hn',
    mul_le_mul_of_nonneg_left h₂.2 hn', mul_le_mul_of_nonneg_left h₃.1 hn',
    mul_le_mul_of_nonneg_left h₃.2 hn', mul_le_mul_of_nonneg_left h₄.1 hn',
    mul_le_mul_of_nonneg_left h₄.2 hn']

theorem multi_core (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ (v : V) (h : ScoreSpace), ‖h‖ ≤ r →
        |(∑ i ∈ Finset.range n, (core t).indicator (FKMLRegular.residual q h) (s.obs i w)) +
          n * multiInfo q.2.1 q.2.2 v / 2| ≤
          n * (K * ‖h - multiAxis q.2.1 v‖ ^ 2 + ε * ‖v‖ ^ 2) :=
  multi_core_closed s hq ⟨ht.1.le, ht.2⟩ hr hd he

end Asymptotics.FKMLMixed
