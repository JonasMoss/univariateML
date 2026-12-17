module

public import Asymptotics.Families.DPKnotUniqueRate
public import UnivariateML.Family.HeldSweepDoublePareto
import Mathlib.Tactic

set_option linter.style.header false

/-! # Double Pareto knot scores and the finite likelihood

The free score reverses the squared profile radius. The held score is
the profiled log likelihood times sample size, up to a common shift.

## Deviations

All rates and distances are in the standardized signed log coordinates.
These identities are at individual knots, including the first knot.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
open UnivariateML.DoublePareto
namespace Asymptotics.DPKnot

private theorem held_lub {L R N : ℝ} (hL : 0 ≤ L) (hN : 0 < N) :
    let w := (L / 2 + sqrt ((L / 2) ^ 2 + N * L)) / N
    IsLUB ((fun a ↦ objective (L / N) (R / N) a 1) '' Ioi 0)
      (-(R / N) - (log (1 + w) + w / (1 + w))) := by
  intro w
  rcases hL.eq_or_lt with h | h
  · subst L
    simpa [w] using
      (UnivariateML.HeldSweepDoublePareto.held_right_rate_zero_deviation
        (R := R / N) zero_lt_one).2.1
  have hw : 0 < w := by unfold w; positivity
  have he : L / N = w ^ 2 / (1 + w) := by
    apply (eq_div_iff (by positivity : 1 + w ≠ 0)).mpr
    unfold w
    have ht := sq_sqrt (show 0 ≤ (L / 2) ^ 2 + N * L by positivity)
    generalize sqrt ((L / 2) ^ 2 + N * L) = z at ht ⊢
    field_simp
    nlinarith
  constructor
  · rintro _ ⟨a, ha, rfl⟩
    change 0 < a at ha
    have ht := log_le_sub_one_of_pos
      (show 0 < a / (a + 1) * (1 + w) by positivity)
    rw [log_mul (by positivity) (by positivity)] at ht
    have hb : a / (a + 1) * (1 + w) - 1 - a * (w ^ 2 / (1 + w)) + w / (1 + w) ≤ 0 := by
      field_simp
      nlinarith [sq_nonneg (a * w - 1)]
    simp only [objective, mul_one, one_mul, he]
    linarith
  · intro y hy
    have ht := hy (mem_image_of_mem _ (inv_pos.mpr hw : w⁻¹ ∈ Ioi (0 : ℝ)))
    have hi : w⁻¹ / (w⁻¹ + 1) = (1 + w)⁻¹ := by field_simp
    have hj : w⁻¹ * (w ^ 2 / (1 + w)) = w / (1 + w) := by field_simp
    simp only [objective, mul_one, one_mul, he, hi, log_inv, hj] at ht
    linarith

/-- The comparison is exact for every order statistic. No distinctness
or probability-one qualification is needed for these identities. -/
theorem sample_likelihood {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P (expMeasure 1)) (ω : Ω)
    {n : ℕ} (k : Fin (n + 1)) :
    let x := fun i : Fin (n + 1) ↦ s.obs i ω
    let t := TauCeti.orderStatistic k x
    let e := spacings (samplePath s n ω)
    let N := (n + 1 : ℝ)
    let l := UnivariateML.DoublePareto.left x t
    let r := UnivariateML.DoublePareto.right x t
    freeScore e n k = mass e n - N * radius l r ^ 2 ∧
    freeWidth e n k = N * (leftRate l r)⁻¹ ∧
    IsLUB ((fun a ↦ logLik x t a 1) '' Ioi 0) ((heldScore e n k - mass e n) / N) := by
  intro x t e N l r
  let L := ∑ i, max (t - x i) 0
  let R := ∑ i, max (x i - t) 0
  have hL : 0 ≤ L := Finset.sum_nonneg fun _ _ ↦ le_max_right _ _
  have hR : 0 ≤ R := Finset.sum_nonneg fun _ _ ↦ le_max_right _ _
  have hN : 0 < N := by unfold N; positivity
  have hl : l = L / N := by simp [l, UnivariateML.DoublePareto.left, mean, L, N]
  have hr : r = R / N := by simp [r, UnivariateML.DoublePareto.right, mean, R, N]
  have hs : radius l r = (sqrt L + sqrt R) / sqrt N := by
    rw [radius, hl, hr, sqrt_div hL, sqrt_div hR, add_div]
  obtain ⟨hf, hw, _, hh⟩ := sample_profiles s ω k
  refine ⟨hf.trans ?_, hw.trans ?_, ?_⟩
  · rw [hs, div_pow, sq_sqrt hN.le, mul_div_cancel₀ _ hN.ne']
  · rw [leftRate, inv_inv, hs, hl, sqrt_div hL, div_mul_div_comm,
      ← sq, sq_sqrt hN.le, mul_div_cancel₀ _ hN.ne', mul_add, ← sq, sq_sqrt hL, sqrt_mul hL]
  · change IsLUB ((fun a ↦ objective l r a 1) '' Ioi 0) _
    rw [hl, hr, hh]
    convert held_lub (R := R) hL hN using 1
    exact (show ∀ a b c : ℝ, (a - b - N * c - a) / N = -(b / N) - c from by
      intros
      field_simp
      ring) _ _ _

end Asymptotics.DPKnot
