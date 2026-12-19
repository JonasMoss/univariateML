module

public import Asymptotics.Families.GenBetaRidgeModerate
public import Asymptotics.Families.GenBetaRidgeMixture
public import Asymptotics.Families.GenBetaRidgeTruncate
public import Asymptotics.Families.GenBetaRidgePairLift
public import Asymptotics.Families.GenBetaRidgeCross
public import Asymptotics.Families.GenBetaRidgeCrossScale
public import Asymptotics.Families.GenBetaRidgeSpaced
public import Asymptotics.Families.GenBetaRidgeScanMoment

set_option linter.style.header false

/-! # A lower bound for the peak without a Gaussian approximation

On a sparse deterministic grid the clipped tilts retain asymptotic
mean one. A bound on their pair moments makes the average concentrate.
Any surviving term witnesses the height required to beat the outer fits.

## Deviations

This establishes a lower bound for the central peak at a fixed fraction
of log log n. It does not determine the exact extreme-value law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {a b C ε : ℝ}

private def term (s : IIDSample P (expMeasure 1)) (n : ℕ) (a : ℝ) (w : Ω) :=
  clipped (radius n) (scanVar s n a w)

private theorem term_bounds (s : IIDSample P (expMeasure 1)) (hr : 1 ≤ radius n)
    (he : 0 ≤ ε) (hm : Moderate n ε) (ha : a ∈ powers n) :
    Integrable (term s n a) P ∧
    exp (-ε) - 2 * exp (ε - radius n / 800) ≤ (∫ w, term s n a w ∂P) ∧
    (∫ w, term s n a w * term s n a w ∂P) ≤ exp (19 / 20 * radius n + ε) :=
  clipped_lower hr he (hm.mgf s ha) (scan_memLp_four s n (power_pos ha)).aemeasurable

private theorem term_product (s : IIDSample P (expMeasure 1)) (hr : 1 ≤ radius n)
    (he : 0 ≤ ε) (hm : Moderate n ε) (ha : a ∈ powers n) (hb : b ∈ powers n) :
    Integrable (fun w ↦ term s n a w * term s n b w) P := by
  have hi := (term_bounds s hr he hm ha).1
  have hj := (term_bounds s hr he hm hb).1
  refine (hi.mul_const (exp (19 / 20 * radius n))).mono'
    (hi.aestronglyMeasurable.mul hj.aestronglyMeasurable) (ae_of_all _ fun w ↦ ?_)
  unfold term
  rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (clipped_nonneg _ _) (clipped_nonneg _ _))]
  exact mul_le_mul_of_nonneg_left (clipped_le_exp (zero_le_one.trans hr) _) (clipped_nonneg _ _)

private theorem term_cross (s : IIDSample P (expMeasure 1)) (hr : 1 ≤ radius n)
    (hn : 0 < n) (hl : 1 ≤ log n) (he : 0 ≤ ε) (hm : Moderate n ε)
    (ha : a ∈ powers n) (hb : b ∈ powers n) (hc : 0 < C)
    (hj : (∫ y, kernel (a * y) * kernel (b * y) ∂expMeasure 1) ≤ C / (log n * √a * √b)) :
    (∫ w, term s n a w * term s n b w ∂P) ≤
      exp (2 * ε + 16 * C / info * (radius n / log n)) := by
  let d := dose (radius n)
  have hd : 0 ≤ d := by unfold d dose; positivity
  have hd' : d ≤ 2 * sqrt (radius n) := by unfold d dose; linarith [sqrt_nonneg (radius n)]
  obtain ⟨hu, h₁⟩ := hm a ha d hd hd'
  obtain ⟨hv, h₂⟩ := hm b hb d hd hd'
  obtain ⟨hi, hp⟩ := scan_pair s (power_pos ha) (power_pos hb) hd hu hv
  have hh := cross_scaled hn (one_pos.trans_le hl) (power_pos ha) (power_pos hb)
    hc hd hd' (zero_le_one.trans hr) hj
  let g := fun w ↦ exp (d * scanVar s n a w) * exp (d * scanVar s n b w)
  have hle (w : Ω) : term s n a w * term s n b w ≤ g w * exp (-(d^2)) := by
    refine (mul_le_mul (clipped_le_weight _ _) (clipped_le_weight _ _)
      (clipped_nonneg _ _) (exp_pos _).le).trans_eq ?_
    unfold weight g d
    rw [← exp_add, ← exp_add, ← exp_add]
    congr 1
    ring
  refine (integral_mono (term_product s hr he hm ha hb)
    (hi.mul_const (exp (-(d^2)))) hle).trans ?_
  rw [integral_mul_const]
  refine (mul_le_mul_of_nonneg_right hp (exp_pos _).le).trans ?_
  rw [← exp_add, exp_le_exp]
  linarith only [hh, (abs_le.mp h₁).2, (abs_le.mp h₂).2]

private theorem clipped_mass {err : ℕ → ℝ} (he : Tendsto err atTop (𝓝 0)) :
    Tendsto (fun n ↦ exp (-err n) - 2 * exp (err n - radius n / 800)) atTop (𝓝 1) := by
  have h := tendsto_exp_atTop.comp
    (radius_atTop.atTop_div_const (by norm_num : (0 : ℝ) < 800))
  simp only [exp_sub]
  simpa only [Function.comp_def, neg_zero, exp_zero, mul_zero, sub_zero] using
    (Real.continuous_exp.continuousAt.tendsto.comp he.neg).sub
      (((Real.continuous_exp.continuousAt.tendsto.comp he).div_atTop h).const_mul 2)

private theorem diagonal {err : ℕ → ℝ} (he : Tendsto err atTop (𝓝 0)) :
    Tendsto (fun n ↦ exp (19 / 20 * radius n + err n) / spacedCount n) atTop (𝓝 0) := by
  simp only [exp_add, mul_div_right_comm (exp _) (exp _)]
  simpa only [Function.comp_def, zero_mul] using
    spaced_ratio.mul (Real.continuous_exp.continuousAt.tendsto.comp he)

/-- A single positive excursion already forces the global fit off the ridge. -/
theorem scan_lower (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P, ∃ a ∈ powers i.1,
      3 * radius i.1 / 4 ≤ (scan (fun j : Fin i.1 ↦ s.obs j i.2) a)^2 / 2 := by
  obtain ⟨err, he, hm⟩ := moderate
  obtain ⟨C, hc, hj⟩ := kernel_cross
  let F := fun n (j : Fin (spacedCount n)) ↦ term s n (spacedPower n j)
  have hu : Tendsto (fun n ↦ exp (2 * err n + 16 * C / info * (radius n / log n)))
      atTop (𝓝 1) := by
    simpa only [Function.comp_def, mul_zero, zero_add, exp_zero] using
      (Real.continuous_exp.continuousAt.tendsto.comp ((he.const_mul 2).add (cross_zero C)))
  have hh : ∀ᶠ i in highProbability P, ∃ j, F i.1 j i.2 ≠ 0 := by
    refine mixture_exists (F := F) (clipped_mass he) hu
      (B := fun n ↦ exp (19 / 20 * radius n + err n)) (diagonal he) ?_
    filter_upwards [hm, spaced, radius_atTop.eventually (eventually_ge_atTop 1),
      eventually_gt_atTop (0 : ℕ), (tendsto_log_atTop.comp
        (tendsto_natCast_atTop_atTop (R := ℝ))).eventually (eventually_ge_atTop 1)]
      with n hn hg hr hp hl
    have hb (i : Fin (spacedCount n)) := term_bounds s hr hn.1 hn.2 (hg.2.1 i)
    refine ⟨hg.1, (exp_pos _).le, fun i ↦ (hb i).1,
      fun i j ↦ term_product s hr hn.1 hn.2 (hg.2.1 i) (hg.2.1 j),
      fun i ↦ (hb i).2.1, fun i ↦ (hb i).2.2, ?_⟩
    intro i j hij
    exact term_cross s hr hp hl hn.1 hn.2 (hg.2.1 i) (hg.2.1 j) hc
      (hj (power_pos (hg.2.1 i)) hl (hg.2.2 i j hij))
  filter_upwards [hh, highProbability_atTop P spaced] with i hi hg
  obtain ⟨j, hj⟩ := hi
  exact ⟨_, hg.2.1 j, clipped_ne_zero hj⟩

end
end Asymptotics.GenBetaRidge
end
