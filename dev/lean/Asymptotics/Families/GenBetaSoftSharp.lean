module

public import Asymptotics.Families.GenBetaSoftWindow
public import Asymptotics.Families.LeftGammaSelect
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Approaching sharp shifted exponential fits by finite generalized beta trials

The upper shape is chosen by profiling the exponential approximation.
At fixed rate the two-sided error vanishes as power grows, and the
profile is continuous at zero width. A finite likelihood bound thus
extends to all shifted exponential competitors at no extra cost.

## Deviations

The data are log distances c + x, with positive c and nonnegative
residuals. The shift is profiled at the smallest log distance. The
deterministic comparison requires a nonempty sample.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaSoft
open LeftGammaRace (profiled contact rawMarks contact_upper profile_sharp)
open LeftGammaSelect (clamp clamped_continuous)
open Twopiece4GedProfilePath (first_witness)
variable {n : ℕ} {r c A : ℝ} {x : Fin n → ℝ}

theorem contact_witness (hn : 0 < n) (hr : 0 < r) (x : Fin n → ℝ) :
    ∃ i, contact hn r x = -x i := by
  obtain ⟨i, hi⟩ := first_witness hn (rawMarks r x)
  refine ⟨i, ?_⟩
  rw [contact, hi, rawMarks]
  field_simp

theorem contact_rate (hn : 0 < n) (hr : 0 < r) (hA : 0 < A) (x : Fin n → ℝ) :
    contact hn A x = contact hn r x := by
  obtain ⟨i, hi⟩ := contact_witness hn hA x
  obtain ⟨j, hj⟩ := contact_witness hn hr x
  exact le_antisymm (hi.trans_le (contact_upper hn hr x i))
    (hj.trans_le (contact_upper hn hA x j))

theorem sharp_approx (hn : 0 < n) (hr : 0 < r) (hc : 0 < c)
    (hx : ∀ i, 0 ≤ x i) (hA : 0 < A) :
    Tendsto (fun a ↦ sample (fun i ↦ c + x i) a (A / a)
      (trial (fun i ↦ c + x i) a (A / a))) atTop (𝓝 (profiled hn r x (A, 0))) := by
  have ht : Tendsto (fun a : ℝ ↦ n * A / a) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_id
  have hL : Tendsto (fun a : ℝ ↦ profiled hn A x (A, n * A / a)) atTop
      (𝓝 (profiled hn r x (A, 0))) := by
    have hh := (clamped_continuous hn hA).continuousAt.tendsto.comp
      ((tendsto_const_nhds (x := x)).prodMk_nhds ((tendsto_const_nhds (x := A)).prodMk_nhds ht))
    have hz : clamp A (A, 0) = (A, 0) := by simp [clamp, max_eq_right (half_le_self hA.le)]
    have he : profiled hn A x (A, 0) = profiled hn r x (A, 0) := by
      rw [profile_sharp hn hA, profile_sharp hn hr, contact_rate hn hr hA]
    rw [← he, ← hz]
    refine hh.congr' ?_
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
    simp [clamp, max_eq_right (half_le_self hA.le),
      max_eq_right (show 0 ≤ n * A / a by positivity)]
  have hd : Tendsto (fun a : ℝ ↦ 3 * n * exp (-(a * c))) atTop (𝓝 0) := by
    simpa using (tendsto_exp_neg_atTop_nhds_zero.comp
      (tendsto_id.atTop_mul_const hc)).const_mul (3 * (n : ℝ))
  have hl := hL.sub hd
  have hu := hL.add hd
  rw [sub_zero] at hl
  rw [add_zero] at hu
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hu
  · filter_upwards [eventually_ge_atTop A, error_small hA hc one_pos] with a ha hd'
    have ha' := hA.trans_le ha
    have hb := (comparison hn hA hc hx ha' (div_pos hA ha')
      ((div_le_one ha').mpr ha) hd'.1).1
    rwa [div_mul_cancel₀ A ha'.ne'] at hb
  filter_upwards [eventually_ge_atTop A, error_small hA hc one_pos] with a ha hd'
  have ha' := hA.trans_le ha
  have hb := (comparison hn hA hc hx ha' (div_pos hA ha')
    ((div_le_one ha').mpr ha) hd'.1).2 _ (trial_pos hn (fun j ↦ c + x j) a (div_pos hA ha'))
  rwa [div_mul_cancel₀ A ha'.ne'] at hb

theorem sharp_le_of_finite (hn : 0 < n) (hr : 0 < r) (hc : 0 < c) (hx : ∀ i, 0 ≤ x i)
    {B : ℝ} (hf : ∀ a p q : ℝ, 0 < a → 0 < p → 0 < q →
      sample (fun i ↦ c + x i) a p q ≤ B) (hA : 0 < A) : profiled hn r x (A, 0) ≤ B := by
  apply le_of_tendsto (sharp_approx hn hr hc hx hA)
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
  exact hf _ _ _ ha (div_pos hA ha) (trial_pos hn (fun j ↦ c + x j) a (div_pos hA ha))

theorem shift_le_profile (hn : 0 < n) (hr : 0 < r) (hA : 0 < A)
    {d : ℝ} (hd : ∀ i, d ≤ c + x i) :
    (∑ i, (log A - A * (c + x i - d))) ≤ profiled hn r x (A, 0) := by
  obtain ⟨j, hj⟩ := contact_witness hn hr x
  rw [profile_sharp hn hr, hj]
  apply Finset.sum_le_sum
  intro i _
  linarith only [mul_le_mul_of_nonneg_left (hd j) hA.le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem sharp_dominates [IsProbabilityMeasure P] (hn : 0 < n) (hr : 0 < r)
    (s : IIDSample P (expMeasure r)) (ω : Ω)
    (hb : 0 < Threshold.exponentialShape s n ω) (hA : 0 < A)
    {d : ℝ} (hd : ∀ i : Fin n, d ≤ c + s.obs i ω) :
    (∑ i : Fin n, (log A - A * (c + s.obs i ω - d))) ≤
      profiled hn r (fun i ↦ s.obs i ω) (Threshold.exponentialShape s n ω, 0) :=
  (shift_le_profile hn hr hA hd).trans (LeftGammaSelect.sharp_max hn hr s ω hb hA)

theorem sharp_rate_aemeasurable (s : IIDSample P (expMeasure r)) (n : ℕ) :
    AEMeasurable (Threshold.exponentialShape s n) P := by
  exact (((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
    (s.law i).aemeasurable).const_mul (n : ℝ)⁻¹).sub
      (Threshold.aemeasurable_sampleMin s n)).inv

end Asymptotics.GenBetaSoft
end
