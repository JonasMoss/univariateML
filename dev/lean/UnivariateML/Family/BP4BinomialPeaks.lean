module

public import UnivariateML.Family.BP2BinomialPeaks
public import UnivariateML.Family.BP4BinomialLogs
import all UnivariateML.Family.BP2Representation
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two strict interior peaks and the unique all-free binomial fit

The four consecutive signs use all three possible strict sign changes.
Every subsequent increment is therefore nonpositive. The strict decrease
at 2003 already makes all larger grid points inferior to 2003.

## Deviations

This result concerns the integer grid. It does not address the stationary
points of the continuous size extension.
-/

@[expose] public section

namespace UnivariateML.BP4

open BinomialSize BP2 Real Set

/-- One zero, 3766 copies of 1999 and 150 copies of 2000. -/
def sample : Fin 3917 → ℕ :=
  Fin.append (fun _ : Fin 1 ↦ 0)
    (Fin.append (fun _ : Fin 3766 ↦ 1999) (fun _ : Fin 150 ↦ 2000))

theorem sum_sample (f : ℕ → ℝ) :
    (∑ i, f (sample i)) = f 0 + (3766 * f 1999 + 150 * f 2000) := by
  unfold sample
  rw [Fin.sum_univ_add (a := 1) (b := 3766 + 150)]
  simp only [Fin.append_left, Fin.append_right, Fin.sum_const, one_smul]
  rw [Fin.sum_univ_add (a := 3766) (b := 150)]
  simp only [Fin.append_left, Fin.append_right, Fin.sum_const, nsmul_eq_mul, Nat.cast_ofNat]

theorem mean_sample : mean sample = 7828234 / 3917 := by
  rw [mean, sum_sample (fun k ↦ (k : ℝ))]
  norm_num

theorem variance_sample : variance sample = 15649504666 / 15342889 := by
  rw [variance, sum_sample (fun k ↦ ((k : ℝ) - mean sample) ^ 2), mean_sample]
  norm_num

theorem underdispersed : 0 < variance sample ∧ variance sample < mean sample := by
  norm_num [variance_sample, mean_sample]

theorem maximum : maxCount sample = 2000 := by
  apply le_antisymm
  · apply Finset.sup_le
    intro i _
    change Fin (1 + (3766 + 150)) at i
    induction i using Fin.addCases with
    | left i => simp only [sample, Fin.append_left, Nat.zero_le]
    | right i =>
      induction i using Fin.addCases with
      | left i => simp only [sample, Fin.append_right, Fin.append_left]; decide
      | right i => simp only [sample, Fin.append_right, le_refl]
  · have h := le_maxCount sample (Fin.natAdd 1 (Fin.natAdd 3766 (0 : Fin 150)))
    simpa only [sample, Fin.append_right] using h

/-- Histogram reduction of the adjacent log-likelihood difference. -/
theorem increment_sample {N : ℕ} (hN : 2000 ≤ N) : increment sample N = step N := by
  have hN' : (2000 : ℝ) ≤ N := by exact_mod_cast hN
  have hu : upper sample < (N : ℝ) + 1 := by
    rw [upper, maximum, mean_sample]
    push_cast
    apply max_lt <;> linarith
  have hf : N ∈ feasible sample := by rwa [feasible_eq, maximum, mem_Ici]
  have hm : mean sample < N := by rw [mean_sample]; linarith
  rw [increment_eq_transform sample (by decide) hm hf, transform_eq_formula sample hu,
    differenceFormula, H, H, H, H,
    sum_sample (fun k ↦ log ((N : ℝ) + 1) - log ((N : ℝ) + 1 - (k : ℝ))), mean_sample]
  norm_num [step]
  ring

theorem signs :
    0 < increment sample 2000 ∧ increment sample 2001 < 0 ∧
    0 < increment sample 2002 ∧ increment sample 2003 < 0 ∧
    0 < increment sample 2001 + increment sample 2002 := by
  simp only [increment_sample (N := 2000) (by decide), increment_sample (N := 2001) (by decide),
    increment_sample (N := 2002) (by decide), increment_sample (N := 2003) (by decide),
    Nat.cast_ofNat]
  refine ⟨?_, ?_, ?_, ?_, ?_⟩ <;> linarith only [step_2000, step_2001, step_2002, step_2003]

theorem tail_nonpos {N : ℕ} (hN : 2003 < N) : increment sample N ≤ 0 := by
  by_contra! h
  obtain ⟨ha, hb, hc, hd, _⟩ := signs
  apply increment_at_most_three_sign_changes sample (by decide) underdispersed.1 underdispersed.2
  rw [maximum]
  refine ⟨![2000, 2001, 2002, 2003, N], Fin.strictMono_iff_lt_succ.mpr ?_, ?_, ?_⟩
  · intro i
    fin_cases i <;> simp
    omega
  · intro i
    fin_cases i <;> simp
    omega
  · intro i
    fin_cases i
    · exact Or.inr ⟨ha, hb⟩
    · exact Or.inl ⟨hb, hc⟩
    · exact Or.inr ⟨hc, hd⟩
    · exact Or.inl ⟨hd, h⟩

/-- Both peaks are strictly interior and there are no others. -/
theorem peaks :
    maxCount sample < 2001 ∧ strictPeaks sample = {2001, 2003} := by
  obtain ⟨ha, hb, hc, hd, _⟩ := signs
  rw [maximum, strictPeaks, maximum]
  refine ⟨by decide, ?_⟩
  ext N
  simp only [mem_ofPred_eq, mem_insert_iff, mem_singleton_iff]
  constructor
  · rintro ⟨hn, h, hl⟩
    have hu : N ≤ 2003 := by
      by_contra! hN
      have he := hl (by omega)
      rcases (show 2003 ≤ N - 1 by omega).eq_or_lt with heq | hlt
      · rw [← heq] at he
        exact he.not_ge hd.le
      · exact he.not_ge (tail_nonpos hlt)
    interval_cases N
    · exact (ha.not_gt h).elim
    · exact Or.inl rfl
    · exact (hc.not_gt h).elim
    · exact Or.inr rfl
  · rintro (rfl | rfl)
    · exact ⟨by decide, hb, fun _ ↦ ha⟩
    · exact ⟨by decide, hd, fun _ ↦ hc⟩

theorem dominates (N : ℕ) (hN : N ∈ feasible sample) (hne : N ≠ 2003) :
    profile sample N < profile sample 2003 := by
  obtain ⟨ha, _, hc, hd, he⟩ := signs
  rw [feasible_eq, maximum, mem_Ici] at hN
  by_cases hl : N < 2003
  · unfold increment at ha hc he
    interval_cases N <;> norm_num at ha hc he ⊢ <;> linarith
  · have htail : AntitoneOn (profile sample) (Ici 2004) := by
      apply antitoneOn_of_succ_le ordConnected_Ici
      intro j _ hj _
      exact sub_nonpos.mp (tail_nonpos (N := j) hj)
    exact (htail (show 2004 ≤ 2004 from le_rfl) (show 2004 ≤ N by omega) (by omega)).trans_lt
      (sub_neg.mp hd)

/-- The larger of the two peaks is the sole global maximizing size. -/
theorem unique_size : maximizingSizes sample = {2003} := by
  have hf : 2003 ∈ feasible sample := by rw [feasible_eq, maximum, mem_Ici]; decide
  ext N
  constructor
  · intro h
    exact mem_singleton_iff.mpr (by_contra fun he ↦ (dominates N h.1 he).not_ge (h.2 hf))
  · rw [mem_singleton_iff]
    rintro rfl
    refine ⟨hf, fun M hm ↦ ?_⟩
    exact (eq_or_ne M 2003).elim (fun he ↦ he ▸ le_rfl) (fun he ↦ (dominates M hm he).le)

/-- The joint maximizing pair for the original binomial likelihood. -/
theorem joint_maximizers :
    {q ∈ parameterDomain | IsMaxOn
      (fun q ↦ Discrete.Binomial.sampleLikelihood sample q.1 q.2) parameterDomain q} =
      {((2003 : ℕ), (7828234 / (3917 * 2003) : ℝ))} := by
  rw [joint_maximizers_eq_profile_graph sample (by decide) (by rw [mean_sample]; positivity),
    ← maximizingSizes, unique_size, image_singleton]
  norm_num [mean_sample]

end UnivariateML.BP4
