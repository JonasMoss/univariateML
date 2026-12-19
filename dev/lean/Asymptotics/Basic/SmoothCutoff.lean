module

public import Asymptotics.Basic.SmoothScalar
public import Mathlib.Analysis.SpecialFunctions.SmoothTransition
import Mathlib.Analysis.Calculus.Taylor
import Mathlib.Analysis.Calculus.IteratedDeriv.Lemmas

set_option linter.style.header false

/-! # Smooth cutoffs at a real threshold

Rescale the smooth transition on the unit interval. Compactness gives
one constant controlling the first three Taylor orders, independent of
the threshold and width.

## Deviations

The cutoff decreases across a strip of strictly positive width.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.LindebergReplace
noncomputable section

def cutoff (b h x : ℝ) := 1 - smoothTransition ((x - b) / h)

theorem cutoff_unit (b h x : ℝ) : cutoff b h x ∈ Icc 0 1 :=
  ⟨sub_nonneg.mpr (smoothTransition.le_one _), sub_le_self _ (smoothTransition.nonneg _)⟩

theorem cutoff_one {b h x : ℝ} (hh : 0 < h) (hx : x ≤ b) : cutoff b h x = 1 := by
  rw [cutoff, smoothTransition.zero_of_nonpos (div_nonpos_of_nonpos_of_nonneg
    (sub_nonpos.mpr hx) hh.le), sub_zero]

theorem cutoff_zero {b h x : ℝ} (hh : 0 < h) (hx : b + h ≤ x) : cutoff b h x = 0 := by
  rw [cutoff, smoothTransition.one_of_one_le ((one_le_div hh).mpr (by linarith)), sub_self]

private theorem transition_bound (n : ℕ) (hn : 0 < n) :
    ∃ C ≥ (1 : ℝ), ∀ x : ℝ, |iteratedDeriv n smoothTransition x| ≤ C := by
  have hc : Continuous (fun x ↦ |iteratedDeriv n smoothTransition x|) :=
    (ContDiff.continuous_iteratedDeriv' n smoothTransition.contDiff).abs
  obtain ⟨B,hB⟩ := (isCompact_Icc : IsCompact (Icc (0:ℝ) 1)).bddAbove_image
    hc.continuousOn
  refine ⟨max 1 B, le_max_left _ _, fun x ↦ ?_⟩
  by_cases hx : x ∈ Icc (0:ℝ) 1
  · exact (hB (mem_image_of_mem _ hx)).trans (le_max_right _ _)
  have hconst : ∃ c, smoothTransition =ᶠ[𝓝 x] fun _ ↦ c := by
    rw [mem_Icc, not_and_or] at hx
    rcases hx with hl | hr
    · refine ⟨0, ?_⟩
      filter_upwards [gt_mem_nhds (lt_of_not_ge hl)] with y hy
      exact smoothTransition.zero_of_nonpos hy.le
    refine ⟨1, ?_⟩
    filter_upwards [lt_mem_nhds (lt_of_not_ge hr)] with y hy
    exact smoothTransition.one_of_one_le hy.le
  obtain ⟨c,he⟩ := hconst
  rw [he.iteratedDeriv_eq n, iteratedDeriv_const]
  simp only [ite_eq_right hn.ne', abs_zero]
  exact zero_le_one.trans (le_max_left _ _)

private theorem transition_taylor (n : ℕ) {C z u : ℝ} (hc : 1 ≤ C)
    (hb : ∀ x, |iteratedDeriv (n + 1) smoothTransition x| ≤ C)
    (hu : z ≠ z + u) :
    |smoothTransition (z + u) -
      taylorWithinEval smoothTransition n (uIcc z (z + u)) z (z + u)| ≤
      C ^ (n + 1) * |u| ^ (n + 1) := by
  obtain ⟨s,_,he⟩ := taylor_mean_remainder_lagrange_iteratedDeriv (n := n)
    (f := smoothTransition) hu smoothTransition.contDiff.contDiffOn
  rw [he, add_sub_cancel_left, abs_div, abs_mul, abs_pow]
  have hfac : (1:ℝ) ≤ |((n + 1).factorial : ℝ)| := by
    rw [abs_of_nonneg (Nat.cast_nonneg _)]
    exact_mod_cast Nat.factorial_pos (n + 1)
  refine (div_le_self (by positivity) hfac).trans ?_
  exact mul_le_mul_of_nonneg_right ((hb s).trans (le_self_pow₀ hc (by omega))) (by positivity)

private theorem transition_test : ∃ C > (0 : ℝ), ScalarTest smoothTransition C := by
  obtain ⟨A,hA,h₁⟩ := transition_bound 1 (by norm_num)
  obtain ⟨B,hB,h₂⟩ := transition_bound 2 (by norm_num)
  obtain ⟨D,hD,h₃⟩ := transition_bound 3 (by norm_num)
  let C := A + B + D
  have hc : 1 ≤ C := by unfold C; linarith
  have hc₁ : A ≤ C := by unfold C; linarith
  have hc₂ : B ≤ C := by unfold C; linarith
  have hc₃ : D ≤ C := by unfold C; linarith
  refine ⟨C, zero_lt_one.trans_le hc, smoothTransition.continuous.measurable,
    fun x ↦ ?_, zero_le_one.trans hc, ?_⟩
  · rw [abs_of_nonneg (smoothTransition.nonneg _)]
    exact smoothTransition.le_one _
  intro z
  refine ⟨iteratedDeriv 1 smoothTransition z, iteratedDeriv 2 smoothTransition z / 2,
    (h₁ z).trans hc₁, ?_, ?_⟩
  · rw [abs_div, abs_of_pos (by norm_num : (0:ℝ) < 2)]
    nlinarith [h₂ z]
  intro u
  by_cases hu : z = z + u
  · have h : u = 0 := by linarith
    simp [h]
  have e₁ := transition_taylor 0 hc (fun x ↦ (h₁ x).trans hc₁) hu
  have e₂ := transition_taylor 1 hc (fun x ↦ (h₂ x).trans hc₂) hu
  have e₃ := transition_taylor 2 hc (fun x ↦ (h₃ x).trans hc₃) hu
  have hd (n : ℕ) := iteratedDerivWithin_eq_iteratedDeriv (n := n) (uniqueDiffOn_uIcc hu)
    (f := smoothTransition) smoothTransition.contDiffAt left_mem_uIcc
  simp only [taylorWithinEval_succ, taylor_within_zero_eval, hd, smul_eq_mul,
    add_sub_cancel_left] at e₁ e₂ e₃
  norm_num at e₁ e₂ e₃
  rw [iteratedDeriv_one, sq_abs]
  refine ⟨e₁, ?_, ?_⟩
  · convert e₂ using 1
    ring_nf
  convert e₃ using 1
  ring_nf

theorem cutoff_smooth :
    ∃ C > (0 : ℝ), ∀ b h : ℝ, 0 < h → ScalarTest (cutoff b h) (C / h) := by
  obtain ⟨C, hc, hs⟩ := transition_test
  refine ⟨C, hc, fun b h hh ↦ ⟨?_, ?_, by positivity, ?_⟩⟩
  · exact (show Continuous (cutoff b h) by unfold cutoff; fun_prop).measurable
  · intro x
    rw [abs_of_nonneg (cutoff_unit b h x).1]
    exact (cutoff_unit b h x).2
  intro z
  obtain ⟨l,q,hl,hq,he⟩ := hs.expansion ((z - b) / h)
  refine ⟨-(l / h), -(q / h ^ 2), ?_, ?_, ?_⟩
  · rw [abs_neg, abs_div, abs_of_pos hh]
    exact div_le_div_of_nonneg_right hl hh.le
  · rw [abs_neg, abs_div, abs_of_pos (by positivity : 0 < h ^ 2), div_pow]
    exact div_le_div_of_nonneg_right hq (by positivity)
  intro u
  obtain ⟨e₁,e₂,e₃⟩ := he (u / h)
  simp only [abs_div, abs_of_pos hh, div_pow] at e₁ e₂ e₃
  simp only [cutoff, show (z + u - b) / h = (z - b) / h + u / h by ring, div_pow]
  refine ⟨?_, ?_, ?_⟩
  · rw [← abs_neg]
    convert e₁ using 1 <;> ring_nf
  · rw [← abs_neg]
    convert e₂ using 1 <;> ring_nf
  · rw [← abs_neg]
    convert e₃ using 1 <;> ring_nf

end
end Asymptotics.LindebergReplace
end
