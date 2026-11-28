module

public import UnivariateML.Family.D6Binomial

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

@[expose] public section

open Set Filter Real

namespace UnivariateML.MC2Binomial

open Discrete.Binomial BinomialSize

private theorem profile_upper {n : ℕ} (x : Fin n → ℕ) (hμ : 0 < mean x)
    {N : ℕ} (hN : N ∈ feasible x) (hμN : mean x < N) :
    profile x N ≤ poissonLogLik x + n * (mean x)^2 / N := by
  have hN' : 0 < (N : ℝ) := hμ.trans hμN
  let z := mean x * (N : ℝ)⁻¹
  have hz : 0 ≤ z := by positivity
  have hz' : z < 1 := by
    rw [show z = mean x/N by simp [z, div_eq_mul_inv]]
    exact (div_lt_one hN').mpr hμN
  have hm : entropyRemainder z ≤ z^2 := by
    unfold entropyRemainder
    have H := log_le_sub_one_of_pos (sub_pos.mpr hz')
    have H' := mul_le_mul_of_nonneg_left H (sub_nonneg.mpr hz'.le)
    nlinarith only [H']
  have hj : (∑ i, ∑ j ∈ Finset.range (x i), log (1 - (j : ℝ) * (N : ℝ)⁻¹)) ≤ 0 := by
    refine Finset.sum_nonpos fun i _ ↦ Finset.sum_nonpos fun j hj ↦ ?_
    have hjN : (j : ℝ) ≤ N := by
      exact_mod_cast ((Finset.mem_range.mp hj).le.trans (hN i))
    rw [← div_eq_mul_inv]
    exact log_nonpos (sub_nonneg.mpr ((div_le_one hN').mpr hjN))
      (sub_le_self _ (by positivity))
  have hB := mul_le_mul_of_nonneg_left
    (div_le_div_of_nonneg_right hm (inv_nonneg.mpr hN'.le)) (Nat.cast_nonneg n)
  have he : (n : ℝ) * (z^2 / (N : ℝ)⁻¹) = n * (mean x)^2 / N := by
    dsimp [z]
    field_simp
    <;> ring
  rw [he] at hB
  change poissonLogLik x + _ + (n : ℝ) * (entropyRemainder z / (N : ℝ)⁻¹) ≤ _
  linarith only [hj,hB]

/-- A strict Poisson witness and an explicit finite size cutoff yield a
global scan returning every maximizing pair, including all ties. -/
theorem all_free_finite_comparison {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let L := fun p : ℕ × ℝ ↦ sampleLikelihood x p.1 p.2
    let W := {p ∈ parameterDomain | IsMaxOn L parameterDomain p}
    ((∀ i, x i = 0) → W = {p ∈ parameterDomain | p.1 = 0 ∨ p.2 = 0}) ∧
    (∀ c : ℕ, 0 < c → (∀ i, x i = c) → W = {(c, 1)}) ∧
    (0 < mean x →
      ((mean x ≤ variance x) → W = ∅) ∧
      (variance x < mean x →
        ∃ A ∈ feasible x, poissonLogLik x < profile x A ∧
          let C := max (A+1) (⌈max (mean x)
            ((n : ℝ) * (mean x)^2 / (profile x A-poissonLogLik x))⌉₊+1)
          let G := {N ∈ feasible x | N < C}
          G.Finite ∧ G.Nonempty ∧
          W = (fun N : ℕ ↦ (N,mean x/N)) '' {N ∈ G | IsMaxOn (profile x) G N})) := by
  intro L W
  obtain ⟨hzero, hconst, hpos⟩ := Base7Binomial.all_free_maximizer_branches hn x
  refine ⟨hzero, hconst, fun hμ ↦ ?_⟩
  obtain ⟨hgraph, hnonempty, _⟩ := hpos hμ
  refine ⟨fun hv ↦ Set.not_nonempty_iff_eq_empty.mp (fun H ↦ hv.not_gt (hnonempty.mp H)), ?_⟩
  intro hv
  let M := Finset.univ.sup x
  have hfeas : ∀ᶠ N : ℕ in atTop, N ∈ feasible x :=
    (eventually_ge_atTop M).mono fun _ hN i ↦ (Finset.le_sup (Finset.mem_univ i)).trans hN
  obtain ⟨A, hA, hstrict⟩ := (hfeas.and (eventually_poisson_lt_profile x hn hv)).exists
  refine ⟨A,hA,hstrict,?_⟩
  dsimp only
  let d := profile x A - poissonLogLik x
  let t := max (mean x) ((n : ℝ) * (mean x)^2/d)
  let C := max (A+1) (⌈t⌉₊+1)
  let G := {N ∈ feasible x | N < C}
  have hAC : A < C := (Nat.lt_succ_self _).trans_le (le_max_left _ _)
  have hd : 0 < d := sub_pos.mpr hstrict
  have hout (N : ℕ) (hN : N ∈ feasible x) (hNC : C ≤ N) :
      profile x N < profile x A := by
    have hceil : ⌈t⌉₊ < N := (Nat.lt_succ_self _).trans_le
      ((le_max_right _ _).trans hNC)
    have hNt : t < N := (Nat.le_ceil t).trans_lt (by exact_mod_cast hceil)
    have hNM : mean x < N := (le_max_left _ _).trans_lt hNt
    have hNpos : 0 < (N : ℝ) := hμ.trans hNM
    have hNt' : (n : ℝ) * (mean x)^2/d < N := (le_max_right _ _).trans_lt hNt
    have H := (div_lt_iff₀ hd).mp hNt'
    have H' := (div_lt_iff₀ hNpos).mpr (by linarith only [H] :
      (n : ℝ) * (mean x)^2 < d * N)
    exact (profile_upper x hμ hN hNM).trans_lt (by dsimp [d] at H'; linarith only [H'])
  refine ⟨(finite_lt_nat C).subset (fun _ h ↦ h.2), ⟨A,hA,hAC⟩, ?_⟩
  change W = _ at hgraph
  rw [hgraph]
  congr 1
  ext N
  constructor
  · rintro ⟨hN, hm⟩
    exact ⟨⟨hN, lt_of_not_ge (fun H ↦ (hout N hN H).not_ge (hm hA))⟩,
      fun _ h ↦ hm h.1⟩
  · rintro ⟨hN, hm⟩
    refine ⟨hN.1, fun q hq ↦ ?_⟩
    by_cases hqC : q < C
    · exact hm ⟨hq,hqC⟩
    · exact (hout q hq (le_of_not_gt hqC)).le.trans (hm ⟨hA,hAC⟩)

/-- The continuous-size score coefficients for the underdispersed
sample (4,4,4,1) reverse from positive at order 20 to negative at order
21. Thus positivity of one coefficient does not imply positivity of
the next. -/
theorem score_coefficient_sign_reversal :
    let x : Fin 4 → ℕ := ![4,4,4,1]
    let μ : ℚ := (∑ i, (x i : ℚ))/4
    let C (j : ℕ) : ℚ :=
      (∑ i, ∑ s ∈ Finset.range (x i), (s : ℚ)^(j-1))/4 - μ^j/j
    (∑ i, ((x i : ℚ)-μ)^2)/4 < μ ∧ 0 < C 20 ∧ C 21 < 0 := by
  norm_num [Fin.sum_univ_succ, Finset.sum_range_succ]

end UnivariateML.MC2Binomial
end
