module

public import UnivariateML.Family.TDist

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.TDist

variable {n : ℕ}

private theorem j6_divergence_excludes_max {l : ℝ → ℝ}
    (hl : Tendsto (fun s ↦ Real.exp (l s)) (𝓝[>] 0) atTop) :
    ¬ ∃ s ∈ Ioi 0, IsMaxOn l (Ioi 0) s := by
  rintro ⟨s, _, hm⟩
  have hpos : ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s := self_mem_nhdsWithin
  obtain ⟨t, ht, hgt⟩ := (hpos.and
    (hl.eventually_gt_atTop (Real.exp (l s)))).exists
  exact hgt.not_ge (Real.exp_le_exp.mpr (hm ht))

/-- Atlas lst / df+mu / criterion and failure. The collapse exponent
selects attainment, a finite unattained limit, or divergence. -/
theorem j6_heldLocation (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {ν : ℝ} (hν : 0 < ν) :
    ((∃ a ∈ Ioi 0, IsMaxOn (logLik x μ ν) (Ioi 0) a) ↔ 0 < exponent x μ ν) ∧
    (exponent x μ ν = 0 →
      Tendsto (likelihood x μ ν) (𝓝[>] 0) (𝓝 (exp (collapseLogValue x μ ν))) ∧
      sSup (likelihood x μ ν '' Ioi 0) = exp (collapseLogValue x μ ν) ∧
      ∀ a > 0, likelihood x μ ν a < exp (collapseLogValue x μ ν)) ∧
    (exponent x μ ν < 0 → Tendsto (likelihood x μ ν) (𝓝[>] 0) atTop) := by
  have hall (h : ¬ ∃ i, x i ≠ μ) : exponent x μ ν < 0 := by
    rw [exponent_all_tied x μ ν (by simpa using h)]
    exact neg_neg_of_pos (by exact_mod_cast hn)
  refine ⟨?_, ?_, collapse_unbounded x μ hν⟩
  · by_cases h : ∃ i, x i ≠ μ
    · exact (heldLocation_maximum x μ hν h).1
    · exact iff_of_false (j6_divergence_excludes_max (collapse_unbounded x μ hν (hall h)))
        (hall h).not_gt
  · intro he
    have hx : ∃ i, x i ≠ μ := by
      by_contra h
      exact (hall h).ne he
    exact heldLocation_likelihood_equality x μ hν hx he

/-- Atlas std / mean+nu / criterion and failure. In standard deviation
coordinates the collapse exponent gives all three branches, including
the all-tied sample. -/
theorem j6_std_heldLocation (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {ν : ℝ} (hν : 2 < ν) :
    ((∃ σ ∈ Ioi 0, IsMaxOn (stdLogLik x μ ν) (Ioi 0) σ) ↔ 0 < exponent x μ ν) ∧
    (exponent x μ ν = 0 →
      Tendsto (stdLogLik x μ ν) (𝓝[>] 0) (𝓝 (collapseLogValue x μ ν)) ∧
      sSup (stdLogLik x μ ν '' Ioi 0) = collapseLogValue x μ ν ∧
      ∀ σ > 0, stdLogLik x μ ν σ < collapseLogValue x μ ν) ∧
    (exponent x μ ν < 0 →
      Tendsto (fun σ ↦ exp (stdLogLik x μ ν σ)) (𝓝[>] 0) atTop) := by
  have hv : 0 < ν := by linarith
  have hc : 0 < sqrt ((ν - 2) / ν) := sqrt_pos.mpr (div_pos (by linarith) hv)
  have hpos : ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s := self_mem_nhdsWithin
  have hscale : Tendsto (ordinaryScale ν) (𝓝[>] 0) (𝓝[>] 0) := by
    apply tendsto_inf.mpr
    have h : Continuous (ordinaryScale ν) := continuous_id.mul continuous_const
    have ht := ((h.continuousAt (x := (0 : ℝ))).continuousWithinAt (s := Ioi 0)).tendsto
    exact ⟨by simpa [ordinaryScale] using ht,
      tendsto_principal.mpr (hpos.mono fun s hs ↦ mul_pos hs hc)⟩
  have hd (he : exponent x μ ν < 0) :
      Tendsto (fun σ ↦ exp (stdLogLik x μ ν σ)) (𝓝[>] 0) atTop :=
    ((collapse_unbounded x μ hv he).comp hscale).congr'
      (hpos.mono fun σ hσ ↦ congrArg exp (stdLogLik_eq x μ hν hσ).symm)
  refine ⟨?_, ?_, hd⟩
  · have hj := (j6_heldLocation hn x μ hv).1
    refine ⟨?_, ?_⟩
    · rintro ⟨σ, hσ, hm⟩
      exact hj.mp ⟨ordinaryScale ν σ, mul_pos hσ hc,
        ((std_reparametrization x μ hν).2 σ hσ).mp hm⟩
    · intro he
      by_cases hx : ∃ i, x i ≠ μ
      · exact (((std_heldLocation x μ hν hx).1).mpr he).exists
      · rw [exponent_all_tied x μ ν (by simpa using hx)] at he
        have hn' : (0 : ℝ) < n := by exact_mod_cast hn
        linarith
  · intro he
    have hx : ∃ i, x i ≠ μ := by
      by_contra h
      rw [exponent_all_tied x μ ν (by simpa using h)] at he
      have hn' : (0 : ℝ) < n := by exact_mod_cast hn
      linarith
    exact (std_heldLocation x μ hν hx).2.1 he

end UnivariateML.TDist

end
