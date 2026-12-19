module

public import Asymptotics.Families.GenBetaRidgeBaseline
import Asymptotics.Families.GenBetaGammaFaceApprox

set_option linter.style.header false

/-! # The gamma face of the generalized beta ridge

A finite generalized beta sequence with powers tending to zero can approximate
each gamma trial at every positive observation. Thus a simultaneous
finite-sample bound on the small powers extends to the gamma face.

## Deviations

All observations, rates, and gamma shapes are strictly positive.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.GenBetaRidge
open GenBetaGamma (gamma_approx fromFinite fromGamma gamma_log)

noncomputable section
variable {n : ℕ}

def gammaGain (x : Fin n → ℝ) (l q : ℝ) :=
  ∑ j, (q * log l - log (Real.Gamma q) - l * x j + (q - 1) * log (x j) + x j)

theorem gamma_outer {x : Fin n → ℝ} (hx : ∀ j, 0 < x j) {A B : ℝ} (hA : 0 < A)
    (h : ∀ a ∈ Ioc 0 A, ∀ l q : ℝ, 0 < l → 0 < q → gain x a l q - baseline x ≤ B)
    (l q : ℝ) (hl : 0 < l) (hq : 0 < q) :
    gammaGain x l q - baseline x ≤ B := by
  obtain ⟨v, hv, hh, hy⟩ := gamma_approx q l hq hl
  have hm : Tendsto (fun k ↦ (v k 0)^2) atTop (𝓝 0) := by
    have hd := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt.tendsto.comp hh
    simpa [Function.comp_def, fromFinite, fromGamma] using hd
  have hs : Tendsto (fun k ↦ gain x (v k 0) (v k 0 * v k 1) (v k 2)) atTop
      (𝓝 (gammaGain x l q)) := by
    unfold gain gammaGain
    apply tendsto_finsetSum
    intro j _
    have ht := (hy _ (hx j)).add_const (x j)
    rw [gamma_log hq hl (hx j), log_div (rpow_pos_of_pos hl q).ne' (Gamma_pos_of_pos hq).ne',
      log_rpow hl, add_sub_right_comm] at ht
    refine ht.congr fun k ↦ ?_
    obtain ⟨ha, hb, hc⟩ := hv k
    rw [point_eq ha (mul_pos ha hb) hc, mul_div_cancel_left₀ _ ha.ne']
    rfl
  apply le_of_tendsto (hs.sub_const (baseline x))
  filter_upwards [hm.eventually (gt_mem_nhds (sq_pos_of_pos hA))] with k hk
  obtain ⟨ha, hb, hc⟩ := hv k
  exact h _ ⟨ha, by nlinarith only [show (v k 0)^2 < A^2 from hk, hA]⟩ _ _ (mul_pos ha hb) hc

end
end Asymptotics.GenBetaRidge
end
