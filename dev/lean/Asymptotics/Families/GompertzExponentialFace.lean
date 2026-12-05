module

public import UnivariateML.Family.Misc
import all UnivariateML.Family.Misc
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

/-! # Gompertz at the exponential seam: finite-data derivatives -/

public section

open Set MeasureTheory intervalIntegral

namespace Asymptotics.GompertzExponentialFace

open UnivariateML.Gompertz

theorem moment_at_zero {n : ℕ} (x : Fin n → ℝ) (j : ℕ) :
    moment x j 0 = ∑ i, (x i)^(j+1)/((j:ℝ)+1) := by
  unfold moment
  simp

/-- At zero growth, the same likelihood used for positive growth is the
exponential likelihood, rather than a formula involving division by zero. -/
theorem logLikelihood_at_zero {n : ℕ} (x : Fin n → ℝ) (a : ℝ) :
    logLik x a 0 = (n:ℝ)*Real.log a - a*sampleSum x := by
  simp [logLik, integrated_zero]

/-- The first and second derivatives at zero growth in the physical
held-hazard chart. The Hessian is the negative third raw sample moment
times the initial hazard divided by three. -/
theorem held_score_derivative_at_zero {n : ℕ} (x : Fin n → ℝ) (a : ℝ) :
    HasDerivAt (heldScore x a)
      (-(a * (∑ i, (x i)^3/3))) 0 := by
  have H := ((moment_deriv x 1 0).const_mul a).const_sub (sampleSum x)
  rw [show moment x (1+1) 0 = ∑ i, (x i)^3/3 by
    rw [moment_at_zero]; norm_num] at H
  unfold heldScore
  exact H

/-- Exact membership of zero in the maximizing set on the *closed*
growth domain. This is valid before any asymptotic approximation. -/
theorem held_zero_maximizes {n : ℕ} (x : Fin n → ℝ)
    (hx : ∀ i, 0 ≤ x i) (hs : 0 < sampleSum x)
    {a : ℝ} (ha : 0 < a) (h : sampleSum x ≤ a*squareSum x/2) :
    IsMaxOn (logLik x a) (Ici 0) 0 := by
  intro b hb
  rcases eq_or_lt_of_le hb with he | hb'
  · subst b
    exact le_rfl
  · exact ((heldHazard_face x hx hs ha h).2.1 b hb').le

end Asymptotics.GompertzExponentialFace

end
