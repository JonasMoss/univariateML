module

public import UnivariateML.Family.Frechet
import all UnivariateML.Family.Shape3Frechet

set_option linter.style.header false

/-!
# Global optimality in the Fréchet threshold coordinate

With shape and scale held positive, the score in the minimum-gap
coordinate is a positive factor times a strictly decreasing ratio
minus a constant. A local maximum is therefore the unique global fit.

## Deviations

The result is deterministic on the positive threshold-distance chart.
It permits ties and every nonempty sample of nonnegative gaps.
-/

public section

open Real Set UnivariateML.Frechet

namespace Asymptotics.Frechet

/-- Any interior local maximum in the threshold-distance coordinate strictly
beats every other feasible distance, even for shape below one. -/
theorem fixed_threshold_global {n : ℕ} (hn : 0 < n) {g : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ g i) {k e σ : ℝ} (hk : 0 < k) (he : 0 < e) (hs : 0 < σ)
    (hm : IsLocalMax (fun u : ℝ ↦ logLik g k u σ) e) :
    ∀ q > 0, q ≠ e → logLik g k q σ < logLik g k e σ := by
  let R := fun u ↦ powerSum g (k + 1) u / powerSum g 1 u
  let T := (k + 1) / (k * σ ^ k)
  have hks : 0 < k * σ ^ k := mul_pos hk (rpow_pos_of_pos hs _)
  have hpos (u : ℝ) (hu : 0 < u) : 0 < powerSum g 1 u :=
    UnivariateML.Shape3Frechet.sum_pos hn hg hu 1
  have hR : StrictAntiOn R (Ioi 0) :=
    UnivariateML.Shape3Frechet.ratio_decreasing hn hg (show 1 < k + 1 by linarith)
  have hd (u : ℝ) (hu : 0 < u) :
      HasDerivAt (fun x ↦ logLik g k x σ)
        (powerSum g 1 u * (k * σ ^ k * (R u - T))) u := by
    refine (UnivariateML.Shape3Frechet.likelihood_deriv hg hu hs).congr_deriv ?_
    dsimp [R, T]
    field_simp [(hpos u hu).ne', hks.ne']
  have hroot : R e = T := by
    have h := hm.hasDerivAt_eq_zero (hd e he)
    have hr := (mul_eq_zero.mp h).resolve_left (hpos e he).ne'
    exact sub_eq_zero.mp ((mul_eq_zero.mp hr).resolve_left hks.ne')
  intro q hq hne
  rcases lt_or_gt_of_ne hne with h | h
  · have hinc : StrictMonoOn (fun u ↦ logLik g k u σ) (Ioc 0 e) := by
      apply strictMonoOn_of_deriv_pos (convex_Ioc 0 e)
      · exact fun u hu ↦ (hd u hu.1).continuousAt.continuousWithinAt
      intro u hu
      rw [interior_Ioc] at hu
      rw [(hd u hu.1).deriv, ← hroot]
      exact mul_pos (hpos u hu.1) (mul_pos hks (sub_pos.mpr (hR hu.1 he hu.2)))
    exact hinc ⟨hq, h.le⟩ ⟨he, le_rfl⟩ h
  · have hdec : StrictAntiOn (fun u ↦ logLik g k u σ) (Ici e) := by
      apply strictAntiOn_of_deriv_neg (convex_Ici e)
      · exact fun u hu ↦ (hd u (he.trans_le hu)).continuousAt.continuousWithinAt
      intro u hu
      rw [interior_Ici] at hu
      have hu' := he.trans hu
      rw [(hd u hu').deriv, ← hroot]
      exact mul_neg_of_pos_of_neg (hpos u hu') (mul_neg_of_pos_of_neg hks
        (sub_neg.mpr (hR he hu' hu)))
    exact hdec le_rfl h.le h

end Asymptotics.Frechet

end
