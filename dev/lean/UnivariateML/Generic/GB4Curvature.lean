module

public import Mathlib.Analysis.Calculus.Deriv.MeanValue
public import Mathlib.Analysis.Calculus.Deriv.Pow

import Mathlib.Tactic

set_option linter.style.header false

/-! Quadratic comparison for centered potentials with two derivatives. -/

@[expose] public section

open Set

namespace UnivariateML.GB4Curvature

private theorem nonneg_of_second_nonneg {f g h : ℝ → ℝ} {R : ℝ}
    (hf : ∀ x, HasDerivAt f (g x) x) (hg : ∀ x, HasDerivAt g (h x) x)
    (hf₀ : f 0 = 0) (hg₀ : g 0 = 0) (hR : 0 ≤ R)
    (hh : ∀ x ∈ Icc (-R) R, 0 ≤ h x) {d : ℝ} (hd : d ∈ Icc (-R) R) :
    0 ≤ f d := by
  have hmono : MonotoneOn g (Icc (-R) R) :=
    monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun x _ ↦ (hg x).continuousAt.continuousWithinAt)
      (fun x _ ↦ (hg x).differentiableAt.differentiableWithinAt)
      (fun x hx ↦ by rw [(hg x).deriv]; exact hh x (interior_subset hx))
  have hzero : (0 : ℝ) ∈ Icc (-R) R := ⟨by linarith, hR⟩
  rcases le_or_gt 0 d with hp | hn
  · have hm : MonotoneOn f (Icc 0 R) :=
      monotoneOn_of_deriv_nonneg (convex_Icc _ _)
        (fun x _ ↦ (hf x).continuousAt.continuousWithinAt)
        (fun x _ ↦ (hf x).differentiableAt.differentiableWithinAt) (by
          intro x hx
          have hx' : x ∈ Icc 0 R := interior_subset hx
          rw [(hf x).deriv, ← hg₀]
          exact hmono hzero ⟨hzero.1.trans hx'.1, hx'.2⟩ hx'.1)
    simpa only [hf₀] using hm ⟨le_rfl, hR⟩ ⟨hp, hd.2⟩ hp
  · have hm : AntitoneOn f (Icc (-R) 0) :=
      antitoneOn_of_deriv_nonpos (convex_Icc _ _)
        (fun x _ ↦ (hf x).continuousAt.continuousWithinAt)
        (fun x _ ↦ (hf x).differentiableAt.differentiableWithinAt) (by
          intro x hx
          have hx' : x ∈ Icc (-R) 0 := interior_subset hx
          rw [(hf x).deriv, ← hg₀]
          exact hmono ⟨hx'.1, hx'.2.trans hR⟩ hzero hx'.2)
    simpa only [hf₀] using hm ⟨hd.1, hn.le⟩ ⟨hzero.1, le_rfl⟩ hn.le

/-- A bound on the second derivative gives a quadratic bound on the potential
when its value and first derivative vanish at the origin. -/
theorem quadratic_bounds {f g h : ℝ → ℝ} {R L U d : ℝ}
    (hf : ∀ x, HasDerivAt f (g x) x) (hg : ∀ x, HasDerivAt g (h x) x)
    (hf₀ : f 0 = 0) (hg₀ : g 0 = 0) (hd : |d| ≤ R)
    (hh : ∀ x, |x| ≤ R → L ≤ h x ∧ h x ≤ U) :
    L * d ^ 2 / 2 ≤ f d ∧ f d ≤ U * d ^ 2 / 2 := by
  have hq (k x : ℝ) : HasDerivAt (fun t : ℝ ↦ k * t ^ 2 / 2) (k * x) x := by
    convert (((hasDerivAt_id x).pow 2).const_mul k).div_const 2 using 1
    · rfl
    · simp only [id_eq]
      ring
  have hq' (k x : ℝ) : HasDerivAt (fun t : ℝ ↦ k * t) k x := by
    simpa using (hasDerivAt_id x).const_mul k
  have hR := (abs_nonneg d).trans hd
  have hd' : d ∈ Icc (-R) R := abs_le.mp hd
  constructor
  · have h := nonneg_of_second_nonneg (fun x ↦ (hf x).sub (hq L x))
      (fun x ↦ (hg x).sub (hq' L x)) (by simp [hf₀]) (by simp [hg₀])
      hR (fun x hx ↦ sub_nonneg.mpr (hh x (abs_le.mpr hx)).1) hd'
    exact sub_nonneg.mp h
  · have h := nonneg_of_second_nonneg (fun x ↦ (hq U x).sub (hf x))
      (fun x ↦ (hq' U x).sub (hg x)) (by simp [hf₀]) (by simp [hg₀])
      hR (fun x hx ↦ sub_nonneg.mpr (hh x (abs_le.mpr hx)).2) hd'
    exact sub_nonneg.mp h

end UnivariateML.GB4Curvature
end
