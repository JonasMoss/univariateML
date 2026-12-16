module

public import Asymptotics.Families.TukeySeamQuantile
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # Displacement of Tukey quantiles under parameter perturbation

A lower bound on both shapes controls the whole shape segment. The zeroth
and first quantile jets then give a common bound for all three coordinates.

## Deviations

The probability coordinate is fixed and interior. The envelope is allowed
to grow at both endpoints.
-/

public section

open Real Set Filter Topology
open UnivariateML.TLHeldScale (Q)

namespace Asymptotics.TukeyLambdaRegular.Seam

theorem quantile_shift_of_lower_bound {p q : V} {A u : ℝ} (hA : 0 ≤ A)
    (hp : -A ≤ p 2) (hq : -A ≤ q 2) (hu : u ∈ Ioo (0 : ℝ) 1) :
    |physical q u - physical p u| ≤ (2 + |p 1|) * ‖q - p‖ * (min u (1 - u))^(-A) *
      (1 + (|log u| + |log (1 - u)|)^2) := by
  let D := (min u (1 - u))^(-A)
  let L := |log u| + |log (1 - u)|
  have hD : 1 ≤ D := by
    have hv : 0 < min u (1 - u) := lt_min hu.1 (sub_pos.mpr hu.2)
    simpa [D] using rpow_le_rpow_of_nonpos hv ((min_le_left _ _).trans hu.2.le)
      (neg_nonpos.mpr hA)
  have hd : 0 ≤ D := zero_le_one.trans hD
  have hcoord (i : Fin 3) : |q i - p i| ≤ ‖q - p‖ := by
    simpa [Real.norm_eq_abs] using PiLp.norm_apply_le (q - p) i
  have hQ : |Q (q 2) u| ≤ D * L := by
    simpa [jet_zero hu, D, L] using jet_bound hu hA hq 0
  have hdiff : |Q (q 2) u - Q (p 2) u| ≤ D * L^2 * |q 2 - p 2| := by
    have h := (convex_Ici (-A)).norm_image_sub_le_of_norm_hasDerivWithin_le
      (f := fun l ↦ Q l u) (f' := fun l ↦ jet 1 l u) (C := D * L^2)
      (fun l _ ↦ (quantile_deriv hu l).hasDerivWithinAt)
      (fun l hl ↦ by simpa [Real.norm_eq_abs, D, L] using jet_bound hu hA hl 1)
      (x := p 2) (y := q 2) hp hq
    simpa only [Real.norm_eq_abs] using h
  let W := D * (1 + L^2)
  have hW : 1 ≤ W := hD.trans (le_mul_of_one_le_right hd (le_add_of_nonneg_right (sq_nonneg L)))
  have hQ' : |Q (q 2) u| ≤ W :=
    hQ.trans (mul_le_mul_of_nonneg_left (by nlinarith [sq_nonneg (L - 1)]) hd)
  have hdiff' : |Q (q 2) u - Q (p 2) u| ≤ W * ‖q - p‖ :=
    hdiff.trans (mul_le_mul (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left zero_le_one) hd)
      (hcoord 2) (abs_nonneg _) (zero_le_one.trans hW))
  rw [show physical q u - physical p u =
    (q 0 - p 0) + (q 1 - p 1) * Q (q 2) u + p 1 * (Q (q 2) u - Q (p 2) u)
      by unfold physical; ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul]
  refine (add_le_add (b := ‖q - p‖ * W + ‖q - p‖ * W) ((abs_add_le _ _).trans ?_)
    (mul_le_mul_of_nonneg_left hdiff' (abs_nonneg (p 1)))).trans_eq ?_
  · rw [abs_mul]
    exact add_le_add ((hcoord 0).trans (le_mul_of_one_le_right (norm_nonneg _) hW))
      (mul_le_mul (hcoord 1) hQ' (abs_nonneg _) (norm_nonneg _))
  · unfold W D L
    ring

theorem quantile_shift {p : V} {A : ℝ} (hA : 0 ≤ A) (ha : -A < p 2) :
    ∃ R > 0, ∃ C > 0, ∀ q ∈ Metric.ball p R, ∀ u ∈ Ioo (0 : ℝ) 1,
      |physical q u - physical p u| ≤ C * ‖q - p‖ * (min u (1 - u))^(-A) *
        (1 + (|log u| + |log (1 - u)|)^2) := by
  have h : ∀ᶠ q : V in 𝓝 p, -A < q 2 :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt.eventually (lt_mem_nhds ha)
  obtain ⟨R,hR,hsub⟩ := Metric.mem_nhds_iff.mp h
  exact ⟨R,hR,2 + |p 1|,by positivity,fun q hq _ hu ↦
    quantile_shift_of_lower_bound hA ha.le (le_of_lt (hsub hq)) hu⟩

end Asymptotics.TukeyLambdaRegular.Seam
