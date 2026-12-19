module

public import Asymptotics.Families.GenBetaRidgeBasic
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Uniform expansion of the generalized beta ridge normalizer

Taking a difference along the lower shape before bounding derivatives
preserves the factor of inverse power. The shape perturbation then has
a quadratic expansion uniform even when the lower shape tends to zero.

## Deviations

The baseline lower shape is in (0,1]. Both relative rate error and
upper shape displacement are at most one half in absolute value.
-/

public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

private theorem lip_bound {f g : ℝ → ℝ} {a b x y C : ℝ}
    (hd : ∀ t ∈ Icc a b, HasDerivAt f (g t) t)
    (hb : ∀ t ∈ Icc a b, |g t| ≤ C) (hx : x ∈ Icc a b) (hy : y ∈ Icc a b) :
    |f y - f x| ≤ C * |y - x| := by
  simpa only [Real.norm_eq_abs] using (convex_Icc a b).norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun t ht ↦ (hd t ht).hasDerivWithinAt)
    (fun t ht ↦ by rw [Real.norm_eq_abs]; exact hb t ht) hx hy

private theorem lg_deriv {x : ℝ} (hx : 0 < x) :
    HasDerivAt (Real.log ∘ Real.Gamma) (psi x) x :=
  (Asymptotics.Gamma.analyticAt_logGamma hx).differentiableAt.hasDerivAt

private theorem psi_deriv {x : ℝ} (hx : 0 < x) :
    HasDerivAt psi (deriv psi x) x :=
  (Asymptotics.Gamma.analyticAt_logGamma hx).deriv.differentiableAt.hasDerivAt

private theorem psi_second {x : ℝ} (hx : 0 < x) :
    HasDerivAt (deriv psi) (deriv (deriv psi) x) x :=
  (Asymptotics.Gamma.analyticAt_logGamma hx).deriv.deriv.differentiableAt.hasDerivAt

private theorem compact_bounds :
    ∃ C > (0 : ℝ), ∀ x ∈ Icc (1 / 2 : ℝ) 4,
      |deriv psi x| ≤ C ∧ |deriv (deriv psi) x + info| ≤ C * |x - 1| := by
  have hpos (x : ℝ) (hx : x ∈ Icc (1 / 2 : ℝ) 4) : 0 < x :=
    (show (0:ℝ) < 1 / 2 by norm_num).trans_le hx.1
  have hA : ContinuousOn (deriv psi) (Icc (1 / 2 : ℝ) 4) :=
    fun x hx ↦ (psi_second (hpos x hx)).continuousAt.continuousWithinAt
  have hB : ContinuousOn (deriv (deriv (deriv psi))) (Icc (1 / 2 : ℝ) 4) :=
    fun x hx ↦ (Asymptotics.Gamma.analyticAt_logGamma (hpos x hx)).deriv.deriv.deriv.deriv
      |>.continuousAt.continuousWithinAt
  obtain ⟨A, hA'⟩ := isCompact_Icc.exists_bound_of_continuousOn hA
  obtain ⟨B, hB'⟩ := isCompact_Icc.exists_bound_of_continuousOn hB
  refine ⟨max 1 (max A B), lt_of_lt_of_le zero_lt_one (le_max_left _ _), fun x hx ↦ ⟨?_, ?_⟩⟩
  · rw [← Real.norm_eq_abs]
    exact (hA' x hx).trans ((le_max_left _ _).trans (le_max_right _ _))
  rw [info, ← sub_eq_add_neg]
  refine lip_bound (g := deriv (deriv (deriv psi))) ?_ ?_ ?_ hx
  · exact fun t ht ↦ (Asymptotics.Gamma.analyticAt_logGamma
      (hpos t ht)).deriv.deriv.deriv.differentiableAt.hasDerivAt
  · intro t ht
    rw [← Real.norm_eq_abs]
    exact (hB' t ht).trans ((le_max_right _ _).trans (le_max_right _ _))
  · norm_num

variable {C p u v : ℝ}

private theorem partition_perturb
    (hC : ∀ x ∈ Icc (1 / 2 : ℝ) 4, |deriv psi x| ≤ C)
    (hp : 0 < p) (hp' : p ≤ 1) (hu : |u| ≤ 1 / 2) (hv : |v| ≤ 1 / 2) :
    |partition ((1+u)*p) (1+v) - partition p (1+v)| ≤ C * p * (|u| * |v|) := by
  obtain ⟨hu₁, hu₂⟩ := abs_le.mp hu
  obtain ⟨hv₁, hv₂⟩ := abs_le.mp hv
  have hd (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 2) :
      HasDerivAt (fun s ↦ partition s (1+v)) (psi (1+v+t) - psi (1+t)) t := by
    have ha := (lg_deriv (show 0 < 1 + v + t by linarith [ht.1])).comp t
      ((hasDerivAt_id' t).const_add (1+v))
    have hb := (lg_deriv (show 0 < 1+t by linarith [ht.1])).comp t
      ((hasDerivAt_id' t).const_add 1)
    convert (ha.sub_const (log (Gamma (1+v)))).sub hb using 1
    · rfl
    ring
  have hb (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 2) : |psi (1+v+t) - psi (1+t)| ≤ C * |v| := by
    have h := lip_bound (fun s hs ↦ psi_deriv
      (show 0 < s by linarith [show 1 / 2 ≤ s from hs.1])) hC
      (show 1+t ∈ Icc (1 / 2 : ℝ) 4 from ⟨by linarith [ht.1], by linarith [ht.2]⟩)
      (show 1+v+t ∈ Icc (1 / 2 : ℝ) 4 from ⟨by linarith [ht.1], by linarith [ht.2]⟩)
    rwa [show 1+v+t-(1+t) = v by ring] at h
  have h := lip_bound hd hb (show p ∈ Icc (0 : ℝ) 2 from ⟨hp.le, by linarith⟩)
    (show (1+u)*p ∈ Icc (0 : ℝ) 2 from
      ⟨mul_nonneg (by linarith) hp.le, by nlinarith [mul_le_mul_of_nonneg_right hu₂ hp.le]⟩)
  rw [show (1+u)*p - p = u*p by ring, abs_mul, abs_of_pos hp] at h
  exact h.trans_eq (by ring)

private theorem curvature_bound (hc : 0 < C)
    (hC : ∀ x ∈ Icc (1 / 2 : ℝ) 4, |deriv (deriv psi) x + info| ≤ C * |x - 1|)
    (hp : 0 < p) (hp' : p ≤ 1) (hv : |v| ≤ 1 / 2) :
    |deriv psi (1+v+p) - deriv psi (1+v) + p*info| ≤ C * p * (p + |v|) := by
  let f (t : ℝ) := deriv psi (1+v+t) + t*info
  have hpos (t : ℝ) (ht : t ∈ Icc 0 p) : 1+v+t ∈ Icc (1 / 2 : ℝ) 4 :=
    ⟨by linarith [(abs_le.mp hv).1, ht.1], by linarith [(abs_le.mp hv).2, ht.2]⟩
  have hd (t : ℝ) (ht : t ∈ Icc 0 p) :
      HasDerivAt f (deriv (deriv psi) (1+v+t) + info) t := by
    have hh := (psi_second (show 0 < 1+v+t by linarith [(hpos t ht).1])).comp t
      ((hasDerivAt_id' t).const_add (1+v))
    convert hh.add (hasDerivAt_mul_const info) using 1
    · rfl
    ring
  have hb (t : ℝ) (ht : t ∈ Icc 0 p) :
      |deriv (deriv psi) (1+v+t) + info| ≤ C * (p + |v|) := by
    refine (hC _ (hpos t ht)).trans (mul_le_mul_of_nonneg_left ?_ hc.le)
    rw [show 1+v+t-1 = t+v by ring]
    exact (abs_add_le t v).trans (add_le_add ((abs_of_nonneg ht.1).le.trans ht.2) le_rfl)
  have h := lip_bound hd hb (left_mem_Icc.mpr hp.le) (right_mem_Icc.mpr hp.le)
  simp only [f, add_zero, zero_mul, sub_zero, abs_of_pos hp] at h
  rwa [show deriv psi (1+v+p) - deriv psi (1+v) + p*info =
          deriv psi (1+v+p) + p*info - deriv psi (1+v) by ring,
       show C*p*(p+|v|) = C*(p+|v|)*p by ring]

private theorem partition_centered (hc : 0 < C)
    (hC : ∀ x ∈ Icc (1 / 2 : ℝ) 4, |deriv (deriv psi) x + info| ≤ C * |x - 1|)
    (hp : 0 < p) (hp' : p ≤ 1) (hv : |v| ≤ 1 / 2) :
    |partition p (1+v) - v*center p + p*info*v^2/2| ≤ C * p * (p + |v|) * v^2 := by
  let F (s : ℝ) := partition p (1+s) - s*center p + p*info*s^2/2
  let G (s : ℝ) := psi (1+s+p) - psi (1+s) - center p + p*info*s
  let H (s : ℝ) := deriv psi (1+s+p) - deriv psi (1+s) + p*info
  let S := Icc (-|v|) |v|
  have h0 : (0 : ℝ) ∈ S := ⟨neg_nonpos.mpr (abs_nonneg _), abs_nonneg _⟩
  have hpos (s : ℝ) (hs : s ∈ S) : 0 < 1+s := by linarith [hs.1]
  have hG (s : ℝ) (hs : s ∈ S) : HasDerivAt G (H s) s := by
    have h1 := (hasDerivAt_id' s).const_add 1
    have ha := (psi_deriv (add_pos (hpos s hs) hp)).comp s (h1.add_const p)
    have hb := (psi_deriv (hpos s hs)).comp s h1
    convert (((ha.sub hb).sub_const (center p)).add
      ((hasDerivAt_id' s).const_mul (p*info))) using 1
    · rfl
    unfold H
    ring
  have hF (s : ℝ) (hs : s ∈ S) : HasDerivAt F (G s) s := by
    have h1 := (hasDerivAt_id' s).const_add 1
    have ha := (lg_deriv (add_pos (hpos s hs) hp)).comp s (h1.add_const p)
    have hb := (lg_deriv (hpos s hs)).comp s h1
    convert ((((ha.sub hb).sub_const (log (Gamma (1+p)))).sub
      (hasDerivAt_mul_const (center p))).add
      ((((hasDerivAt_id' s).pow 2).const_mul (p*info)).div_const 2)) using 1
    · rfl
    unfold G
    ring
  have hH (s : ℝ) (hs : s ∈ S) : |H s| ≤ C * p * (p + |v|) := by
    have hh := abs_le.mpr hs
    exact (curvature_bound hc hC hp hp' (hh.trans hv)).trans
      (mul_le_mul_of_nonneg_left (add_le_add le_rfl hh) (mul_pos hc hp).le)
  have hG' (s : ℝ) (hs : s ∈ S) : |G s| ≤ C * p * (p + |v|) * |v| := by
    have h := lip_bound hG hH h0 hs
    rw [show G 0 = 0 by simp [G, center], sub_zero, sub_zero] at h
    exact h.trans (mul_le_mul_of_nonneg_left (abs_le.mpr hs) (by positivity))
  have h := lip_bound hF hG' h0 (show v ∈ S from abs_le.mp le_rfl)
  rw [show F 0 = 0 by simp [F, partition, Gamma_one], sub_zero, sub_zero, mul_assoc _ |v|,
    ← sq, sq_abs] at h
  exact h

/-- The factor p is uniform down to arbitrarily small positive lower
shapes, including simultaneous perturbation of rate and upper shape. -/
theorem partition_bound :
    ∃ C > (0 : ℝ), ∀ p u v : ℝ, 0 < p → p ≤ 1 → |u| ≤ 1 / 2 → |v| ≤ 1 / 2 →
      |partition ((1+u)*p) (1+v) - v*center p + p*info*v^2/2| ≤
        C * p * (|u| * |v| + (p + |v|) * v ^ 2) := by
  obtain ⟨C, hc, hC⟩ := compact_bounds
  refine ⟨C, hc, fun p u v hp hp' hu hv ↦ ?_⟩
  have h := partition_perturb (fun _ hx ↦ (hC _ hx).1) hp hp' hu hv
  have g := partition_centered hc (fun _ hx ↦ (hC _ hx).2) hp hp' hv
  rw [show partition ((1+u)*p) (1+v) - v*center p + p*info*v^2/2 =
    (partition ((1+u)*p) (1+v) - partition p (1+v)) +
    (partition p (1+v) - v*center p + p*info*v^2/2) by ring]
  exact (abs_add_le _ _).trans ((add_le_add h g).trans_eq (by ring))

end
end Asymptotics.GenBetaRidge
end
