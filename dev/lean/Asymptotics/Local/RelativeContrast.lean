module

public import Asymptotics.Inference.Observed
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Face.Quadratic
import Asymptotics.Local.MovingSupport

set_option linter.style.header false

/-!
# Uniform relative approximation of a log likelihood near truth

The empirical Hessian error on a fixed small ball controls the error in
the total log likelihood, relative to the squared root-n displacement.
The comparison is simultaneous for every point of the ball, including
random points whose root-n displacements need not be bounded in advance.

## Deviations

The ball is in an open ambient parameter space. The result can be
restricted to constraints there. No definiteness assumption is required.
-/

public section

open Set Filter Topology MeasureTheory RealInnerProductSpace

namespace Asymptotics.LocalLikelihood

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
  {p : InteriorPoint E} {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}

/-- One Hessian event controls the relative error in the total log likelihood. -/
theorem relative_contrast (h : LocalLikelihood (ν := ν) p L g H)
    (s : IIDSample P ν) {J : E →L[ℝ] E} (hm : (∫ x, H x p.truth ∂ν) = -J)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ r > 0, ∀ᶠ i in Face.highProbability P, ∀ y : E, ‖y - p.truth‖ ≤ r →
      |sampleLogLikelihood s L i.1 i.2 y - sampleLogLikelihood s L i.1 i.2 p.truth +
        Face.criterion J (normalizedScore s (fun x ↦ g x p.truth) i.1 i.2)
          (Real.sqrt (i.1 : ℝ) • (y - p.truth))| ≤
      ε * ‖Real.sqrt (i.1 : ℝ) • (y - p.truth)‖ ^ 2 := by
  obtain ⟨r, hr, hrad, hu⟩ := h.uniform_hessian_near_truth s J hm hε
  refine ⟨r, hr, ?_⟩
  have hev : ∀ᶠ i in Face.highProbability P, ¬ ∃ z ∈ Metric.closedBall p.truth r,
      ε ≤ ‖empiricalMean s (fun x ↦ H x z) i.1 i.2 + J‖ := by
    rw [Face.highProbability_iff]
    simpa only [not_not] using hu
  filter_upwards [hev, Face.highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
    with i hi hn y hy
  let u := y - p.truth
  let v := Real.sqrt (i.1 : ℝ) • u
  let a (t : ℝ) := p.truth + t • u
  let f (t : ℝ) := sampleLogLikelihood s L i.1 i.2 (a t)
  let G (z : E) := empiricalMean s (fun x ↦ g x z) i.1 i.2
  let B (z : E) := empiricalMean s (fun x ↦ H x z) i.1 i.2
  let d (t : ℝ) := (i.1 : ℝ) * ⟪u, G (a t)⟫
  let b (t : ℝ) := ⟪B (a t) v, v⟫
  have hn' : 0 < (i.1 : ℝ) := Nat.cast_pos.mpr hn
  have seg (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : a t ∈ Metric.closedBall p.truth r := by
    rw [Metric.mem_closedBall, dist_eq_norm, show a t - p.truth = t • u by simp [a],
      norm_smul, Real.norm_of_nonneg ht.1]
    exact (mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hy
  have hmem (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :=
    Metric.closedBall_subset_closedBall hrad (seg t ht)
  have da (t : ℝ) : HasDerivAt a u t := by
    simpa [a] using ((hasDerivAt_id' t).smul_const u).const_add p.truth
  have hf (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt f (d t) t := by
    have hd : HasFDerivAt (sampleLogLikelihood s L i.1 i.2)
        (innerSL ℝ (∑ j ∈ Finset.range i.1, g (s.obs j i.2) (a t))) (a t) := by
      rw [map_sum]
      exact HasFDerivAt.fun_sum fun j _ ↦ h.deriv_log _ _ (hmem t ht)
    apply (hd.comp_hasDerivAt t (da t)).congr_deriv
    unfold d G
    rw [innerSL_apply_apply, empiricalMean, real_inner_smul_right, mul_inv_cancel_left₀ hn'.ne']
    exact real_inner_comm _ _
  have hd (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt d (b t) t := by
    have hg : HasFDerivAt G (B (a t)) (a t) :=
      (HasFDerivAt.fun_sum (u := Finset.range i.1) fun j _ ↦
        h.deriv_gradient (s.obs j i.2) _ (hmem t ht)).const_smul (i.1 : ℝ)⁻¹
    have hs := hg.comp_hasDerivAt t (da t)
    apply (((innerSL ℝ u).hasFDerivAt.comp_hasDerivAt t hs).const_mul (i.1 : ℝ)).congr_deriv
    unfold b v
    rw [innerSL_apply_apply, map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc,
      ← sq, Real.sq_sqrt hn'.le, real_inner_comm]
  have hb (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      |b t - -⟪J v, v⟫| ≤ ε * ‖v‖ ^ 2 := by
    let A := B (a t) + J
    have he : ‖A‖ ≤ ε := le_of_not_ge fun hbad ↦ hi ⟨_, seg t ht, hbad⟩
    have ha := (A.le_opNorm v).trans (mul_le_mul_of_nonneg_right he (norm_nonneg v))
    unfold b
    rw [sub_neg_eq_add, ← inner_add_left, sq, ← mul_assoc]
    exact (abs_real_inner_le_norm (A v) v).trans (mul_le_mul_of_nonneg_right ha (norm_nonneg v))
  have hb' := MovingSupport.scalar_segment_remainder (mul_nonneg hε.le (sq_nonneg _)) hf hd hb
  have hf' : f 1 - f 0 =
      sampleLogLikelihood s L i.1 i.2 y - sampleLogLikelihood s L i.1 i.2 p.truth := by
    simp [f, a, u]
  have hs : ⟪normalizedScore s (fun x ↦ g x p.truth) i.1 i.2, v⟫ = d 0 := by
    simp only [v, d, G, a, zero_smul, add_zero, empiricalMean, normalizedScore,
      real_inner_smul_left, real_inner_smul_right, mul_inv_cancel_left₀ hn'.ne']
    rw [mul_inv_cancel_left₀ (Real.sqrt_pos.mpr hn').ne']
    exact real_inner_comm _ _
  rw [hf', neg_div, sub_neg_eq_add] at hb'
  unfold Face.criterion
  rw [show Real.sqrt (i.1 : ℝ) • (y - p.truth) = v from rfl]
  rwa [hs, ← add_sub_assoc, add_sub_right_comm]

end Asymptotics.LocalLikelihood
end
