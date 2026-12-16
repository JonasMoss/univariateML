module

public import Asymptotics.Families.BroadShift
public import Asymptotics.Families.LeftFeasibleTaylor
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

/-! # Local expansion of the broad likelihood with free scale and shape

A compact uniform strong law for the Hessian and a deterministic Taylor
bound give a relative quadratic error on a single probability-one event.
For the broad contribution, combine this with the expansion of the clipped
translation. Coordinate zero is log scale and coordinate one is shape.

## Deviations

The unshifted likelihood supplies local derivative and domination data and
the mean Hessian identity. The joint statement assumes the shift expansion.
It excludes the thin-side crossing cost and width penalty.
-/

@[expose] public section

open Filter MeasureTheory Set Topology RealInnerProductSpace
open scoped InnerProductSpace

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

section Quadratic

variable {X E : Type*} [MeasurableSpace X] {ν : Measure X}
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {p : InteriorPoint E}
  {ℓ : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E} {J : E →L[ℝ] E}

omit [MeasurableSpace E] [BorelSpace E] in
/-- On one event the empirical mean Hessian is uniformly close to its
population value at truth throughout a sufficiently small closed ball. -/
theorem LocalLikelihood.hessian_near_ae (h : LocalLikelihood (ν := ν) p ℓ g H)
    (s : IIDSample P ν) (hm : (∫ x, H x p.truth ∂ν) = -J) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∃ δ > 0, δ ≤ h.radius ∧
      ∀ᶠ n : ℕ in atTop, ∀ q ∈ Metric.closedBall p.truth δ,
        ‖empiricalMean s (fun x ↦ H x q) n ω - (-J)‖ ≤ ε := by
  let K := Metric.closedBall p.truth h.radius
  let _ : CompactSpace K := isCompact_iff_compactSpace.mp (isCompact_closedBall _ _)
  let _ : Nonempty K := ⟨⟨p.truth, Metric.mem_closedBall_self h.radius_pos.le⟩⟩
  have hc : ContinuousOn (fun q ↦ ∫ x, H x q ∂ν) K :=
    continuousOn_of_dominated (F := fun q x ↦ H x q)
      (fun q hq ↦ (h.measurable_hessian q hq).aestronglyMeasurable)
      (fun q hq ↦ ae_of_all _ fun x ↦ h.bound x q hq)
      h.integrable_envelope (ae_of_all _ h.continuous_hessian)
  have hs := s.uniform_strong_law (f := fun x (q : K) ↦ H x q)
    (fun x ↦ (h.continuous_hessian x).domRestrict)
    (fun q ↦ h.measurable_hessian _ q.property) h.integrable_envelope
    (fun x q ↦ h.bound x _ q.property)
  filter_upwards [hs] with ω hw
  intro ε hε
  obtain ⟨r, hr, hnear⟩ := Metric.continuousAt_iff.mp
    (hc.continuousAt (Metric.closedBall_mem_nhds _ h.radius_pos)) _ (half_pos hε)
  refine ⟨min h.radius (r / 2), lt_min h.radius_pos (half_pos hr), min_le_left _ _, ?_⟩
  filter_upwards [hw _ (half_pos hε)] with n hn q hq
  have hqK : q ∈ K := Metric.closedBall_subset_closedBall (min_le_left _ _) hq
  have hd := hnear ((Metric.mem_closedBall.mp hq).trans_lt
    ((min_le_right _ _).trans_lt (half_lt_self hr)))
  rw [hm, dist_eq_norm] at hd
  rw [← dist_eq_norm]
  refine (dist_triangle _ (∫ x, H x q ∂ν) _).trans ?_
  rw [dist_eq_norm, dist_eq_norm]
  exact (add_le_add (hn ⟨q,hqK⟩).le hd.le).trans_eq (add_halves ε)

/-- Almost sure quadratic expansion, uniform over nearby parameters. The
remainder bound scales with the actual displacement, including zero. -/
theorem LocalLikelihood.quadratic_ae (h : LocalLikelihood (ν := ν) p ℓ g H)
    (s : IIDSample P ν) (hm : (∫ x, H x p.truth ∂ν) = -J) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop, ∀ q, ‖q - p.truth‖ < δ →
      |(∑ i : Fin n, (ℓ (s.obs i ω) q - ℓ (s.obs i ω) p.truth)) -
        ⟪∑ i : Fin n, g (s.obs i ω) p.truth, q - p.truth⟫_ℝ +
        n * ⟪J (q - p.truth), q - p.truth⟫_ℝ / 2| ≤ ε * n * ‖q - p.truth‖ ^ 2 := by
  filter_upwards [h.hessian_near_ae s hm] with ω hw
  intro ε hε
  obtain ⟨δ, hδ, hsmall, hbound⟩ := hw ε hε
  refine ⟨δ, hδ, ?_⟩
  filter_upwards [hbound, eventually_gt_atTop (0 : ℕ)] with n hn hn' q hq
  have hsub := Metric.closedBall_subset_closedBall (x := p.truth) hsmall
  have ht := LeftFeasibleTaylor.mean_second_order s (convex_closedBall p.truth δ)
    (Metric.mem_closedBall_self hδ.le) hε.le
    (show q ∈ Metric.closedBall p.truth δ by rw [Metric.mem_closedBall, dist_eq_norm]; exact hq.le)
    (fun x w hw ↦ h.deriv_log x w (hsub hw))
    (fun x w hw ↦ h.deriv_gradient x w (hsub hw)) n ω (-J) hn
  have hnR : 0 < (n : ℝ) := by exact_mod_cast hn'
  have ht' := mul_le_mul_of_nonneg_left ht hnR.le
  simp only [empiricalMean, smul_eq_mul, real_inner_smul_left, neg_apply,
    inner_neg_left, ← Fin.sum_univ_eq_sum_range] at ht'
  rw [← abs_of_pos hnR, ← abs_mul, abs_of_pos hnR] at ht'
  rw [Finset.sum_sub_distrib]
  convert ht' using 1
  · congr 1
    field_simp
    ring
  · ring

end Quadratic

namespace ThinEdge

abbrev JointParam := EuclideanSpace ℝ (Fin 2)

/-- Ambient log scale and shape. Only the ball in the derivative data is used. -/
noncomputable def jointPoint (v : ℝ) : InteriorPoint JointParam :=
  ⟨univ, isOpen_univ, WithLp.toLp 2 ![0, v], mem_univ _⟩

/-- The parameter-dependent normalizer is included in the unshifted term.
Clipping extends the objective from the positive half-line to all observations. -/
noncomputable def jointLog (A : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (x : ℝ) (q : JointParam) :=
  A (q 1) - q 0 - φ (q 1) (max x 0 / Real.exp (q 0))

/-- Existing local likelihood data for a free log scale and shape. -/
abbrev JointLoss (ν : Measure ℝ) (v : ℝ) (A : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (g : ℝ → JointParam → JointParam) (H : ℝ → JointParam → JointParam →L[ℝ] JointParam) :=
  LocalLikelihood (ν := ν) (jointPoint v) (jointLog A φ) g H

noncomputable def jointGain (A : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (v x d : ℝ) (q : JointParam) :=
  A (q 1) - q 0 - φ (q 1) (max (x - d) 0 / Real.exp (q 0)) - (A v - φ v x)

variable {A : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {v c : ℝ} {L : ℝ → ℝ}
  {g : ℝ → JointParam → JointParam} {H : ℝ → JointParam → JointParam →L[ℝ] JointParam}
  {J : JointParam →L[ℝ] JointParam}

def JointExpansion {ν : Measure ℝ} (s : IIDSample P ν) (A : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c : ℝ) (f : ℝ → JointParam) (J : JointParam →L[ℝ] JointParam) : Prop :=
  let p := (jointPoint v).truth
  ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop, ∀ (d : ℝ) (q : JointParam),
    |d| < δ → ‖q - p‖ < δ →
    |(∑ i : Fin n, jointGain A φ v (s.obs i ω) d q) - n * d * c -
      ⟪∑ i : Fin n, f (s.obs i ω), q - p⟫_ℝ +
      n * ⟪J (q - p), q - p⟫_ℝ / 2| ≤ ε * n * (|d| + ‖q - p‖ ^ 2)

private theorem jointGain_eq {x : ℝ} (hx : 0 < x) (d : ℝ) (q : JointParam) :
    jointGain A φ v x d q = shiftGain (φ (q 1)) x d (Real.exp (q 0)) +
      (jointLog A φ x q - jointLog A φ x (jointPoint v).truth) := by
  rw [jointGain, shiftGain, jointLog, jointLog, max_eq_left hx.le,
    show (jointPoint v).truth 0 = 0 from rfl, show (jointPoint v).truth 1 = v from rfl,
    Real.exp_zero, div_one]
  ring

theorem joint_expansion (s : IIDSample P (halfLaw L c)) (hs : ShiftExpansion s φ v c)
    (h : JointLoss (halfLaw L c) v A φ g H)
    (hm : (∫ x, H x (jointPoint v).truth ∂halfLaw L c) = -J) :
    JointExpansion s A φ v c (fun x ↦ g x (jointPoint v).truth) J := by
  let p := (jointPoint v).truth
  filter_upwards [h.quadratic_ae s hm, hs, sample_pos s] with ω hquad hshift hx
  intro ε hε
  obtain ⟨a, ha, hqa⟩ := hquad ε hε
  obtain ⟨b, hb, hsb⟩ := hshift ε hε
  obtain ⟨r, hr, hscale⟩ := Metric.continuousAt_iff.mp
    (Real.continuous_exp.continuousAt (x := 0)) b hb
  refine ⟨min a (min b r), lt_min ha (lt_min hb hr), ?_⟩
  filter_upwards [hqa, hsb] with n hn hn' d q hd hq
  have ht := hn q (lt_min_iff.mp hq).1
  have hnear (i : Fin 2) : |q i - p i| < min b r := by
    have hb' : |q i - p i| ≤ ‖q - p‖ := by
      simpa [Real.norm_eq_abs] using PiLp.norm_apply_le (q - p) i
    exact hb'.trans_lt (lt_min_iff.mp hq).2
  have hexp : |Real.exp (q 0) - 1| < b := by
    have hc : dist (q 0) 0 < r := by
      rw [Real.dist_eq]
      exact (lt_min_iff.mp (hnear 0)).2
    simpa only [Real.dist_eq, Real.exp_zero] using hscale hc
  have ht' := hn' d (Real.exp (q 0)) (q 1) (lt_min_iff.mp (lt_min_iff.mp hd).2).1
    hexp (lt_min_iff.mp (hnear 1)).1
  simp_rw [jointGain_eq (hx _)]
  rw [Finset.sum_add_distrib, mul_add]
  refine le_trans (le_of_eq ?_) ((abs_add_le _ _).trans (add_le_add ht' ht))
  congr 1
  ring

end ThinEdge
end Asymptotics
