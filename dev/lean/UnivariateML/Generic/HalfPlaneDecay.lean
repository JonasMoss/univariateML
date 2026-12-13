module

public import Mathlib.Analysis.Complex.AbsMax
public import Mathlib.Analysis.Complex.ReImTopology
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-!
# Uniqueness from rapid decay on a half-plane

On a large right half-disk, the maximum modulus principle controls
exp(L z) • g(z) by a bound independent of L. Taking L to infinity
shows that g vanishes. A shifted stretched exponential of power greater
than one supplies the required decay.

## Deviations

This is the half-plane argument only. The change of variables from a
sector and the derivation of the decay estimate are separate steps.
-/

@[expose] public section

namespace UnivariateML.HalfPlaneDecay

open Filter Topology Bornology Set Metric

variable {E : Type*} [NormedAddCommGroup E] {g : ℂ → E}

/-- Decay faster than every exponential, uniformly in the closed right half-plane. -/
def Rapid (g : ℂ → E) : Prop :=
  ∀ L : ℝ, 0 < L → Tendsto (fun z : ℂ ↦ Real.exp (L * ‖z‖) * ‖g z‖)
    (cobounded ℂ ⊓ 𝓟 {z : ℂ | 0 ≤ z.re}) (𝓝 0)

private theorem Rapid.tail (hg : Rapid g) {L : ℝ} (hL : 0 < L) :
    ∃ R : ℝ, ∀ z : ℂ, R ≤ ‖z‖ → 0 ≤ z.re → Real.exp (L * ‖z‖) * ‖g z‖ ≤ 1 := by
  have he := (hg L hL).eventually (eventually_le_nhds zero_lt_one)
  rw [eventually_inf_principal, hasBasis_cobounded_norm.eventually_iff] at he
  obtain ⟨R, _, hR⟩ := he
  exact ⟨R, fun z hz ↦ hR hz⟩

private theorem Rapid.bound (hg : Rapid g) (hc : ContinuousOn g {z : ℂ | 0 ≤ z.re}) :
    ∃ C : ℝ, 1 ≤ C ∧ ∀ z : ℂ, 0 ≤ z.re → ‖g z‖ ≤ C := by
  obtain ⟨R, hR⟩ := hg.tail zero_lt_one
  have hk := (isCompact_closedBall (0 : ℂ) R).inter_right
    (isClosed_le continuous_const Complex.continuous_re (f := fun _ ↦ (0 : ℝ)))
  obtain ⟨B, hB⟩ := hk.exists_bound_of_continuousOn (hc.mono inter_subset_right)
  refine ⟨max 1 B, le_max_left _ _, fun z hz ↦ ?_⟩
  rcases le_total R ‖z‖ with h | h
  · have h1 : 1 ≤ Real.exp (1 * ‖z‖) := Real.one_le_exp_iff.mpr (by positivity)
    exact ((le_mul_of_one_le_left (norm_nonneg _) h1).trans (hR z h hz)).trans (le_max_left _ _)
  · exact (hB z ⟨by simpa using h, hz⟩).trans (le_max_right _ _)

variable [NormedSpace ℂ E]

/-- Maximum modulus on right half-disks, with a bound independent of the weight. -/
private theorem weighted {C L : ℝ} (hC : 1 ≤ C) (hL : 0 < L)
    (hB : ∀ z : ℂ, 0 ≤ z.re → ‖g z‖ ≤ C)
    (hd : DiffContOnCl ℂ g {z : ℂ | 0 < z.re}) (hg : Rapid g)
    {z : ℂ} (hz : 0 < z.re) :
    Real.exp (L * z.re) * ‖g z‖ ≤ C := by
  obtain ⟨R, hR⟩ := hg.tail hL
  let r := max R (‖z‖ + 1)
  let U := {w : ℂ | 0 < w.re} ∩ ball 0 r
  have hu : IsOpen U := (isOpen_lt continuous_const Complex.continuous_re).inter isOpen_ball
  have hsub : U ⊆ {w : ℂ | 0 < w.re} := inter_subset_left
  have hmem : z ∈ U := by
    refine ⟨hz, ?_⟩
    rw [mem_ball, dist_zero_right]
    exact lt_of_lt_of_le (lt_add_one _) (le_max_right _ _)
  let f (w : ℂ) := Complex.exp (L * w) • g w
  have hf : DiffContOnCl ℂ f U :=
    (Complex.differentiable_exp.comp ((differentiable_const (c := (L : ℂ))).mul differentiable_id))
      |>.diffContOnCl.smul (hd.mono hsub)
  have he (w : ℂ) : ‖f w‖ = Real.exp (L * w.re) * ‖g w‖ := by
    unfold f
    rw [norm_smul, Complex.norm_exp, Complex.re_ofReal_mul]
  rw [← he]
  refine Complex.norm_le_of_forall_mem_frontier_norm_le
    (isBounded_ball.subset inter_subset_right) hf ?_ (subset_closure hmem)
  intro w hw
  have hw₀ := closure_mono hsub hw.1
  rw [Complex.closure_setOfPred_lt_re] at hw₀
  change 0 ≤ w.re at hw₀
  rw [he]
  rcases hw₀.eq_or_lt with h | h
  · rw [← h, mul_zero, Real.exp_zero, one_mul]
    exact hB w hw₀
  · have hr : r ≤ ‖w‖ := by
      by_contra! ht
      exact hw.2 (hu.interior_eq.symm ▸ (show w ∈ U from ⟨h, by simpa using ht⟩))
    exact (mul_le_mul_of_nonneg_right
      (Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_left (Complex.re_le_norm w) hL.le))
      (norm_nonneg _)).trans ((hR w ((le_max_left _ _).trans hr) hw₀).trans hC)

/-- A holomorphic function with uniform rapid decay vanishes on the entire
closed half-plane, including the boundary by continuity. -/
theorem eq_zero (hd : DiffContOnCl ℂ g {z : ℂ | 0 < z.re}) (hg : Rapid g) :
    EqOn g 0 {z : ℂ | 0 ≤ z.re} := by
  have hc := hd.continuousOn
  rw [Complex.closure_setOfPred_lt_re] at hc
  obtain ⟨C, hC, hB⟩ := hg.bound hc
  apply EqOn.of_subset_closure (s := {z : ℂ | 0 < z.re}) _ hc continuousOn_const
    (fun z hz ↦ show 0 ≤ z.re from (show 0 < z.re from hz).le)
    (by rw [Complex.closure_setOfPred_lt_re])
  intro z hz
  change 0 < z.re at hz
  change g z = 0
  by_contra hn
  have ht := (Real.tendsto_exp_atTop.comp (tendsto_id.atTop_mul_const hz)).atTop_mul_const
    (norm_pos_iff.mpr hn)
  obtain ⟨L, hL, h⟩ := ((eventually_gt_atTop (0 : ℝ)).and (ht.eventually_gt_atTop C)).exists
  exact h.not_ge (weighted hC hL hB hd hg hz)

omit [NormedSpace ℂ E] in
/-- A nonnegative real shift increases the norm in the right half-plane. -/
theorem norm_le_shift {R : ℝ} (hR : 0 ≤ R) {z : ℂ} (hz : 0 ≤ z.re) :
    ‖z‖ ≤ ‖(R : ℂ) + z‖ := by
  apply le_of_sq_le_sq _ (norm_nonneg _)
  simp only [Complex.sq_norm, Complex.normSq_apply, Complex.add_re, Complex.add_im,
    Complex.ofReal_re, Complex.ofReal_im, zero_add]
  nlinarith only [mul_nonneg hR hz, sq_nonneg R]

omit [NormedSpace ℂ E] in
/-- The shifted exponential estimate from the sector substitution implies
uniform rapid decay. It suffices to have the estimate outside a bounded set. -/
theorem rapid_of_shifted_power {C c b R : ℝ} (hC : 0 ≤ C) (hc : 0 < c) (hb : 1 < b)
    (hR : 0 ≤ R) (hg : ∀ᶠ z in cobounded ℂ ⊓ 𝓟 {z : ℂ | 0 ≤ z.re},
      ‖g z‖ ≤ C * Real.exp (-(c * ‖(R : ℂ) + z‖ ^ b))) : Rapid g := by
  intro L _
  have ht : Tendsto (fun z : ℂ ↦ ‖z‖) (cobounded ℂ ⊓ 𝓟 {z : ℂ | 0 ≤ z.re}) atTop :=
    tendsto_norm_cobounded_atTop.mono_left inf_le_left
  have hlim := (Real.tendsto_exp_neg_atTop_nhds_zero.comp ht).const_mul C
  rw [mul_zero] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun z ↦ mul_nonneg (Real.exp_pos _).le (norm_nonneg _)) ?_
  have hp := ((tendsto_rpow_atTop (sub_pos.mpr hb)).comp ht).const_mul_atTop hc
  have hhalf : ∀ᶠ z in cobounded ℂ ⊓ 𝓟 {z : ℂ | 0 ≤ z.re}, 0 ≤ z.re :=
    eventually_inf_principal.mpr (Eventually.of_forall fun _ hz ↦ hz)
  filter_upwards [hg, hhalf, ht.eventually_gt_atTop 0, hp.eventually_ge_atTop (L + 1)]
    with z hg' hz hz₀ hz'
  have h1 : (L + 1) * ‖z‖ ≤ c * ‖z‖ ^ b := by
    have he : ‖z‖ ^ (b - 1) * ‖z‖ = ‖z‖ ^ b := by
      rw [← Real.rpow_add_one hz₀.ne', sub_add_cancel]
    change L + 1 ≤ c * ‖z‖ ^ (b - 1) at hz'
    simpa only [mul_assoc, he] using mul_le_mul_of_nonneg_right hz' hz₀.le
  have h2 := h1.trans (mul_le_mul_of_nonneg_left
    (Real.rpow_le_rpow hz₀.le (norm_le_shift hR hz) (zero_lt_one.trans hb).le) hc.le)
  refine (mul_le_mul_of_nonneg_left hg' (Real.exp_pos _).le).trans ?_
  rw [mul_left_comm, ← Real.exp_add]
  exact mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr (by linarith only [h2])) hC

end UnivariateML.HalfPlaneDecay
