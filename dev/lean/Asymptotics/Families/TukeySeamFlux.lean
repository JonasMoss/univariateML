module

public import Asymptotics.Families.TukeySeamScore
import all UnivariateML.Family.AE10TukeyLambda
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus

set_option linter.style.header false

/-!
# The Tukey score as a derivative in probability

A vanishing boundary flux centers each integrable score. A single vanishing
boundary value also lets us recover quantile rank from score rank.

## Deviations

The endpoint conditions and integrability are separate hypotheses, so the
identities apply independently of which shape regime supplies them.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
open UnivariateML.TLHeldScale (Q)

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V} {u l : ℝ}

theorem tangent_deriv (p v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (tangent p v) (v 1 * jac (p 2) u + p 1 * v 2 * jacL (p 2) u) u := by
  have hQ : HasDerivAt (Q (p 2)) (jac (p 2) u) u :=
    UnivariateML.AE10TukeyLambda.quantile_deriv hu
  have hJ : HasDerivAt (jet 1 (p 2)) (jacL (p 2) u) u := by
    simpa only [pow_one, jacL] using jet_prob_deriv hu 1 (p 2)
  exact ((hQ.const_mul (v 1)).const_add (v 0)).add (hJ.const_mul (p 1 * v 2))

theorem jac_deriv (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (jac l) (jacU l u) u := by
  have h1 := Real.hasDerivAt_rpow_const (x := u) (p := l - 1) (Or.inl hu.1.ne')
  have h2 := (Real.hasDerivAt_rpow_const (x := 1 - u) (p := l - 1)
    (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
  apply (h1.add h2).congr_deriv
  unfold jacU
  rw [show l - 1 - 1 = l - 2 by ring]
  ring

theorem flux_deriv (hs : 0 < p 1) (v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (flux p v) (-score p v u) u := by
  have hj := jac_pos (l := p 2) hu
  apply ((tangent_deriv p v hu).div
    ((jac_deriv (l := p 2) hu).const_mul (p 1)) (mul_pos hs hj).ne').congr_deriv
  unfold score
  field_simp
  ring

theorem score_continuous (hs : 0 < p 1) (v : V) :
    ContinuousOn (score p v) (Ioo (0 : ℝ) 1) := by
  intro u hu
  have hu' : u ≠ 0 := hu.1.ne'
  have hr : 1 - u ≠ 0 := (sub_pos.mpr hu.2).ne'
  have ha : ContinuousAt (fun t : ℝ ↦ t) u := continuousAt_id
  have hb : ContinuousAt (fun t : ℝ ↦ 1 - t) u := continuousAt_const.sub ha
  have hL : ContinuousAt (jacL (p 2)) u :=
    ((ha.rpow_const (Or.inl hu')).mul (ha.log hu')).add
      ((hb.rpow_const (Or.inl hr)).mul (hb.log hr))
  have hU : ContinuousAt (jacU (p 2)) u := continuousAt_const.mul
    ((ha.rpow_const (Or.inl hu')).sub (hb.rpow_const (Or.inl hr)))
  have hJ := (jac_deriv (l := p 2) hu).continuousAt
  have hj := (jac_pos (l := p 2) hu).ne'
  have hT := (tangent_deriv p v hu).continuousAt
  apply ContinuousAt.continuousWithinAt
  exact (continuousAt_const.add (continuousAt_const.mul (hL.div hJ hj))).neg.add
    ((hU.div (hJ.pow 2) (pow_ne_zero 2 hj)).mul (hT.div continuousAt_const hs.ne'))

theorem integral_score_zero (hs : 0 < p 1) (v : V)
    (hi : IntegrableOn (score p v) (Ioo 0 1))
    (h0 : Tendsto (flux p v) (𝓝[>] 0) (𝓝 0))
    (h1 : Tendsto (flux p v) (𝓝[<] 1) (𝓝 0)) :
    ∫ u in Ioo (0 : ℝ) 1, score p v u = 0 := by
  have hd (x : ℝ) (hx : x ∈ Ioo (0 : ℝ) 1) :
      HasDerivAt (fun t ↦ -flux p v t) (score p v x) x := by
    exact (flux_deriv hs v hx).neg.congr_deriv (neg_neg _)
  have he := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one hd
    ((intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one).mpr hi) h0.neg h1.neg
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo,
    sub_self] at he

theorem score_rank (hs : 0 < p 1) (hl : p 2 ≤ 1) {v : V}
    (h0 : Tendsto (flux p v) (𝓝[>] 0) (𝓝 0))
    (h : ∀ u ∈ Ioo (0 : ℝ) 1, score p v u = 0) : v = 0 := by
  apply quantile_tangent_rank hs hl
  intro u hu
  have hc : flux p v =ᶠ[𝓝[>] 0] fun _ ↦ flux p v u := by
    filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0 : ℝ) < 1)] with t ht
    exact isOpen_Ioo.is_const_of_deriv_eq_zero isPreconnected_Ioo
      (fun x hx ↦ (flux_deriv hs v hx).differentiableAt.differentiableWithinAt)
      (fun x hx ↦ by rw [(flux_deriv hs v hx).deriv, h x hx, neg_zero]; rfl) ht hu
  have he : flux p v u = 0 := tendsto_nhds_unique tendsto_const_nhds (h0.congr' hc)
  exact (div_eq_zero_iff.mp he).resolve_right (mul_pos hs (jac_pos hu)).ne'

end Asymptotics.TukeyLambdaRegular.Seam

end
