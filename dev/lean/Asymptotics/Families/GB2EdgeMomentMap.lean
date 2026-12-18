module

public import Mathlib.Analysis.Calculus.InverseFunctionTheorem.ContDiff
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.Convex.Slope
import Mathlib.Analysis.Normed.Operator.Banach
import Mathlib.LinearAlgebra.FiniteDimensional.Basic
import Mathlib.Tactic.LinearCombination

set_option linter.style.header false

/-! # A local inverse for three exponential penalty moments

The derivative can have a nonzero kernel vector only if two adjacent
secants of the logarithm agree. Strict concavity excludes this.

## Deviations

This result concerns three distinct, strictly positive transformed
marks, with coordinates ordered from largest to smallest.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

abbrev Triple := ℝ × ℝ × ℝ

def moments (v : Triple) : Triple :=
  (v.1 + v.2.1 + v.2.2, v.1 ^ 2 + v.2.1 ^ 2 + v.2.2 ^ 2,
    v.1 * log v.1 + v.2.1 * log v.2.1 + v.2.2 * log v.2.2)

private theorem trivial_kernel {x y z a b c : ℝ} (hz : 0 < z) (hy : z < y) (hx : y < x)
    (hs : a + b + c = 0) (ht : 2 * x * a + 2 * y * b + 2 * z * c = 0)
    (hu : a + log x * a + (b + log y * b) + (c + log z * c) = 0) :
    a = 0 ∧ b = 0 ∧ c = 0 := by
  have hd := (div_lt_div_iff₀ (sub_pos.mpr hx) (sub_pos.mpr hy)).mp
    (strictConcaveOn_log_Ioi.slope_anti_adjacent hz ((hz.trans hy).trans hx) hy hx)
  have hl : (x - y) * a - (y - z) * c = 0 := by linear_combination ht / 2 - y * hs
  have hr : (log x - log y) * a - (log y - log z) * c = 0 := by
    linear_combination hu - (1 + log y) * hs
  have ha : a = 0 := by
    apply (mul_eq_zero.mp ?_).resolve_left (sub_ne_zero.mpr hd.ne)
    linear_combination (y - z) * hr - (log y - log z) * hl
  have hc : c = 0 := by
    apply (mul_eq_zero.mp ?_).resolve_left (sub_pos.mpr hy).ne'
    linear_combination (x - y) * ha - hl
  exact ⟨ha, by linarith, hc⟩

private theorem moments_ker {v : Triple} (hz : 0 < v.2.2)
    (hy : v.2.2 < v.2.1) (hx : v.2.1 < v.1) :
    (fderiv ℝ moments v).ker = ⊥ := by
  have hz' := hz.ne'
  have hy' := (hz.trans hy).ne'
  have hx' := ((hz.trans hy).trans hx).ne'
  have h := hasFDerivAt_id (𝕜 := ℝ) v
  have X := h.fst
  have Y := h.snd.fst
  have Z := h.snd.snd
  have hd := ((X.add Y).add Z).prodMk ((((X.pow 2).add (Y.pow 2)).add (Z.pow 2)).prodMk
    (((X.mul (X.log hx')).add (Y.mul (Y.log hy'))).add (Z.mul (Z.log hz'))))
  apply LinearMap.ker_eq_bot'.mpr
  rintro ⟨a,b,c⟩ hh
  change fderiv ℝ moments v (a,b,c) = 0 at hh
  have hd' : fderiv ℝ moments v = _ := hd.fderiv
  rw [hd'] at hh
  simp only [ContinuousLinearMap.comp_id, id_eq, Nat.add_one_sub_one, pow_one, nsmul_eq_mul,
    Nat.cast_ofNat, ne_eq, hx', not_false_eq_true, smul_inv_smul₀, hy', hz',
    ContinuousLinearMap.prod_apply, add_apply, ContinuousLinearMap.coe_fst',
    ContinuousLinearMap.comp_apply, ContinuousLinearMap.coe_snd', smul_apply, smul_eq_mul,
    Prod.mk_eq_zero] at hh
  obtain ⟨ha,hb,hc⟩ := trivial_kernel hz hy hx hh.1 hh.2.1 hh.2.2
  simp [ha,hb,hc]

theorem moments_inverse {v : Triple} (hz : 0 < v.2.2) (hy : v.2.2 < v.2.1)
    (hx : v.2.1 < v.1) :
    ∃ g : Triple → Triple, ContDiffAt ℝ 1 g (moments v) ∧ ∀ᶠ w in 𝓝 v, g (moments w) = w := by
  have hc : ContDiffAt ℝ 1 moments v := by
    unfold moments
    fun_prop (disch := linarith)
  have hk := moments_ker hz hy hx
  let e := ContinuousLinearEquiv.ofBijective (fderiv ℝ moments v) hk
    (LinearMap.ker_eq_bot_iff_range_eq_top.mp hk)
  have hd : HasFDerivAt moments (e : Triple →L[ℝ] Triple) v := by
    rw [show (e : Triple →L[ℝ] Triple) = _ from ContinuousLinearEquiv.coe_ofBijective _ _ _]
    exact (hc.differentiableAt one_ne_zero).hasFDerivAt
  exact ⟨_,hc.to_localInverse hd one_ne_zero,
    (hc.hasStrictFDerivAt hd one_ne_zero).eventually_left_inverse⟩

end
end Asymptotics.GB2Edge
end
