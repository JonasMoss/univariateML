module

public import Asymptotics.Families.GB2EdgeLaw
public import Asymptotics.Families.GB2EdgeGammaNorm

set_option linter.style.header false

/-! # One-sided normalizer derivative on the inverse transformed gamma axis

Subtracting the gamma-axis normalizer leaves a single log gamma increment
at a diverging shape. The physical scale is absorbed by the increment.

## Deviations

The quotient uses strictly positive widths and a positive rate. The
first width has a strictly positive limit and the second tends to zero.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
open LeftGB2NormalizerPaths

theorem gamma_correction_eq {r u k : ℝ} (hr : 0 < r) (hu : 0 < u) (hk : 0 < k) :
    (correction r u k - correction r u 0) / (r*k) =
      u/k * (increment (r*u) (u/k) - log (1+u/k)) := by
  rw [correction_finite hr hu hk, correction_gamma hr hu,
    GB2LayerCommon.oneSidedCorrection, increment, add_comm (u/k) (r*u)]
  field_simp
  ring

theorem gamma_correction
    {r u k : ℕ → ℝ} {U : ℝ} (hr : ∀ n, 0 < r n) (hu : ∀ n, 0 < u n)
    (hk : ∀ n, 0 < k n) (hU : 0 < U) (tr : Tendsto r atTop (𝓝 0))
    (tu : Tendsto u atTop (𝓝 U)) (tk : Tendsto k atTop (𝓝 0)) :
    Tendsto (fun n ↦ (correction (r n) (u n) (k n) - correction (r n) (u n) 0) /
      (r n * k n)) atTop (𝓝 (-(3 : ℝ) / 2)) := by
  have tp : Tendsto (fun n ↦ u n / k n) atTop atTop := by
    have ht : Tendsto (fun n ↦ k n / u n) atTop (𝓝[>] 0) := by
      refine tendsto_nhdsWithin_iff.mpr ⟨?_, .of_forall fun n ↦ div_pos (hk n) (hu n)⟩
      simpa only [Pi.div_def, zero_div] using tk.div tu hU.ne'
    simpa only [Function.comp_def, inv_div] using tendsto_inv_nhdsGT_zero.comp ht
  have tq : Tendsto (fun n ↦ r n * u n) atTop (𝓝 0) := by
    simpa only [zero_mul] using tr.mul tu
  exact (gamma_increment (fun n ↦ div_pos (hu n) (hk n))
    (fun n ↦ mul_pos (hr n) (hu n)) tp tq).congr
    fun n ↦ (gamma_correction_eq (hr n) (hu n) (hk n)).symm

end Asymptotics.GB2Edge
end
