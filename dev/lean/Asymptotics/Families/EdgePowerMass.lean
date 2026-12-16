module

public import Asymptotics.Families.EdgePowerLoss
public import Asymptotics.Families.SgedKernelLaw

set_option linter.style.header false

/-! # Normalization of the power loss on the half-line

The scale in the limiting residual is the height of the unit half-density.

## Deviations

The calculation holds for every positive power, independent of fitting bounds.
-/

@[expose] public section
open Real Set MeasureTheory
namespace Asymptotics.ThinEdge

noncomputable def powerScale (ν : ℝ) := (Gamma (1 + 1 / ν))⁻¹

theorem powerScale_pos {ν : ℝ} (hv : 0 < ν) : 0 < powerScale ν :=
  inv_pos.mpr (Gamma_pos_of_pos (by positivity))

theorem power_mass {ν : ℝ} (hv : 0 < ν) :
    (∫ x in Ioi (0 : ℝ), exp (-(x / powerScale ν) ^ ν)) = 1 := by
  rw [SgedKernel.right_kernel_integral hv (powerScale_pos hv)]
  exact inv_mul_cancel₀ (Gamma_pos_of_pos (by positivity)).ne'

theorem power_mono {ν c : ℝ} (hv : 0 < ν) (hc : 0 < c) :
    MonotoneOn (fun x : ℝ ↦ (x / c) ^ ν) (Ici 0) :=
  fun _ hx _ _ h ↦ Real.rpow_le_rpow (div_nonneg hx hc.le)
    (div_le_div_of_nonneg_right h hc.le) hv.le

end Asymptotics.ThinEdge
