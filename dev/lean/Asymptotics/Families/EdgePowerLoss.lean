module

public import Asymptotics.Families.EdgeLoss
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Positive power losses identify the edge width

The slope of the scaled derivative has the positive factor
`1 + ν * w * u` even for concave powers.

## Deviations

None. Differentiability at zero is not required.
-/

@[expose] public section

open Real Set Filter
namespace Asymptotics.ThinEdge

theorem power_loss {ν c : ℝ} (hv : 0 < ν) (hc : 0 < c) :
    IdentifyingLoss (fun x ↦ (x / c) ^ ν) (fun x ↦ ν * (x / c) ^ (ν - 1) / c) := by
  refine ⟨fun x hx ↦ by positivity, fun x hx ↦ by positivity, ?_, ?_, ?_⟩
  · exact ((continuous_id.div_const c).rpow_const (fun _ ↦ Or.inr hv.le)).continuousOn
  · intro x hx
    have hx' := zero_lt_one.trans hx
    apply (((hasDerivAt_id x).div_const c).rpow_const (p := ν)
      (Or.inl (div_pos hx' hc).ne')).congr_deriv
    simp only [id_eq]
    ring
  intro w hw
  have hd (u : ℝ) (hu : 0 < u) :
      HasDerivAt (fun t ↦ t * (ν * ((1 + w * t) / c) ^ (ν - 1) / c))
        (ν * ((1 + w * u) / c) ^ (ν - 1 - 1) * (1 + ν * w * u) / c ^ 2) u := by
    have h : 0 < (1 + w * u) / c := by positivity
    have hbase := (((hasDerivAt_id u).const_mul w).const_add 1).div_const c
    have hpow := hbase.rpow_const (p := ν - 1) (Or.inl h.ne')
    apply ((hasDerivAt_id u).mul ((hpow.const_mul ν).div_const c)).congr_deriv
    simp only [id_eq]
    rw [rpow_sub_one h.ne' (ν - 1)]
    field_simp
    ring
  apply strictMonoOn_of_deriv_pos (convex_Ioi _)
    (fun u hu ↦ (hd u hu).continuousAt.continuousWithinAt)
  intro u hu
  have hu' : 0 < u := interior_subset hu
  rw [(hd u hu').deriv]
  positivity

theorem power_top {ν c : ℝ} (hv : 0 < ν) (hc : 0 < c) :
    Tendsto (fun x : ℝ ↦ (x / c) ^ ν) atTop atTop :=
  (tendsto_rpow_atTop hv).comp (tendsto_id.atTop_div_const hc)

theorem power_zero {ν c : ℝ} (hv : 0 < ν) (_hc : 0 < c) :
    (0 / c) ^ ν = 0 := by simp [Real.zero_rpow hv.ne']

end Asymptotics.ThinEdge
