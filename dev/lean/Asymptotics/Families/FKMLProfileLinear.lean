module

public import Asymptotics.Families.FKMLJointMLE
public import Asymptotics.Families.FKMLJointJacobian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Linearization of a shape fluctuation under a profile restriction

Tightness of the linear prediction absorbs an error relative to the
unknown fluctuation. The prediction operator may have a kernel.

## Deviations
The relative error bound is an input. No restriction geometry is assumed.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
namespace Asymptotics.FKMLProfile

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

theorem info_inverse (ht : t ∈ Frac) (hr : r ∈ Frac) (v : V) :
    op (info t r) (op (info t r)⁻¹ v) = v := by
  rw [← mul_apply_eq_comp, ← map_mul,
    Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp (moments ht hr).posDef.isUnit),
    map_one]
  rfl

theorem linearize (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac) (A : V →L[ℝ] V)
    {Y : ℕ → Ω → V}
    (he : ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
      ‖Y i.1 i.2 - A (normalizedScore s (central t r) i.1 i.2)‖ ≤
        ‖A‖ * ε * (1 + ‖Y i.1 i.2‖)) :
    TendstoInMeasure P (fun n w ↦ Y n w -
      A (op (info t r) (normalizedScore s (influence t r) n w))) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  simp only [sub_zero]
  have htight := boundedInProbability_of_limit ((influence_clt s ht hr).continuous_comp
    (A.continuous.comp (op (info t r)).continuous))
  suffices hh : ∀ᶠ i in highProbability P,
      ‖Y i.1 i.2 - A (op (info t r) (normalizedScore s (influence t r) i.1 i.2))‖ < δ by
    simpa only [not_lt] using highProbability_iff.mp hh
  apply highProbability_of_bounded htight
  intro R hR
  have hc : ContinuousAt (fun ε : ℝ ↦ ‖A‖ * ε * (1 + R + δ)) 0 := by fun_prop
  obtain ⟨ε,hε,hsmall⟩ := ((show ∀ᶠ x in 𝓝[>] (0:ℝ), 0 < x from self_mem_nhdsWithin).and
    (mem_nhdsWithin_of_mem_nhds (hc (Iio_mem_nhds
      (show ‖A‖ * 0 * (1 + R + δ) < δ by simpa using hδ))))).exists
  change ‖A‖ * ε * (1 + R + δ) < δ at hsmall
  change 0 < ε at hε
  filter_upwards [he ε hε] with i hi hR'
  change ‖A (op (info t r) (normalizedScore s (influence t r) i.1 i.2))‖ ≤ R at hR'
  rw [influence_eq, info_inverse ht hr] at hR' ⊢
  have hy := (norm_le_norm_sub_add (Y i.1 i.2)
    (A (normalizedScore s (central t r) i.1 i.2))).trans (add_le_add le_rfl hR')
  have ha : ‖A‖ * ε < 1 := by nlinarith [norm_nonneg A]
  nlinarith [mul_le_mul_of_nonneg_left hy (show 0 ≤ ‖A‖ * ε by positivity)]

end Asymptotics.FKMLProfile
