module

public import Asymptotics.Families.FKMLFastNear
public import Asymptotics.Families.FKMLFastCompact
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global mixed FKML limit when only the fast shape varies

## Deviations
Issue #114. Either orientation is allowed. Location, scale and the other
shape are held at truth. No rate, drift or envelope assumption is imposed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLRegular Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
open Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

theorem fast_slope_near_closed {t r : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Icc (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastSlope r z)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 1) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht1 := sub_pos.mpr ht.2
  have hf : ContinuousAt fastFactor t := by unfold fastFactor; fun_prop (disch := positivity)
  have hd : ContinuousAt fastFactorD t := by unfold fastFactorD; fun_prop (disch := positivity)
  have ha : Tendsto Prod.fst ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 t) := tendsto_fst
  have h := ((hd.tendsto.comp ha).mul (left_near_closed ht hr)).add
    ((hf.tendsto.comp ha).mul (fast_near_closed ht hr))
  rw [mul_zero, zero_add, show fastFactor t * ((t - 1) / t ^ 3) = 1 by
    unfold fastFactor
    field_simp
    ring] at h
  apply h.congr'
  filter_upwards with z
  simp only [Function.comp_apply, fastSlope]
  ring

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {a b : Option ℝ} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

theorem fast_envelope_closed (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Icc (-1 : ℝ) 1) : FastEnvelope q :=
  envelope_of_slope hq ht (fast_bound_closed ht hr (fast_slope_near_closed ht hr))

theorem fast_slope_near_wide {t r : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) 1) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastSlope r z)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 1) :=
  fast_slope_near_closed ht ⟨hr.1, hr.2.le⟩

theorem fast_envelope_wide (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) 1) : FastEnvelope q :=
  fast_envelope_closed hq ht ⟨hr.1, hr.2.le⟩

theorem fast_slope_near {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastSlope r z)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 1) :=
  fast_slope_near_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩

theorem fast_envelope (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) : FastEnvelope q :=
  fast_envelope_wide hq ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩

/-- Pointwise law for the fast shape of an eventual global maximizer. -/
theorem fast_shape_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((orient d (Q n w)).2.1 - (orient d q).2.1)) atTop
      (fun z : PoissonSpace × V ↦ -poissonRoot (1 / (orient d q).2.1) z.1 * (orient d q).2.1)
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) :=
  fast_shape_of_envelope s d hq ht hr hk hd hs hm hf (fast_envelope (orient_domain d hq) ht hr)

end Asymptotics.FKMLMixed
