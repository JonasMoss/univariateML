module

public import Asymptotics.Families.FKMLContactNet
import Mathlib.Tactic

set_option linter.style.header false

/-! # The second localization window at FKML contact

Issue #142. Restrict the net centres to the initial logarithmic
neighbourhood. The linear affinity loss in endpoint distance gives
a squared logarithmic window in that coordinate.
-/

public section
noncomputable section
open Set Filter Topology Real MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.AffinityWindow
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Chart} {k : ℕ} {S : Set Chart} {R c B : ℝ}

theorem net_endpoint (s : IIDSample P (Strong.law p)) (hR : 0 < R)
    (hS : S ⊆ domain ∩ Metric.ball p R) (hp : p ∈ S) (hc : 0 < c) (_hB : 0 < B)
    (hu : ∀ q ∈ S, ∀ x, density x q ≤ 1)
    (hm : ∀ z ∈ S, Measurable (rootRatio density p z))
    (hi : ∀ z ∈ S, Integrable (rootRatio density p z) (Strong.law p))
    (ha : ∀ᶠ n : ℕ in atTop, ∀ z ∈ S, ‖z-p‖ ≤ B*logWindow n →
      (n:ℝ)⁻¹ ≤ -(z.1.1-z.1.2/z.2.1) →
      (∫ x, rootRatio density p z x ∂Strong.law p) ≤ 1-c*(-(z.1.1-z.1.2/z.2.1)))
    (hlip : ∀ᶠ n : ℕ in atTop, ∀ q ∈ S, ∀ z ∈ S, ‖q-z‖ ≤ ((n:ℝ)^k)⁻¹ →
      ∀ x : ℝ, ((n:ℝ)^20)⁻¹ ≤ |x-(z.1.1-z.1.2/z.2.1)| →
        density x q - density x z ≤ ((n:ℝ)^20)⁻¹)
    (ht : Tendsto (fun n : ℕ ↦ P {w | ¬ ∀ i ∈ Finset.range n,
      ((n : ℝ)^10)⁻¹ ≤ density (s.obs i w) p}) atTop (𝓝 0)) :
    ∃ K > 0, Tendsto (fun n ↦ P {w | ∃ z ∈ S, ‖z-p‖ ≤ B*logWindow n ∧
      K*logWindow n ^ 2 ≤ -(z.1.1-z.1.2/z.2.1) ∧
      extendedTotal s logE n w p ≤ extendedTotal s logE n w z}) atTop (𝓝 0) := by
  let E (K : ℝ) (n : ℕ) (z : Chart) :=
    ‖z-p‖ ≤ B*logWindow n ∧ K^2*logWindow n ^ 2 ≤ -(z.1.1-z.1.2/z.2.1)
  have hb (K : ℝ) (hK : 0 < K) : ∀ᶠ n in atTop, ∀ z ∈ S, E K n z →
      (∫ x, rootRatio density p z x ∂Strong.law p) ≤ 1 - c * (K * logWindow n)^2 := by
    filter_upwards [ha,eventually_gt_atTop 0,
      (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
        (eventually_ge_atTop ((K^2)⁻¹))] with n hn hn' hl z hz he
    change (K^2)⁻¹ ≤ log (n:ℝ) at hl
    have hl' : 0 ≤ log (n:ℝ) := le_trans (by positivity) hl
    have hw : (n:ℝ)⁻¹ ≤ K^2*logWindow n^2 := by
      rw [logWindow,sq_sqrt (by positivity),← mul_div_assoc,← one_div]
      exact div_le_div_of_nonneg_right
        (by simpa [hK.ne'] using mul_le_mul_of_nonneg_left hl (sq_nonneg K)) (by positivity)
    rw [mul_pow]
    exact (hn z hz he.1 (hw.trans he.2)).trans
      (sub_le_sub_left (mul_le_mul_of_nonneg_left he.2 hc.le) _)
  obtain ⟨K,hK,h⟩ := net_restrict E s hR hS hp hc hu hm hi hb hlip ht
  refine ⟨K^2,by positivity,tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) ?_⟩
  intro n
  apply measure_mono
  rintro w ⟨z,hz,hw,he,hfit⟩
  exact ⟨z,hz,⟨hw,he⟩,hfit.trans (le_add_of_nonneg_right zero_le_one)⟩

end Asymptotics.FKMLContact
