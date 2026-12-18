module

public import Asymptotics.Families.ParetoClanFractionalScore
public import Asymptotics.Families.SupportEdgeTruncation
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Random sums of weaker second-order poles

Truncate below a small fraction of the extreme scale. The discarded
event is rare even when the untruncated pole has infinite expectation.

## Deviations

This bound is for one iid edge with exponent strictly between one and two.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.TukeyFractionalCenter
open Edge SupportEdgeTruncation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

/-- After division by the squared extreme rate, any pole strictly
weaker than the inverse square is negligible in probability. -/
theorem weaker_pole_sum (he : EdgeLaw ν c α) {p : ℝ → ℝ} (hp : EdgeDensity ν c α p)
    (ha : 1 < α) (ha2 : α < 2) {κ K : ℝ} (hk : 0 < κ) (hk2 : κ ≤ 2) (hK : 0 ≤ K)
    (s : IIDSample P ν) :
    TendstoInMeasure P (fun n ω ↦ ∑ i ∈ Finset.range n,
      K / (scale c α n)^2 * (s.obs i ω) ^ (κ - 2)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  let r := scale c α
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le measureReal_nonneg,?_⟩
  intro η hη
  obtain ⟨m,hm,hmin⟩ :=
    ParetoClanFractionalScore.near_contact_limit_small he s 0 (η/3) (by positivity)
  let G (n : ℕ) (d : ℝ) := K/(r n)^2*(Ioi (m/r n)).indicator (fun d ↦ d^(κ-2)) d
  have hGm (n : ℕ) : Measurable (G n) :=
    ((show Measurable (fun d : ℝ ↦ d^(κ-2)) by fun_prop).indicator measurableSet_Ioi).const_mul _
  have hr0 : r 0=0 := by unfold r scale; simp [Real.zero_rpow (inv_ne_zero he.exponent_pos.ne')]
  have hGi (n : ℕ) : Integrable (G n) ν := by
    by_cases hn : 0<n
    · exact ((integrable_indicator_iff measurableSet_Ioi).mpr
        (power_above_integrable (ν:=ν) (div_pos hm (scale_pos he hn))
          (by linarith : κ≤2))).const_mul _
    · have hn' : n=0 := by omega
      subst n
      have h : G 0=fun _ ↦ 0 := by funext d; simp [G,hr0]
      rw [h]
      exact integrable_const 0
  have hGn (n : ℕ) : ∀ᵐ d ∂ν,0≤G n d := by
    filter_upwards [he.distance_pos] with d hd
    unfold G
    by_cases hmem : d∈Ioi (m/r n)
    · rw [indicator_of_mem hmem]
      exact mul_nonneg (div_nonneg hK (sq_nonneg _)) (rpow_nonneg hd.le _)
    · simp only [indicator_of_notMem hmem,mul_zero,le_refl]
  have hGmean : Tendsto (fun n : ℕ ↦ (n : ℝ)*(∫ d,G n d ∂ν)) atTop (𝓝 0) := by
    have h := (truncated_power_small he hp ha ha2 hk (by linarith) hm).const_mul K
    rw [mul_zero] at h
    apply h.congr
    intro n
    unfold G
    rw [integral_const_mul,integral_indicator measurableSet_Ioi]
    change K*((n:ℝ)/(r n)^2*(∫ d in Ioi (m/r n),d^(κ-2) ∂ν))=_
    ring
  let A (n : ℕ) (ω : Ω) := ∑ i∈Finset.range n,G n (s.obs i ω)
  have hA : TendstoInMeasure P A atTop (fun _ ↦ 0) :=
    nonnegativeRows_negligible s hGm hGi hGn hGmean
  have hE := (tendstoInMeasure_iff_measureReal_norm.mp hA ε hε).eventually
    (Iio_mem_nhds (show 0<η/3 by positivity))
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff measurableSet_Ioi.mem).mpr he.distance_pos
  filter_upwards [hmin,hE,eventually_gt_atTop (0:ℕ)] with n hmin' hE' hn
  have hr : 0 < r n := scale_pos he hn
  let E := {ω | ε ≤ ‖A n ω-0‖}
  let H := {ω | ∃ i : Fin n, 0 < r n*s.obs i ω+0 ∧ r n*s.obs i ω+0 ≤ m}
  have hE'' : P.real E < η/3 := hE'
  have hH' : P.real H < η/3 := hmin'
  refine lt_of_le_of_lt ?_ ((measureReal_union_le (μ:=P) E H).trans_lt (by linarith))
  apply ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae ?_)
  filter_upwards [hpos] with ω hw
  intro herr
  refine or_iff_not_imp_right.mpr fun hh ↦ ?_
  have hEq : A n ω = ∑ i ∈ Finset.range n,K/(r n)^2*(s.obs i ω)^(κ-2) := by
    apply Finset.sum_congr rfl
    intro i hi
    have hd : s.obs i ω ∈ Ioi (m/r n) := by
      apply (div_lt_iff₀ hr).mpr
      by_contra! hh'
      exact hh ⟨⟨i,Finset.mem_range.mp hi⟩,by linarith [mul_pos hr (hw i)],by linarith⟩
    unfold G
    rw [indicator_of_mem hd]
  change ε ≤ ‖A n ω-0‖
  rw [hEq]
  exact herr

end Asymptotics.TukeyFractionalCenter
