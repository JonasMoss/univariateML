module

public import Asymptotics.Families.FKMLContactLeftScore
public import Asymptotics.Families.FKMLContactScaleCore
import Mathlib.Tactic

set_option linter.style.header false

/-! # A uniform positive term in the FKML contact score sum

Issue #142. Observations from the central third remain in the central
half of all sufficiently close fitted charts.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ}

theorem left_log_sum (ht : t ∈ Ico (-1:ℝ) 1) :
    ∃ c > (0:ℝ), ∃ r > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ q ∈ domain,
    ‖q-trueParam 1 t‖ < r → ∀ v : ℕ → ℝ,
    (∀ j < n, v j ∈ Ioo (0:ℝ) 1 ∧ physical q (v j) = (leftGaps s 1 t).obs j w) →
    c*n ≤ ∑ j ∈ Finset.range n, (v j)^(q.2.1-1)*log (v j)*displacement q.2.1 q.2.2 (v j) := by
  let A := core (1/3)
  let F := A.indicator (fun _ ↦ (1/200:ℝ))
  have hm : Measurable F := measurable_const.indicator measurableSet_Icc
  have hi : Integrable F unitLaw := (integrable_const _).indicator measurableSet_Icc
  have hA : A ⊆ Ioo (0:ℝ) 1 := fun _ h ↦ ⟨by linarith [h.1],by linarith [h.2]⟩
  have he : (1:ℝ)/800 < ∫ p, F p ∂unitLaw := by
    rw [show F = A.indicator (fun _ ↦ (1/200:ℝ)) from rfl,
      integral_indicator_const _ (show MeasurableSet A from measurableSet_Icc),unitLaw,
      Measure.real,Measure.restrict_apply (show MeasurableSet A from measurableSet_Icc),
      inter_eq_self_of_subset_left hA]
    norm_num [A,core,Real.volume_Icc]
  obtain ⟨r,hr,h⟩ := Metric.eventually_nhds_iff.mp
    (fitted_score_core ht (by norm_num : (0:ℝ) < 1/3) (fun _ p ↦ 2*p) (by intros; fun_prop))
  refine ⟨1/800,by norm_num,r,hr,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hm hi,sample_interior s] with w hw hobs
  filter_upwards [hw.eventually (lt_mem_nhds he),eventually_gt_atTop (0:ℕ)]
    with n hn hn' q hq hdist v hv
  change 1/800 < empiricalMean s F n w at hn
  rw [empiricalMean,smul_eq_mul,lt_inv_mul_iff₀ (Nat.cast_pos.mpr hn'),mul_comm] at hn
  apply hn.le.trans
  apply Finset.sum_le_sum
  intro j hj
  obtain ⟨hu,hu'⟩ := hv j (Finset.mem_range.mp hj)
  by_cases hp : s.obs j w ∈ A
  · rw [show F (s.obs j w) = 1/200 from indicator_of_mem hp _]
    apply (left_log_lower hq.2.1 hq.2.2 _).le
    have hx : physical q (v j) = physical (trueParam 1 t) (s.obs j w) := by
      rw [hu',true_gap one_pos]
      change gap 1 t (inside (s.obs j w)) = _
      rw [inside,ite_eq_left (hobs j)]
    rw [← dist_eq_norm] at hdist
    have H := abs_lt.mp (h hdist _ hp _ hu hq hx)
    exact ⟨by linarith [hp.1],by linarith [hp.2]⟩
  rw [show F (s.obs j w) = 0 from indicator_of_notMem hp _]
  exact (left_log_pos hu).le

end Asymptotics.FKMLContact
