module

public import Asymptotics.Families.FKMLContactSpanRate
public import Asymptotics.Families.FKMLContactGapSpanFloor
public import Asymptotics.Families.FKMLContactFreeSpanJoint
public import Asymptotics.Families.FKMLContactLeftSpanDeriv
public import Asymptotics.Families.FKMLContactLeftSpanSum
import all Asymptotics.Families.FKMLContactProfileClose
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Evaluating the contact shape score at the estimated span, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem span_rate (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) :
    BoundedInProbability P (fun n w ↦ profileRate t n * shift t (Q n w)) ∧
    ∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j i.2)+shift t (Q i.1 i.2) := by
  rcases ht.1.eq_or_lt with he|he
  · subst t
    have hh := span_critical_tight s hm h
    exact ⟨by simpa [profileRate] using hh,
      critical_floor s (Y:=fun n w ↦ shift (1/2) (Q n w)) hh⟩
  have ht' : t ∈ Ioo (1/2:ℝ) 1 := ⟨he,ht.2⟩
  have hh := span_fractional_close s ht' hm h
  refine ⟨?_,empirical_floor s ht' (Y:=fun n w ↦ shift t (Q n w)) hh⟩
  apply tight_comparison (X:=empiricalRoot s t)
    (boundedInProbability_of_limit ((empirical_joint s ht').continuous_comp continuous_snd))
  intro R hR
  refine ⟨R+1,by positivity,?_⟩
  filter_upwards [Metric.tendsto_nhds.mp hh 1 one_pos] with i hi hb
  rw [Real.dist_eq,sub_zero] at hi
  simp only [profileRate,ite_eq_right he.ne',norm_eq_abs] at hb ⊢
  linarith only [hi,hb,abs_sub_abs_le_abs_sub ((i.1:ℝ)^t*shift t (Q i.1 i.2))
    (empiricalRoot s t i.1 i.2)]

omit [IsProbabilityMeasure P] in
private theorem root_bound {u : ℕ → Ω → ℝ} {ε : ℝ} (he : 0 < ε)
    (hu : BoundedInProbability P u) {r : ℕ → ℝ} (hr : ∀ᶠ n in atTop, 0 < r n)
    (hs : Tendsto (fun n : ℕ ↦ √(n:ℝ)/r n) atTop (𝓝 0)) {X : ℕ → Ω → ℝ}
    (hx : ∀ᶠ i in highProbability P, (r i.1)*|X i.1 i.2| ≤ ‖u i.1 i.2‖+1) :
    ∀ᶠ i in highProbability P, √(i.1:ℝ)*|X i.1 i.2| ≤ ε := by
  apply highProbability_of_bounded hu
  intro R hR
  have h := hs.mul_const (R+1)
  rw [zero_mul] at h
  filter_upwards [hx,highProbability_atTop P hr,highProbability_atTop P
    (h.eventually (ge_mem_nhds he))] with i hi hr' hs' hb
  apply le_trans _ hs'
  rw [show √(i.1:ℝ)*|X i.1 i.2| = √(i.1:ℝ)/r i.1*(r i.1*|X i.1 i.2|) by field_simp]
  exact mul_le_mul_of_nonneg_left (hi.trans (by linarith)) (by positivity)

theorem span_root_small (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, √(i.1:ℝ)*|fixedEdge s t i.1 i.2| ≤ ε ∧
      √(i.1:ℝ)*|shift t (Q i.1 i.2)| ≤ ε := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hg := gap_limit s (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2.le⟩)
  apply Eventually.and
  · have hs : Tendsto (fun n : ℕ ↦ √(n:ℝ)/(n:ℝ)) atTop (𝓝 0) := by
      apply (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).inv_tendsto_atTop.congr'
      filter_upwards [eventually_gt_atTop 0] with n hn
      rw [Pi.inv_apply,Function.comp_apply,inv_eq_one_div,div_eq_div_iff (by positivity) (by positivity),
        one_mul,mul_self_sqrt (by positivity)]
    refine root_bound he (boundedInProbability_of_limit hg)
      (eventually_gt_atTop (0:ℕ) |>.mono fun n hn ↦ Nat.cast_pos.mpr hn) hs ?_
    filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hn
    rw [mul_comm]
    exact (le_div_iff₀ (by positivity : 0 < (i.1:ℝ))).mp (edge_bound s hn le_rfl)
  refine root_bound (X:=fun n w ↦ shift t (Q n w)) he (span_rate s ht hm h).1 (profileRate_pos t) (sqrt_div_profileRate ht) ?_
  filter_upwards [highProbability_atTop P (profileRate_pos t)] with i hi
  rw [norm_eq_abs,abs_mul,abs_of_pos hi]
  linarith

theorem span_gradient_one (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      |spanGradient s t i.1 i.2 (shift t (Q i.1 i.2)) 1 / √(i.1:ℝ) -
        normalizedScore s (J t) i.1 i.2| ≤ ε := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (gap_limit s (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2.le⟩)))
  intro R hR
  obtain ⟨δ,hδ,hs⟩ := left_span_sum s ht (show 0 < R+1 by positivity) he
  obtain ⟨B,_,hf⟩ := span_fit s ht hm h
  have hu : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hs,hf,hu,highProbability_atTop P (eventually_gt_atTop 0),
    span_root_small s ht hm h hδ] with i hs' hfit hp hn hd hb
  have ht0 : 0 < t := by linarith [ht.1]
  have ho := hfit.2.2.2.1
  have hh := hs' (edge_bound s hn hb) _ ho hd.2
  rw [spanGradient,div_eq_inv_mul]
  apply le_trans _ hh
  apply le_of_eq
  congr 3
  apply Finset.sum_congr rfl
  intro j hj
  have hr := (span_open_iff s ht0 hp).mp ho j (Finset.mem_range.mp hj)
  have hy : (leftGaps s 1 t).obs j i.2 = gap 1 t (s.obs j i.2) := by
    change gap 1 t (inside (s.obs j i.2)) = _
    rw [inside,ite_eq_left (hp j)]
  rw [hy] at hr
  have hmin : sampleMin (leftGaps s 1 t) i.1 i.2 ≤ gap 1 t (s.obs j i.2) := by
    rw [← hy,sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
    exact Finset.inf'_le _ hj
  have hL : gap 1 t (s.obs j i.2)-fixedEdge s t i.1 i.2 ∈
      Ioo 0 (1+(1+shift t (Q i.1 i.2))/t-fixedEdge s t i.1 i.2) := by
    refine ⟨sub_pos.mpr ((sub_lt_self _ (margin_mem hn).1).trans_le hmin),?_⟩
    exact sub_lt_sub_right (by linarith [(lt_div_iff₀' ht0).mpr hr]) _
  exact (J_component ht0 (FKMLJoint.trial_eq one_pos ht0 (hL.1.trans hL.2) hL).1).symm

end Asymptotics.FKMLContact
