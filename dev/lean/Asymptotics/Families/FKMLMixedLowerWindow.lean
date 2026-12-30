module

public import Asymptotics.Families.FKMLMixedLowerEdge
public import Asymptotics.Families.FKMLRegularWeightedSample
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A fitted slow-shape test in the mixed FKML model

Use the displaced-gap formula near the fast endpoint and the
weighted inverse estimate on the rest of the sample. The bound uses
only the original uniforms and a bounded root-n window.

## Deviations
The direction only changes the slow shape. The endpoint displacement
and the fitted slow coordinates must be in the window.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

private theorem small_gap (hq : q ∈ domain) (ht : 0 < q.2.1) {d : ℝ} (hd : 0 < d) :
    ∃ a ∈ Ioc (0 : ℝ) 1, ∀ p ∈ Ioo 0 a, gap q.2.1 q.2.2 p < d := by
  have hl : ContinuousAt (fun p : ℝ ↦ p^q.2.1 + q.2.1 * (2*p)) 0 := by
    fun_prop (disch := positivity)
  have h : ∀ᶠ p : ℝ in 𝓝 0, p^q.2.1 + q.2.1 * (2*p) < d :=
    hl.eventually (gt_mem_nhds (by simp [zero_rpow ht.ne',hd]))
  obtain ⟨a,ha,hh⟩ := Metric.eventually_nhds_iff.mp h
  refine ⟨min a (1 / 2),⟨by positivity,by simp; norm_num⟩,?_⟩
  intro p hp
  obtain ⟨h₁,h₂⟩ := lt_min_iff.mp hp.2
  apply (gap_le_power_add ht hq.2.2 ⟨hp.1.le,h₂.le⟩).trans_lt
  exact hh (by simpa [Real.dist_eq,abs_of_pos hp.1])

omit [IsProbabilityMeasure P] in
theorem window (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 < 1 / 2) (hR : 1 ≤ R) :
    ∃ B > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m : ℝ, ∀ x : V,
    |m| ≤ R / √(n : ℝ) → ‖x‖ ≤ R / √(n : ℝ) → multiChart false q m x ∈ domain →
    (∀ i < n, 0 < gap q.2.1 q.2.2 (s.obs i w) + m) →
    ∀ r : ℝ, |r| ≤ R / √(n : ℝ) →
    ∃ W : ℕ → ℝ, (∑ i ∈ Finset.range n, W i) ≤ B * n ∧
      ∀ i < n, Good (multiChart false q m x) (physical q (s.obs i w)) r (W i) := by
  have hR₀ : 0 < R := one_pos.trans_le hR
  obtain ⟨K,hK,d,hd,he⟩ := edge hq ht
  obtain ⟨a,ha,hg⟩ := small_gap hq (by linarith [ht.1]) (half_pos hd)
  obtain ⟨L,hL,hw⟩ := Window.sample s hq ha hr (by positivity : 0 < 80 * R)
  have hl : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  refine ⟨K + 181 * L,by positivity,?_⟩
  filter_upwards [hw,sample_interior s] with w hw' hp
  filter_upwards [hw',hl.eventually_lt_const (lt_min (half_pos hd)
    (by norm_num : (0 : ℝ)<1/4))] with n hn hh m x hm hx hz hgap r hstep
  obtain ⟨W,hW,hmax,hcen⟩ := hn
  obtain ⟨h₁,h₂⟩ := lt_min_iff.mp hh
  refine ⟨fun i ↦ K + 181 * W i ^ 2,?_,?_⟩
  · rw [Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    linarith
  intro i hi
  by_cases hsmall : s.obs i w < a
  · have hy := hg _ ⟨(hp i).1,hsmall⟩
    obtain ⟨D,hD,hh'⟩ := he (s.obs i w) m (by linarith [(abs_le.mp hm).1])
      ⟨hgap i hi,by linarith [(abs_le.mp hm).2]⟩ x (by linarith) r (by
        apply (norm_add_le _ _).trans_lt
        rw [norm_smul,dir_norm,mul_one,Real.norm_eq_abs]
        linarith)
    exact ⟨D,hD,hh'.trans (add_le_add le_rfl
      (mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (by positivity)) (sq_nonneg _)))⟩
  have hnorm := multiStep_norm_closed false ht h₂.le hm hx (by simp)
  rw [← mul_div_assoc] at hnorm
  obtain ⟨u,hu,hy,hu'⟩ := hcen _ hnorm hz i hi (Or.inr ⟨le_rfl,not_lt.mp hsmall⟩)
  have hmax' : ‖r • axis‖ * W i ≤ 1/100 := by
    rw [norm_smul,axis_norm,mul_one,Real.norm_eq_abs]
    apply le_trans _ (hmax i hi).2
    apply mul_le_mul_of_nonneg_right _ (zero_le_one.trans (hmax i hi).1)
    exact hstep.trans (div_le_div_of_nonneg_right (by linarith) (by positivity))
  change physical (multiChart false q m x) u = physical q (s.obs i w) at hy
  have hd' := logAt_deriv hz.1 hu axis
  have hres := (abs_le.mp (Window.residual_estimate hz hu hu' hmax')).1
  rw [FKMLRegular.residual, logAt, logAt,hy,real_inner_smul_right,mul_pow,norm_smul,
    axis_norm,mul_one,Real.norm_eq_abs,sq_abs] at hres
  simp only [logAt,hy] at hd'
  refine ⟨_,hd',?_⟩
  simp only [move_zero] at hres
  simp only [changeLog,zero_smul,move_zero]
  linarith only [hres,mul_nonneg hK.le (sq_nonneg r)]

end Asymptotics.FKMLMixed.Lower
