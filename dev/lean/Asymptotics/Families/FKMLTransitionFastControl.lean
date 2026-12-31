module

public import Asymptotics.Families.FKMLTransitionControl
import all Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Localizing the larger endpoint displacement, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLTransition

attribute [local instance] poissonLaw_probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ} {H K : ℕ → Ω → ℝ}

theorem root_ratio (ht : t ∈ Ioo (1/2:ℝ) 1) :
    Tendsto (fun n : ℕ ↦ √(n:ℝ)/(n:ℝ)^t) atTop (𝓝 0) := by
  apply ((tendsto_rpow_neg_atTop (sub_pos.mpr ht.1)).comp
    (tendsto_natCast_atTop_atTop (R := ℝ))).congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  simp only [Function.comp_apply,neg_sub,rpow_sub (Nat.cast_pos.mpr hn : (0:ℝ)<n),sqrt_eq_rpow]

theorem fast_event (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    (ht : t ∈ Ioo (1/2:ℝ) 1) (hr : r ∈ Range) (hc : Control s g H K)
    (hm : ∀ n, AEMeasurable (H n) P) (hm' : ∀ n, AEMeasurable (K n) P)
    {B ε : ℝ} (hB : 0 ≤ B) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |K i.1 i.2| ≤ |H i.1 i.2| + B/√(i.1:ℝ) →
      Accurate g i.1 i.2 (scaled t H i.1 i.2) ε := by
  have hs : Moment t (smoothTerm t r) := by
    apply smoothTerm_moment_wide ht hr
    simpa only [smoothTerm,basePole,poleTerm,add_zero] using
      remainder_moment_wide ht hr (∫ x, x⁻¹ ∂gapLaw t r)
  apply highProbability_of_bounded (truth_tight ht (dom hr) g)
  intro R hR
  let k := min (1/2) (ε/8/R)
  have hk : 0 < k := by unfold k; positivity
  have hk' : k ≤ 1/2 := min_le_left _ _
  have hkR := (le_div_iff₀ hR).mp (show k ≤ ε/8/R from min_le_right _ _)
  obtain ⟨M,hM,h⟩ := hc k ⟨hk,hk'⟩
  have hf := (hs.small s).abs
  have hl := (root_ratio ht).const_mul (M*B)
  rw [abs_zero] at hf
  rw [mul_zero] at hl
  have he : 0 < ε/8 := by positivity
  refine highProbability_of_ae_imp (hf.eventually (ge_mem_nhds he)) ?_ ?_
  · intro n
    have hv : AEMeasurable (fun w ↦ residualAt g n w 0) P := by
      have h (i : ℕ) := (g.law i).aemeasurable
      unfold residualAt Edge.score
      fun_prop
    have hx : AEMeasurable (scaled t H n) P := aemeasurable_const.mul (hm n)
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le hv.norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hm' n).norm ((hm n).norm.add aemeasurable_const)).compl.union
        (accurate_null g hx n ε))
  filter_upwards [h] with w hw
  filter_upwards [hw,hl.eventually (ge_mem_nhds he)] with n hn hsmall hf' h0 hK
  refine ⟨hn.1,?_⟩
  let X := residualAt g n w (scaled t H n w)
  let U := scaledSum s (smoothTerm t r) t n w
  change |X| < ε
  rw [norm_eq_abs] at h0
  have h1 := abs_sub (X+U) U
  rw [add_sub_cancel_right] at h1
  have h2 := mul_le_mul_of_nonneg_left
    ((abs_sub X (residualAt g n w 0)).trans (add_le_add le_rfl h0)) hk.le
  linarith only [h1,h2,hn.2 B hB hK,hf',hsmall,hkR,
    mul_le_mul_of_nonneg_right hk' (abs_nonneg X),hε]

/-- On the event where the fractional displacement is larger it already
has its natural rate. Elsewhere the exact pole optimizer fills in the statistic. -/
theorem preliminary (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    (ht : t ∈ Ioo (1/2:ℝ) 1) (hr : r ∈ Range) (hc : Control s g H K)
    (hm : ∀ n, AEMeasurable (H n) P) (hm' : ∀ n, AEMeasurable (K n) P) :
    ∃ Z : ℕ → Ω → ℝ, BoundedInProbability P Z ∧
      ∀ n w, |K n w| ≤ |H n w| → Z n w = scaled t H n w := by
  classical
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  let U := poleFit ht' (dom hr) g
  let Z := fun n w ↦ if |K n w| ≤ |H n w| then scaled t H n w else U n w
  refine ⟨Z,?_,fun n w h ↦ ite_eq_left h⟩
  apply boundedInProbability_of_limit
    (scalar_peak ht (dom hr) g (Y := Z) ?_ ?_)
  · intro n
    have hx : AEMeasurable (scaled t H n) P := aemeasurable_const.mul (hm n)
    have hu : AEMeasurable (U n) P := ae_poleFit ht' (dom hr) g n
    refine ⟨fun w ↦ if |(hm' n).mk _ w| ≤ |(hm n).mk _ w| then hx.mk _ w else hu.mk _ w,
      Measurable.ite (measurableSet_le (hm' n).measurable_mk.norm (hm n).measurable_mk.norm)
        hx.measurable_mk hu.measurable_mk, ?_⟩
    filter_upwards [(hm n).ae_eq_mk,(hm' n).ae_eq_mk,hx.ae_eq_mk,hu.ae_eq_mk] with w ha hb hd he
    simp only [Z,ha,hb,hd,he]
  intro ε hε
  filter_upwards [fast_event s g ht hr hc hm hm' (le_refl 0) hε,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn
  unfold Z
  split
  · exact hi (by simpa)
  obtain ⟨ha,hb⟩ := poleFit_spec ht' (dom hr) g hn i.2
  exact ⟨ha,by unfold U; rw [hb,abs_zero]; exact hε⟩

end Asymptotics.FKMLTransition
