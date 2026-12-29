module

public import Asymptotics.Families.FKMLContactRegularShiftExpansion
public import Asymptotics.Families.FKMLContactGapShiftCost
public import Asymptotics.Families.FKMLContactScaleOppositeRegularJoint
public import Asymptotics.Families.FKMLContactGapScaleShiftFit
public import Asymptotics.Families.FKMLContactScaleOppositeRegularScore
public import Asymptotics.Families.FKMLContactScaleOppositePin
import all Asymptotics.Families.FKMLContactRegularCompare
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint scale and regular shape opposite an FKML contact

Issue #142. The profiled fit pins scale with high probability. The shifted
likelihood has the same leading quadratic as the unshifted likelihood
on every bounded window for the scaled minimum.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

namespace Regular

include ht in
theorem scale_shifted_comparison (h : GlobalFit s t scaleOpposite Q)
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let Z := normalizedScore s (rightScore 1 t) n w
      let v := project t Z
      let x := √(n:ℝ) * ((Q n w).2.2 - t)
      let m := sampleMin (leftGaps s 1 t) n w
      (n:ℝ)*m ≤ R → |v| ≤ R → 1-(Q n w).1.2 = m → m ∈ Icc 0 (1/2) →
      ∀ u, ScaleShiftSample (fun j ↦ s.obs j w) u t m n →
      (∀ y : ℝ, |y| ≤ R/√(n:ℝ) → t+y ∈ Ico (-1:ℝ) 1 →
        ∀ j < n, 0 < density ((leftGaps s 1 t).obs j w) ((1,1-m),1,t+y)) →
        info t / 2 * (x-v)^2 ≤ ε * (1+x^2) := by
  let η := ε/(4+R^2)
  have hη : 0 < η := by unfold η; positivity
  have hη₁ : η ≤ ε := div_le_self he.le (by nlinarith [sq_nonneg R])
  have hη₂ : η*(4+R^2) = ε := div_mul_cancel₀ _ (by positivity)
  obtain ⟨a,ha,hA⟩ := shifted_expansion_two_sided s ht hR hη (by norm_num : (0:ℝ) < 2)
  obtain ⟨W,hW,hI,hb⟩ := scale_regular_score_shift ht
  obtain ⟨b,hb,hB⟩ := shifted_cost_of_bound (t:=t) s
    (fun p u m n ↦ m ∈ Icc 0 (1/2) ∧ ScaleShiftSample p u t m n) hW hI
    (fun p u m n h j hj ↦ by
      obtain ⟨hp,hu,he,hle⟩ := h.2 j hj
      exact hb _ hp _ hu _ h.1 he hle) R hR η hη
  let δ := min a (min b (1-t))
  have hδ : 0 < δ := lt_min ha (lt_min hb (by linarith [ht.2]))
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hl : Tendsto (fun n : ℕ ↦ R/√(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [fit_tendsto s ht' h,h,sample_interior s,hA,hB]
    with w hw hf hp hA' hB'
  have hc := Metric.tendsto_nhds.mp hw.snd_nhds.snd_nhds δ hδ
  filter_upwards [eventually_ge_atTop 3,hc,hA',hB',trial_bounds ht (R:=R),
    hl.eventually_lt_const hδ] with n hn hd hA'' hB'' hb' he' Z v x m hm hv hpin hhalf u hu hs
  have hn' : 0 < n := by omega
  have hn0 : 0 < (n:ℝ) := by positivity
  let d := (Q n w).2.2 - t
  let e := v / √(n:ℝ)
  have hm' : m ∈ Icc 0 (R/(n:ℝ)) :=
    ⟨loc_scale_min_nonneg s ⟨ht.1,by linarith [ht.2]⟩ hn',
      (le_div_iff₀ hn0).mpr (by rwa [mul_comm])⟩
  rw [Real.dist_eq] at hd
  change |d| < δ at hd
  have hde := lt_min_iff.mp hd
  have hdb := lt_min_iff.mp hde.2
  have he₀ : |e| ≤ R/√(n:ℝ) := by
    rw [show e = v/√(n:ℝ) from rfl,abs_div,abs_of_nonneg (sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right hv (by positivity)
  have he₁ := lt_min_iff.mp (he₀.trans_lt he')
  have he₂ := lt_min_iff.mp he₁.2
  have hmem := (hb' v hv (project_nonneg Z)).1
  have htrial : t+e ∈ Ico (-1:ℝ) 1 := by
    change move (trueParam 1 t) (e • slowAxis) ∈ domain at hmem
    rw [slow_move] at hmem
    exact ⟨hmem.2.2.1,by linarith [(abs_lt.mp he₂.2).2]⟩
  have hfit := hf n hn
  have hlt : (Q n w).2.2 < 1 := by
    have hl := (abs_lt.mp hdb.2).2
    unfold d at hl
    linarith
  obtain ⟨hf',hmax⟩ := scale_shifted_compare s ht hp hfit.1 hfit.2 hlt hpin htrial hu
    (hs e he₀ htrial)
  have hu' : ∀ j < n, s.obs j w ∈ Ioo (0:ℝ) 1 ∧ u j ∈ Ico (0:ℝ) 1 ∧
      u j ≤ (1+s.obs j w)/2 ∧ |s.obs j w-u j| ≤ 2*m := by
    intro j hj
    obtain ⟨hp,hu,he,hle⟩ := hu j hj
    exact ⟨hp,hu,hle,scale_shift_distance ht hp hu hhalf he⟩
  have hdom : move (trueParam 1 t) (d • slowAxis) ∈ domain := by
    rw [slow_move,show t+d = (Q n w).2.2 by unfold d; ring]
    exact (truth_mem hfit.1.1.2.2 scaleOpposite).1
  have hU := (hA'' m hm' u hu' d hde.1.le hdom).1 hf'
  have hL := (hA'' m hm' u hu' e he₁.1.le hmem).2 he₀
  have hD := (abs_le.mp (hB'' m hm' u ⟨hhalf,hu⟩ d hdb.1.le)).1
  have hE := (abs_le.mp (hB'' m hm' u ⟨hhalf,hu⟩ e he₂.1.le)).2
  have hx : t = -1 → 0 ≤ x := by
    intro ht0
    exact mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr (ht0 ▸ hfit.1.1.2.2.1))
  have hg := growth ht Z x hx
  have hxe : √(n:ℝ)*e = v := mul_div_cancel₀ _ (by positivity)
  have aux (y : ℝ) : (n:ℝ)*y^2 = (√(n:ℝ)*y)^2 := by rw [mul_pow,sq_sqrt hn0.le]
  rw [aux d] at hU
  rw [aux e,hxe] at hL
  rw [hxe] at hE
  have hη₃ := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg v) hv 2) hη.le
  rw [sq_abs] at hη₃
  dsimp only [x,Z,v,d,e] at *
  linarith only [hU,hL,hD,hE,hmax,hg,hη₂,hη₃,mul_le_mul_of_nonneg_right hη₁ (sq_nonneg x)]

end Regular

include ht in
theorem regular_scale_shift_error (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t scaleOpposite Q) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-t) -
      Regular.project t (normalizedScore s (rightScore 1 t) n w)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hS : Measurable (rightScore 1 t) :=
    (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
  have hl := (centered_clt s hS (rightScore_memLp_closed le_rfl ht.2)
    (rightScore_contact_mean ht.2)).continuous_comp (Regular.continuous_project t)
  have hg := gap_limit s ⟨ht.1,by linarith [ht.2]⟩
  let X (n : ℕ) (w : Ω) := √(n:ℝ) * ((Q n w).2.2 - t)
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const)
  apply tendsto_of_relative_growth (rightScore_contact_pos ht.2) (boundedInProbability_of_limit hl)
  intro R hR ε he
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro B hB
  have hp := scale_opposite_pin s ⟨ht.1,by linarith [ht.2]⟩ hm h
  have hs := Regular.scale_shift_support s ht (lt_max_of_lt_left hR : 0 < max R B)
  refine highProbability_of_ae_imp (hp.and hs) ?_ ?_
  · intro n
    have hY := hl.forall_aemeasurable n
    have hx := hX n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hg.forall_aemeasurable n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le hY.norm aemeasurable_const).compl.union
        (nullMeasurableSet_le (by fun_prop) (by fun_prop)))
  filter_upwards [Regular.scale_shifted_comparison s ht h (lt_max_of_lt_left hR : 0 < max R B) he]
    with w hw
  filter_upwards [hw] with n hn haux hgap hv
  rw [norm_eq_abs] at hv hgap
  rw [norm_eq_abs,sq_abs,norm_eq_abs,sq_abs]
  have hm' := (le_abs_self _).trans (hgap.trans (le_max_right R _))
  obtain ⟨hhalf,⟨u,hu⟩,hs⟩ := haux.2 hm'
  exact hn hm' (hv.trans (le_max_left _ _)) haux.1 hhalf u hu hs

include ht in
theorem regular_scale_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t scaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),√(n:ℝ)*((Q n w).2.2-t)))
      atTop (fun z ↦ (z.1,Regular.project t z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 (Regular.info t).toNNReal)) :=
  regular_scale_opposite_of_error s ht hm
    (scale_opposite_pin s ⟨ht.1,by linarith [ht.2]⟩ hm h) (regular_scale_shift_error s ht hm h)

include ht in
theorem regular_scale_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t scaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),√(n:ℝ)*((Q n w).2.1-t)))
      atTop (fun z ↦ (z.1,Regular.project t z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 (Regular.info t).toNNReal)) :=
  regular_scale_opposite_right_of_error s ht hm
    (scale_opposite_pin (Q:=FKMLTransition.reflected Q) (orientedRight s) ⟨ht.1,by linarith [ht.2]⟩
      (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h))
    (regular_scale_shift_error (Q:=FKMLTransition.reflected Q) (orientedRight s) ht (FKMLTransition.reflected_measurable hm)
      ((right_iff s).mp h))

end Asymptotics.FKMLContact
