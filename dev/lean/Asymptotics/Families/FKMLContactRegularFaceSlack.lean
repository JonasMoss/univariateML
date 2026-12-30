module

public import Asymptotics.Families.FKMLContactRegularFaceTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Slack implication and regular contact indicator laws

Remove the bounded windows and compare to the projected Gaussian
criterion. A single normalized score vector decides both shape events
when both constraints are present.

## Deviations
The results assume fixed truth, a regular opposite shape, a moving
physical endpoint and a measurable choice of global maximizers.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {b : Bool}

private theorem transfer (ht : t ∈ Ico (-1:ℝ) (1/2)) (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) (b : Bool) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let Z := normalizedScore s (scores t) i.1 i.2
      let q := Q i.1 i.2
      ⟪Z - J t (scaled t i.1 q), dir f b q⟫ ≤
        ⟪Z - J t (predicted s t f i.1 i.2), inward f b⟫ + ε := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hd := direction s ht' hm h b
  have hx := actual_error s ht hu hm h
  have hy := (((J t).continuous.tendsto _).comp hx).inner (𝕜:=ℝ) hd
  simp only [map_zero,inner_zero_left] at hy
  have hr : Continuous (fun z ↦ z - J t (optimum t f z)) :=
    continuous_id.sub ((J t).continuous.comp (continuous_optimum t f))
  apply highProbability_of_bounded
    (boundedInProbability_of_limit (((moments ht).clt s).continuous_comp hr))
  intro R hR
  have hn := (tendsto_sub_nhds_zero_iff.mpr hd).norm.const_mul R
  rw [norm_zero,mul_zero] at hn
  filter_upwards [hy.eventually_const_lt (neg_neg_of_pos (half_pos he)),
    hn.eventually_lt_const (half_pos he)] with i h₁ h₂
  intro h₃ Z q
  let x := scaled t i.1 q
  let y := predicted s t f i.1 i.2
  let d := dir f b q
  change -(ε/2) < ⟪J t (x-y),d⟫ at h₁
  change R * ‖d-inward f b‖ < ε/2 at h₂
  change ‖Z - J t y‖ ≤ R at h₃
  have h₄ := (real_inner_le_norm (Z - J t y) (d-inward f b)).trans
    (mul_le_mul_of_nonneg_right h₃ (norm_nonneg _))
  change ⟪Z-J t x,d⟫ ≤ ⟪Z-J t y,inward f b⟫ + ε
  rw [map_sub,inner_sub_left] at h₁
  rw [inner_sub_right,inner_sub_left] at h₄
  rw [inner_sub_left]
  linarith only [h₁,h₂,h₄]

theorem slack (ht : t ∈ Ico (-1:ℝ) (1/2)) (hb : Enabled t f b)
    (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) : Slack s t f b Q := by
  intro ε he
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hZ := (moments ht).clt s
  have hp := hZ.continuous_comp (continuous_optimum t f)
  have hg := gap_limit s ⟨ht.1,ht'.2.le⟩
  apply highProbability_of_bounded (boundedInProbability_of_limit hp)
  intro A hA
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro B hB
  let R := B+A+‖inward f b‖+1
  have hR : 0 < R := by unfold R; positivity
  have hx := (actual_error s ht hu hm h).norm
  rw [norm_zero] at hx
  have hd := (direction s ht' hm h b).norm
  have hD := hd.eventually_lt_const (show ‖inward f b‖ < R by unfold R; linarith)
  have hh := (moving_rate s ht' hm h hu).and ((fixed_nonneg s ht').and
    ((transfer s ht hu hm h b (half_pos he)).and ((hx.eventually_lt_const one_pos).and hD)))
  apply highProbability_of_ae_imp hh
  · intro n
    have hv : AEMeasurable (normalizedScore s (scores t) n) P := hZ.forall_aemeasurable n
    have hw : AEMeasurable (predicted s t f n) P := hp.forall_aemeasurable n
    have hb' : NullMeasurableSet {w | binds b (Q n w)} P := by
      cases b
      · exact nullMeasurableSet_eq_fun (hm n).snd.fst aemeasurable_const
      exact nullMeasurableSet_eq_fun (hm n).snd.snd aemeasurable_const
    simp only [imp_iff_not_or,ofPred_or,not_not]
    exact (nullMeasurableSet_le (hg.forall_aemeasurable n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le hw.norm aemeasurable_const).compl.union
        (hb'.union (nullMeasurableSet_le aemeasurable_const (by fun_prop))))
  filter_upwards [h,fit_tendsto s ⟨ht.1,ht'.2.le⟩ h,slope s ht hb hR (half_pos he)]
    with w hw htend hs
  filter_upwards [hs,eventually_ge_atTop 3,
    htend.fst_nhds.snd_nhds.eventually_const_lt (by norm_num : (1/2:ℝ)<1),
    htend.snd_nhds.fst_nhds.eventually_const_lt (by norm_num : (1/2:ℝ)<1),
    htend.snd_nhds.snd_nhds.eventually_lt_const ht.2]
    with n hs' hn hσ ha ht₀ H hB' hA' hnb
  obtain ⟨hm',hf,htrans,hx',hd'⟩ := H
  have hfit : ‖scaled t n (Q n w)‖ ≤ R := by
    have hv := norm_le_norm_sub_add (scaled t n (Q n w)) (predicted s t f n w)
    change ‖predicted s t f n w‖ ≤ A at hA'
    unfold R
    linarith only [hv,hx',hA',hB,norm_nonneg (inward f b)]
  have hgap : (n:ℝ) * sampleMin (leftGaps s 1 t) n w ≤ R := by
    apply (le_abs_self _).trans
    exact hB'.trans (by unfold R; linarith [norm_nonneg (inward f b)])
  have htest := hs' _ ⟨(hw n hn).1,hσ.le,ha.le,ht₀.le⟩ (hw n hn).2 hnb hf hm' hgap hfit hd'.le
  change -ε ≤ ⟪normalizedScore s (scores t) n w - J t (predicted s t f n w), inward f b⟫
  dsimp only at htrans
  linarith only [htrans,htest]

theorem decide (ht : t ∈ Ico (-1:ℝ) (1/2)) (hb : Enabled t f b)
    (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    (∀ᶠ i in highProbability P, binds b (Q i.1 i.2) ↔ coord b (predicted s t f i.1 i.2) = 0) ∧
    Tendsto (fun n ↦ P {w | binds b (Q n w)}) atTop (𝓝 (mass t f b)) :=
  selection s ht hb hm h (slack s ht hb hu hm h)

theorem intersection (ht : t ∈ Ico (-1:ℝ) (1/2)) (ha : Enabled t f false)
    (hb : Enabled t f true) (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    Tendsto (fun n ↦ P {w | (Q n w).2.1 = 1 ∧ (Q n w).2.2 = -1}) atTop (𝓝 (joint t f)) := by
  apply both s ht ha hb hm h
  intro b
  have hu : f.loc = true ∨ f.scale = true := (show f.fast = true ∧ _ from ha).2
  exact slack s ht (by cases b; exact ha; exact hb) hu hm h

end RegularFace
end Asymptotics.FKMLContact
