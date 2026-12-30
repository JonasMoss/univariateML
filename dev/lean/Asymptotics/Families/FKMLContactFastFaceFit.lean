module

public import Asymptotics.Families.FKMLContactFastFaceSign
import all Asymptotics.Families.FKMLContactGapSpanTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fitted shape coordinates and the right endpoint at a fast FKML contact

The Gaussian shape approximation transfers from the regularized
contact to the original fit. The displacement of the other endpoint
is negligible at the root-n scale and keeps all right gaps positive.

## Deviations
The mask permits a fixed-interval shape path. The two masks with
only one free physical parameter and the opposite shape held require
a different normalization.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLJoint (Pair ShapeRange trialProb component numerator)
namespace FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

theorem range (ht : t ∈ Ico (1/2:ℝ) 1) : t ∈ Ico (-1:ℝ) 1 :=
  ⟨by linarith [ht.1],ht.2⟩

private theorem correct {q : Chart} {m u : ℝ} (ha : q.2.1 ∈ Icc (1/2:ℝ) 1)
    (hs : 1/2 ≤ q.1.2) (hd : m-edge q ∈ Icc 0 u) :
    q.2.1 - (FKMLContact.trial q m u).2.1 ∈ Icc 0 (2*u) := by
  let a := q.2.1
  let d := q.1.1-m+u
  have ha₀ : 0 < a := by unfold a; linarith [ha.1]
  have he : d = q.1.2/a + (u-(m-edge q)) := by unfold d a edge; ring
  have h₁ : 1/2 ≤ d := by
    linarith [hd.2,le_div_self (by linarith : 0 ≤ q.1.2) ha₀ ha.2]
  have h₂ : 0 < d := by linarith
  have hx : a*d = q.1.2 + a*(u-(m-edge q)) := by rw [he,mul_add,mul_div_cancel₀ _ ha₀.ne']
  have h₃ := sub_nonneg.mpr hd.2
  have h₄ := hd.1.trans hd.2
  change a - q.1.2/d ∈ Icc 0 (2*u)
  rw [mem_Icc,sub_nonneg,div_le_iff₀ h₂,sub_le_comm,le_div_iff₀ h₂]
  constructor
  · linarith [mul_nonneg ha₀.le h₃]
  linarith [mul_le_of_le_one_left h₃ (show a ≤ 1 from ha.2),hd.1,mul_le_mul_of_nonneg_right h₁ h₄]

def actual (t : ℝ) (Q : ℕ → Ω → Chart) (i : ℕ × Ω) : Pair :=
  (√(i.1:ℝ)*((Q i.1 i.2).2.1-1),√(i.1:ℝ)*((Q i.1 i.2).2.2-t))

private theorem actual_error (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : Adjustable f) :
    Tendsto (fun i ↦ actual t Q i -
      (√(i.1:ℝ)*(spanShape s t Q i.1 i.2-1),√(i.1:ℝ)*((Q i.1 i.2).2.2-t)))
        (highProbability P) (𝓝 0) := by
  have hh := (sqrt_margin.const_mul 2).comp (size_top (P:=P) le_rfl)
  rw [mul_zero] at hh
  have hc := Clearance.fit_limit s (range ht) hm h
  have hi : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t f := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn using h.mono fun w hw ↦ (hw n hn).1
  apply squeeze_zero_norm' _ hh
  filter_upwards [hi,hc.eventually (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ)<1/2)),
    free_rate s (range ht) hm h hf hu.movable] with i hq hx hd
  obtain ⟨hs,_,ha⟩ := near_scale hx
  have hz : (Q i.1 i.2).2.1 - spanShape s t Q i.1 i.2 ∈ Icc 0 (2*margin i.1) :=
    correct ⟨ha,hq.1.2.1.2⟩ hs hd
  simp only [actual,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,norm_eq_abs,sub_self,abs_zero,
    max_le_iff,Function.comp_apply,← mul_sub,sub_sub_sub_cancel_right]
  rw [abs_of_nonneg (mul_nonneg (sqrt_nonneg _) hz.1)]
  constructor <;> linarith [mul_le_mul_of_nonneg_left hz.2 (sqrt_nonneg (i.1:ℝ)),
    mul_nonneg (sqrt_nonneg (i.1:ℝ)) (hz.1.trans hz.2)]

omit [IsProbabilityMeasure P] in
theorem span_data_fit (ht : t ∈ Ico (1/2:ℝ) 1) (h : GlobalFit s t spanMask Q) :
    ∀ᶠ i in highProbability P, (Q i.1 i.2).2.2 = t ∧
      bothShift t (Q i.1 i.2) = shift t (Q i.1 i.2) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  apply highProbability_of_ae
  filter_upwards [eventually_ge_atTop 3] with n hn
  filter_upwards [h] with w hw
  have he := (hw n hn).1.2.2.2.2 rfl
  refine ⟨he,?_⟩
  simp only [bothShift,shift,he]
  field_simp
  ring

theorem actual_limit (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : Adjustable f)
    {F : Filter (ℕ × Ω)} (hl : F ≤ highProbability P) {Z : Pair}
    (hZ : Tendsto (fun i ↦ normalizedScore s (FKMLJoint.score 1 t) i.1 i.2) F (𝓝 Z)) :
    Tendsto (actual t Q) F (𝓝 (gainShapes t f Z)) := by
  apply add_error ((actual_error s ht hm h hf hu).mono_left hl)
  cases hs : f.slow
  · have he := hu.span hf hs
    subst f
    have hp : ∀ᶠ i in highProbability P,
        (normalizedScore s (FKMLJoint.score 1 t) i.1 i.2).1 = normalizedScore s (J t) i.1 i.2 := by
      apply highProbability_of_ae
      filter_upwards with n
      filter_upwards [both_score_sum s (show 0 < t by linarith [ht.1])] with w hw
      rw [both_raw_eq,hw n]
      simp [FKMLJoint.vec]
    have hz := hZ.fst_nhds.congr' (hp.filter_mono hl)
    have h₁ := add_error ((span_shape_close s ht hm h).mono_left hl)
      (tendsto_const_nhds.min (hz.div_const (spanInfo t)))
    have h₂ : Tendsto (fun i ↦ √(i.1:ℝ)*((Q i.1 i.2).2.2-t)) F (𝓝 0) := by
      apply tendsto_const_nhds.congr'
      filter_upwards [(span_data_fit s ht h).filter_mono hl] with i hi
      rw [hi.1,sub_self,mul_zero]
    exact h₁.prodMk_nhds h₂
  simp only [gainShapes,hf,hs,hu.active,Bool.and_self,↓reduceIte]
  have he := both_close s ht hm h hf hs hu.movable
  unfold ShapesApprox at he
  exact add_error (he.mono_left hl) (((shapeProjection_cont f t).tendsto Z).comp hZ)

theorem endpoint_data (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : Adjustable f) :
    (∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j i.2)+bothShift t (Q i.1 i.2)) ∧
    (∀ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      √(i.1:ℝ)*|fixedEdge s t i.1 i.2| ≤ δ ∧ √(i.1:ℝ)*|bothShift t (Q i.1 i.2)| ≤ δ) := by
  cases hs : f.slow
  · have he := hu.span hf hs
    subst f
    constructor
    · filter_upwards [span_data_fit s ht h,(span_rate s ht hm h).2] with i hi hx
      rwa [hi.2]
    intro δ hd
    filter_upwards [span_data_fit s ht h,span_root_small s ht hm h hd] with i hi hx
    rwa [hi.2]
  exact ⟨(both_rate s ht hm h hf hs hu.movable).2,
    fun _ hd ↦ both_root_small s ht hm h hf hs hu.movable hd⟩

end FastFace
end Asymptotics.FKMLContact
