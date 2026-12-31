module

public import Asymptotics.Families.FKMLContactLowerWindow
public import Asymptotics.Families.FKMLContactShiftLimit
public import Asymptotics.Families.FKMLContactScaleShiftLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Negative scores for a regular shape opposite a fitted FKML endpoint

Profile the contact at the minimum, and use the zero-step trial to
exclude every positive shape change on a bounded minimum window.

## Deviations
One of location or scale is free. The contact shape is held at one.
The other shape is free with truth minus one. The conclusion holds
with high probability for each fixed negative score threshold.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Regular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart} {f : Free}

private def EitherShift (p u : ℕ → ℝ) (m : ℝ) (n : ℕ) : Prop :=
  0 ≤ m ∧ (ShiftSample p u (-1) m n ∨ m ∈ Icc 0 (1/2) ∧ ScaleShiftSample p u (-1) m n)

private theorem either_score :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p u m n, EitherShift p u m n → ∀ j < n,
        |rightScore 1 (-1) (u j) - rightScore 1 (-1) (p j)| ≤ m * W (p j) := by
  have ht : (-1:ℝ) ∈ Ico (-1:ℝ) (1/2) := by constructor <;> norm_num
  obtain ⟨A,ha,hi,hA⟩ := regular_score_shift ht
  obtain ⟨B,hb,hj,hB⟩ := scale_regular_score_shift ht
  refine ⟨fun p ↦ |A p| + |B p|,ha.norm.add hb.norm,hi.abs.add hj.abs,?_⟩
  rintro p u m n ⟨hm,h|⟨hm',h⟩⟩ j hj
  · obtain ⟨hp,hu,he,hle,_⟩ := h j hj
    have h' := hA _ hp _ hu hle
    rw [he,sub_sub_cancel] at h'
    exact h'.trans (mul_le_mul_of_nonneg_left
      ((le_abs_self _).trans (le_add_of_nonneg_right (abs_nonneg _))) hm)
  obtain ⟨hp,hu,he,hle⟩ := h j hj
  exact (hB _ hp _ hu _ hm' he hle).trans (mul_le_mul_of_nonneg_left
    ((le_abs_self _).trans (le_add_of_nonneg_left (abs_nonneg _))) hm)

private theorem either_distance (p u : ℕ → ℝ) (m : ℝ) (n : ℕ)
    (hm : 0 ≤ m) (h : EitherShift p u m n) (j : ℕ) (hj : j < n) :
    p j ∈ Ioo (0 : ℝ) 1 ∧ u j ∈ Ico (0 : ℝ) 1 ∧ u j ≤ (1 + p j) / 2 ∧
      |p j - u j| ≤ 2 * m := by
  rcases h.2 with h|⟨hhalf,h⟩
  · obtain ⟨hp,hu,_,hle,hd⟩ := h j hj
    rw [abs_of_nonneg (sub_nonneg.mpr hle)]
    exact ⟨hp,hu,by linarith [hp.2],by linarith⟩
  obtain ⟨hp,hu,he,hle⟩ := h j hj
  exact ⟨hp,hu,hle,scale_shift_distance (by constructor <;> norm_num) hp hu hhalf he⟩

theorem shifted_negative (hf : f = locOpposite ∨ f = scaleOpposite)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s (-1) f Q)
    (η : ℝ) (hη : 0 < η) :
    ∀ᶠ i in highProbability P,
      normalizedScore s (rightScore 1 (-1)) i.1 i.2 ≤ -η → (Q i.1 i.2).2.2 = -1 := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have ht : (-1:ℝ) ∈ Ico (-1:ℝ) (1/2) := by constructor <;> norm_num
  have ht' : (-1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  have ht₁ : (-1:ℝ) ∈ Ico (-1:ℝ) 1 := by constructor <;> norm_num
  have hg := gap_limit s ht'
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro R hR
  obtain ⟨W,hW,hI,hb⟩ := either_score
  obtain ⟨δ,hδ,hA⟩ := negative_on_window s EitherShift hW hI hb either_distance hR hη
  have hpin : ∀ᶠ i in highProbability P, f = scaleOpposite →
      1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 (-1)) i.1 i.2 := by
    by_cases he : f = scaleOpposite
    · subst f
      exact (scale_opposite_pin s ht₁ hm h).mono fun _ hi _ ↦ hi
    exact Eventually.of_forall fun _ hi ↦ (he hi).elim
  refine highProbability_of_ae_imp (hpin.and (scale_shift_support s ht hR)) ?_ ?_
  · intro n
    have hS : Measurable (rightScore 1 (-1)) :=
      (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
    have hl := centered_clt s hS (rightScore_memLp_closed le_rfl ht.2)
      (rightScore_contact_mean ht.2)
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hg.forall_aemeasurable n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hl.forall_aemeasurable n) aemeasurable_const).compl.union
        (nullMeasurableSet_eq_fun (hm n).snd.snd aemeasurable_const))
  filter_upwards [fit_tendsto s ht' h,h,sample_interior s,hA] with w hw hfit hp ha
  have hc := Metric.tendsto_nhds.mp hw.snd_nhds.snd_nhds (min δ 1) (by positivity)
  filter_upwards [eventually_ge_atTop 3,hc,ha] with n hn hd hA' haux hgap hs
  have hn' : 0 < n := by omega
  have hn₀ : 0 < (n:ℝ) := by positivity
  let m := sampleMin (leftGaps s 1 (-1)) n w
  have hsmall : (n:ℝ)*m ≤ R := (le_abs_self _).trans hgap
  have hmr : m ∈ Icc 0 (R/(n:ℝ)) :=
    ⟨loc_scale_min_nonneg s ht₁ hn', (le_div_iff₀ hn₀).mpr (by rwa [mul_comm])⟩
  rw [Real.dist_eq,lt_min_iff] at hd
  have hlt : (Q n w).2.2 < 1 := by
    have hh : |(Q n w).2.2 - (-1)| < 1 := hd.2
    linarith [(abs_lt.mp hh).2]
  have hq := hfit n hn
  have hdom : move (trueParam 1 (-1)) (((Q n w).2.2 - (-1)) • slowAxis) ∈ domain := by
    rw [slow_move,add_sub_cancel]
    exact (truth_mem hq.1.1.2.2 f).1
  have hz : -1+(0:ℝ) ∈ Ico (-1:ℝ) 1 := by rwa [add_zero]
  apply sub_eq_zero.mp
  rcases hf with rfl|rfl
  · have hpos : ∀ j < n, 0 < density (physical (trueParam 1 (-1)) (s.obs j w))
        (move (trueParam 1 (-1)) ((0:ℝ) • slowAxis)) := by
      intro j _
      have hq₀ := (truth_mem ht' locOpposite).1
      rw [zero_smul,move_zero,density_on hq₀ (hp j)]
      exact weight_pos hq₀ (hp j)
    obtain ⟨u,hu,hf',hmax⟩ := shifted_compare s ht hn' hp hq.1 hq.2 hlt hz hpos
    exact hA' m hmr u ⟨hmr.1,Or.inl hu⟩ _ hd.1.le hdom hf' hmax hs
  obtain ⟨hhalf,⟨u,hu⟩,hpos⟩ := haux.2 hsmall
  obtain ⟨hf',hmax⟩ := scale_shifted_compare s ht hp hq.1 hq.2 hlt (haux.1 rfl) hz hu
    (hpos 0 (by rw [abs_zero]; positivity) hz)
  exact hA' m hmr u ⟨hmr.1,Or.inr ⟨hhalf,hu⟩⟩ _ hd.1.le hdom hf' hmax hs

end Asymptotics.FKMLContact.Regular
