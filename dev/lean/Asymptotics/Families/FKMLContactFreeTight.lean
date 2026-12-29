module

public import Asymptotics.Families.FKMLContactLeftNoiseLimit
public import Asymptotics.Families.FKMLContactFreeCritical
public import Asymptotics.Basic.LogWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Tightness of the free FKML pole at truth, issue #142

The critical reference and the fractional residual give the same
tightness conclusion when normalized at their respective rates.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {t : ℝ}

theorem profileRate_top (ht : t ∈ Ico (1/2:ℝ) 1) :
    Tendsto (profileRate t) atTop atTop := by
  unfold profileRate
  rcases ht.1.eq_or_lt with h|h
  · subst t
    simpa using criticalRate_atTop
  simpa only [h.ne',↓reduceIte,Function.comp_def] using
    (tendsto_rpow_atTop (show 0 < t by linarith)).comp tendsto_natCast_atTop_atTop

theorem profileRate_sublinear (ht : t ∈ Ico (1/2:ℝ) 1) :
    Tendsto (fun n : ℕ ↦ profileRate t n/(n:ℝ)) atTop (𝓝 0) := by
  rcases ht.1.eq_or_lt with h|h
  · subst t
    apply logWindow_tendsto.congr'
    filter_upwards [eventually_gt_atTop 1] with n hn
    have hn' : (1:ℝ) < n := by exact_mod_cast hn
    have hn₀ := zero_lt_one.trans hn'
    rw [profileRate,ite_eq_left rfl,criticalRate,logWindow,sqrt_div (log_nonneg hn'.le),
      sqrt_mul hn₀.le,div_eq_div_iff (sqrt_pos.mpr hn₀).ne' hn₀.ne',
      mul_right_comm,mul_self_sqrt hn₀.le,mul_comm]
  apply ((tendsto_rpow_neg_atTop (sub_pos.mpr ht.2)).comp tendsto_natCast_atTop_atTop).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [Function.comp_apply,neg_sub,rpow_sub (Nat.cast_pos.mpr hn),rpow_one,
    profileRate,ite_eq_right h.ne']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem tight_of_equal {X Y : ℕ → Ω → ℝ} (h : BoundedInProbability P Y)
    (he : ∀ᶠ i in highProbability P, X i.1 i.2 = Y i.1 i.2) :
    BoundedInProbability P X := by
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr⟩ := h _ hη'
  refine ⟨R,hR,?_⟩
  filter_upwards [hr,(highProbability_iff.mp he).eventually (Iio_mem_nhds hη')] with n hn ha
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn ha).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases hh : X n w = Y n w
  · exact Or.inl (show R < ‖Y n w‖ from hh ▸ (show R < ‖X n w‖ from hw))
  exact Or.inr hh

theorem raw_tight [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ico (1/2:ℝ) 1) :
    BoundedInProbability P (fun n w ↦ rawPole s t n w 0 / profileRate t n) := by
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  rcases ht.1.eq_or_lt with h|h
  · subst t
    apply tight_of_equal (boundedInProbability_of_limit (reference_limit (rightGaps s 1 (1/2)) hr))
    simpa [profileRate] using free_critical_zero s
  apply tight_of_equal (truth_tight ⟨h,ht.2⟩ hr (rightGaps s 1 t))
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  filter_upwards [hi,highProbability_atTop P (eventually_gt_atTop 0)] with i hp hn
  have hg (j) : (rightGaps s 1 t).obs j i.2 = gap t 1 (1-s.obs j i.2) := by
    simp only [rightGaps,inside,ite_eq_left (hp j)]
  rw [residualAt,score_identity _ hn _ _ hg,zero_div,profileRate,ite_eq_right h.ne',rawPole]

end Asymptotics.FKMLContact
