module

public import Asymptotics.Families.SgedThinOrder
import Mathlib.Probability.Independence.InfinitePi
import Mathlib.MeasureTheory.Function.ConvergenceInDistribution

set_option linter.style.header false

/-! # Marginal law of a thinned exponential race

Read the same padded order statistics from a uniform sample in two ways.
Sorting distances from the endpoint in the two-sided race selects the
successive indices with the prescribed sign. In the one-sided race
the same statistic converges to the ordinary exponential arrival times.
Uniqueness of the weak limit identifies the whole sequence law.

## Deviations

This gives the rate-one marginal for either sign. Joint independence
of the two thinned sequences is a separate question.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SgedThin
open BhattRace BhattDepth BhattExperiment Twopiece4ExponentialRace
open Twopiece4SgedMarkedUniform Threshold

variable {n : ℕ}

noncomputable def scaled (n : ℕ) (x : Fin n → ℝ) :=
  sorted n (fun i ↦ n * (1 - exp (-x i / n)))

theorem scaled_measurable (n : ℕ) : Measurable (scaled n) :=
  (sorted_measurable n).comp (Measurable.of_eval fun i ↦ by fun_prop)

noncomputable def unmarked (n : ℕ) (x : ℕ → ℝ) :=
  scaled n (arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val))

theorem unmarked_measurable (n : ℕ) : Measurable (unmarked n) :=
  (scaled_measurable n).comp ((arrivals_measurable n _).comp
    (Measurable.of_eval fun i ↦ measurable_pi_apply i.val))

theorem unmarked_limit {x : ℕ → ℝ} (hx : x ∈ LeftEMGEdgeUnique.good) :
    Tendsto (fun n ↦ unmarked n x) atTop
      (𝓝 (fun i ↦ ∑ j ∈ Finset.range (i+1), x j)) := by
  apply tendsto_pi_nhds.mpr
  intro i
  have h := (depth_limit hx i).const_mul 2
  rw [arrival, mul_div_cancel₀ _ two_ne_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop i] with n hn
  have he : unmarked n x = sorted n (fun j ↦ 2 * depth n j.val x) := by
    unfold unmarked scaled
    congr 1
    funext j
    rw [← clock_eq, depth, radius]
    ring
  have hm : Monotone (fun j : Fin n ↦ 2 * depth n j.val x) :=
    fun a b h ↦ mul_le_mul_of_nonneg_left (depth_mono hx h b.isLt) two_pos.le
  rw [he, sorted, dite_eq_left hn, Tuple.sort_eq_refl_iff_monotone.mpr hm]
  rfl

theorem unmarked_law (hn : 0 < n) :
    stdExpSpace.map (unmarked n) = (product n (1 / (n : ℝ))).map (scaled n) := by
  have hm : Measurable (fun x : ℕ → ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have ha := (scaled_measurable n).comp (arrivals_measurable n (1 / (n : ℝ)))
  change stdExpSpace.map ((scaled n ∘ arrivals n (1 / (n : ℝ))) ∘ (fun x i ↦ x i.val)) = _
  rw [← Measure.map_map ha hm, Twopiece4GedPathLaw.prefix_law]
  ext A hA
  rw [Measure.map_apply ha hA, Measure.map_apply (scaled_measurable n) hA]
  rw [← lintegral_indicator_one (ha hA), ← lintegral_indicator_one (scaled_measurable n hA)]
  apply arrivals_lintegral n (by positivity : 0 < 1 / (n : ℝ))
    ((scaled n ⁻¹' A).indicator (1 : (Fin n → ℝ) → ℝ≥0∞))
    (measurable_const.indicator (scaled_measurable n hA))
  intro σ x
  have he : scaled n (x ∘ σ) = scaled n x :=
    sorted_perm σ (fun i ↦ n * (1 - exp (-x i / n)))
  have hmem : x ∘ σ ∈ scaled n ⁻¹' A ↔ x ∈ scaled n ⁻¹' A := by
    change scaled n (x ∘ σ) ∈ A ↔ scaled n x ∈ A
    rw [he]
  by_cases hx : x ∈ scaled n ⁻¹' A
  · rw [indicator_of_mem (hmem.mpr hx), indicator_of_mem hx]
    rfl
  · rw [indicator_of_notMem (hmem.not.mpr hx), indicator_of_notMem hx]

noncomputable def logClock (b : Bool) (n : ℕ) (x : ℝ) :=
  -(n : ℝ) * log (if b then 1-x else x)

theorem clock_law (b : Bool) (hn : 0 < n) :
    (uniformLaw 0 1).map (logClock b n) = expMeasure (1 / (n : ℝ)) := by
  have h : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  unfold logClock
  cases b
  · simpa using oneSide_mark_law zero_lt_one h
  · simpa using reflected_mark_law zero_lt_one h

noncomputable def marked (b : Bool) (n : ℕ) (w : Path) :=
  sorted n (fun j ↦ GedMoving.mark w b n j.val)

theorem marked_measurable (b : Bool) (n : ℕ) : Measurable (marked b n) := by
  apply (sorted_measurable n).comp
  apply Measurable.of_eval
  intro i
  unfold GedMoving.mark
  apply Measurable.ite (measurableSet_eq_fun
    ((measurable_pi_apply i.val).comp measurable_fst) measurable_const) <;>
    unfold depth radius clock <;> fun_prop

noncomputable def stat (b : Bool) (n : ℕ) (y : Fin n → ℝ) :=
  sorted n (fun i ↦ n * (if b then y i else 1 - y i))

theorem stat_measurable (b : Bool) (n : ℕ) : Measurable (stat b n) := by
  apply (sorted_measurable n).comp
  cases b <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop

theorem stat_eq (b : Bool) (n : ℕ) :
    stat b n ∘ obs (1/2) (1/2) n = marked b n := by
  funext w
  unfold Function.comp stat marked
  congr 1
  funext i
  unfold GedMoving.mark obs depth
  cases b <;> cases w.1 i.val <;> simp <;> ring

theorem finite_law (b : Bool) (hn : 0 < n) :
    law.map (marked b n) = stdExpSpace.map (unmarked n) := by
  let _ := uniformLaw_probability zero_lt_one
  let P := Measure.infinitePi (fun _ : ℕ ↦ uniformLaw 0 1)
  let s : IIDSample P (uniformLaw 0 1) :=
    ⟨fun i x ↦ x i, iIndepFun_infinitePi (X := fun _ ↦ id) (fun _ ↦ measurable_id),
      fun i ↦ (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ uniformLaw 0 1) i).hasLaw⟩
  let s' : IIDSample P (uniformLaw (1/2-1/2) (1/2+1/2)) :=
    ⟨s.obs,s.independent, fun i ↦ by norm_num; exact s.law i⟩
  have hs := iid_law (by norm_num : (0 : ℝ) < 1/2) s' hn (stat_measurable b n)
    (fun σ y ↦ sorted_perm σ (fun i ↦ n * (if b then y i else 1 - y i)))
  rw [← stat_eq, ← hs, unmarked_law hn]
  let f := logClock b n
  have hf : Measurable f := by
    unfold f logClock
    cases b <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  let g (x : ℕ → ℝ) (i : Fin n) := f (x i.val)
  have hg : Measurable g := Measurable.of_eval fun i ↦ hf.comp (measurable_pi_apply i.val)
  have hi : iIndepFun (fun i : Fin n ↦ fun x ↦ g x i) P :=
    (s.independent.precomp (Fin.val_injective (n := n))).comp (fun _ ↦ f) (fun _ ↦ hf)
  have hl (i : Fin n) : P.map (fun x ↦ g x i) = expMeasure (1 / (n : ℝ)) := by
    change P.map (f ∘ s.obs i.val) = _
    rw [← AEMeasurable.map_map_of_aemeasurable hf.aemeasurable (s.law i).aemeasurable,
      (s.law i).map_eq, clock_law b hn]
  have hm : P.map g = product n (1 / (n : ℝ)) := by
    have h := (iIndepFun_iff_map_fun_eq_pi_map (fun i : Fin n ↦
      (hf.comp (measurable_pi_apply i.val)).aemeasurable)).mp hi
    change P.map g = Measure.pi (fun i : Fin n ↦ P.map (fun x ↦ g x i)) at h
    simpa only [hl, product] using h
  rw [← hm, Measure.map_map (scaled_measurable n) hg]
  apply Measure.map_congr
  have hpos : ∀ᵐ x ∂P, ∀ i, x i ∈ Ioo (0 : ℝ) 1 := ae_all_iff.mpr fun i ↦
    (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ uniformLaw 0 1) i).quasiMeasurePreserving.ae
      (uniform_on_support zero_lt_one)
  filter_upwards [hpos] with x hx
  change stat b n (fun i ↦ x i.val) = scaled n (g x)
  unfold stat scaled
  congr 1
  funext i
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he : -g x i / n = log (if b then 1 - x i.val else x i.val) := by
    unfold g f logClock
    field_simp
  rw [he]
  cases b
  · simp [exp_log (hx i.val).1]
  · simp [exp_log (sub_pos.mpr (hx i.val).2)]

/-- Each sign subrace has the law of partial sums of iid standard exponentials. -/
theorem preserving (b : Bool) :
    MeasurePreserving (fun w i ↦ BhattDepth.arrival w.2 (BhattSigns.idx w.1 b i))
      BhattRace.law (stdExpSpace.map (fun x i ↦ ∑ j ∈ Finset.range (i+1), x j)) := by
  let y (x : ℕ → ℝ) (i : ℕ) := ∑ j ∈ Finset.range (i+1), x j
  have hy : Measurable y := Measurable.of_eval fun i ↦
    Finset.measurable_fun_sum _ fun j _ ↦ measurable_pi_apply j
  have hm := tendstoInDistribution_of_ae_tendsto
    (fun n ↦ (marked_measurable b n).aemeasurable)
    (measurable_thinned b).aemeasurable (good_ae.mono fun _ hw ↦ marked_limit b hw)
  have hu := tendstoInDistribution_of_ae_tendsto
    (fun n ↦ (unmarked_measurable n).aemeasurable) hy.aemeasurable
    ((LeftEMGEdgeUnique.good_ae LeftEMGEdgeWindow.gap_upper_ae).mono fun _ hw ↦ unmarked_limit hw)
  refine ⟨measurable_thinned b, ?_⟩
  have he := tendsto_nhds_unique_of_eventuallyEq hm.tendsto hu.tendsto
    (by filter_upwards [eventually_gt_atTop 0] with n hn; exact Subtype.ext (finite_law b hn))
  exact congrArg Subtype.val he

end Asymptotics.SgedThin
