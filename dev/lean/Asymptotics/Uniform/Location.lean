module

public import Asymptotics.Uniform.Cutoff
public import Asymptotics.Uniform.LogConcaveTail
public import Mathlib.MeasureTheory.Constructions.Pi
public import Mathlib.MeasureTheory.Measure.WithDensity
import Mathlib.MeasureTheory.Group.LIntegral
import Mathlib.MeasureTheory.Measure.Haar.Unique
import Mathlib.Probability.Distributions.Gaussian.Real
import TauCeti.MeasureTheory.Measure.PiWithDensity
import Mathlib.Tactic

set_option linter.style.header false

/-! # Log-concave location models: a cutoff for every sample size

Let `x i = θ₀ + e i` be real observations whose errors have a known joint density, and let the
likelihood be log-concave in the location for almost every sample. Independent errors with
log-concave densities are enough. Then the likelihood ratio statistic `D` of the location satisfies
`P (D > c) ≤ exp (-c / 2)` at every sample size, so `2 log 20 = 5.99` is always valid.

* `location_tail_invariant`: the joint form, restricted to any shift-invariant event `C`, with
  the bound `exp (-c / 2) * P C`. This is the conditional statement given the configuration,
  the differences `x i - x j`, because events of the configuration are shift invariant.
* `location_tail_joint`: the unconditional joint form.
* `location_tail`: independent errors, whose log-concave densities may differ between observations.
* `location_tail_fiber`: the same for a submodel and a function of the location.
* `valid_two_log_twenty`: uniform validity at level `0.05`.

This is Theorem 7 of `dev/research/uniform-wilks/location.md` for `d = 1`.

## Proof

Lebesgue measure on the sample space is shift invariant, so an integral does not change if the
sample is first shifted by every `s` and the result averaged. Along a shift orbit the density of
the truth runs through the whole likelihood. On each orbit
`LogConcaveTail.setLIntegral_lt_mul_iSup_le` applies.
This replaces the conditional density of the written proof.

## Deviations

* Only `d = 1` is treated.
* The likelihood-ratio order between `D` and `χ²₂` is not proved, only the tail bound.
* The supremum runs over all real locations, and an undefined statistic counts as a rejection
  (see `Asymptotics.Uniform.lrStat`), so the bound also shows that the likelihood is almost
  surely bounded.
* `D` is not assumed or shown measurable. The bound holds for the outer measure of the event.
* The extension to scales through logarithms is not stated.
-/

public section

open Set MeasureTheory TauCeti
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.Location

variable {ι : Type*} [Fintype ι]

omit [Fintype ι] in
private theorem measurable_shift : Measurable fun p : (ι → ℝ) × ℝ ↦ fun i ↦ p.1 i + p.2 := by
  fun_prop

/-- Averaging over shifts leaves the integral unchanged. -/
private theorem lintegral_eq_orbits (i₀ : ι) {w : ℝ → ℝ≥0∞} (hw : Measurable w)
    (hw1 : ∫⁻ s, w s = 1) {h : (ι → ℝ) → ℝ≥0∞} (hh : Measurable h) :
    ∫⁻ x, h x = ∫⁻ x : ι → ℝ, w (x i₀) * ∫⁻ s : ℝ, h fun i ↦ x i + s := by
  have hhs : Measurable fun p : (ι → ℝ) × ℝ ↦ h fun i ↦ p.1 i + p.2 := hh.comp measurable_shift
  have m1 : Measurable (Function.uncurry fun (x : ι → ℝ) (s : ℝ) ↦
      w (x i₀) * h fun i ↦ x i + s) :=
    (hw.comp (by fun_prop : Measurable fun p : (ι → ℝ) × ℝ ↦ p.1 i₀)).mul hhs
  have m2 : Measurable (Function.uncurry fun (s : ℝ) (y : ι → ℝ) ↦ w (y i₀ - s) * h y) :=
    (hw.comp (by fun_prop : Measurable fun p : ℝ × (ι → ℝ) ↦ p.2 i₀ - p.1)).mul
      (hh.comp measurable_snd)
  symm
  calc ∫⁻ x : ι → ℝ, w (x i₀) * ∫⁻ s : ℝ, h (fun i ↦ x i + s)
      = ∫⁻ x : ι → ℝ, ∫⁻ s : ℝ, w (x i₀) * h fun i ↦ x i + s := by
        refine lintegral_congr fun x ↦ (lintegral_const_mul _ ?_).symm
        exact hhs.comp measurable_prodMk_left
    _ = ∫⁻ s : ℝ, ∫⁻ x : ι → ℝ, w (x i₀) * h fun i ↦ x i + s :=
        lintegral_lintegral_swap m1.aemeasurable
    _ = ∫⁻ s : ℝ, ∫⁻ y : ι → ℝ, w (y i₀ - s) * h y := by
        refine lintegral_congr fun s ↦ ?_
        rw [← lintegral_add_right_eq_self (fun y : ι → ℝ ↦ w (y i₀ - s) * h y) fun _ ↦ s]
        refine lintegral_congr fun x ↦ ?_
        simp only [Pi.add_apply, add_sub_cancel_right]
        rfl
    _ = ∫⁻ y : ι → ℝ, ∫⁻ s : ℝ, w (y i₀ - s) * h y :=
        lintegral_lintegral_swap m2.aemeasurable
    _ = ∫⁻ y, h y := by
        refine lintegral_congr fun y ↦ ?_
        have m3 : Measurable fun s ↦ w (y i₀ - s) := hw.comp (by fun_prop)
        rw [lintegral_mul_const _ m3,
          lintegral_sub_left_eq_self w (y i₀), hw1, one_mul]

private theorem gaussian_weight : Measurable (ProbabilityTheory.gaussianPDF 0 1) ∧
    ∫⁻ s, ProbabilityTheory.gaussianPDF 0 1 s = 1 :=
  ⟨ProbabilityTheory.measurable_gaussianPDF 0 1,
    ProbabilityTheory.lintegral_gaussianPDF_eq_one 0 one_ne_zero⟩

private theorem lintegral_le_of_orbits [Nonempty ι] {h k : (ι → ℝ) → ℝ≥0∞} (hh : Measurable h)
    (hk : Measurable k)
    (h' : ∀ᵐ x : ι → ℝ, ∫⁻ s : ℝ, h (fun i ↦ x i + s) ≤ ∫⁻ s : ℝ, k fun i ↦ x i + s) :
    ∫⁻ x, h x ≤ ∫⁻ x, k x := by
  obtain ⟨i₀⟩ := ‹Nonempty ι›
  rw [lintegral_eq_orbits i₀ gaussian_weight.1 gaussian_weight.2 hh,
    lintegral_eq_orbits i₀ gaussian_weight.1 gaussian_weight.2 hk]
  exact lintegral_mono_ae (h'.mono fun x hx ↦ mul_le_mul_right hx _)

/-- A null function vanishes along almost every orbit. -/
private theorem orbit_eq_zero [Nonempty ι] {h : (ι → ℝ) → ℝ≥0∞} (hh : Measurable h)
    (h0 : ∫⁻ x, h x = 0) : ∀ᵐ x : ι → ℝ, ∫⁻ s : ℝ, h (fun i ↦ x i + s) = 0 := by
  obtain ⟨i₀⟩ := ‹Nonempty ι›
  rw [lintegral_eq_orbits i₀ gaussian_weight.1 gaussian_weight.2 hh, lintegral_eq_zero_iff] at h0
  · filter_upwards [h0] with x hx
    exact (mul_eq_zero.mp hx).resolve_left
      (ProbabilityTheory.gaussianPDF_pos 0 one_ne_zero _).ne'
  · exact ((ProbabilityTheory.measurable_gaussianPDF 0 1).comp (measurable_pi_apply i₀)).mul
      (hh.comp measurable_shift).lintegral_prod_right'

variable {f : (ι → ℝ) → ℝ≥0∞}

private theorem logConcave_shift {g : ℝ → ℝ≥0∞} (hg : LogConcave g) (r : ℝ) :
    LogConcave fun s ↦ g (r + s) := by
  refine logConcave_def.mpr fun x y a b ha hb hab ↦ ?_
  refine (hg.rpow_mul_rpow_le (x := r + x) (y := r + y) ha hb hab).trans_eq (congrArg g ?_)
  simp only [smul_eq_mul]
  linear_combination r * hab

omit [Fintype ι] in
private theorem logConcave_orbit {x : ι → ℝ}
    (h : LogConcave fun s ↦ f fun i ↦ x i + s) (r : ℝ) :
    LogConcave fun s ↦ f fun i ↦ x i + r + s := by
  simpa only [add_assoc] using logConcave_shift h r

/-- Almost every orbit carries a log-concave likelihood or no mass. -/
private theorem orbit_cases [Nonempty ι] (hf : Measurable f)
    (hlc : ∀ᵐ x ∂volume.withDensity f, LogConcave fun s ↦ f fun i ↦ x i + s) :
    ∀ᵐ x : ι → ℝ, (LogConcave fun s ↦ f fun i ↦ x i + s) ∨
      ∫⁻ s : ℝ, f (fun i ↦ x i + s) = 0 := by
  let B := toMeasurable (volume.withDensity f) {x | ¬ LogConcave fun s ↦ f fun i ↦ x i + s}
  have hB : MeasurableSet B := measurableSet_toMeasurable _ _
  have h0 : ∫⁻ x, B.indicator f x = 0 := by
    rw [lintegral_indicator hB, ← withDensity_apply _ hB, measure_toMeasurable]
    exact hlc
  filter_upwards [orbit_eq_zero (hf.indicator hB) h0] with x hx
  refine or_iff_not_imp_left.mpr fun hn ↦ ?_
  rw [← hx]
  refine lintegral_congr fun s ↦ (indicator_of_mem (subset_toMeasurable _ _ ?_) f).symm
  intro h
  refine hn ?_
  simpa only [add_neg_cancel_right] using logConcave_orbit h (-s)

/-- The bound with the supremum over rational shifts, which makes the event measurable. -/
private theorem measure_rat_le [Nonempty ι] (hf : Measurable f)
    (hlc : ∀ᵐ x ∂volume.withDensity f, LogConcave fun s ↦ f fun i ↦ x i + s)
    {C : Set (ι → ℝ)} (hC : MeasurableSet C) (hinv : ∀ x ∈ C, ∀ s : ℝ, (fun i ↦ x i + s) ∈ C)
    (t : ℝ≥0∞) :
    volume.withDensity f ({x | f x < t * ⨆ q : ℚ, f fun i ↦ x i + q} ∩ C) ≤
      t * volume.withDensity f C := by
  have hE : MeasurableSet {x | f x < t * ⨆ q : ℚ, f fun i ↦ x i + q} :=
    measurableSet_lt hf ((Measurable.iSup fun q ↦ hf.comp (by fun_prop)).const_mul t)
  rw [withDensity_apply _ (hE.inter hC), withDensity_apply _ hC,
    ← lintegral_indicator (hE.inter hC), ← lintegral_indicator hC,
    ← lintegral_const_mul _ (hf.indicator hC)]
  refine lintegral_le_of_orbits (hf.indicator (hE.inter hC)) ((hf.indicator hC).const_mul t) ?_
  filter_upwards [orbit_cases hf hlc] with x hx
  have hms : Measurable fun s : ℝ ↦ fun i ↦ x i + s := by fun_prop
  have hmC : Measurable fun s : ℝ ↦ C.indicator f fun i ↦ x i + s := (hf.indicator hC).comp hms
  rw [lintegral_const_mul _ hmC]
  by_cases hxC : x ∈ C
  · have hind (s : ℝ) : C.indicator f (fun i ↦ x i + s) = f fun i ↦ x i + s :=
      indicator_of_mem (hinv x hxC s) f
    simp only [hind]
    rcases hx with hx | hx
    · refine le_trans ?_ (LogConcaveTail.setLIntegral_lt_mul_iSup_le hx t)
      have hset : MeasurableSet {s : ℝ | f (fun i ↦ x i + s) < t * ⨆ u : ℝ, f fun i ↦ x i + u} :=
        LogConcaveTail.measurable hx measurableSet_Iio
      rw [← lintegral_indicator hset]
      refine lintegral_mono fun s ↦ ?_
      by_cases hs : (fun i ↦ x i + s) ∈ {x | f x < t * ⨆ q : ℚ, f fun i ↦ x i + q} ∩ C
      · have hle : ⨆ q : ℚ, f (fun i ↦ x i + s + q) ≤ ⨆ u : ℝ, f fun i ↦ x i + u :=
          iSup_le fun q ↦ by
            simpa only [add_assoc] using le_iSup (fun u : ℝ ↦ f fun i ↦ x i + u) (s + q)
        rw [indicator_of_mem hs, indicator_of_mem]
        exact lt_of_lt_of_le hs.1 (mul_le_mul_right hle t)
      · rw [indicator_of_notMem hs]
        exact bot_le
    · exact ((lintegral_mono fun s ↦ indicator_le_self _ f _).trans_eq hx).trans bot_le
  · refine le_trans (le_of_eq ?_) bot_le
    refine lintegral_eq_zero_of_ae_eq_zero ?_
    refine ae_of_all _ fun s ↦ indicator_of_notMem (fun hs ↦ hxC ?_) f
    simpa only [add_neg_cancel_right] using hinv _ hs.2 (-s)

/-- Almost surely the supremum along the orbit is attained along rational shifts. -/
private theorem ae_iSup_rat [Nonempty ι] (hf : Measurable f)
    (hlc : ∀ᵐ x ∂volume.withDensity f, LogConcave fun s ↦ f fun i ↦ x i + s) :
    ∀ᵐ x ∂volume.withDensity f,
      ⨆ s : ℝ, f (fun i ↦ x i + s) ≤ ⨆ q : ℚ, f fun i ↦ x i + q := by
  let N : Set (ι → ℝ) := {x | f x ≠ 0 ∧ ∀ q : ℚ, q ≠ 0 → f (fun i ↦ x i + q) = 0}
  have hz : MeasurableSet {x | f x = 0} := hf (measurableSet_singleton 0)
  have hN : MeasurableSet N := by
    change MeasurableSet ({x | f x = 0}ᶜ ∩ {x | ∀ q : ℚ, q ≠ 0 → f (fun i ↦ x i + q) = 0})
    refine hz.compl.inter ?_
    have he : {x : ι → ℝ | ∀ q : ℚ, q ≠ 0 → f (fun i ↦ x i + q) = 0} =
        ⋂ q : ℚ, ⋂ _ : q ≠ 0, (fun x : ι → ℝ ↦ fun i ↦ x i + (q : ℝ)) ⁻¹' {x | f x = 0} := by
      ext x; simp
    rw [he]
    exact .iInter fun q ↦ .iInter fun _ ↦ hz.preimage (by fun_prop)
  have hnull : volume.withDensity f N = 0 := by
    rw [withDensity_apply _ hN, ← lintegral_indicator hN, ← nonpos_iff_eq_zero]
    refine (lintegral_le_of_orbits (hf.indicator hN) measurable_zero ?_).trans_eq
      lintegral_zero
    filter_upwards [orbit_cases hf hlc] with x hx
    refine le_trans (le_of_eq ?_) bot_le
    rcases hx with hx | hx
    · have hsub : {s : ℝ | (fun i ↦ x i + s) ∈ N}.Subsingleton := by
        have key {s u : ℝ} (hs : (fun i ↦ x i + s) ∈ N) (hu : (fun i ↦ x i + u) ∈ N) :
            ¬ s < u := by
          intro hlt
          obtain ⟨q, hq1, hq2⟩ := exists_rat_btwn (sub_pos.mpr hlt)
          have hq0 : q ≠ 0 := by rintro rfl; simp at hq1
          refine (hx.convex_support.ordConnected.out hs.1 hu.1
            (show s + q ∈ Icc s u from ⟨by linarith, by linarith⟩)) ?_
          simpa only [add_assoc] using hs.2 q hq0
        exact fun s hs u hu ↦ le_antisymm (not_lt.mp (key hu hs)) (not_lt.mp (key hs hu))
      refine lintegral_eq_zero_of_ae_eq_zero ?_
      filter_upwards [compl_mem_ae_iff.mpr (hsub.measure_zero volume)] with s hs
      exact indicator_of_notMem (show (fun i ↦ x i + s) ∉ N from hs) f
    · refine le_antisymm (le_trans ?_ hx.le) bot_le
      exact lintegral_mono fun s ↦ indicator_le_self _ f _
  have hpos : ∀ᵐ x ∂volume.withDensity f, f x ≠ 0 :=
    (ae_withDensity_iff hf).mpr (ae_of_all _ fun _ h ↦ h)
  filter_upwards [hlc, hpos, compl_mem_ae_iff.mpr hnull] with x hx h0 hxN
  obtain ⟨q, hq, hfq⟩ : ∃ q : ℚ, q ≠ 0 ∧ f (fun i ↦ x i + q) ≠ 0 := by
    by_contra! h
    exact hxN ⟨h0, h⟩
  exact LogConcaveTail.iSup_le_iSup_rat hx hq (by simpa using h0) hfq

/-- The density of the truth is below `t` times the supremum along its orbit with probability
at most `t`, also on any shift-invariant event `C`. -/
theorem measure_lt_mul_iSup_le (hf : Measurable f)
    (hlc : ∀ᵐ x ∂volume.withDensity f, LogConcave fun s ↦ f fun i ↦ x i + s)
    {C : Set (ι → ℝ)} (hC : MeasurableSet C) (hinv : ∀ x ∈ C, ∀ s : ℝ, (fun i ↦ x i + s) ∈ C)
    (t : ℝ≥0∞) :
    volume.withDensity f ({x | f x < t * ⨆ s : ℝ, f fun i ↦ x i + s} ∩ C) ≤
      t * volume.withDensity f C := by
  rcases isEmpty_or_nonempty ι with h | h
  · rcases le_total 1 t with ht | ht
    · exact (measure_mono inter_subset_right).trans (le_mul_of_one_le_left bot_le ht)
    · have he : {x | f x < t * ⨆ s : ℝ, f fun i ↦ x i + s} = ∅ := by
        refine eq_empty_of_forall_notMem fun x hx ↦ ?_
        have hs : ⨆ s : ℝ, f (fun i ↦ x i + s) = f x :=
          (iSup_congr fun s ↦ congrArg f (Subsingleton.elim _ _)).trans iSup_const
        have hx' : f x < t * f x := by simpa only [mem_ofPred, hs] using hx
        exact hx'.not_ge (mul_le_of_le_one_left bot_le ht)
      simp [he]
  · refine (measure_mono_ae ?_).trans (measure_rat_le hf hlc hC hinv t)
    filter_upwards [ae_iSup_rat hf hlc] with x hx hxE
    exact ⟨lt_of_lt_of_le hxE.1 (mul_le_mul_right hx t), hxE.2⟩

/-- The likelihood ratio statistic of a real location, for observations with joint error
density `f`. -/
@[expose] noncomputable def locationStat (f : (ι → ℝ) → ℝ≥0∞) (θ₀ : ℝ) (x : ι → ℝ) : ℝ≥0∞ :=
  lrStat (fun θ : ℝ ↦ ENNReal.log (f fun i ↦ x i - θ)) univ {θ₀}

/-- **Theorem 7 for `d = 1`, given the configuration.** If the likelihood is log-concave in the
location for almost every sample, then on every shift-invariant event `C` the statistic exceeds
`c` with probability at most `exp (-c / 2) P(C)`, for every sample size and every truth. -/
theorem location_tail_invariant (hf : Measurable f) (h1 : ∫⁻ x, f x = 1) (θ₀ : ℝ)
    (hlc : ∀ᵐ x ∂volume.withDensity fun x : ι → ℝ ↦ f fun i ↦ x i - θ₀,
      LogConcave fun θ ↦ f fun i ↦ x i - θ)
    {C : Set (ι → ℝ)} (hC : MeasurableSet C) (hinv : ∀ x ∈ C, ∀ s : ℝ, (fun i ↦ x i + s) ∈ C)
    (c : ℝ≥0) :
    volume.withDensity (fun x : ι → ℝ ↦ f fun i ↦ x i - θ₀) ({x | c < locationStat f θ₀ x} ∩ C) ≤
      ENNReal.ofReal (Real.exp (-c / 2)) *
        volume.withDensity (fun x : ι → ℝ ↦ f fun i ↦ x i - θ₀) C := by
  set f₀ : (ι → ℝ) → ℝ≥0∞ := fun x ↦ f fun i ↦ x i - θ₀ with hf₀def
  have hf₀ : Measurable f₀ := hf.comp (by fun_prop)
  have h1' : ∫⁻ x, f₀ x = 1 := by
    rw [← h1, ← lintegral_sub_right_eq_self f fun _ : ι ↦ θ₀]
    rfl
  have hlc' : ∀ᵐ x ∂volume.withDensity f₀, LogConcave fun s ↦ f₀ fun i ↦ x i + s := by
    filter_upwards [hlc] with x hx
    have h2 := logConcave_shift (hx.comp_linearMap (-LinearMap.id)) (-θ₀)
    refine cast (congrArg LogConcave (funext fun s ↦ congrArg f (funext fun i ↦ ?_))) h2
    simp only [LinearMap.neg_apply, LinearMap.id_apply]
    ring
  refine (measure_mono_ae ?_).trans (measure_lt_mul_iSup_le hf₀ hlc' hC hinv _)
  have hpos : ∀ᵐ x ∂volume.withDensity f₀, f₀ x ≠ 0 :=
    (ae_withDensity_iff hf₀).mpr (ae_of_all _ fun _ h ↦ h)
  have hfin : ∀ᵐ x ∂volume.withDensity f₀, f₀ x ≠ ∞ :=
    (withDensity_absolutelyContinuous _ _).ae_le
      ((ae_lt_top hf₀ (by simp [h1'])).mono fun _ h ↦ h.ne)
  filter_upwards [hpos, hfin] with x h0 ht hx
  refine ⟨?_, hx.2⟩
  have hx1 := lt_lrStat_log_iff.mp (show c < locationStat f θ₀ x from hx.1)
  simp only [iSup_singleton, iSup_univ] at hx1
  have hx2 := (hx1.resolve_left ht).resolve_left h0
  have he : ⨆ θ : ℝ, f (fun i ↦ x i - θ) = ⨆ s : ℝ, f₀ fun i ↦ x i + s := by
    refine le_antisymm (iSup_le fun θ ↦ ?_) (iSup_le fun s ↦ ?_)
    · refine le_trans (le_of_eq (congrArg f (funext fun i ↦ ?_)))
        (le_iSup (fun s : ℝ ↦ f₀ fun i ↦ x i + s) (θ₀ - θ))
      ring
    · refine le_trans (le_of_eq (congrArg f (funext fun i ↦ ?_)))
        (le_iSup (fun θ : ℝ ↦ f fun i ↦ x i - θ) (θ₀ - s))
      ring
  rw [he] at hx2
  have hinvexp : ENNReal.ofReal (Real.exp (-c / 2)) =
      (ENNReal.ofReal (Real.exp (c / 2)))⁻¹ := by
    rw [← ENNReal.ofReal_inv_of_pos (Real.exp_pos _), ← Real.exp_neg, neg_div]
  rw [mem_ofPred, hinvexp, mul_comm, ← div_eq_mul_inv,
    ENNReal.lt_div_iff_mul_lt (.inl (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne')
      (.inl ENNReal.ofReal_ne_top), mul_comm]
  exact hx2

/-- **Theorem 7 for `d = 1`, joint densities.** -/
theorem location_tail_joint (hf : Measurable f) (h1 : ∫⁻ x, f x = 1) (θ₀ : ℝ)
    (hlc : ∀ᵐ x ∂volume.withDensity fun x : ι → ℝ ↦ f fun i ↦ x i - θ₀,
      LogConcave fun θ ↦ f fun i ↦ x i - θ) (c : ℝ≥0) :
    volume.withDensity (fun x : ι → ℝ ↦ f fun i ↦ x i - θ₀) {x | c < locationStat f θ₀ x} ≤
      ENNReal.ofReal (Real.exp (-c / 2)) := by
  have h := location_tail_invariant hf h1 θ₀ hlc MeasurableSet.univ (fun _ _ _ ↦ mem_univ _) c
  have hu : volume.withDensity (fun x : ι → ℝ ↦ f fun i ↦ x i - θ₀) univ = 1 := by
    rw [withDensity_apply _ MeasurableSet.univ, setLIntegral_univ, ← h1,
      ← lintegral_sub_right_eq_self f fun _ : ι ↦ θ₀]
    rfl
  rwa [inter_univ, hu, mul_one] at h

omit [Fintype ι] in
private theorem logConcave_prod (S : Finset ι) {F : ι → ℝ → ℝ≥0∞} (h : ∀ i, LogConcave (F i)) :
    LogConcave fun θ ↦ ∏ i ∈ S, F i θ := by
  classical
  induction S using Finset.induction_on with
  | empty => simpa using logConcave_const (E := ℝ) 1
  | insert i S hi ih =>
    simp only [Finset.prod_insert hi]
    exact (h i).mul ih

variable {g : ι → ℝ → ℝ≥0∞}

/-- **Theorem 7 for `d = 1`.** Independent observations `x i = θ₀ + e i`, where `e i` has the
log-concave density `g i`. The likelihood ratio statistic of the location exceeds `c` with
probability at most `exp (-c / 2)`, for every sample size and every truth `θ₀`. -/
theorem location_tail (hg : ∀ i, LogConcave (g i)) (h1 : ∀ i, ∫⁻ y, g i y = 1) (θ₀ : ℝ)
    (c : ℝ≥0) :
    Measure.pi (fun i ↦ volume.withDensity fun y ↦ g i (y - θ₀))
      {x | c < lrStat (fun θ : ℝ ↦ ENNReal.log (∏ i, g i (x i - θ))) univ {θ₀}} ≤
      ENNReal.ofReal (Real.exp (-c / 2)) := by
  have hm (i : ι) := LogConcaveTail.measurable (hg i)
  have hms (i : ι) : Measurable fun y ↦ g i (y - θ₀) := (hm i).comp (by fun_prop)
  have hp (i : ι) : IsProbabilityMeasure (volume.withDensity fun y ↦ g i (y - θ₀)) :=
    ⟨by rw [withDensity_apply _ MeasurableSet.univ, setLIntegral_univ,
      lintegral_sub_right_eq_self (g i), h1]⟩
  rw [TauCeti.pi_withDensity _ hms]
  refine location_tail_joint (f := fun x ↦ ∏ i, g i (x i))
    (Finset.measurable_prod _ fun i _ ↦ (hm i).comp (measurable_pi_apply i)) ?_ θ₀
    (ae_of_all _ fun x ↦ logConcave_prod _ fun i ↦ ?_) c
  · rw [volume_pi, TauCeti.lintegral_fintype_prod_eq_prod _ hm]
    simp [h1]
  · have h2 := (logConcave_shift (hg i) (x i)).comp_linearMap (-LinearMap.id)
    refine cast (congrArg LogConcave (funext fun s ↦ congrArg (g i) ?_)) h2
    simp only [LinearMap.neg_apply, LinearMap.id_apply]
    ring

/-- The bound survives restricting the location to a set that contains the truth, and passing
to a function of the location. -/
theorem location_tail_fiber {Φ : Type*} (φ : ℝ → Φ) (hg : ∀ i, LogConcave (g i))
    (h1 : ∀ i, ∫⁻ y, g i y = 1) {M : Set ℝ} {θ₀ : ℝ} (h₀ : θ₀ ∈ M) (c : ℝ≥0) :
    Measure.pi (fun i ↦ volume.withDensity fun y ↦ g i (y - θ₀))
      {x | c < lrStat (fun θ : ℝ ↦ ENNReal.log (∏ i, g i (x i - θ))) M
        {θ ∈ M | φ θ = φ θ₀}} ≤ ENNReal.ofReal (Real.exp (-c / 2)) :=
  (measure_mono fun _ hx ↦ mem_ofPred.mpr (lt_of_lt_of_le (mem_ofPred.mp hx)
    ((lrStat_fiber_le φ h₀).trans (lrStat_mono_model (subset_univ M))))).trans
    (location_tail hg h1 θ₀ c)

/-- **The cutoff 5.99.** For any sequence of log-concave error densities, which may change with
`n` and with the observation, `2 log 20` is uniformly valid at level `0.05` over all locations. -/
theorem valid_two_log_twenty (k : ℕ → ℕ) {g : ∀ n, Fin (k n) → ℝ → ℝ≥0∞}
    (hg : ∀ n i, LogConcave (g n i)) (h1 : ∀ n i, ∫⁻ y, g n i y = 1) :
    Valid (Θ := fun _ ↦ ℝ)
      (fun n θ₀ ↦ Measure.pi fun i ↦ volume.withDensity fun y ↦ g n i (y - θ₀))
      (fun n θ₀ x ↦ lrStat (fun θ : ℝ ↦ ENNReal.log (∏ i, g n i (x i - θ))) univ {θ₀})
      (ENNReal.ofReal (1 / 20)) (ENNReal.ofReal (2 * Real.log 20)) := by
  refine valid_of_forall_le fun n θ₀ ↦ ?_
  refine (location_tail (hg n) (h1 n) θ₀ (2 * Real.log 20).toNNReal).trans_eq ?_
  rw [Real.coe_toNNReal _ (by positivity), neg_div, mul_div_cancel_left₀ _ two_ne_zero,
    Real.exp_neg, Real.exp_log (by norm_num)]
  norm_num

end Asymptotics.Uniform.Location

end
