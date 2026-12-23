module

public import Asymptotics.Families.FKMLWindows
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

/-!
# FKML power-edge normalization

On either side, let t be the shape at this end and r the opposite shape.
Measure distances in units of σ/t. The quantile representation gives a
power tail with coefficient one and a quantitative uniform approximation
of all marks with bounded scaled probability.

## Deviations
This is a marginal statement for a uniform input probability. Independence
of a second tail and convergence of the likelihood are separate questions.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology

namespace Asymptotics.FKMLFractional
open FKMLWindows

/-- Oriented inward distance in units of σ/t. -/
def gap (t r p : ℝ) : ℝ := p ^ t + t * opposite r p

/-- Law of the normalized distance for a uniform quantile input. -/
def gapLaw (t r : ℝ) : Measure ℝ :=
  Measure.map (gap t r) (volume.restrict (Ioo 0 1))

theorem measurable_gap (t r : ℝ) : Measurable (gap t r) := by
  unfold gap opposite
  by_cases h : r = 0
  · simp only [ite_eq_left h]
    fun_prop
  · simp only [ite_eq_right h]
    fun_prop

instance gapLaw_probability (t r : ℝ) : IsProbabilityMeasure (gapLaw t r) where
  measure_univ := by
    rw [gapLaw, Measure.map_apply (measurable_gap t r) MeasurableSet.univ,
      preimage_univ, Measure.restrict_apply_univ, Real.volume_Ioo]
    simp

variable {t r p : ℝ}

theorem power_le_gap (ht : 0 < t) (hr : r ∈ Icc (-1) 1) (hp : p ∈ Ico 0 1) :
    p ^ t ≤ gap t r p := by
  have ho := (opposite_bounds hr.1 hr.2 hp.1 hp.2).1
  exact le_add_of_nonneg_right (mul_nonneg ht.le (hp.1.trans ho))

theorem gap_le_power_add (ht : 0 < t) (hr : r ∈ Icc (-1) 1) (hp : p ∈ Icc 0 (1 / 2)) :
    gap t r p ≤ p ^ t + t * (2 * p) := by
  have hu := (opposite_bounds hr.1 hr.2 hp.1 (by linarith [hp.2])).2
  apply add_le_add le_rfl
  apply mul_le_mul_of_nonneg_left _ ht.le
  refine hu.trans ((div_le_iff₀ (by linarith [hp.2] : 0 < 1 - p)).mpr ?_)
  nlinarith [hp.1, hp.2]

theorem gap_pos_ae (ht : 0 < t) (hr : r ∈ Icc (-1) 1) :
    ∀ᵐ d ∂gapLaw t r, 0 < d := by
  rw [gapLaw, ae_map_iff (measurable_gap t r).aemeasurable measurableSet_Ioi]
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  exact (Real.rpow_pos_of_pos hp.1 t).trans_le (power_le_gap ht hr ⟨hp.1.le, hp.2⟩)

theorem gap_strictMonoOn (ht : 0 < t) (r : ℝ) : StrictMonoOn (gap t r) (Ioo 0 1) := by
  intro x hx y hy hxy
  unfold gap
  refine add_lt_add_of_lt_of_le (Real.rpow_lt_rpow hx.1.le hxy ht)
    (mul_le_mul_of_nonneg_left ?_ ht.le)
  have hyv := sub_pos.mpr hy.2
  have huv := sub_lt_sub_left hxy (1:ℝ)
  unfold opposite
  split
  · exact neg_le_neg (Real.log_le_log hyv huv.le)
  · next hr =>
      rcases lt_or_gt_of_ne hr with hn|hp
      · exact div_le_div_of_nonpos_of_le hn.le
          (sub_le_sub_left (by
            rw [Real.rpow_def_of_pos (hyv.trans huv), Real.rpow_def_of_pos hyv, Real.exp_le_exp]
            exact mul_le_mul_of_nonpos_right (Real.log_le_log hyv huv.le) hn.le) _)
      · exact div_le_div_of_nonneg_right
          (sub_le_sub_left (Real.rpow_le_rpow hyv.le huv.le hp.le) _) hp.le

theorem gapLaw_cdf (t r d : ℝ) :
    (gapLaw t r).real (Iic d) = volume.real (gap t r ⁻¹' Iic d ∩ Ioo 0 1) := by
  rw [gapLaw, measureReal_def, Measure.map_apply (measurable_gap t r) measurableSet_Iic,
    Measure.restrict_apply ((measurable_gap t r) measurableSet_Iic), measureReal_def]

theorem gap_cdf_eq (ht : 0 < t) (r : ℝ) (hp : p ∈ Ioo 0 1) :
    (gapLaw t r).real (Iic (gap t r p)) = p := by
  have he : gap t r ⁻¹' Iic (gap t r p) ∩ Ioo 0 1 = Ioc 0 p := by
    ext x
    constructor
    · rintro ⟨hx,hx'⟩
      exact ⟨hx'.1, ((gap_strictMonoOn ht r).le_iff_le hx' hp).mp hx⟩
    · rintro ⟨hx,hxp⟩
      have hx' : x ∈ Ioo (0:ℝ) 1 := ⟨hx,hxp.trans_lt hp.2⟩
      exact ⟨((gap_strictMonoOn ht r).le_iff_le hx' hp).mpr hxp,hx'⟩
  rw [gapLaw_cdf, he, Real.volume_real_Ioc, sub_zero, max_eq_left hp.1.le]

theorem gap_cdf_le (ht : 0 < t) (hr : r ∈ Icc (-1) 1) {d : ℝ} (hd : 0 ≤ d) :
    (gapLaw t r).real (Iic d) ≤ d ^ (1 / t) := by
  have hs : gap t r ⁻¹' Iic d ∩ Ioo 0 1 ⊆ Ioc 0 (d ^ (1 / t)) := by
    rintro p ⟨hx, hp⟩
    refine ⟨hp.1, ?_⟩
    have h := (power_le_gap ht hr ⟨hp.1.le, hp.2⟩).trans (show gap t r p ≤ d from hx)
    rw [one_div]
    exact (Real.rpow_rpow_inv hp.1.le ht.ne').symm.le.trans
      (Real.rpow_le_rpow (Real.rpow_nonneg hp.1.le t) h (inv_nonneg.mpr ht.le))
  rw [gapLaw_cdf]
  simpa only [Real.volume_real_Ioc, sub_zero, max_eq_left (Real.rpow_nonneg hd _)]
    using measureReal_mono (μ := volume) hs (by simp [Real.volume_Ioc])

theorem gap_tail (ht : t ∈ Ioo 0 1) (hr : r ∈ Icc (-1) 1) :
    Tendsto (fun d : ℝ ↦ (gapLaw t r).real (Iic d) / d ^ (1/t)) (𝓝[>] 0) (𝓝 1) := by
  have ha : 1 < 1 / t := (one_lt_div ht.1).mpr ht.2
  have hpow (x : ℝ) (hx : 0 < x) : Tendsto (fun d : ℝ ↦ d ^ x) (𝓝[>] 0) (𝓝 0) := by
    have h : Tendsto (fun d : ℝ ↦ d) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    simpa [Real.zero_rpow hx.ne'] using (h.rpow_const (Or.inr hx.le))
  apply tendsto_order.mpr
  constructor
  · intro b hb
    obtain ⟨c,hbc,hc⟩ := exists_between (max_lt hb zero_lt_one)
    have hcp : 0 < c := (le_max_right b 0).trans_lt hbc
    have hct : c ^ t < 1 := Real.rpow_lt_one hcp.le hc ht.1
    have hsmall := (hpow (1/t-1) (by linarith)).const_mul (t*2)
    rw [mul_zero] at hsmall
    filter_upwards [self_mem_nhdsWithin,
      (hpow (1/t) (by linarith)).eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1/2)),
      hsmall.eventually (gt_mem_nhds (sub_pos.mpr hct))] with d hd hd' hcorr
    change 0 < d at hd
    have hd0 := Real.rpow_pos_of_pos hd (1/t)
    have hc' := mul_le_of_le_one_left hd0.le hc.le
    have hm := hc'.trans hd'.le
    have hc0 := mul_pos hcp hd0
    have hs : gap t r (c * d ^ (1/t)) ≤ d := by
      refine (gap_le_power_add ht.1 hr ⟨hc0.le, hm⟩).trans ?_
      refine (add_le_add le_rfl (mul_le_mul_of_nonneg_left
        (mul_le_mul_of_nonneg_left hc' (by norm_num : (0:ℝ) ≤ 2)) ht.1.le)).trans ?_
      rw [Real.mul_rpow hcp.le hd0.le, one_div, Real.rpow_inv_rpow hd.le ht.1.ne']
      rw [Real.rpow_sub hd, Real.rpow_one, ← mul_div_assoc, div_lt_iff₀ hd, one_div] at hcorr
      linarith
    have hvol := measureReal_mono (μ := gapLaw t r) (Iic_subset_Iic.mpr hs)
    rw [gap_cdf_eq ht.1 r ⟨hc0, by linarith⟩] at hvol
    rw [lt_div_iff₀ hd0]
    exact (mul_lt_mul_of_pos_right ((le_max_left b 0).trans_lt hbc) hd0).trans_le hvol
  · intro b hb
    filter_upwards [self_mem_nhdsWithin] with d hd
    change 0 < d at hd
    rw [div_lt_iff₀ (Real.rpow_pos_of_pos hd _)]
    exact (gap_cdf_le ht.1 hr hd.le).trans_lt
      (lt_mul_of_one_lt_left (Real.rpow_pos_of_pos hd _) hb)

theorem gap_continuousAt (t r : ℝ) (hp : p ∈ Ioo 0 1) :
    ContinuousAt (gap t r) p := by
  have hv : 1 - p ≠ 0 := (sub_pos.mpr hp.2).ne'
  have hp0 := hp.1.ne'
  unfold gap opposite
  by_cases h : r = 0
  · simp only [ite_eq_left h]
    fun_prop (disch := aesop)
  · simp only [ite_eq_right h]
    fun_prop (disch := aesop)

/-- Convert a strict physical threshold to a uniform probability threshold. -/
theorem gap_lt_iff (ht : 0 < t) (r : ℝ) (hp : p ∈ Ioo 0 1) (d : ℝ) :
    gap t r p < d ↔ p < (gapLaw t r).real (Iic d) := by
  constructor
  · intro hd
    have hh : Tendsto (gap t r) (𝓝[>] p) (𝓝 (gap t r p)) :=
      (gap_continuousAt t r hp).continuousWithinAt
    obtain ⟨q,hq,hq1,hq2⟩ := ((hh.eventually (gt_mem_nhds hd)).and
      (eventually_mem_nhdsWithin.and
        ((gt_mem_nhds hp.2).filter_mono nhdsWithin_le_nhds))).exists
    change p < q at hq1
    have hh' := measureReal_mono (μ := gapLaw t r) (Iic_subset_Iic.mpr hq.le)
    rw [gap_cdf_eq ht r ⟨hp.1.trans hq1,hq2⟩] at hh'
    exact hq1.trans_le hh'
  · contrapose!
    intro hd
    have hh := measureReal_mono (μ := gapLaw t r) (Iic_subset_Iic.mpr hd)
    rw [gap_cdf_eq ht r hp] at hh
    exact hh

/-- Finite-sample error in the map from the scaled probability to a
normalized distance. The right hand side is independent of the other shape. -/
theorem scaled_gap_error (ht : 0 < t) (hr : r ∈ Icc (-1) 1) {n : ℕ} (hn : 0 < n)
    {M : ℝ} (hp : 0 ≤ p) (hm : (n : ℝ) * p ≤ M) (hM : 2 * M ≤ n) :
    (n : ℝ) ^ t * gap t r p - ((n : ℝ) * p) ^ t ∈
      Icc 0 ((2 * t * M) * (n : ℝ) ^ (t - 1)) := by
  have hn0 : (0 : ℝ) < n := by exact_mod_cast hn
  have hh : p ≤ 1/2 := by
    apply le_of_mul_le_mul_left _ hn0
    linarith
  rw [Real.mul_rpow hn0.le hp]
  refine ⟨sub_nonneg.mpr (mul_le_mul_of_nonneg_left
    (power_le_gap ht hr ⟨hp, by linarith⟩) (Real.rpow_nonneg hn0.le _)), ?_⟩
  have hpow := Real.rpow_pos_of_pos hn0 t
  rw [Real.rpow_sub hn0, Real.rpow_one]
  calc
    _ ≤ (n : ℝ) ^ t * (t * (2 * p)) := by
      have h := mul_le_mul_of_nonneg_left (gap_le_power_add ht hr ⟨hp, hh⟩) hpow.le
      rw [mul_add] at h
      linarith
    _ = (2 * t * (n * p)) * ((n : ℝ) ^ t / n) := by field_simp
    _ ≤ _ := mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left hm (by positivity)) (by positivity)

/-- All marks in a fixed scaled probability window have small errors
simultaneously. The opposite shape may move with the sample size. -/
theorem scaled_gap_window (ht : t ∈ Ioo 0 1) (M : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ r ∈ Icc (-1 : ℝ) 1, ∀ p : ℝ, 0 ≤ p → n * p ≤ M →
      |(n : ℝ) ^ t * gap t r p - ((n : ℝ) * p) ^ t| < ε := by
  have h := (subcontact ht.2).const_mul (2 * t * M)
  rw [mul_zero] at h
  filter_upwards [eventually_gt_atTop 0, (tendsto_natCast_atTop_atTop (R := ℝ)).eventually
    (eventually_ge_atTop (2*M)), h.eventually (gt_mem_nhds he)] with n hn hM hc
  intro r hr p hp hm
  obtain ⟨hl,hu⟩ := scaled_gap_error ht.1 hr hn hp hm hM
  rw [abs_of_nonneg hl]
  exact hu.trans_lt hc

end Asymptotics.FKMLFractional
