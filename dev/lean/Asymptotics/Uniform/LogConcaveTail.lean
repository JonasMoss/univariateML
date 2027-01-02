module

public import Asymptotics.Uniform.MonotoneRatio
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
import Mathlib.MeasureTheory.Group.LIntegral
import Mathlib.MeasureTheory.Measure.Haar.Unique
import Mathlib.MeasureTheory.Measure.WithDensity
public import TauCeti.Analysis.Convex.LogConcave
import Mathlib.Tactic

set_option linter.style.header false

/-! # The tail of a log-concave function on the line

For a log-concave `g : ℝ → [0, ∞]` and any `t`, the part of the integral where
`g < t sup g` is at most the fraction `t` of the whole:
`∫_{g < t sup g} g ≤ t ∫ g`. So if `V` has density proportional to `g`, then
`-log (g V / sup g)` is stochastically below a unit exponential.

The proof is a translation. If `a ≤ b` and `0 ≤ x`, then `g a * g (b + x) ≤ g b * g (a + x)`.
So beyond a point `b ≥ a` with `g b < s` the function is at most `s / g a` times its own
translate that starts at `a`.

Log-concavity is `TauCeti.LogConcave`. It allows the value `0`, which is `-∞` for the logarithm,
and needs neither continuity nor measurability, which follows.

## Deviations

None. Integrability is not assumed. If `g` is not integrable the bound is trivial, and if it
is integrable and unbounded then it vanishes almost everywhere.
-/

public section

open Set MeasureTheory
open scoped ENNReal Pointwise

namespace Asymptotics.Uniform.LogConcaveTail

open TauCeti

variable {g : ℝ → ℝ≥0∞}

/-- Log-concave functions on the line are measurable. -/
theorem measurable (hg : LogConcave g) : Measurable g :=
  measurable_of_Ioi fun r ↦ (hg.convex_gt r).ordConnected.measurableSet

/-- The supremum is attained along the rationals if the support contains `0` and another
rational. Otherwise the function may live on a single irrational point. -/
theorem iSup_le_iSup_rat (hg : LogConcave g) {q : ℚ} (hq : q ≠ 0) (h0 : g 0 ≠ 0)
    (hgq : g q ≠ 0) : ⨆ x, g x ≤ ⨆ r : ℚ, g r := by
  refine iSup_le fun u ↦ le_of_forall_lt fun c hc ↦ ?_
  obtain ⟨d, hcd, hdu⟩ := exists_between hc
  -- A second point where `g` is above `c`.
  obtain ⟨v, hvu, hv⟩ : ∃ v ≠ u, c < g v := by
    obtain ⟨v, hvu, hv⟩ : ∃ v ≠ u, g v ≠ 0 := by
      by_cases hu : u = 0
      · exact ⟨q, by simpa [hu] using hq, hgq⟩
      · exact ⟨0, Ne.symm hu, h0⟩
    obtain ⟨e, he0, hev⟩ := exists_between (pos_iff_ne_zero.mpr hv)
    have hd0 : 0 < d.toReal := ENNReal.toReal_pos (bot_le.trans_lt hcd).ne' (ne_top_of_lt hdu)
    have hep : 0 < e.toReal := ENNReal.toReal_pos he0.ne' (ne_top_of_lt hev)
    have ht : Filter.Tendsto (fun ε : ℝ ↦ d.toReal ^ (1 - ε) * e.toReal ^ ε)
        (nhdsWithin 0 (Ioi 0)) (nhds d.toReal) := by
      have hcont : Continuous fun ε : ℝ ↦ d.toReal ^ (1 - ε) * e.toReal ^ ε :=
        ((Real.continuous_const_rpow hd0.ne').comp (continuous_const.sub continuous_id)).mul
          (Real.continuous_const_rpow hep.ne')
      simpa using (hcont.tendsto 0).mono_left nhdsWithin_le_nhds
    have hlt : c.toReal < d.toReal := ENNReal.toReal_strict_mono (ne_top_of_lt hdu) hcd
    obtain ⟨ε, hε, hε0, hε1⟩ := ((ht.eventually_const_lt hlt).and
      (Ioo_mem_nhdsGT one_pos)).exists
    refine ⟨(1 - ε) • u + ε • v, fun h ↦ hvu ?_, ?_⟩
    · have : ε * (v - u) = 0 := by simp only [smul_eq_mul] at h; linarith
      exact sub_eq_zero.mp ((mul_eq_zero.mp this).resolve_left hε0.ne')
    · calc c = ENNReal.ofReal c.toReal := (ENNReal.ofReal_toReal (ne_top_of_lt hcd)).symm
        _ < ENNReal.ofReal (d.toReal ^ (1 - ε) * e.toReal ^ ε) :=
          (ENNReal.ofReal_lt_ofReal_iff (by positivity)).mpr hε
        _ = d ^ (1 - ε) * e ^ ε := by
          rw [ENNReal.ofReal_mul (by positivity), ← ENNReal.ofReal_rpow_of_pos hd0,
            ← ENNReal.ofReal_rpow_of_pos hep, ENNReal.ofReal_toReal (ne_top_of_lt hdu),
            ENNReal.ofReal_toReal (ne_top_of_lt hev)]
        _ ≤ g u ^ (1 - ε) * g v ^ ε := by gcongr
        _ ≤ _ := hg.rpow_mul_rpow_le (sub_nonneg.mpr hε1.le) hε0.le (by ring)
  have ho := (hg.convex_gt c).ordConnected
  rcases lt_or_gt_of_ne hvu with h | h
  · obtain ⟨r, h1, h2⟩ := exists_rat_btwn h
    exact lt_iSup_iff.mpr ⟨r, ho.out hv hc ⟨h1.le, h2.le⟩⟩
  · obtain ⟨r, h1, h2⟩ := exists_rat_btwn h
    exact lt_iSup_iff.mpr ⟨r, ho.out hc hv ⟨h1.le, h2.le⟩⟩

/-- Increments of the logarithm decrease. -/
theorem four_point (hg : LogConcave g) {a b x : ℝ} (hab : a ≤ b) (hx : 0 ≤ x) :
    g a * g (b + x) ≤ g b * g (a + x) := by
  rcases (by linarith : a ≤ b + x).eq_or_lt with h | h
  · obtain rfl : a = b := by linarith
    obtain rfl : x = 0 := by linarith
    exact le_rfl
  have hl : 0 < b + x - a := sub_pos.mpr h
  have h1 : 0 ≤ x / (b + x - a) := div_nonneg hx hl.le
  have h2 : 0 ≤ (b - a) / (b + x - a) := div_nonneg (sub_nonneg.mpr hab) hl.le
  have hs : x / (b + x - a) + (b - a) / (b + x - a) = 1 := by field_simp; ring
  have e1 : (x / (b + x - a)) • a + ((b - a) / (b + x - a)) • (b + x) = b := by
    simp only [smul_eq_mul]; field_simp; ring
  have e2 : ((b - a) / (b + x - a)) • a + (x / (b + x - a)) • (b + x) = a + x := by
    simp only [smul_eq_mul]; field_simp; ring
  have i1 := hg.rpow_mul_rpow_le (x := a) (y := b + x) h1 h2 hs
  have hs' := (add_comm _ _).trans hs
  have i2 := hg.rpow_mul_rpow_le (x := a) (y := b + x) h2 h1 hs'
  rw [e1] at i1
  rw [e2] at i2
  refine le_trans (le_of_eq ?_) (mul_le_mul' i1 i2)
  rw [mul_mul_mul_comm, ← ENNReal.rpow_add_of_nonneg _ _ h1 h2,
    ← ENNReal.rpow_add_of_nonneg _ _ h2 h1, hs, hs', ENNReal.rpow_one, ENNReal.rpow_one]

/-- The right tail. -/
private theorem right_tail (hg : LogConcave g) (a : ℝ) (s : ℝ≥0∞) :
    g a * ∫⁻ x in {x | g x < s} ∩ Ici a, g x ≤ s * ∫⁻ x in Ici a, g x := by
  have hm := measurable hg
  let ρ : Measure ℝ := g a • volume.withDensity g
  have hρ (A : Set ℝ) : ρ A = g a * ∫⁻ x in A, g x := by
    rw [smul_apply, withDensity_apply', smul_eq_mul]
  rw [← hρ]
  have hsub : {x | g x < s} ∩ Ici a ⊆ id ⁻¹' ⋃ r : {r // a ≤ r ∧ g r < s}, Ici (r : ℝ) :=
    fun x hx ↦ mem_iUnion.mpr ⟨⟨x, hx.2, hx.1⟩, le_rfl⟩
  refine (measure_mono hsub).trans (measure_preimage_iUnion_upper_le id
    (fun r ↦ IsUpperSet.Ici _) fun r ↦ ?_)
  obtain ⟨r, har, hr⟩ := r
  have hm' : Measurable fun x ↦ (Ici a).indicator g (x + (a - r)) :=
    (hm.indicator measurableSet_Ici).comp (measurable_id.add_const _)
  rw [preimage_id, hρ, ← lintegral_indicator measurableSet_Ici,
    ← lintegral_indicator measurableSet_Ici,
    ← lintegral_add_right_eq_self (fun x ↦ (Ici a).indicator g x) (a - r),
    ← lintegral_const_mul _ (hm.indicator measurableSet_Ici), ← lintegral_const_mul _ hm']
  refine lintegral_mono fun y ↦ ?_
  by_cases hy : r ≤ y
  · have hy' : a ≤ y + (a - r) := by linarith
    simp only [indicator_of_mem (show y ∈ Ici r from hy),
      indicator_of_mem (show y + (a - r) ∈ Ici a from hy')]
    have h4 := four_point hg har (sub_nonneg.mpr hy)
    rw [add_sub_cancel, show a + (y - r) = y + (a - r) by ring] at h4
    exact h4.trans (mul_le_mul_left hr.le _)
  · simp [indicator_of_notMem (show y ∉ Ici r from hy)]

/-- For a log-concave `g` on the line, every value `g a` times the integral of `g` over
`{g < s}` is at most `s` times the whole integral. -/
theorem mul_setLIntegral_lt_le (hg : LogConcave g) (a : ℝ) (s : ℝ≥0∞) :
    g a * ∫⁻ x in {x | g x < s}, g x ≤ s * ∫⁻ x, g x := by
  have hr := right_tail hg a s
  have hl := right_tail (hg.comp_linearMap (-LinearMap.id)) (-a) s
  have hneg (A : Set ℝ) (hA : MeasurableSet A) :
      ∫⁻ x in -A, g (-x) = ∫⁻ x in A, g x := by
    rw [← lintegral_indicator hA.neg, ← lintegral_indicator hA,
      ← lintegral_neg_eq_self (fun x ↦ A.indicator g x)]
    rfl
  have hms : MeasurableSet {x | g x < s} := measurable hg measurableSet_Iio
  have e1 := hneg ({x | g x < s} ∩ Iic a) (hms.inter measurableSet_Iic)
  have e2 := hneg (Iic a) measurableSet_Iic
  have s1 : -({x | g x < s} ∩ Iic a) = {x | g (-x) < s} ∩ Ici (-a) := by
    ext x; simp
  have s2 : -(Iic a) = Ici (-a) := by ext x; simp
  rw [s1] at e1
  rw [s2] at e2
  simp only [Function.comp_apply, LinearMap.neg_apply, LinearMap.id_apply, neg_neg] at hl
  rw [e1, e2] at hl
  calc g a * ∫⁻ x in {x | g x < s}, g x
      ≤ g a * ((∫⁻ x in {x | g x < s} ∩ Iic a, g x) + ∫⁻ x in {x | g x < s} ∩ Ici a, g x) := by
        gcongr
        refine (lintegral_mono_set fun x hx ↦ ?_).trans (lintegral_union_le _ _ _)
        exact (le_total x a).imp (fun h ↦ ⟨hx, h⟩) fun h ↦ ⟨hx, h⟩
    _ ≤ s * (∫⁻ x in Iic a, g x) + s * ∫⁻ x in Ici a, g x := by
        rw [mul_add]; exact add_le_add hl hr
    _ = s * ∫⁻ x, g x := by
        rw [setLIntegral_congr Ioi_ae_eq_Ici.symm, ← mul_add, ← compl_Iic,
          lintegral_add_compl _ measurableSet_Iic]

/-- **The tail of a log-concave function.** The part of the integral where `g` is below
the fraction `t` of its supremum is at most the fraction `t` of the integral. -/
theorem setLIntegral_lt_mul_iSup_le (hg : LogConcave g) (t : ℝ≥0∞) :
    ∫⁻ x in {x | g x < t * ⨆ a, g a}, g x ≤ t * ∫⁻ x, g x := by
  have h (s : ℝ≥0∞) : (⨆ a, g a) * ∫⁻ x in {x | g x < s}, g x ≤ s * ∫⁻ x, g x := by
    rw [ENNReal.iSup_mul]
    exact iSup_le fun a ↦ mul_setLIntegral_lt_le hg a s
  rcases eq_or_ne t 0 with rfl | ht
  · simp
  rcases eq_or_ne (⨆ a, g a) 0 with h0 | h0
  · simp [h0]
  rcases eq_or_ne (⨆ a, g a) ∞ with h1 | h1
  · rcases eq_or_ne (∫⁻ x, g x) ∞ with hi | hi
    · simp [hi, ENNReal.mul_top ht]
    have hz (n : ℕ) : ∫⁻ x in {x | g x < n}, g x = 0 := by
      by_contra hn
      have := h n
      rw [h1, ENNReal.top_mul hn] at this
      exact (ENNReal.mul_lt_top (ENNReal.natCast_lt_top n) hi.lt_top).not_ge this
    have hu : {x | g x < t * ⨆ a, g a} ⊆ ⋃ n : ℕ, {x | g x < n} := fun x hx ↦
      mem_iUnion.mpr (ENNReal.exists_nat_gt (ne_top_of_lt hx))
    refine (lintegral_mono_set hu).trans ((lintegral_iUnion_le _ _).trans ?_)
    simp [hz]
  · refine (ENNReal.mul_le_mul_iff_right h0 h1).mp ((h _).trans_eq ?_)
    ring

end Asymptotics.Uniform.LogConcaveTail

end
