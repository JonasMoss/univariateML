module

public import Asymptotics.Families.LogConcavePopulation
public import TauCeti.Probability.Distributions.Exponential.Basic
import all Asymptotics.Families.LogConcavePopulation

set_option linter.style.header false

/-! # Recovery of an exponential edge from clipped population scores

For a full-line log-concave density compared against the one-sided
exponential, a deficit in the clipped population score pays for both
mass outside the true support and discrepancies in its interior.
Three small intervals then recover each interior value by concavity.
A finite value persisting to the left would force excess mass there.

## Deviations

The reference law is unit exponential. The competitors have full support
and are normalized. The lower bounds concern every fixed clipping level.
There is no assertion at the boundary itself.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GB2Edge
open LogConcaveFit TauCeti.Probability

local notation "ν₀" => expMeasure 1

private theorem edge_ratio {g : ℝ → ℝ} (hg : Density univ g) :
    Integrable (fun z ↦ exp (g z + z)) ν₀ ∧
      (∫ z, exp (g z + z) ∂ν₀) + (∫ z in Iic (0 : ℝ), exp (g z)) = 1 := by
  have hi : Integrable (fun z ↦ exp (g z)) := by simpa using hg.integrable
  have he (z : ℝ) : (1 * exp (-(1 * z))) • exp (g z + z) = exp (g z) := by
    rw [one_mul, one_mul, smul_eq_mul, ← exp_add]
    ring_nf
  rw [integrable_expMeasure_iff_integrableOn_Ioi one_pos,
    integral_expMeasure_eq_integral_Ioi one_pos]
  simp only [he]
  refine ⟨hi.integrableOn, ?_⟩
  rw [← compl_Ioi, integral_add_compl measurableSet_Ioi hi]
  simpa using hg.mass

variable {g : ℕ → ℝ → ℝ}

private def ClippedFit (g : ℕ → ℝ → ℝ) : Prop :=
  ∀ K : ℝ, 0 < K → ∀ η : ℝ, 0 < η → ∀ᶠ n in atTop,
    -1 + K - η < ∫ z, max (g n z + K) 0 ∂ν₀

private theorem deficit (hg : ∀ᶠ n in atTop, Density univ (g n)) (hfit : ClippedFit g)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ η : ℝ, 0 < η → ∀ᶠ n in atTop,
      ∀ A : Set ℝ, MeasurableSet A → (∀ z ∈ A, ε ≤ |g n z + z|) →
        (expMeasure 1).real A * δ + (∫ z in Iic (0 : ℝ), exp (g n z)) < η := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  obtain ⟨δ, hd, hd1, hloss⟩ := LogConcaveFit.strict_loss hε
  refine ⟨δ, hd, fun η hη ↦ ?_⟩
  have hi : Integrable (fun z ↦ -z) ν₀ := by
    simpa only [pow_one, Pi.neg_def] using (integrable_pow_expMeasure (r := 1) one_pos 1).neg
  obtain ⟨M, hM, W, hw, hw', hwb⟩ := small_tail (f := fun z ↦ -z) measurable_id.neg hi (half_pos hη)
  let K := M + 1 + η
  filter_upwards [hg, hfit K (by unfold K; positivity) _ (half_pos hη)] with n hn hscore
  intro A ha hgap
  obtain ⟨hr, hr'⟩ := edge_ratio hn
  let R (z : ℝ) := exp (g n z + z)
  let L := A.indicator (fun _ ↦ δ)
  have hL : Integrable L ν₀ := (integrable_const _).indicator ha
  have hc : Integrable (fun z ↦ max (g n z + K) 0) ν₀ := by
    by_contra h
    rw [integral_undef h] at hscore
    unfold K at hscore
    linarith
  have hle (z : ℝ) : max (g n z + K) 0 + L z ≤ R z + -z + (K - 1) + W z := by
    have hwz := hwb z
    rw [← max_add_add_right]
    apply max_le
    · unfold R
      by_cases hz : z ∈ A
      · rw [show L z = δ from indicator_of_mem hz _]
        linarith [hloss _ (hgap z hz), hwz.1]
      · rw [show L z = 0 from indicator_of_notMem hz _]
        linarith [add_one_le_exp (g n z + z), hwz.1]
    · have hLz : L z ≤ 1 := by
        by_cases hz : z ∈ A
        · simpa only [L, indicator_of_mem hz] using hd1
        · simp [L, hz]
      have hrz : 0 < R z := exp_pos _
      unfold K
      linarith [hwz.2]
  have h := integral_mono (hc.add hL) (((hr.add hi).add (integrable_const (K-1))).add hw) hle
  rw [integral_add' hc hL, integral_add' ((hr.add hi).add (integrable_const (K-1))) hw,
    integral_add' (hr.add hi) (integrable_const (K-1)), integral_add' hr hi,
    integral_neg, integral_id_expMeasure one_pos, inv_one,
    integral_const, probReal_univ, one_smul, show (∫ z, L z ∂ν₀) = (expMeasure 1).real A * δ by
      rw [show L = A.indicator (fun _ ↦ δ) from rfl,
        integral_indicator ha, setIntegral_const, smul_eq_mul]] at h
  linarith only [h, hw', hscore, hr']

private theorem window_pos {a b : ℝ} (ha : 0 < a) (hab : a < b) :
    0 < expMeasure 1 (Ioo a b) := by
  refine bot_lt_iff_ne_bot.mpr ?_
  intro hz
  have hm := (measurable_exponentialPDFReal 1).ennreal_ofReal
  rw [expMeasure_eq_withDensity] at hz
  have h := (withDensity_apply_eq_zero hm).mp hz
  have he : {x | exponentialPDF 1 x ≠ 0} ∩ Ioo a b = Ioo a b := by
    refine inter_eq_right.mpr (fun x hx ↦ ?_)
    change exponentialPDF 1 x ≠ 0
    rw [exponentialPDF_of_nonneg (ha.trans hx.1).le]
    exact (ENNReal.ofReal_pos.mpr (by positivity)).ne'
  change (volume : Measure ℝ) ({x | exponentialPDF 1 x ≠ 0} ∩ Ioo a b) = 0 at h
  rw [he] at h
  exact (isOpen_Ioo.measure_pos (μ := (volume : Measure ℝ)) (nonempty_Ioo.mpr hab)).ne' h

private theorem interior (hg : ∀ᶠ n in atTop, Density univ (g n)) (hfit : ClippedFit g)
    (y : ℝ) (hy : 0 < y) : Tendsto (fun n ↦ g n y) atTop (𝓝 (-y)) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  refine Metric.tendsto_nhds.mpr fun ε he ↦ ?_
  have he8 : 0 < ε / 8 := by positivity
  obtain ⟨δ, hd, hloss⟩ := deficit hg hfit he8
  have wit (a b : ℝ) (ha : 0 < a) (hab : a < b) :
      ∀ᶠ n in atTop, ∃ z ∈ Ioo a b, |g n z + z| < ε / 8 := by
    have hpos : 0 < (expMeasure 1).real (Ioo a b) * δ :=
      mul_pos (ENNReal.toReal_pos (window_pos ha hab).ne' (measure_ne_top _ _)) hd
    filter_upwards [hloss _ hpos] with n hn
    by_contra! h
    have h0 : 0 ≤ ∫ z in Iic (0 : ℝ), exp (g n z) :=
      integral_nonneg fun _ ↦ (exp_pos _).le
    exact (not_lt.mpr (le_add_of_nonneg_right h0)) (hn _ measurableSet_Ioo h)
  let d := min (y/2) (ε/8)
  have hd0 : 0 < d := lt_min (half_pos hy) he8
  have hdy : d ≤ y/2 := min_le_left _ _
  have hde : d ≤ ε/8 := min_le_right _ _
  filter_upwards [hg, wit (y-d) y (by linarith) (by linarith),
    wit y (y+d/4) hy (by linarith), wit (y+d/2) (y+d) (by linarith) (by linarith)]
    with n hn hl hr hs
  obtain ⟨l, ⟨hll, hly⟩, hl⟩ := hl
  obtain ⟨r, ⟨hyr, hrr⟩, hr⟩ := hr
  obtain ⟨s, ⟨hsl, hss⟩, hs⟩ := hs
  rw [abs_lt] at hl hr hs
  rw [Real.dist_eq, abs_lt]
  constructor
  · have hy' : y ∈ segment ℝ l r := by
      rw [segment_eq_Icc (hly.trans hyr).le]
      exact ⟨hly.le, hyr.le⟩
    have hlo := (lt_min (show -y - ε < g n l by linarith)
      (show -y - ε < g n r by linarith)).trans_le
        (hn.concave.ge_on_segment (mem_univ l) (mem_univ r) hy')
    linarith
  · have hrs : r < s := by linarith
    have hsec := (div_le_div_iff₀ (sub_pos.mpr hrs) (sub_pos.mpr hyr)).mp
      (hn.concave.slope_anti_adjacent (mem_univ y) (mem_univ s) hyr hrs)
    have h1 := mul_lt_mul_of_pos_right (show -(ε/2) < g n s - g n r by linarith)
      (sub_pos.mpr hyr)
    have h2 := mul_le_mul_of_nonpos_left (show r-y ≤ s-r by linarith)
      (show -(ε/2) ≤ 0 by linarith)
    have h3 := lt_of_mul_lt_mul_right (h2.trans_lt (h1.trans_le hsec)) (sub_pos.mpr hrs).le
    linarith

private theorem exterior (hg : ∀ᶠ n in atTop, Density univ (g n)) (hfit : ClippedFit g)
    (y : ℝ) (hy : y < 0) : Tendsto (fun n ↦ g n y) atTop atBot := by
  refine tendsto_atBot.mpr fun b ↦ ?_
  obtain ⟨_, _, hloss⟩ := deficit hg hfit one_pos
  have hm : 0 < (0 - y) * exp (min b (-2)) := mul_pos (sub_pos.mpr hy) (exp_pos _)
  have h1 := interior hg hfit 1 one_pos
  filter_upwards [hg, hloss _ hm, h1.eventually (lt_mem_nhds (show (-2:ℝ) < -1 by norm_num))]
    with n hn hdef hval
  by_contra! h
  have hsmall := hdef ∅ MeasurableSet.empty (by simp)
  rw [measureReal_empty, zero_mul, zero_add] at hsmall
  have hi : Integrable (fun z ↦ exp (g n z)) := by simpa using hn.integrable
  have hcomp := setIntegral_mono_on (μ := volume)
    (integrableOn_const (by simp : volume (Icc y 0) ≠ ⊤) (C := exp (min b (-2))))
    hi.integrableOn (measurableSet_Icc (a := y) (b := 0)) (fun z hz ↦ by
      have hseg : z ∈ segment ℝ y 1 := by
        rw [segment_eq_Icc (hy.trans one_pos).le]
        exact ⟨hz.1, hz.2.trans zero_le_one⟩
      exact exp_le_exp.mpr ((min_le_min h.le hval.le).trans
        (hn.concave.ge_on_segment (mem_univ y) (mem_univ 1) hseg)))
  have hlarge := hcomp.trans (setIntegral_mono_set (hi.integrableOn (s := Iic 0))
    (ae_of_all _ fun _ ↦ (exp_pos _).le) (Filter.Eventually.of_forall Icc_subset_Iic_self))
  rw [setIntegral_const, measureReal_def, volume_Icc,
    ENNReal.toReal_ofReal (sub_nonneg.mpr hy.le), smul_eq_mul] at hlarge
  exact hsmall.not_ge hlarge

/-- Clipped population recovery on the positive half-line, with divergence to the left. -/
theorem edge_pointwise (hg : ∀ᶠ n in atTop, Density univ (g n))
    (hfit : ∀ K : ℝ, 0 < K → ∀ η : ℝ, 0 < η → ∀ᶠ n in atTop,
      -1 + K - η < ∫ z, max (g n z + K) 0 ∂(expMeasure 1)) :
    (∀ y : ℝ, 0 < y → Tendsto (fun n ↦ g n y) atTop (𝓝 (-y))) ∧
    Tendsto (fun n ↦ g n (-1)) atTop atBot :=
  ⟨interior hg hfit, exterior hg hfit (-1) (by norm_num)⟩

end Asymptotics.GB2Edge
end
