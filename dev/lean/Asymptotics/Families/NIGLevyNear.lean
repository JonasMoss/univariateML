module

public import Asymptotics.Families.NIGIGLocal
public import Asymptotics.Families.NIGSecondIGTrace
public import Asymptotics.Families.NIGLevyLaw
public import Asymptotics.Families.NIGLevyLog
public import Asymptotics.Face.BoundProbability
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global localization at the Lévy corner

Rational density evaluation still identifies the correct orientation
at rate zero. Compact trace exclusion applies because the true density
is bounded and its logarithm is integrable under the Lévy law. A
finite competitor with threshold fixed at zero suffices to dominate
the true likelihood on each positive sample.

## Deviations

Observations are distances in the true orientation. Localization
controls all finite competitors and holds whether the threshold is
fixed at zero or free. No rate of localization is asserted here.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
open UnivariateML.NIG2Escape UnivariateML.NIGFaces

namespace Asymptotics.NIGLevyNear
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGIdentify
open NIGBoundaryConfinement NIGSecondIGTrace NIGIGExpansion Face

theorem dominates {n : ℕ} {x : ℕ → ℝ} {h b : ℝ} (hh : 0 < h) (hx : ∀ i < n, 0 < x i)
    (hb : ∀ p ∈ feasible, p.2.2.2 = 0 →
      (∑ i ∈ Finset.range n, nigLog (x i) p) ≤ b) :
    (∑ i ∈ Finset.range n, log (igDensity h 0 (x i))) ≤ b := by
  rcases n.eq_zero_or_pos with rfl | hn
  · simpa using hb (1,0,1,0) (by norm_num [feasible]) rfl
  obtain ⟨a, β, d, hd, ha, hl⟩ := levy_likelihood_improves hn (fun i ↦ x i) 0 hh
  let p : Param := (a,β,d,0)
  have hp : p ∈ feasible := ⟨hd,ha⟩
  have he : (∏ i : Fin n, igDensity h 0 (x i)) < ∏ i : Fin n, observationDensity p (x i) := by
    simpa only [sub_zero, UnivariateML.NIGCollapse.likelihood, observationDensity, p] using hl
  have hpos (i : Fin n) := (side_pos_iff (t := 0) hh).mpr (hx i i.isLt)
  have hs := log_lt_log (Finset.prod_pos (fun i _ ↦ hpos i)) he
  rw [log_prod (fun i _ ↦ (hpos i).ne'),
    log_prod (fun (i : Fin n) _ ↦ (observationDensity_pos hp (x i)).ne')] at hs
  rw [← Fin.sum_univ_eq_sum_range (fun i ↦ log (igDensity h 0 (x i))) n]
  apply hs.le.trans
  exact (Fin.sum_univ_eq_sum_range (fun i ↦ nigLog (x i) p) n).le.trans (hb p hp rfl)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {h : ℝ}

theorem global_chart_exclusion (hh : 0 < h) (s : IIDSample P (law h 0))
    {δ : ℝ} (hd : 0 < δ) :
    ∃ ε > 0, Excludes P (meanGap s (boundaryLog (igDensity h 0)) none)
      {q : Option Param | ∃ p ∈ feasible, q = some p ∧
        (δ ≤ dist (chart p) (h,0,0,0) ∨ p.2.1 < 0)} ε := by
  let A := closure (traceEmbed '' {p ∈ feasible |
    δ ≤ dist (chart p) (h,0,0,0) ∨ p.2.1 < 0})
  have hA : IsCompact A := isClosed_closure.isCompact
  have hm : (∫⁻ x, ENNReal.ofReal (igDensity h 0 x)) = 1 := by
    have hm := (NIGLevyLaw.probability hh).measure_univ
    rwa [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ] at hm
  obtain ⟨_, hK⟩ := density_bounded_nonneg hh (le_refl 0)
  obtain ⟨ε, he, H⟩ := NIGContinuationSupportConfine.support_compact_exclusion
    (igDensity_continuous hh le_rfl) (density_nonneg h 0) hm hK (NIGLevyLaw.log_integrable hh) s hA
    (fun z hz ↦ bad_trace_separated_nonneg hh le_rfl hd hz)
  exact ⟨ε, he, H.mono (fun q ⟨p, hp, hq, hbad⟩ ↦
    ⟨p, hp, hq, subset_closure ⟨p, ⟨hp,hbad⟩, rfl⟩⟩) le_rfl⟩

theorem localize (hh : 0 < h) (s : IIDSample P (law h 0))
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ p ∈ feasible,
      base s i.1 i.2 ≤ sampleLogLikelihood s nigLog i.1 i.2 p + (i.1 : ℝ)⁻¹ →
      0 ≤ p.2.1 ∧ dist (chart p) (h,0,0,0) < δ := by
  obtain ⟨b, hb, G, hG, hE⟩ := global_chart_exclusion hh s hd
  have hg : ∀ᶠ z in highProbability P, z.2 ∈ G z.1 := hG
  have hi : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  have hi2 := hi.mul hi
  rw [mul_zero] at hi2
  filter_upwards [hg, highProbability_atTop P (hi2.eventually (gt_mem_nhds hb))]
    with z hzG he p hp hf
  have hok : ¬ (δ ≤ dist (chart p) (h,0,0,0) ∨ p.2.1 < 0) := by
    intro hbad
    have hgap := hE z.1 z.2 hzG _ ⟨p,hp,rfl,hbad⟩
    apply not_le_of_gt hgap
    unfold meanGap empiricalMean
    simp only [boundaryLog,smul_eq_mul,←mul_sub]
    exact (mul_le_mul_of_nonneg_left (sub_le_iff_le_add'.mpr hf)
      (inv_nonneg.mpr (Nat.cast_nonneg _))).trans he.le
  exact ⟨le_of_not_gt (not_or.mp hok).2, lt_of_not_ge (not_or.mp hok).1⟩

end Asymptotics.NIGLevyNear
