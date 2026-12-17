module

public import Asymptotics.Families.HalfTNormalInformation
public import Asymptotics.Face.StudentTUnconditional
import all Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-! # Half-t separation at the half-normal truth

At the true endpoint the ordinary Student log density is even, so its
expected value under the half-normal equals its full Gaussian mean.
Compact continuity extends the resulting strict comparison to a small
neighbourhood of the endpoint, allowing a sample minimum in its place.

## Deviations

These are population bounds for the continuous log-density formula.
Feasibility of a random endpoint and localization to a compact parameter
set are separate sample-level questions.
-/

public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.HalfTMin
open Threshold HalfTNormalInformation Face.StudentT

local notation "V" => EuclideanSpace ℝ (Fin 3)

/-- Folding a Gaussian preserves the expectation of an even function. -/
theorem half_even_integral {f : ℝ → ℝ} (hi : Integrable f (gaussianReal 0 1))
    (he : ∀ x, f (-x) = f x) :
    (∫ x, f x ∂Q) = ∫ x, f x ∂gaussianReal 0 1 := by
  let g (x : ℝ) := gaussianPDFReal 0 1 x * f x
  have hg : Integrable g := by
    rw [gaussianReal_of_var_ne_zero _ one_ne_zero, integrable_withDensity_iff_integrable_smul'
      (measurable_gaussianPDF _ _) (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)] at hi
    simpa [g, gaussianPDF, ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _),
      smul_eq_mul] using hi
  have hge (x : ℝ) : g (-x) = g x := by simp [g, he, gaussianPDFReal]
  have hm : Measurable (hnormDensity 0 1) := by unfold hnormDensity; fun_prop
  have hp (x : ℝ) : 0 ≤ hnormDensity 0 1 x := by unfold hnormDensity; positivity
  have hw (x : ℝ) : hnormDensity 0 1 x * f x = 2 * g x := by
    have h : sqrt (2 / π) = 2 * (sqrt (2 * π))⁻¹ := by
      rw [← div_eq_mul_inv, ← sqrt_sq (by norm_num : (0:ℝ) ≤ 2), ← sqrt_div (by positivity)]
      congr 1
      field_simp
      ring
    simp only [hnormDensity, g, gaussianPDFReal, NNReal.coe_one, h, one_pow, mul_one, div_one]
    ring
  rw [Q, jumpLaw, integral_withDensity_eq_integral_toReal_smul hm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top) _,
    integral_gaussianReal_eq_integral_smul one_ne_zero]
  simp_rw [ENNReal.toReal_ofReal (hp _), smul_eq_mul, hw]
  change (∫ x in Ioi (0:ℝ), 2 * g x) = ∫ x, g x
  have hsym := integral_comp_neg_Ioi 0 g
  simp only [hge, neg_zero] at hsym
  rw [integral_const_mul, ← integral_add_compl (s := Iic (0:ℝ)) measurableSet_Iic hg,
    compl_Iic, ← hsym, two_mul]

/-- Normalization follows from folding, independently of any given sample. -/
theorem half_normal_probability : IsProbabilityMeasure Q := by
  have h := half_even_integral (integrable_const (1 : ℝ)) (fun _ ↦ rfl)
  rw [integral_const, integral_const, (show (gaussianReal 0 1).real univ = 1 from probReal_univ),
    smul_eq_mul, smul_eq_mul,
    mul_one, mul_one, measureReal_def, ENNReal.toReal_eq_one_iff] at h
  exact ⟨h⟩

theorem half_population_strict {p : V} (hp : p ∈ domain) (h0 : p 0 = 0) (hne : p ≠ 0) :
    (∫ x, logDensity x p ∂Q) < ∫ x, logDensity x 0 ∂Q := by
  have hev (q : V) (hq : q 0 = 0) (x : ℝ) : logDensity (-x) q = logDensity x q := by
    simp [logDensity, hq, neg_mul]
  rw [half_even_integral (logDensity_integrable hp) (hev p h0),
    half_even_integral (logDensity_integrable truth_mem) (hev 0 rfl)]
  exact population_strict hp hne

theorem half_population_continuousOn (hQ : IsProbabilityMeasure Q) {R : ℝ} (hR : 0 ≤ R) :
    ContinuousOn (fun p : V ↦ ∫ x, logDensity x p ∂Q) (domain ∩ Metric.closedBall 0 R) := by
  let : IsProbabilityMeasure Q := hQ
  have hi : Integrable (fun x : ℝ ↦ x ^ 2) Q :=
    Integrable.of_integral_ne_zero (by rw [normal_even_moments.1]; norm_num)
  obtain ⟨C, _, hC⟩ := compact_logDensity_envelope R hR
  intro p hp
  apply tendsto_integral_filter_of_dominated_convergence (fun x : ℝ ↦ C * (1 + x ^ 2))
  · exact Eventually.of_forall fun q ↦
      (logDensity_measurable.comp (measurable_id.prodMk measurable_const)).aestronglyMeasurable
  · filter_upwards [self_mem_nhdsWithin] with q hq
    exact ae_of_all _ fun x ↦ hC x q hq.1
      (by simpa [Metric.mem_closedBall, dist_zero_right] using hq.2)
  · exact ((integrable_const 1).add hi).const_mul C
  · exact ae_of_all _ fun x ↦ (logDensity_continuousOn x p hp.1).mono_left
      (nhdsWithin_mono _ inter_subset_left)

/-- On a compact annulus of nuisance alternatives, the maximum of the
endpoint error and the population loss has a strictly positive minimum. -/
theorem compact_gap_near (hQ : IsProbabilityMeasure Q) {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ p : V, p ∈ domain → ‖p‖ ≤ R → |p 0| ≤ δ → ε ≤ ‖p‖ →
      (∫ x, logDensity x p ∂Q) + δ ≤ ∫ x, logDensity x 0 ∂Q := by
  let K : Set V := domain ∩ Metric.closedBall 0 R ∩ {p | ε ≤ ‖p‖}
  let pop (p : V) := ∫ x, logDensity x p ∂Q
  let cost (p : V) := max |p 0| (pop 0 - pop p)
  have hK : IsCompact K := (isCompact_closedBall (0 : V) R).of_isClosed_subset
    ((domain_closed.inter Metric.isClosed_closedBall).inter
      (isClosed_le continuous_const continuous_norm))
    (fun _ hp ↦ hp.1.2)
  have hc : ContinuousOn cost K := by
    have h := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) (0 : Fin 3)
    exact h.abs.continuousOn.sup (continuousOn_const.sub
      ((half_population_continuousOn hQ hR.le).mono inter_subset_left))
  by_cases hn : K.Nonempty
  · obtain ⟨q,hq,hmin⟩ := hK.exists_isMinOn hn hc
    have hpos : 0 < cost q := by
      by_cases he : q 0 = 0
      · have hne : q ≠ 0 := by
          intro h
          have hh : ε ≤ ‖q‖ := hq.2
          rw [h, norm_zero] at hh
          exact hε.not_ge hh
        exact lt_max_of_lt_right (sub_pos.mpr (half_population_strict hq.1.1 he hne))
      · exact lt_max_of_lt_left (abs_pos.mpr he)
    refine ⟨cost q / 2, half_pos hpos, fun p hp hpR hp0 hpε ↦ ?_⟩
    have hmem : p ∈ K := ⟨⟨hp, by simpa [Metric.mem_closedBall, dist_zero_right] using hpR⟩, hpε⟩
    have hh : cost q ≤ max |p 0| (pop 0 - pop p) := hmin hmem
    change pop p + cost q / 2 ≤ pop 0
    rcases le_max_iff.mp hh with hh | hh <;> linarith
  · refine ⟨1, one_pos, fun p hp hpR _ hpε ↦ ?_⟩
    exact (hn ⟨p, ⟨hp, by simpa [Metric.mem_closedBall, dist_zero_right] using hpR⟩, hpε⟩).elim

theorem compact_gap (hQ : IsProbabilityMeasure Q) {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ p : V, p ∈ domain → ‖p‖ ≤ R → p 0 = 0 → ε ≤ ‖p‖ →
      (∫ x, logDensity x p ∂Q) + δ ≤ ∫ x, logDensity x 0 ∂Q := by
  obtain ⟨δ,hδ,hgap⟩ := compact_gap_near hQ hR hε
  exact ⟨δ,hδ,fun p hp hpR hp0 ↦ hgap p hp hpR (by simpa [hp0] using hδ.le)⟩

end Asymptotics.HalfTMin
