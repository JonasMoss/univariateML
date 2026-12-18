module

public import Asymptotics.Families.NSBetaPairRegular
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.TriangCharacteristic

set_option linter.style.header false

/-!
# Global beta MLE with one regular and one faster endpoint

The normalized regular score is asymptotically independent of the
fractional Poisson root or the critical Gaussian score. Both results
use a common sample. Reflection gives the other shape order.

## Deviations

Both shapes are held above one, with exactly one above two. The laws
are for scaled outward errors on (0,1). A reflected sample is supplied
by NSBetaConditionalTwoBelowTwoStatistics.reflect.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
namespace Asymptotics.NSBetaPairRegular
open NSBetaPairFractional Endpoint
variable {a b : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem reflected_memLp (ha : 0 < a) (hb : 2 < b) :
    MemLp (fun x ↦ influence b a (1-x)) 2 (betaMeasure a b) := by
  have hb0 : 0 < b := by linarith
  exact (influence_memLp hb ha).comp_measurePreserving
    (show MeasurePreserving (fun x : ℝ ↦ 1-x) (betaMeasure a b) (betaMeasure b a) from
      ⟨by fun_prop,NSBetaJoint.betaMeasure_reflect ha hb0⟩)

private theorem reflected_limit (ha : 0 < a) (hb : 2 < b)
    (s : IIDSample P (betaMeasure a b)) (t : IIDSample P (betaMeasure b a))
    (ht : ∀ i w, t.obs i w = 1 - s.obs i w) :
    TendstoInDistribution (normalizedScore s (fun x ↦ influence b a (1-x)))
      atTop id (fun _ ↦ P) (normal b a) := by
  apply (oracle_limit hb ha t).congr _ EventuallyEq.rfl
  exact fun n ↦ ae_of_all _ fun w ↦ by simp only [normalizedScore,ht]

/-- An independent Poisson root and ordinary Gaussian estimator, in
either order. -/
theorem fractional (ha : 1 < a) (ha2 : a < 2) (hb : 2 < b)
    (s : IIDSample P (betaMeasure a b)) (t : IIDSample P (betaMeasure b a))
    (ht : ∀ i w, t.obs i w = 1 - s.obs i w) :
    let := poissonLaw_probability a
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot a).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw a))
    let L := (poissonLaw a).map (poissonRoot a)
    let R := NSBetaFractionalClearance.rate a b
    Law s R regularRate (L.prod (normal b a)) ∧
    Law t regularRate R ((normal b a).prod L) := by
  intro hQ hL L R
  have ha0 := zero_lt_one.trans ha
  have hb0 : 0 < b := by linarith
  refine pair ha hb s t ht (Edge.scale_tendsto (NSBetaEdge.edge ha0 hb0).1)
    (NSBetaFractionalJoint.sqrt_ratio ha0 hb0 ha2) (fractional_ready ha ha2 hb0 s) ?_
  have H := NSBetaMixedScores.fractional_fit_score_joint ha ha2 hb0 s
    (fun x ↦ influence b a (1-x)) (by unfold influence score; fun_prop)
    (reflected_memLp ha0 hb) (reflected_limit ha0 hb s t ht)
  apply H.congr _ EventuallyEq.rfl
  intro n
  filter_upwards with w
  apply Prod.ext
  · rfl
  simp only [normalizedScore,ht]

private theorem critical_joint (hb : 2 < b)
    (s : IIDSample P (betaMeasure 2 b)) (t : IIDSample P (betaMeasure b 2))
    (ht : ∀ i w, t.obs i w = 1 - s.obs i w) :
    TendstoInDistribution (fun n w ↦
      (NSBetaPairCritical.center s n w,normalizedScore t (influence b 2) n w))
      atTop id (fun _ ↦ P) ((NSBetaPairCritical.normal b).prod (normal b 2)) := by
  have h2 : (0:ℝ) < 2 := by norm_num
  have hb0 : 0 < b := by linarith
  let ν := betaMeasure 2 b
  let := isProbabilityMeasureBeta h2 hb0
  let J := NSBetaCriticalJoint.coefficient !₂[2,b]
  let C := ((2:ℝ)+b-1)/(2-1)
  let f (x : ℝ) := (x⁻¹ - C) / J
  let G (x : ℝ) := influence b 2 (1-x)
  have hf : Measurable f := by unfold f; fun_prop
  have hG : Measurable G := by unfold G influence score; fun_prop
  have he := NSBetaEdge.edge h2 hb0
  have hi : Integrable (fun x : ℝ ↦ x⁻¹) ν := by
    simpa using Edge.inverse_moment_integrable he.1 he.2 1 (by norm_num)
  have hfi : Integrable f ν := (hi.sub (integrable_const C)).div_const J
  have hGi : Integrable G ν := (reflected_memLp h2 hb).integrable (by norm_num)
  have hcross (v : ℝ) : Integrable (fun x ↦ |f x| * |⟪G x,v⟫|) ν := by
    have h1 : 0 < (2:ℝ)-1 := by norm_num
    let := isProbabilityMeasureBeta h1 hb0
    have hG' : Integrable G (betaMeasure (2-1) b) := by
      let := isProbabilityMeasureBeta hb0 h1
      have hR := NSBetaEdge.edge hb0 h1
      have hI : Integrable (fun x : ℝ ↦ x⁻¹) (betaMeasure b (2-1)) := by
        simpa using Edge.inverse_moment_integrable hR.1 hR.2 1 (by norm_num; linarith)
      rw [← NSBetaJoint.betaMeasure_reflect h1 hb0,
        integrable_map_measure (by fun_prop)
          (by fun_prop : Measurable (fun x : ℝ ↦ 1-x)).aemeasurable]
        at hI
      exact (((hI.const_mul (b-1)).sub (integrable_const (b+2-1))).div_const (info b 2))
    have hw := NSBetaMixedScores.inverse_weighted_integrable (by norm_num : (1:ℝ) < 2) hb0 hG hG'
    have hh : Integrable (fun x ↦ f x * ⟪G x,v⟫) ν := by
      apply (((hw.sub (hGi.const_mul C)).div_const J).const_mul v).congr
      exact ae_of_all _ fun x ↦ by
        simp only [f,Pi.sub_apply,Real.inner_apply]
        ring
    simpa only [abs_mul] using hh.abs
  have hr : Tendsto (fun n : ℕ ↦
      (n:ℝ) * (|(criticalRate n)⁻¹| * |(√(n:ℝ))⁻¹|)) atTop (𝓝 0) := by
    apply GPDJoint.critical_sqrt_ratio.congr'
    filter_upwards [criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn
    rw [abs_of_pos (inv_pos.mpr hn),abs_of_nonneg (inv_nonneg.mpr (sqrt_nonneg _)),
      ← mul_assoc,← div_eq_mul_inv,← div_eq_mul_inv,div_right_comm,div_sqrt]
  have heq (n : ℕ) (w : Ω) :
      Triang.rowSum s f (fun n ↦ (criticalRate n)⁻¹) n w = NSBetaPairCritical.center s n w := by
    change (criticalRate n)⁻¹ * (∑ i ∈ Finset.range n, ((s.obs i w)⁻¹ - C) / J) =
      ((∑ i ∈ Finset.range n, ((s.obs i w)⁻¹ - C)) / criticalRate n) / J
    rw [← Finset.sum_div]
    ring
  have hF := (NSBetaPairCritical.center_limit hb0 s).congr
    (fun n ↦ ae_of_all _ fun w ↦ (heq n w).symm) EventuallyEq.rfl
  have H := SupportMixed.critical_mixed_rows s hf hG hfi hGi hcross _ hr hF
    (reflected_limit h2 hb s t ht)
  apply H.congr _ EventuallyEq.rfl
  intro n
  filter_upwards with w
  exact Prod.ext (heq n w) (by simp only [normalizedScore,ht,G])

/-- Two independent Gaussian errors with different normalizations. -/
theorem critical (hb : 2 < b)
    (s : IIDSample P (betaMeasure 2 b)) (t : IIDSample P (betaMeasure b 2))
    (ht : ∀ i w, t.obs i w = 1 - s.obs i w) :
    Law s criticalRate regularRate ((NSBetaPairCritical.normal b).prod (normal b 2)) ∧
    Law t regularRate criticalRate ((normal b 2).prod (NSBetaPairCritical.normal b)) :=
  pair (by norm_num) hb s t ht criticalRate_atTop GPDJoint.critical_sqrt_ratio
    (NSBetaPairCritical.critical_ready (by linarith) s) (critical_joint hb s t ht)

end Asymptotics.NSBetaPairRegular
end
