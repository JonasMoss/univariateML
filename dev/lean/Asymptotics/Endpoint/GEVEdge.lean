module

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

/-!
# GEV distance law and fractional edge

## Deviations

The lemmas ending in `_one_le` include unit shape. The singular endpoint
arguments that require strict inequality retain their original hypotheses.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

/-- Physical distance scale is a, not its reciprocal. -/
@[expose] noncomputable def coefficient (a α : ℝ) : ℝ := (a⁻¹)^α

@[expose] noncomputable def distanceLaw (a α : ℝ) : Measure ℝ :=
  Threshold.weibullExtremeLaw (coefficient a α) α

theorem distanceLaw_probability {a α : ℝ} (ha : 0 < a) :
    IsProbabilityMeasure (distanceLaw a α) :=
  Threshold.weibullExtremeLaw_probability (Real.rpow_pos_of_pos (inv_pos.mpr ha) α)

@[expose] noncomputable def distanceDensity (a α d : ℝ) : ℝ :=
  if 0 < d then coefficient a α * α * d^(α-1)*Real.exp (-(a⁻¹*d)^α) else 0

theorem distance_cdf {a α : ℝ} (ha : 0 < a) (hα : 0 < α) (d : ℝ) :
    (distanceLaw a α).real (Iic d) =
      if 0 ≤ d then 1-Real.exp (-(a⁻¹*d)^α) else 0 := by
  let := distanceLaw_probability (α := α) ha
  have h := Threshold.weibullExtremeLaw_tail
    (Real.rpow_pos_of_pos (inv_pos.mpr ha) α) hα d
  have hcomp := measureReal_add_measureReal_compl
    (μ := distanceLaw a α) (s := Ioi d) measurableSet_Ioi
  rw [compl_Ioi, probReal_univ] at hcomp
  change (distanceLaw a α).real (Ioi d) = _ at h
  rw [h] at hcomp
  by_cases hd : 0 ≤ d
  · rw [ite_eq_left hd] at hcomp ⊢
    rw [Real.mul_rpow (inv_nonneg.mpr ha.le) hd]
    linarith
  · rw [ite_eq_right hd] at hcomp ⊢
    linarith

theorem edgeLaw {a α : ℝ} (ha : 0 < a) (hα : 0 < α) :
    Edge.EdgeLaw (distanceLaw a α) (coefficient a α) α := by
  let := distanceLaw_probability (α := α) ha
  refine ⟨hα, Real.rpow_pos_of_pos (inv_pos.mpr ha) α, ?_, ?_⟩
  · rw [ae_iff]
    have h := distance_cdf ha hα 0
    simp [Real.zero_rpow hα.ne'] at h
    have hz : distanceLaw a α (Iic 0) = 0 :=
      (by rw [measureReal_def, ENNReal.toReal_eq_zero_iff] at h; exact h.resolve_right (measure_ne_top _ _))
    rw [show {d : ℝ | ¬0 < d} = Iic 0 by ext d; simp]
    exact hz
  · refine (Edge.gev_tail_ratio (inv_pos.mpr ha) hα).congr' ?_
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ))] with d hd
    rw [distance_cdf ha hα d, ite_eq_left hd.le]

theorem density_nonnegative {a α : ℝ} (ha : 0 < a) (hα : 0 < α) (d : ℝ) :
    0 ≤ distanceDensity a α d := by
  unfold distanceDensity
  split
  · unfold coefficient; positivity
  · rfl

theorem density_measurable (a α : ℝ) : Measurable (distanceDensity a α) := by
  unfold distanceDensity
  exact Measurable.ite measurableSet_Ioi (by fun_prop) measurable_const

/-- Exact density identification via the Weibull CDF. -/
theorem distance_density_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    distanceLaw a α = volume.withDensity (fun d ↦ ENNReal.ofReal (distanceDensity a α d)) := by
  let := distanceLaw_probability (α := α) ha
  apply Measure.ext_of_Iic
  intro t
  rw [withDensity_apply _ measurableSet_Iic]
  have hcut : (∫⁻ d in Iic t, ENNReal.ofReal (distanceDensity a α d)) =
      ∫⁻ d in Ioc 0 t, ENNReal.ofReal (distanceDensity a α d) := by
    rw [← lintegral_indicator measurableSet_Iic, ← lintegral_indicator measurableSet_Ioc]
    congr 1
    funext d
    by_cases hd : 0 < d <;> by_cases ht : d ≤ t <;>
      simp [Set.indicator, distanceDensity, hd, ht]
  rw [hcut]
  by_cases ht : 0 < t
  · let f : ℝ → ℝ := fun d ↦ coefficient a α * α * d^(α-1)*Real.exp (-(coefficient a α*d^α))
    have hf : Continuous f := by
      unfold f
      fun_prop (disch := first | exact Or.inr (by linarith) | positivity)
    have he : ∀ d ∈ Ioc (0:ℝ) t, distanceDensity a α d = f d := by
      intro d hd
      rw [distanceDensity, ite_eq_left hd.1, Real.mul_rpow (inv_nonneg.mpr ha.le) hd.1.le]
      rfl
    have hae : distanceDensity a α =ᵐ[volume.restrict (Ioc 0 t)] f := by
      filter_upwards [ae_restrict_mem measurableSet_Ioc] with d hd
      exact he d hd
    have hi : IntegrableOn (distanceDensity a α) (Ioc 0 t) :=
      hf.intervalIntegrable 0 t |>.1.congr hae.symm
    rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ (density_nonnegative ha (by linarith))),
      integral_congr_ae hae, ← intervalIntegral.integral_of_le ht.le]
    have hder (d : ℝ) : HasDerivAt
        (fun y : ℝ ↦ 1-Real.exp (-(coefficient a α*y^α))) (f d) d := by
      have hh := (Real.hasDerivAt_rpow_const (x := d) (p := α) (Or.inr hα)).const_mul (coefficient a α)
      convert hh.neg.exp.const_sub 1 using 1 <;> simp [f] <;> ring
    rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun d _ ↦ hder d) (hf.intervalIntegrable 0 t)]
    have hc := distance_cdf ha (show 0 < α by linarith) t
    rw [ite_eq_left ht.le, Real.mul_rpow (inv_nonneg.mpr ha.le) ht.le] at hc
    rw [← ENNReal.ofReal_toReal (measure_ne_top (distanceLaw a α) _), ← measureReal_def, hc]
    simp [coefficient, Real.zero_rpow (show α ≠ 0 by linarith)]
  · rw [Ioc_eq_empty_of_le (le_of_not_gt ht), Measure.restrict_empty, lintegral_zero_measure]
    have hz := distance_cdf ha (show 0 < α by linarith) t
    have hz' : (distanceLaw a α).real (Iic t) = 0 := by
      rcases (le_of_not_gt ht).eq_or_lt with h | h
      · subst t
        simpa [Real.zero_rpow (show α ≠ 0 by linarith)] using hz
      · simpa [not_le.mpr h] using hz
    exact by rw [measureReal_def, ENNReal.toReal_eq_zero_iff] at hz'; exact hz'.resolve_right (measure_ne_top _ _)

theorem distance_density {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    distanceLaw a α = volume.withDensity (fun d ↦ ENNReal.ofReal (distanceDensity a α d)) :=
  distance_density_one_le ha hα.le

theorem edgeDensity_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    Edge.EdgeDensity (distanceLaw a α) (coefficient a α) α (distanceDensity a α) := by
  refine ⟨density_measurable a α, density_nonnegative ha (by linarith), ⟨1, by norm_num, ?_⟩, ?_⟩
  · rw [distance_density_one_le ha hα, restrict_withDensity measurableSet_Ioc]
  · refine (Edge.gev_density_ratio (inv_pos.mpr ha) (show 0 < α by linarith)).congr' ?_
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ))] with d hd
    rw [distanceDensity, ite_eq_left (show 0 < d from hd)]
    rfl


theorem edgeDensity {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    Edge.EdgeDensity (distanceLaw a α) (coefficient a α) α (distanceDensity a α) :=
  edgeDensity_one_le ha hα.le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Generic fractional crossing instantiated at the actual Weibull distance law. -/
theorem fractional_crossing {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (v t : ℝ) :
    Tendsto (fun n ↦ P.real {ω |
      ¬ Edge.feasible (Edge.scale (coefficient a α) α n) n (fun i ↦ s.obs i ω) v ∨
      t < Edge.score (distanceLaw a α) α (Edge.scale (coefficient a α) α n) n
        (fun i ↦ s.obs i ω) v})
      atTop (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v t))) := by
  let := distanceLaw_probability (α := α) ha
  exact Edge.fractional_crossing (edgeLaw ha (by linarith)) (edgeDensity ha h1) h1 h2 s v t

theorem inverse_distance_integrable {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    Integrable (fun d ↦ d⁻¹) (distanceLaw a α) := by
  let := distanceLaw_probability (α := α) ha
  simpa using Edge.inverse_moment_integrable (edgeLaw ha (by linarith))
    (edgeDensity ha h1) 1 (by simpa using h1)

theorem scale_eq {a α : ℝ} (ha : 0 < a) (hα : 0 < α) (n : ℕ) :
    Edge.scale (coefficient a α) α n = (n:ℝ)^α⁻¹ / a := by
  unfold Edge.scale coefficient
  rw [Real.mul_rpow (Real.rpow_nonneg (inv_nonneg.mpr ha.le) _) (Nat.cast_nonneg n),
    ← Real.rpow_mul (inv_nonneg.mpr ha.le), mul_inv_cancel₀ hα.ne', Real.rpow_one]
  ring

/-- Rare-window/bulk factorization for any scalar score projection satisfying
the generic square-integrability and CLT hypotheses. -/
theorem window_mixed {a α : ℝ} (ha : 0 < a) (hα : 0 < α)
    (s : IIDSample P (distanceLaw a α))
    (M : ℝ) (hM : 0 < M) (w : ℕ → ℝ → ℝ)
    (hw : ∀ n, Measurable (w n))
    (hz : ∀ n x, x ∉ Iic (M/Edge.scale (coefficient a α) α n) → w n x = 0)
    (t : ℕ → ℝ) (S : ℝ → ℝ) (hs : Measurable S) (h2 : MemLp S 2 (distanceLaw a α))
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q)
    (q : ℝ) (hq : Tendsto (fun n ↦ P.real {ω | t n <
      ∑ i ∈ Finset.range n, w n (s.obs i ω)}) atTop (𝓝 q)) (u : ℝ) :
    Tendsto (fun n ↦ ∫ ω in {ω | t n < ∑ i ∈ Finset.range n,w n (s.obs i ω)},
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((q:ℂ)*charFun Q u)) := by
  let := distanceLaw_probability (α := α) ha
  exact
    Edge.window_mixed (edgeLaw ha hα) s M hM w hw hz t S hs h2 hclt q hq u


end Asymptotics.Endpoint.GEV

end
