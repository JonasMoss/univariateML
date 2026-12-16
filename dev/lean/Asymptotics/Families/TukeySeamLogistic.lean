module

public import Asymptotics.Families.TukeyLambdaHeld
public import Asymptotics.Families.LogisticHeld
import all UnivariateML.Family.LocScaleInstances
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false

/-!
# The fixed zero-shape Tukey fits

At shape zero the Tukey quantile is the logistic quantile. Equality
holds for both the sampling law and the extended log likelihood on
the full fitted slice. Hence the logistic MLE theorems transfer to
the three choices of free location and scale coordinates.

## Deviations

The Gaussian limits use exact maximization with failure probability
tending to zero. Shape is held at zero throughout. Information is
expressed using the logistic location-scale model.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix

namespace Asymptotics.TukeyLambdaRegular

open Frechet (ExtendedMaximizes coe_sum_ereal)
open UnivariateML.LocScaleInstances (logisticLoss)
open UnivariateML.LocScaleTukeyLambda (weight)
open UnivariateML.TLHeldScale (Q)

local notation "F₂" => EuclideanSpace ℝ (Fin 2)
local notation "F₁" => EuclideanSpace ℝ (Fin 1)

noncomputable def logisticPair (p : V) : F₂ := !₂[p 0,p 1]

private theorem logistic_quantile_weight {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    weight 0 u = exp (-logisticLoss (Q 0 u)) := by
  have hu' : 0 < 1 - u := sub_pos.mpr hu.2
  have hu₀ := hu.1
  have he : exp (-Q 0 u) = (1-u)/u := by
    simp only [Q, ite_true, neg_sub, exp_sub, exp_log hu₀, exp_log hu']
  have h₁ : 1 + exp (-Q 0 u) = 1/u := by
    rw [he]
    field_simp
    ring
  rw [logisticLoss, neg_add, exp_add, h₁, he, exp_neg, two_mul, exp_add, exp_log (by positivity)]
  simp only [weight, zero_lt_one, ite_true, sub_zero, rpow_one]
  field_simp
  ring

theorem density_logistic {p : V} (hs : 0 < p 1) (h₀ : p 2 = 0) (x : ℝ) :
    density x p = exp (LocScale.logDensity logisticLoss x (logisticPair p)) := by
  obtain ⟨u,hu,rfl⟩ := (show x ∈ physical p '' Ioo 0 1 by
    rw [physical_covers hs h₀.le]
    exact mem_univ _)
  rw [density_on_graph_wide ⟨hs, by linarith⟩ hu,
    LocScale.exp_logDensity (show logisticPair p ∈ LocScale.domain from hs), h₀,
    logistic_quantile_weight hu]
  change _ = (p 1)⁻¹ * exp (-logisticLoss ((p 0 + p 1 * Q (p 2) u - p 0) / p 1))
  rw [h₀, add_sub_cancel_left, mul_div_cancel_left₀ _ hs.ne', div_eq_mul_inv, mul_comm]

theorem law_logistic {p : V} (hs : 0 < p 1) (h₀ : p 2 = 0) :
    law p = LocScale.law logisticLoss (logisticPair p) := by
  simp only [law, LocScale.law, density_logistic hs h₀]

theorem logE_logistic {p : V} (hs : 0 < p 1) (h₀ : p 2 = 0) (x : ℝ) :
    logE x p = (LocScale.logDensity logisticLoss x (logisticPair p) : EReal) := by
  rw [logE, density_logistic hs h₀, ite_eq_right (exp_pos _).ne', log_exp]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem extended_iff_real {E : Type*} [MeasurableSpace E] {ν : Measure ℝ}
    (s : IIDSample P ν) (m : EstimatorSequence Ω E) {L : ℝ → E → EReal} {f : ℝ → E → ℝ}
    {D : Set E} (h : ∀ z ∈ D, ∀ x, L x z = (f x z : EReal)) :
    ExtendedMaximizes s L D m ↔ MaximizesInProbability s f D m := by
  have he (n : ℕ) (w : Ω) (z : E) (hz : z ∈ D) :
      (∑ i ∈ Finset.range n, L (s.obs i w) z) = (sampleLogLikelihood s f n w z : EReal) := by
    simp only [h z hz, sampleLogLikelihood, coe_sum_ereal]
  have hmax (n : ℕ) (w : Ω) :
      (m.estimate n w ∈ D ∧
        IsMaxOn (fun z ↦ ∑ i ∈ Finset.range n, L (s.obs i w) z) D (m.estimate n w)) ↔
      (m.estimate n w ∈ D ∧ IsMaxOn (sampleLogLikelihood s f n w) D (m.estimate n w)) := by
    refine and_congr_right fun hm ↦ ?_
    constructor
    · intro H z hz
      exact EReal.coe_le_coe_iff.mp (by rw [← he n w z hz, ← he n w _ hm]; exact H hz)
    · intro H z hz
      change (∑ i ∈ Finset.range n, L (s.obs i w) z) ≤ ∑ i ∈ Finset.range n, L (s.obs i w) _
      rw [he n w z hz, he n w _ hm]
      exact EReal.coe_le_coe_iff.mpr (H hz)
  simp only [ExtendedMaximizes, MaximizesInProbability, hmax]

private theorem pair_chart {p : V} (h₀ : p 2 = 0) (z : F₂) :
    let q := slice (twoFree 0 1 (by decide)) p z
    logisticPair q = z ∧ q 2 = 0 := by
  let e := twoFree 0 1 (by decide)
  constructor
  · ext i
    fin_cases i
    · exact Held.chart_free e p z 0
    · exact Held.chart_free e p z 1
  exact (Held.chart_held e p z (i := 2) (by
    rintro ⟨i,hi⟩
    fin_cases i <;> simp [e,twoFree] at hi)).trans h₀

theorem logistic_pair_maximizes_iff {p : V} (h₀ : p 2 = 0) {ν : Measure ℝ}
    (s : IIDSample P ν) (m : EstimatorSequence Ω F₂) :
    ExtendedMaximizes s (fun x z ↦ logE x (slice (twoFree 0 1 (by decide)) p z))
      (slice (twoFree 0 1 (by decide)) p ⁻¹' fitDomain) m ↔
    MaximizesInProbability s (LocScale.logDensity logisticLoss) LocScale.domain m := by
  let f := slice (twoFree 0 1 (by decide)) p
  have he : f ⁻¹' fitDomain = LocScale.domain := by
    ext z
    have h₁ : f z 1 = z 1 := congrArg (fun x : F₂ ↦ x 1) (pair_chart h₀ z).1
    change 0 < f z 1 ∧ f z 2 ∈ Icc (-1 : ℝ) 1 ↔ 0 < z 1
    rw [h₁, show f z 2 = 0 from (pair_chart h₀ z).2]
    norm_num
  rw [he]
  apply extended_iff_real
  intro z hz x
  have hz' : 0 < f z 1 := (show z ∈ f ⁻¹' fitDomain from he.symm ▸ hz).1
  exact (logE_logistic hz' (pair_chart h₀ z).2 x).trans (by rw [(pair_chart h₀ z).1])

variable [IsProbabilityMeasure P]

theorem logistic_pair_exists {p : V} (hs : 0 < p 1) (h₀ : p 2 = 0)
    (s : IIDSample P (law p)) :
    ∃ m : EstimatorSequence Ω F₂,
      ExtendedMaximizes s (fun x z ↦ logE x (slice (twoFree 0 1 (by decide)) p z))
        (slice (twoFree 0 1 (by decide)) p ⁻¹' fitDomain) m := by
  revert s
  rw [law_logistic hs h₀]
  intro s
  obtain ⟨m,hm⟩ := Logistic.exists_maximizesInProbability
    (show logisticPair p ∈ LocScale.domain from hs) s
  exact ⟨m, (logistic_pair_maximizes_iff h₀ s m).mpr hm⟩

theorem logistic_pair_limit {p : V} (hs : 0 < p 1) (h₀ : p 2 = 0)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω F₂)
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice (twoFree 0 1 (by decide)) p z))
      (slice (twoFree 0 1 (by decide)) p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (logisticPair p) ∧
      Efficient P m.estimate (logisticPair p)
        (LocScale.information logisticLoss (logisticPair p)) := by
  revert s
  rw [law_logistic hs h₀]
  intro s hm
  exact Logistic.mle_limit hs s m ((logistic_pair_maximizes_iff h₀ s m).mp hm)


private theorem one_chart {p : V} (h₀ : p 2 = 0) (b : Bool) (z : F₁) :
    let q := slice (oneFree (if b then 1 else 0)) p z
    logisticPair q = Held.locScaleFreeChart b (logisticPair p) z ∧ q 2 = 0 := by
  constructor
  · ext i
    cases b <;> fin_cases i
    · exact Held.chart_free (oneFree 0) p z 0
    · exact Held.chart_held (oneFree 0) p z (i := 1) (by rintro ⟨_,h⟩; exact zero_ne_one h)
    · exact Held.chart_held (oneFree 1) p z (i := 0) (by rintro ⟨_,h⟩; exact one_ne_zero h)
    · exact Held.chart_free (oneFree 1) p z 0
  exact (Held.chart_held _ p z (i := 2) (by cases b <;> simp [oneFree])).trans h₀

omit [IsProbabilityMeasure P] in
theorem logistic_one_maximizes_iff {p : V} (hs : 0 < p 1) (h₀ : p 2 = 0) (b : Bool)
    {ν : Measure ℝ} (s : IIDSample P ν) (m : EstimatorSequence Ω F₁) :
    ExtendedMaximizes s (fun x z ↦ logE x (slice (oneFree (if b then 1 else 0)) p z))
      (slice (oneFree (if b then 1 else 0)) p ⁻¹' fitDomain) m ↔
    MaximizesInProbability s
      (fun x z ↦ LocScale.logDensity logisticLoss x (Held.locScaleFreeChart b (logisticPair p) z))
      (Held.locScaleFreeDomain b) m := by
  let f := slice (oneFree (if b then 1 else 0)) p
  have he : f ⁻¹' fitDomain = Held.locScaleFreeDomain b := by
    ext z
    have h₁ : f z 1 = Held.locScaleFreeChart b (logisticPair p) z 1 :=
      congrArg (fun x : F₂ ↦ x 1) (one_chart h₀ b z).1
    change 0 < f z 1 ∧ f z 2 ∈ Icc (-1 : ℝ) 1 ↔ z ∈ Held.locScaleFreeDomain b
    rw [h₁, show f z 2 = 0 from (one_chart h₀ b z).2]
    cases b <;> norm_num [Held.locScaleFreeChart, Held.locScaleFreeDomain, logisticPair, hs]
  rw [he]
  apply extended_iff_real
  intro z hz x
  have hz' : 0 < f z 1 := (show z ∈ f ⁻¹' fitDomain from he.symm ▸ hz).1
  exact (logE_logistic hz' (one_chart h₀ b z).2 x).trans (by rw [(one_chart h₀ b z).1])

/-- With shape held at zero, true means location held and false means scale held. -/
theorem logistic_one_limit {p : V} (hs : 0 < p 1) (h₀ : p 2 = 0) (b : Bool)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω F₁)
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice (oneFree (if b then 1 else 0)) p z))
      (slice (oneFree (if b then 1 else 0)) p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.locScaleFreeTruth b (logisticPair p)) ∧
      Efficient P m.estimate (Held.locScaleFreeTruth b (logisticPair p))
        ((LocScale.information logisticLoss (logisticPair p)).submatrix
          (fun _ : Fin 1 ↦ if b then 1 else 0) (fun _ : Fin 1 ↦ if b then 1 else 0)) := by
  revert s
  rw [law_logistic hs h₀]
  intro s hm
  exact Logistic.Held.mle_limit hs s b m ((logistic_one_maximizes_iff hs h₀ b s m).mp hm)

end Asymptotics.TukeyLambdaRegular

end
