module

public import Asymptotics.Families.GenBetaGammaChange
public import Asymptotics.Families.GenBetaSuperunitShape
import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # The squared-power chart gives the physical likelihood ratio

The base law is gamma in the log distance from the held endpoint.
Positive power recovers the generalized beta density in this distance.
At power zero the comparison is between two gamma densities.

## Deviations

We compare log densities on the positive half-line. The common Jacobian
for the original observation cancels from the ratio.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Real Set TauCeti.Probability

namespace Asymptotics.GenBetaGamma
noncomputable section

open GenBetaGammaScore (V)
open GenBetaGammaFaceChart (correction log_kernel_identity)
open GenBetaSuperunitShape (physicalLog physicalLog_eq physical_integrable)
open GenBetaConditionalAllFreeShape (gapLog)

variable {q r y : ℝ} {h : V}

/-- The product of lower shape and power, extended by the gamma rate. -/
def productRate (q r : ℝ) (h : V) := r + h 0 - (q + h 1 - 1) * √(h 2) / 2

/-- Power, lower shape and upper shape for the finite branch. -/
def trialParam (q r : ℝ) (h : V) : V :=
  WithLp.toLp 2 ![√(h 2), productRate q r h / √(h 2), q + h 1]

def trialLog (q r y : ℝ) (h : V) :=
  if h 2 = 0 then log (gammaPDFReal (q + h 1) (r + h 0) y)
  else physicalLog (trialParam q r h) y

theorem trialParam_mem (hu : 0 < h 2) (hs : 0 < q + h 1) (ht : 0 < productRate q r h) :
    trialParam q r h ∈ GenBetaPowerLocal.positiveDomain :=
  ⟨sqrt_pos.mpr hu, div_pos ht (sqrt_pos.mpr hu), hs⟩

theorem trialLog_finite (hu : 0 < h 2) (hy : 0 < y) :
    trialLog q r y h = log (√(h 2)) -
      UnivariateML.Beta.logBeta (productRate q r h / √(h 2), q + h 1) -
      productRate q r h * y + (q + h 1 - 1) * log (1 - exp (-√(h 2) * y)) := by
  rw [trialLog, ite_eq_right hu.ne', physicalLog_eq _ hy]
  simp [trialParam, gapLog, mul_div_cancel₀ _ (sqrt_pos.mpr hu).ne']

theorem gamma_log (hq : 0 < q) (hr : 0 < r) (hy : 0 < y) :
    log (gammaPDFReal q r y) =
      log (r ^ q / Real.Gamma q) + (q - 1) * log y - r * y := by
  have ha := div_pos (rpow_pos_of_pos hr q) (Gamma_pos_of_pos hq)
  have hb := rpow_pos_of_pos hy (q - 1)
  rw [gammaPDFReal_of_nonneg hy.le, log_mul (mul_pos ha hb).ne' (exp_pos _).ne',
    log_mul ha.ne' hb.ne', log_rpow hy, log_exp, sub_eq_add_neg (_ + _)]

theorem gamma_normalized (hq : 0 < q) (hr : 0 < r) :
    (∫ y in Ioi (0 : ℝ), exp (log (gammaPDFReal q r y))) = 1 := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have he := integral_gammaMeasure_eq_integral_Ioi hq hr (fun _ ↦ (1 : ℝ))
  rw [integral_const, probReal_univ, one_smul] at he
  rw [he]
  apply setIntegral_congr_fun measurableSet_Ioi
  intro y hy
  have h : 0 < y := hy
  dsimp only
  rw [gammaPDFReal_of_nonneg h.le, smul_eq_mul, mul_one]
  exact exp_log (mul_pos (mul_pos (div_pos (rpow_pos_of_pos hr _)
    (Gamma_pos_of_pos hq)) (rpow_pos_of_pos h _)) (exp_pos _))

theorem trial_normalized (hh : h ∈ space) (hs : 0 < q + h 1)
    (ht : 0 < productRate q r h) :
    (∫ y in Ioi (0 : ℝ), exp (trialLog q r y h)) = 1 := by
  rcases eq_or_lt_of_le (show 0 ≤ h 2 from hh) with hu | hu
  · simp only [trialLog, hu.symm, ite_true]
    exact gamma_normalized hs (by simpa [productRate, hu.symm] using ht)
  simp only [trialLog, ite_eq_right hu.ne']
  exact (physical_integrable (trialParam_mem hu hs ht)).2

private theorem trial_shift (hq : 0 < q) (hr : 0 < r) (hh : h ∈ space)
    (hs : 0 < q + h 1) (ht : 0 < productRate q r h) :
    ∃ C : ℝ, ∀ y > 0, trialLog q r y h - log (gammaPDFReal q r y) = changeRaw q y h + C := by
  rcases eq_or_lt_of_le (show 0 ≤ h 2 from hh) with hu | hu
  · refine ⟨log ((r + h 0) ^ (q + h 1) / Real.Gamma (q + h 1)) -
      log (r ^ q / Real.Gamma q), fun y hy ↦ ?_⟩
    have ht' : 0 < r + h 0 := by simpa [productRate, hu.symm] using ht
    rw [trialLog, ite_eq_left hu.symm, gamma_log hs ht' hy, gamma_log hq hr hy]
    simp only [changeRaw, hu.symm, sqrt_zero, zero_mul, correction, ite_true]
    ring
  refine ⟨(q + h 1) * log (√(h 2)) -
    UnivariateML.Beta.logBeta (productRate q r h / √(h 2), q + h 1) -
    log (r ^ q / Real.Gamma q), fun y hy ↦ ?_⟩
  rw [trialLog_finite hu hy, gamma_log hq hr hy, log_kernel_identity (sqrt_pos.mpr hu) hy,
    changeRaw, abs_of_pos hy, productRate]
  ring

theorem ell_eq (hq : 0 < q) (hr : 0 < r) (hh : h ∈ space) (hs : 0 < q + h 1)
    (ht : 0 < productRate q r h) (hy : 0 < y) :
    ell q r y h = trialLog q r y h - log (gammaPDFReal q r y) := by
  obtain ⟨C, hC⟩ := trial_shift hq hr hh hs ht
  let D := -(C + ∫ x, changeRaw q x h ∂gammaMeasure q r)
  have he (x : ℝ) (hx : 0 < x) :
      log (gammaPDFReal q r x) + centered q r x h = D + trialLog q r x h := by
    unfold centered D
    linarith [hC x hx]
  have hi : (∫ x, exp (centered q r x h) ∂gammaMeasure q r) = exp D := by
    rw [integral_gammaMeasure_eq_integral_Ioi hq hr]
    calc
      _ = ∫ x in Ioi (0 : ℝ), exp D * exp (trialLog q r x h) := by
        apply setIntegral_congr_fun measurableSet_Ioi
        intro x hx
        have hxp : 0 < x := hx
        dsimp only
        rw [smul_eq_mul, ← gammaPDFReal_of_nonneg hxp.le, ← exp_add, ← he x hxp, exp_add,
          exp_log]
        rw [gammaPDFReal_of_nonneg hxp.le]
        exact mul_pos (mul_pos (div_pos (rpow_pos_of_pos hr _)
          (Gamma_pos_of_pos hq)) (rpow_pos_of_pos hxp _)) (exp_pos _)
      _ = exp D := by rw [integral_const_mul, trial_normalized hh hs ht, mul_one]
  rw [ell, partition, hi, log_exp]
  linarith [he y hy]


/-- The finite fits and gamma face in displacement coordinates. -/
def trialDomain (q r : ℝ) : Set V :=
  {h | h ∈ space ∧ 0 < q + h 1 ∧ 0 < productRate q r h}

theorem small_ball (hq : 0 < q) (hr : 0 < r) :
    ∃ ρ > (0 : ℝ), Metric.closedBall (0 : V) ρ ∩ space ⊆ trialDomain q r := by
  have hs : IsOpen {h : V | 0 < q + h 1} := isOpen_lt continuous_const (by fun_prop)
  have ht : IsOpen {h : V | 0 < productRate q r h} :=
    isOpen_lt continuous_const (by unfold productRate; fun_prop)
  have h₀ : (0 : V) ∈ {h : V | 0 < q + h 1} ∩ {h : V | 0 < productRate q r h} := by
    simp [productRate, hq, hr]
  obtain ⟨ρ, hρ, hsub⟩ := Metric.mem_nhds_iff.mp ((hs.inter ht).mem_nhds h₀)
  exact ⟨ρ / 2, half_pos hρ, fun _ hh ↦ ⟨hh.2, hsub
    (Metric.closedBall_subset_ball (half_lt_self hρ) hh.1)⟩⟩

/-- Finite parameters are ordered by power, lower shape and upper shape. -/
def fromFinite (q r : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![p 0 * p 1 + (p 2 - 1) * p 0 / 2 - r, p 2 - q, (p 0) ^ 2]

def fromGamma (q r s t : ℝ) : V := WithLp.toLp 2 ![t - r, s - q, 0]

theorem fromFinite_rate (q r : ℝ) {p : V} (hp : p ∈ GenBetaPowerLocal.positiveDomain) :
    productRate q r (fromFinite q r p) = p 0 * p 1 := by
  simp [productRate, fromFinite, sqrt_sq hp.1.le]

theorem fromFinite_mem (q r : ℝ) {p : V} (hp : p ∈ GenBetaPowerLocal.positiveDomain) :
    fromFinite q r p ∈ trialDomain q r := by
  refine ⟨sq_nonneg (p 0), ?_, ?_⟩
  · simpa [fromFinite] using hp.2.2
  rw [fromFinite_rate q r hp]
  exact mul_pos hp.1 hp.2.1

theorem trialParam_fromFinite (q r : ℝ) {p : V} (hp : p ∈ GenBetaPowerLocal.positiveDomain) :
    trialParam q r (fromFinite q r p) = p := by
  rw [trialParam, fromFinite_rate q r hp]
  ext j
  fin_cases j <;> simp [fromFinite, sqrt_sq hp.1.le, mul_div_cancel_left₀ _ hp.1.ne']

theorem fromFinite_trialParam (q r : ℝ) (hu : 0 < h 2) :
    fromFinite q r (trialParam q r h) = h := by
  ext j
  fin_cases j <;>
    simp only [fromFinite, Fin.isValue, trialParam, Matrix.cons_val_zero, Matrix.cons_val_one,
      mul_div_cancel₀ _ (sqrt_pos.mpr hu).ne', Matrix.cons_val, add_sub_cancel_left,
      sq_sqrt hu.le, Fin.zero_eta, Fin.mk_one, Fin.reduceFinMk]
  unfold productRate
  ring

theorem trialLog_fromFinite (q r y : ℝ) {p : V} (hp : p ∈ GenBetaPowerLocal.positiveDomain) :
    trialLog q r y (fromFinite q r p) = physicalLog p y := by
  have hu : (fromFinite q r p) 2 ≠ 0 := (sq_pos_of_pos hp.1).ne'
  rw [trialLog, ite_eq_right hu, trialParam_fromFinite q r hp]

theorem fromGamma_mem (q r : ℝ) {s t : ℝ} (hs : 0 < s) (ht : 0 < t) :
    fromGamma q r s t ∈ trialDomain q r := by
  simp [trialDomain, fromGamma, productRate, space, hs, ht]

theorem fromGamma_trial (q r : ℝ) (hu : h 2 = 0) :
    fromGamma q r (q + h 1) (r + h 0) = h := by
  ext j
  fin_cases j <;> simp [fromGamma, hu]

theorem trialLog_fromGamma (q r s t y : ℝ) :
    trialLog q r y (fromGamma q r s t) = log (gammaPDFReal s t y) := by
  simp [trialLog, fromGamma]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem sample_eq (hq : 0 < q) (hr : 0 < r) (s : IIDSample P (gammaMeasure q r)) :
    ∀ᵐ ω ∂P, ∀ n h, h ∈ trialDomain q r →
      sampleLogLikelihood s (ell q r) n ω h =
        sampleLogLikelihood s (trialLog q r) n ω h -
        ∑ i ∈ Finset.range n, log (gammaPDFReal q r (s.obs i ω)) := by
  have hpos : ∀ᵐ ω ∂P, ∀ i : ℕ, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
      (ae_pos_gammaMeasure q r)
  filter_upwards [hpos] with ω hω n h hh
  simp only [sampleLogLikelihood, ← Finset.sum_sub_distrib]
  exact Finset.sum_congr rfl fun i _ ↦ ell_eq hq hr hh.1 hh.2.1 hh.2.2 (hω i)

theorem maximizes_iff (hq : 0 < q) (hr : 0 < r) (s : IIDSample P (gammaMeasure q r))
    {D : Set V} (hd : D ⊆ trialDomain q r) (m : EstimatorSequence Ω V) :
    MaximizesInProbability s (ell q r) D m ↔ MaximizesInProbability s (trialLog q r) D m := by
  unfold MaximizesInProbability
  have he (n : ℕ) : P {ω | ¬ (m.estimate n ω ∈ D ∧
      IsMaxOn (sampleLogLikelihood s (ell q r) n ω) D (m.estimate n ω))} =
      P {ω | ¬ (m.estimate n ω ∈ D ∧
        IsMaxOn (sampleLogLikelihood s (trialLog q r) n ω) D (m.estimate n ω))} := by
    apply measure_congr
    filter_upwards [sample_eq hq hr s] with ω hw
    apply not_congr
    refine and_congr_right fun hm ↦ ?_
    simp only [isMaxOn_iff]
    apply forall_congr'
    intro z
    refine forall_congr' fun hz ↦ ?_
    rw [hw n z (hd hz), hw n _ (hd hm), sub_le_sub_iff_right]
  simp_rw [he]

end
end Asymptotics.GenBetaGamma
end
