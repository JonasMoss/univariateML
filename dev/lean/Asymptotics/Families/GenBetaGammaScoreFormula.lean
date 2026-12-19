module

public import Asymptotics.Families.GenBetaGammaScore
import all Asymptotics.Families.Gamma
import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # The transverse score at a gamma fit

The rate and squared-power coordinates use the first two raw gamma
moments. At the profile rate, the transverse score sum changes sign
with the product of shape minus one and excess squared coefficient
of variation.

## Deviations

The calculation is pointwise in the shape. It does not require the
shape score equation or decide which global candidate maximizes.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Set Topology
namespace Asymptotics.GenBetaGammaScore
noncomputable section

variable {q r : ℝ}

theorem mean_direction (hq : 0 < q) (hr : 0 < r) (h : ℝ × ℝ) :
    (∫ x, Gamma.directionStatistic h x ∂gammaMeasure q r) =
      h.1 * (UnivariateML.Gamma.digamma q - Real.log r) - q * h.2 / r := by
  have hp : (q, r) ∈ UnivariateML.Gamma.domain := ⟨hq, hr⟩
  have ht : (q, r) + (0 : ℝ) • h ∈ UnivariateML.Gamma.domain := by simpa using hp
  simpa using (Gamma.directional_partition_moments hp h).2.1.symm.trans
    (Gamma.hasDerivAt_partition_line (p := (q, r)) (h := h) (t := 0) ht).deriv

theorem mean_one (hq : 0 < q) (hr : 0 < r) : (∫ x, x ∂gammaMeasure q r) = q / r :=
  TauCeti.Probability.integral_id_gammaMeasure hq hr

theorem mean_log (hq : 0 < q) (hr : 0 < r) :
    (∫ x, Real.log x ∂gammaMeasure q r) = UnivariateML.Gamma.digamma q - Real.log r := by
  simpa [Gamma.directionStatistic] using mean_direction hq hr (1, 0)

theorem mean_two (hq : 0 < q) (hr : 0 < r) :
    (∫ x, x ^ 2 ∂gammaMeasure q r) = q * (q + 1) / r ^ 2 :=
  TauCeti.Probability.integral_sq_gammaMeasure hq hr

theorem score_coord (hq : 0 < q) (hr : 0 < r) (y : ℝ) (i : Fin 3) :
    score q r y i = raw q y i - ∫ x, raw q x i ∂gammaMeasure q r := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).integral_comp_comm
    ((raw_memLp hq hr).integrable (by norm_num))
  exact congrArg (fun t ↦ raw q y i - t) h.symm

theorem score_rate (hq : 0 < q) (hr : 0 < r) (y : ℝ) :
    score q r y 0 = q / r - y := by
  rw [score_coord hq hr]
  change -y - (∫ x, -x ∂gammaMeasure q r) = _
  rw [integral_neg, mean_one hq hr]
  ring

theorem score_shape (hq : 0 < q) (hr : 0 < r) {y : ℝ} (hy : 0 < y) :
    score q r y 1 = Real.log (r * y) - UnivariateML.Gamma.digamma q := by
  rw [score_coord hq hr]
  change Real.log y - (∫ x, Real.log x ∂gammaMeasure q r) = _
  rw [mean_log hq hr, Real.log_mul hr.ne' hy.ne']
  ring

theorem score_power (hq : 0 < q) (hr : 0 < r) (y : ℝ) :
    score q r y 2 = (q - 1) / 24 * (y ^ 2 - q * (q + 1) / r ^ 2) := by
  rw [score_coord hq hr]
  change (q - 1) / 24 * y ^ 2 - (∫ x, (q - 1) / 24 * x ^ 2 ∂gammaMeasure q r) = _
  rw [integral_const_mul, mean_two hq hr, mul_sub]

variable {n : ℕ}

def sampleMean (x : Fin n → ℝ) : ℝ := (∑ i, x i) / n

def cvSq (x : Fin n → ℝ) : ℝ :=
  sampleMean (fun i ↦ x i ^ 2) / (sampleMean x) ^ 2 - 1

theorem sampleMean_pos (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    0 < sampleMean x := by
  let _ : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  exact div_pos (Finset.sum_pos (fun i _ ↦ hx i) Finset.univ_nonempty) (by positivity)

theorem score_sum_profile (hq : 0 < q) (hn : 0 < n) {x : Fin n → ℝ} (hm : 0 < sampleMean x) :
    (∑ i, score q (q / sampleMean x) (x i) 2) =
      n * (sampleMean x) ^ 2 / 24 * ((q - 1) * (cvSq x - 1 / q)) := by
  simp_rw [score_power hq (div_pos hq hm)]
  rw [← Finset.mul_sum, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin,
    nsmul_eq_mul, cvSq]
  change _ = n * (sampleMean x) ^ 2 / 24 * ((q - 1) *
    (((∑ i, x i ^ 2) / n) / (sampleMean x) ^ 2 - 1 - 1 / q))
  field_simp
  ring

theorem score_sum_pos_iff (hq : 0 < q) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    0 < (∑ i, score q (q / sampleMean x) (x i) 2) ↔ 0 < (q - 1) * (cvSq x - 1 / q) := by
  have hm := sampleMean_pos hn hx
  rw [score_sum_profile hq hn hm, mul_pos_iff_of_pos_left (by positivity)]

end
end Asymptotics.GenBetaGammaScore
end
